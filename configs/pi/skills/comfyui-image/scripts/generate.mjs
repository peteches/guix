#!/usr/bin/env node
// Generate one image with the MiniMax H3 image workflow over the ComfyUI
// HTTP API. Two exported workflows are bundled as assets:
//
//   assets/minimax_h3_image_ref.json  — image-to-image / reference edit.
//     Accepts up to 9 reference images (--ref-0 .. --ref-8). Each reference is
//     base64-encoded (or passed through as a URL) into the corresponding
//     `images.image_N` slot of the "MiniMax H3 Image Conditioning" node, so
//     --ref-N is referenceable in the prompt as <Picture N>.
//
//   assets/minimax_h3_image_t2i.json  — plain text-to-image. Used automatically
//     when no --ref-N flags are given.
//
// Usage:
//   node generate.mjs --prompt "..." [--ref-N PATH_OR_URL] ...
//                     [--aspect-ratio R] [--megapixels N] [--multiple N]
//                     [--seed N] [--out PATH] [--base URL] [--timeout MS]
//
// Resolution is controlled via the workflows' ResolutionSelector nodes:
//   --aspect-ratio  e.g. "1:1 (Square)", "9:16 (Portrait Widescreen)"
//                   (default: "1:1 (Square)" for ref, "9:16 (Portrait Widescreen)" for t2i)
//   --megapixels    resolution budget in megapixels (default: 1 ref / 16 t2i)
//   --multiple      pixel dimension multiple (default: 8 ref / 32 t2i)
//
// Writes the PNG to --out (default ./minimax-h3-image-<seed>.png) and prints
// its path. Exit code 0 on success, 1 on failure.

import { readFileSync, writeFileSync } from 'node:fs';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';

const SKILL_DIR = dirname(dirname(fileURLToPath(import.meta.url)));
const BASE = (process.env.COMFY_URL || 'https://comfyui.ts.peteches.co.uk').replace(/\/$/, '');

const MAX_REFS = 9; // --ref-0 .. --ref-8

const args = process.argv.slice(2);
const flag = (name, dflt) => {
  const i = args.indexOf(`--${name}`);
  return i >= 0 && args[i + 1] != null ? args[i + 1] : dflt;
};

// Collect --ref-N flags; reject unknown indices.
const refs = new Map();
for (let i = 0; i < args.length; i++) {
  const m = /^--ref-(\d+)$/.exec(args[i]);
  if (!m) continue;
  const n = Number(m[1]);
  if (n >= MAX_REFS) {
    console.error(`--ref-${n}: reference index must be 0..${MAX_REFS - 1}`);
    process.exit(1);
  }
  const v = args[i + 1];
  if (v == null || v.startsWith('--')) {
    console.error(`--ref-${n}: missing value (path to an image file, or a URL)`);
    process.exit(1);
  }
  refs.set(n, v);
  i++; // consume value
}

const PROMPT = flag('prompt', '');
const SEED = Number(flag('seed', Math.floor(Math.random() * 2 ** 32)));
const OUT = flag('out', `minimax-h3-image-${SEED}.png`);
const TIMEOUT = Number(flag('timeout', 600000));

if (!PROMPT.trim()) {
  console.error(
    'usage: generate.mjs --prompt "..." [--ref-N PATH] ... [--aspect-ratio R] ' +
    '[--megapixels N] [--multiple N] [--seed N] [--out PATH]'
  );
  process.exit(1);
}
if (!Number.isInteger(SEED) || SEED < 0) {
  console.error(`--seed must be a non-negative integer, got ${SEED}`);
  process.exit(1);
}

// Workflow selection: any reference image => ref workflow, else t2i.
const USE_REF = refs.size > 0;
const TEMPLATE = join(
  SKILL_DIR,
  'assets',
  USE_REF ? 'minimax_h3_image_ref.json' : 'minimax_h3_image_t2i.json'
);

// Per-workflow node ids (from the exported graphs).
const NODES = USE_REF
  ? {
      prompt: '43',      // PrimitiveStringMultiline (.value)
      promptKey: 'value',
      conditioning: '32', // MiniMaxH3ImageConditioning
      resolution: '65',   // ResolutionSelector
      sampler: '38',      // KSampler (.seed)
      // images.image_N slot -> LoadImageFromBase64OrUrl node id
      refSlots: {
        0: '64', 1: '66', 2: '67', 3: '68', 4: '69',
        5: '70', 6: '71', 7: '72', 8: '73', 9: '74',
      },
      defaults: { aspect: '1:1 (Square)', megapixels: 1, multiple: 8 },
    }
  : {
      prompt: '23:5',     // MiniMaxH3ImageConditioning (.prompt)
      promptKey: 'prompt',
      conditioning: '23:5',
      resolution: '14',   // ResolutionSelector
      sampler: '23:7',    // KSampler (.seed)
      refSlots: {},
      defaults: { aspect: '9:16 (Portrait Widescreen)', megapixels: 16, multiple: 32 },
    };

const ASPECT = flag('aspect-ratio', NODES.defaults.aspect);
const MEGAPIXELS = Number(flag('megapixels', NODES.defaults.megapixels));
const MULTIPLE = Number(flag('multiple', NODES.defaults.multiple));

for (const [name, v] of [['megapixels', MEGAPIXELS], ['multiple', MULTIPLE]]) {
  if (!Number.isFinite(v) || v <= 0) {
    console.error(`--${name} must be a positive number, got ${v}`);
    process.exit(1);
  }
}

// Encode a reference: URLs (http/https/data:) pass through; anything else is
// treated as a local file path and base64-encoded.
function encodeRef(n, v) {
  if (/^(https?:|data:)/i.test(v)) return v;
  try {
    return readFileSync(v).toString('base64');
  } catch (err) {
    throw new Error(`--ref-${n}: cannot read '${v}': ${err.message}`);
  }
}

async function api(path, opts) {
  const r = await fetch(BASE + path, opts);
  if (!r.ok) throw new Error(`HTTP ${r.status} ${path}: ${await r.text()}`);
  return r.json();
}

const sleep = (ms) => new Promise((res) => setTimeout(res, ms));

try {
  const wf = JSON.parse(readFileSync(TEMPLATE, 'utf8'));
  const need = (id) => {
    if (!wf[id]) throw new Error(`template bug: node ${id} missing from ${TEMPLATE}`);
    return wf[id];
  };

  // Patch prompt, resolution, seed.
  need(NODES.prompt).inputs[NODES.promptKey] = PROMPT;
  const rs = need(NODES.resolution).inputs;
  rs.aspect_ratio = ASPECT;
  rs.megapixels = MEGAPIXELS;
  rs.multiple = MULTIPLE;
  need(NODES.sampler).inputs.seed = SEED;

  // Patch reference image slots.
  for (const [n, v] of refs) {
    const loaderId = NODES.refSlots[n];
    if (!loaderId) throw new Error(`template bug: no loader node for ref slot ${n}`);
    need(loaderId).inputs.image = encodeRef(n, v);
  }

  const refDesc = refs.size
    ? [...refs.keys()].sort((a, b) => a - b).map((n) => `ref-${n}`).join(',')
    : 'none (t2i)';
  console.log(
    `submitting to ${BASE} (${USE_REF ? 'ref' : 't2i'} workflow, ` +
    `${ASPECT}, ${MEGAPIXELS}MP, multiple ${MULTIPLE}, refs: ${refDesc}, seed ${SEED})...`
  );
  const sub = await api('/prompt', {
    method: 'POST',
    headers: { 'Content-Type': 'application/json' },
    body: JSON.stringify({ prompt: wf, client_id: 'comfyui-image-skill' }),
  });
  const promptId = sub.prompt_id;

  // Poll /history until the prompt settles.
  const deadline = Date.now() + TIMEOUT;
  let entry = null;
  while (Date.now() < deadline) {
    const h = await api(`/history/${promptId}`);
    if (h[promptId]) { entry = h[promptId]; break; }
    await sleep(2000);
  }
  if (!entry) throw new Error(`timed out after ${TIMEOUT} ms waiting for ${promptId}`);

  if (entry.status && entry.status.status_str === 'error') {
    const msg = (entry.status.messages || [])
      .map((m) => (Array.isArray(m) ? m.slice(-1)[0] : m))
      .filter((m) => m && m.message)
      .map((m) => `${m.node_type || ''}: ${m.message}`)
      .join('; ');
    throw new Error(`workflow error: ${msg || JSON.stringify(entry.status)}`);
  }

  const images = Object.values(entry.outputs || {}).flatMap((o) => (o && o.images) || []);
  if (!images.length) throw new Error('no images in output');
  const img = images[0];

  const view = `${BASE}/view?filename=${encodeURIComponent(img.filename)}` +
    `&subfolder=${encodeURIComponent(img.subfolder || '')}&type=${encodeURIComponent(img.type || 'output')}`;
  const r = await fetch(view);
  if (!r.ok) throw new Error(`HTTP ${r.status} downloading ${view}`);
  writeFileSync(OUT, Buffer.from(await r.arrayBuffer()));
  console.log(`saved ${OUT} (${img.filename}, seed ${SEED})`);
} catch (err) {
  console.error(`generate failed: ${err.message}`);
  process.exit(1);
}