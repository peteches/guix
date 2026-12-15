#!/usr/bin/env node
// Generate one image with the Qwen Image 2512 + Lightning 4-step LoRA workflow
// over the ComfyUI HTTP API. Derived from the exported workflow
// image_qwen_Image_2512.json (assets/qwen-image-4step.json, with the
// "Enable 4 Steps LoRA?" switch forced on -> 4 steps, CFG 1.0).
//
// Usage:
//   node generate.mjs --prompt "..." [--width 1024] [--height 1024]
//                     [--seed N] [--out PATH] [--base URL] [--timeout MS]
//
// Width/height are snapped to multiples of 16 (EmptySD3LatentImage requires step 16).
// Writes the PNG to --out (default ./qwen-image-<seed>.png) and prints its path.
// Exit code 0 on success, 1 on failure.

import { readFileSync, writeFileSync } from 'node:fs';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';

const SKILL_DIR = dirname(dirname(fileURLToPath(import.meta.url)));
const TEMPLATE = join(SKILL_DIR, 'assets', 'qwen-image-4step.json');

const BASE = (process.env.COMFY_URL || 'https://comfyui.ts.peteches.co.uk').replace(/\/$/, '');

const args = process.argv.slice(2);
const flag = (name, dflt) => {
  const i = args.indexOf(`--${name}`);
  return i >= 0 && args[i + 1] != null ? args[i + 1] : dflt;
};

const PROMPT = flag('prompt', '');
const WIDTH = Number(flag('width', 1024));
const HEIGHT = Number(flag('height', 1024));
const SEED = Number(flag('seed', Math.floor(Math.random() * 2 ** 32)));
const OUT = flag('out', `qwen-image-${SEED}.png`);
const TIMEOUT = Number(flag('timeout', 600000));

if (!PROMPT.trim()) {
  console.error('usage: generate.mjs --prompt "..." [--width N] [--height N] [--seed N] [--out PATH]');
  process.exit(1);
}
for (const [name, v] of [['width', WIDTH], ['height', HEIGHT]]) {
  if (!Number.isFinite(v) || v < 256 || v > 8192) {
    console.error(`--${name} must be a number between 256 and 8192, got ${v}`);
    process.exit(1);
  }
}
const snap16 = (n) => Math.max(16, Math.round(n / 16) * 16);

async function api(path, opts) {
  const r = await fetch(BASE + path, opts);
  if (!r.ok) throw new Error(`HTTP ${r.status} ${path}: ${await r.text()}`);
  return r.json();
}

// Build the graph from the template: patch prompt, size, seed.
const wf = JSON.parse(readFileSync(TEMPLATE, 'utf8'));
wf['238:227'].inputs.text = PROMPT;          // CLIPTextEncode (positive)
wf['238:232'].inputs.width = snap16(WIDTH);  // EmptySD3LatentImage
wf['238:232'].inputs.height = snap16(HEIGHT);
wf['238:230'].inputs.seed = SEED;            // KSampler
// Sanity: the 4-step switch must be on (steps=4, cfg=1 via the switch nodes).
if (wf['238:229'].inputs.value !== true) throw new Error('template bug: 4-step switch is off');
if (wf['238:230'].inputs.sampler_name !== 'euler' || wf['238:230'].inputs.scheduler !== 'simple')
  throw new Error('template bug: unexpected sampler settings');

const sleep = (ms) => new Promise((res) => setTimeout(res, ms));

try {
  console.log(`submitting to ${BASE} (${snap16(WIDTH)}x${snap16(HEIGHT)}, seed ${SEED})...`);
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