#!/usr/bin/env node
// Drive the "H3 Long Auto" Geiru Window Director workflow over the ComfyUI HTTP API only.
//
// Why this exists: the Director node's buttons (Direct / Blend all / Approve / Re-roll / Rewind /
// Replace) are browser-side sugar over one graph input — `action` — and every bit of window state
// (which windows exist, which are approved, whether the take is blended) lives server-side under
// output/geiru_window_director/<run_name>. Measured 2026-12-11: a whole three-window take plus its
// blend runs headless through this script, no browser and no uploads. The reference portrait goes
// in as a base64 data URI through LoadImageFromBase64OrUrl, so nothing has to be staged on the
// server's filesystem either.
//
// Verbs:
//   run     full take: approve-loop until every window is made, then blend, then download the mp4
//   status  print the server-side director status for a run
//   submit  queue one action (approve|reroll|rewind|replace|blend) and print its prompt_id
//   wait    block until a prompt_id settles
//   blend   submit a blend and wait for it (shortcut for submit+wait)
//
// Flags:
//   --run NAME          take name; windows are kept per name, so a new name is a fresh take
//   --prompts FILE      JSON array of 3 window prompt strings (~25 s take), 6 (~60 s take),
//                       or 30 (~5 min take); the count selects the workflow template (TEMPLATES)
//   --loras FILE        JSON array of {name, strength}; name is relative to the loras folder,
//                       e.g. "minimaxloras/oral-cum/MM-H3 - Blowjob v3.safetensors"
//   --ref PATH          reference image; defaults to Tiffany's canonical portrait (see below)
//   --ref2 PATH          second reference image, wired as <Picture 2> on every
//                       ReferenceToVideo node (the node's ref_images input autogrows;
//                       ordinals in prompts are 1-based per type, so --ref is Picture 1)
//   --refs FILE          per-window reference manifest; replaces --ref/--ref2/--ref-audioN.
//                       JSON array with one entry per window (same count as --prompts):
//                         [
//                           { "images": ["char1.png", "char2.png"], "audios": ["voice1.flac"] },
//                           { "images": ["char1.png", "char2.png"], "audios": ["voice1.flac"] },
//                           { "images": ["char1.png"],               "audios": ["voice1.flac"] }
//                         ]
//                       Each window's images are wired as <Picture 1..N> and audios as
//                       <Audio 1..M> on THAT window's ReferenceToVideo node only, so a
//                       character absent from a clip gets no reference there and the
//                       window's prompt must use its own 1-based ordinals. Image values
//                       are local paths (deduped by resolved path — one LoadImage node
//                       per unique image); audio values are filenames already uploaded
//                       to the server's input directory, as for --ref-audioN. At most 10
//                       images and 3 audios per window.
//                       Videos: "videos": ["clip.mp4"] wires the clip's frames as <Video 1> on
//                       that window only (uploaded to the server's input directory first, as for
//                       audio; resampled to 24 fps, capped at 362 frames ~15 s). To reuse the
//                       clip's sound, give its soundtrack as an object: {"file": "clip.mp4",
//                       "audio": "soundtrack.wav"} — the audio is a separate uploaded filename
//                       wired as the video's paired soundtrack and takes its own <Audio N>
//                       ordinal, emitted BEFORE <Video N>. At most 3 videos per window.
//   --width N           generation width, --height N the height. Both required together and both
//                       multiples of 32. Every shipped template hard-codes 480x864 (portrait) on
//                       each ReferenceToVideo node, which is the model's stock shape rather than a
//                       choice: the node's own default is 1344x768 and it accepts any multiple of 32
//                       up to 16384, so this is the only way to get landscape or 768p output.
//   --ref-video1..3     reference video, max 3, wired onto every window as <Video N> (frames
//                       only; no soundtrack). A filename already in the server's input directory,
//                       resampled to 24 fps and capped at 362 frames (~15 s). For a soundtrack use
//                       the per-window --refs manifest ("audio" key).
//   --ref-audio1..3     standalone reference audio for voice timbre, max 3, wired onto every window
//                       as <Audio N>. The value is a filename already in the server's input
//                       directory, not a local path: POST the file to /upload/image first (the
//                       /upload/audio route is GET-only on this server and answers 405), e.g.
//                         curl -F "image=@voice.flac" -F "overwrite=true" $COMFY_URL/upload/image
//                       Give each speaker's clip a distinct filename or the second upload silently
//                       overwrites the first. /object_info's cached option list for LoadAudio is
//                       stale after an upload; validation at /prompt time re-reads the directory,
//                       so a stale list here does not mean the file is unusable.
//   --out PATH          where the finished mp4 is written (run verb only; default ./<run>-final.mp4)
//   --prompt ID         for wait
//   --action NAME       for submit (default approve)
//   --base URL          ComfyUI base URL (default https://comfyui.ts.peteches.co.uk or $COMFY_URL)
//   --timeout MS        per-prompt wait budget (default 3600000)
//   --send              send the finished mp4 back over Telegram (run verb only)
//   --chat ID           target chat for --send (default: config allowedChats/reminderChats,
//                       else the most recent numeric chat in <dataDir>/harness-chats.sqlite3)
//   --caption TEXT      caption for --send (default: take name, length and size)
//
// Exit code is 0 on success, 1 on a failed or timed-out run, so a calling agent can branch on it.

import { readFileSync, writeFileSync, existsSync, realpathSync } from 'node:fs';
import { dirname, join, resolve } from 'node:path';
import { homedir } from 'node:os';
import { fileURLToPath, pathToFileURL } from 'node:url';

// realpath first: the skill now lives in the guix repo (configs/pi/skills) and is symlinked into
// ~/.agents/skills, so resolving .. through the link would land in a different tree entirely.
// That also means the aiBots checkout is NOT a fixed .. hop away from SKILL_DIR anymore — the
// deployed service sets TIFFANY_WORKSPACE, a symlink back inside the repo would make the old
// '..','..','..' work, and a plain checkout sits at ~/area_51/aiBots, so REPO_DIR must be
// probed (findRepo below), never derived.
const SKILL_DIR = dirname(dirname(realpathSync(fileURLToPath(import.meta.url))));
// Window count selects the workflow: 3 windows tile a 600-frame (~25 s) latent at the stock
// context_length 226 / overlap 39; 6 windows need context_length 277 to tile the 1433-frame
// (~60 s) latent (5*(82-12)+82 = 428 >= 417 video-latent frames); 30 windows tile a 6993-frame
// (~291 s) latent at context_length 277 / overlap 39 (video_latent_t 2059, stride 70, last
// window 1970-2058). One template per count.
const TEMPLATES = {
  3: join(SKILL_DIR, 'assets', 'workflow-template.json'),
  6: join(SKILL_DIR, 'assets', 'workflow-template-6w.json'),
  30: join(SKILL_DIR, 'assets', 'workflow-template-30w.json'),
};
// The PrimitiveStringMultiline node holding each window's prompt, per template.
const TEXT_NODES = {
  3: ['3072', '3073', '3074'],
  6: ['3072', '3073', '3074', '3077', '3078', '3079'],
  30: [
    '3072', '3073', '3074', '3077', '3078', '3079',
    ...Array.from({ length: 24 }, (_, i) => String(4000 + i)),
  ],
};
const BASE = process.env.COMFY_URL || 'https://comfyui.ts.peteches.co.uk';

const args = process.argv.slice(2);
const verb = args[0] || 'status';
const flag = (name, dflt) => {
  const i = args.indexOf(`--${name}`);
  return i >= 0 && args[i + 1] != null ? args[i + 1] : dflt;
};

const RUN = flag('run', process.env.RUN || '');
const PROMPTS_FILE = flag('prompts', '');
const LORAS_FILE = flag('loras', '');
const REF = flag('ref', '');
const REF2 = flag('ref2', '');
// Per-window reference manifest (see --refs in the header). Replaces --ref/--ref2/--ref-audioN
// when given: each window's ReferenceToVideo node gets only the references listed for it.
const REFS_FILE = flag('refs', '');
// Standalone reference audio (voice timbre), as a filename already uploaded to
// ComfyUI's /upload/audio endpoint. Repeatable via --ref-audio1/2/3 (max 3).
const REF_AUDIOS = [flag('ref-audio1', ''), flag('ref-audio2', ''), flag('ref-audio3', '')].filter(Boolean);
// Reference videos (frames only, as for --ref-audioN: uploaded filenames). Repeatable via
// --ref-video1/2/3 (max 3); wired onto every window. Soundtracks need the --refs manifest.
const REF_VIDEOS = [flag('ref-video1', ''), flag('ref-video2', ''), flag('ref-video3', '')].filter(Boolean);
// Generation resolution. The shipped templates hard-code 480x864 (portrait) on every
// ReferenceToVideo node; the node's own default is 1344x768 landscape and both accept any
// multiple of 32 up to 16384, so this overrides it without touching the template.
const WIDTH = Number(flag('width', 0));
const HEIGHT = Number(flag('height', 0));
const OUT = flag('out', '');
const PROMPT_ID = flag('prompt', '');
const ACTION = flag('action', 'approve');
const TIMEOUT_MS = Number(flag('timeout', 3600000));
const SEND = args.includes('--send');
const CHAT = flag('chat', '');
const CAPTION = flag('caption', '');

if (!RUN) {
  console.error('error: --run NAME is required');
  process.exit(1);
}

/** ComfyUI HTTP helper: throws with the body on a non-2xx so the caller sees why. */
async function api(path, opts) {
  const r = await fetch(BASE + path, opts);
  if (!r.ok) throw new Error(`${path} -> HTTP ${r.status}: ${(await r.text()).slice(0, 400)}`);
  return r.json();
}

/**
 * Find the aiBots checkout this skill needs (src/lib for --send, the portrait under findRef).
 * The skill lives in the guix repo now, so the checkout is probed rather than derived:
 * $TIFFANY_WORKSPACE (set by the deployed Tiffany service), the old '..','..','..' shape
 * (works again if the skill is symlinked back inside the repo), then ~/area_51/aiBots.
 * @returns {string} absolute path of the first candidate holding src/lib/config.mjs.
 */
function findRepo() {
  const candidates = [];
  if (process.env.TIFFANY_WORKSPACE) candidates.push(process.env.TIFFANY_WORKSPACE);
  candidates.push(resolve(SKILL_DIR, '..', '..', '..'));
  candidates.push(join(homedir(), 'area_51', 'aiBots'));
  for (const p of candidates) if (existsSync(join(p, 'src', 'lib', 'config.mjs'))) return p;
  throw new Error(
    `could not find the aiBots checkout with src/lib/config.mjs (tried: ${candidates.join(', ')}) — ` +
    'set TIFFANY_WORKSPACE to the checkout path and try again.',
  );
}

/**
 * Find a reference image: explicit --ref first, then Tiffany's canonical portrait in whatever
 * data dir this process is configured with (TIFFANY_DATA_DIR), then the dev checkout, then the
 * deployed service's store-independent path. Returns the first path that exists.
 * @returns {string}
 */
function findRef() {
  const candidates = [REF];
  if (process.env.TIFFANY_DATA_DIR) candidates.push(join(process.env.TIFFANY_DATA_DIR, 'avatar', 'tiffany-reference.png'));
  candidates.push(join(findRepo(), 'bots', 'Tiffany', 'data', 'avatar', 'tiffany-reference.png'));
  candidates.push('/var/lib/tiffany/avatar/tiffany-reference.png');
  for (const p of candidates) if (p && existsSync(p)) return p;
  throw new Error(`no reference image found (tried: ${candidates.filter(Boolean).join(', ')})`);
}

/** @returns {string} a data: URI the LoadImageFromBase64OrUrl node accepts whole. */
function refAsDataUri(path) {
  const mime = /\.jpe?g$/i.test(path) ? 'image/jpeg' : 'image/png';
  return `data:${mime};base64,${readFileSync(path).toString('base64')}`;
}

/**
 * Build the prompt graph for one submission: template + loras + the three window prompts +
 * reference + run name. The Director's `action` is set per call; everything else is per take.
 * @param {string} action
 * @returns {object} API-format graph
 */
function buildGraph(action) {
  if (!PROMPTS_FILE || !LORAS_FILE) throw new Error('--prompts and --loras are required to submit');
  const prompts = JSON.parse(readFileSync(PROMPTS_FILE, 'utf8'));
  if (!Array.isArray(prompts) || !TEMPLATES[prompts.length] || prompts.some((p) => typeof p !== 'string' || !p.trim())) {
    throw new Error('--prompts must be a JSON array of 3, 6 or 30 non-empty window prompt strings');
  }
  if (REFS_FILE && (REF || REF2 || REF_AUDIOS.length || REF_VIDEOS.length)) {
    throw new Error('--refs replaces --ref/--ref2/--ref-audio1..3/--ref-video1..3; pass only one of them');
  }
  const wf = JSON.parse(readFileSync(TEMPLATES[prompts.length], 'utf8'));
  const loras = JSON.parse(readFileSync(LORAS_FILE, 'utf8'));
  if (!Array.isArray(loras)) throw new Error('--loras must be a JSON array of {name, strength}');
  wf['3076'].inputs.data = JSON.stringify(loras);
  TEXT_NODES[prompts.length].forEach((id, i) => {
    wf[id].inputs.value = prompts[i];
  });
  if (REFS_FILE) {
    wirePerWindowRefs(wf, prompts.length);
  } else {
  wf['2010'].inputs.image = refAsDataUri(findRef());
  if (REF2) {
    // MiniMaxH3ReferenceToVideo's ref_images input autogrows (ref_image_0..9); wire the
    // second reference as ref_image_1 on every ReferenceToVideo node so all windows see it.
    let id = '2011';
    while (wf[id]) id = String(Number(id) + 1);
    wf[id] = {
      class_type: 'LoadImageFromBase64OrUrl',
      inputs: { image: refAsDataUri(REF2), on_missing: 'error' },
      _meta: { title: 'Reference 2' },
    };
    for (const n of Object.values(wf)) {
      if (n.class_type === 'MiniMaxH3ReferenceToVideo') n.inputs['ref_images.ref_image_1'] = [id, 0];
    }
  }
  if (REF_AUDIOS.length) {
    // MiniMaxH3ReferenceToVideo's ref_audios input autogrows (ref_audio_0..2). Each entry is a
    // LoadAudio node pointing at a file already uploaded to /upload/audio, wired onto every
    // window so all of them see the same voice.
    if (REF_AUDIOS.length > 3) throw new Error('at most 3 reference audio clips (--ref-audio1..3)');
    REF_AUDIOS.forEach((name, i) => {
      let id = String(5000 + i);
      while (wf[id]) id = String(Number(id) + 1);
      wf[id] = {
        class_type: 'LoadAudio',
        inputs: { audio: name },
        _meta: { title: `Reference audio ${i + 1}` },
      };
      for (const n of Object.values(wf)) {
        if (n.class_type === 'MiniMaxH3ReferenceToVideo') n.inputs[`ref_audios.ref_audio_${i}`] = [id, 0];
      }
    });
  }
  if (REF_VIDEOS.length) {
    // Frames-only reference video on every window; VHS_LoadVideo resamples to 24 fps (H3's
    // reference-video rate) and the 362-frame cap matches the model's trained range (~15 s).
    if (REF_VIDEOS.length > 3) throw new Error('at most 3 reference videos (--ref-video1..3)');
    REF_VIDEOS.forEach((name, i) => {
      let id = String(5100 + i);
      while (wf[id]) id = String(Number(id) + 1);
      wf[id] = {
        class_type: 'VHS_LoadVideo',
        inputs: { video: name, force_rate: 24, custom_width: 0, custom_height: 0, frame_load_cap: 362, skip_first_frames: 0, select_every_nth: 1 },
        _meta: { title: `Reference video ${i + 1}` },
      };
      for (const n of Object.values(wf)) {
        if (n.class_type === 'MiniMaxH3ReferenceToVideo') n.inputs[`ref_videos.ref_video_${i}`] = [id, 0];
      }
    });
  }
  }
  if (WIDTH || HEIGHT) {
    if (!WIDTH || !HEIGHT) throw new Error('--width and --height must be given together');
    if (WIDTH % 32 || HEIGHT % 32) throw new Error('--width/--height must be multiples of 32');
    for (const k of Object.keys(wf)) {
      if (wf[k].class_type === 'MiniMaxH3ReferenceToVideo') {
        wf[k].inputs.width = WIDTH;
        wf[k].inputs.height = HEIGHT;
      }
    }
  }
  wf['3067'].inputs.run_name = RUN;
  wf['3067'].inputs.action = action;
  wf['133'].inputs.filename_prefix = `clown_park/${RUN}`;
  wf['3063'].inputs.filename_prefix = `latents/geiru_window_director/${RUN}`;
  return wf;
}

/**
 * Wire per-window references from the --refs manifest. Each window's ReferenceToVideo node
 * (identified by which PrimitiveStringMultiline text node feeds its `prompt` input) gets only
 * the images/audios listed for that window, renumbered 1-based per window: images become
 * <Picture 1..N> and audios <Audio 1..M> in that window's prompt. LoadImage/LoadAudio nodes
 * are deduped across windows, so a character referenced in several clips costs one node.
 * @param {object} wf API-format graph, mutated in place
 * @param {number} nWindows number of window prompts
 */
function wirePerWindowRefs(wf, nWindows) {
  const refs = JSON.parse(readFileSync(REFS_FILE, 'utf8'));
  if (!Array.isArray(refs) || refs.length !== nWindows) {
    throw new Error(`--refs must be a JSON array with one entry per window (expected ${nWindows})`);
  }
  refs.forEach((r, i) => {
    if (!r || typeof r !== 'object') throw new Error(`--refs entry ${i} must be an object`);
    const images = r.images ?? [];
    const audios = r.audios ?? [];
    if (!Array.isArray(images) || !Array.isArray(audios)) throw new Error(`--refs entry ${i}: images/audios must be arrays`);
    if (images.length > 10) throw new Error(`--refs window ${i}: at most 10 images (ref_image_0..9)`);
    if (audios.length > 3) throw new Error(`--refs window ${i}: at most 3 audios (ref_audio_0..2)`);
    const videos = r.videos ?? [];
    if (!Array.isArray(videos)) throw new Error(`--refs entry ${i}: videos must be an array`);
    if (videos.length > 3) throw new Error(`--refs window ${i}: at most 3 videos (ref_video_0..2)`);
  });
  // Map window index -> its ReferenceToVideo node, via the text node feeding its prompt input.
  const textToWindow = new Map(TEXT_NODES[nWindows].map((id, i) => [id, i]));
  const r2vForWindow = new Array(nWindows);
  for (const n of Object.values(wf)) {
    if (n.class_type !== 'MiniMaxH3ReferenceToVideo') continue;
    const w = textToWindow.get(n.inputs?.prompt?.[0]);
    if (w == null) throw new Error(`ReferenceToVideo node ${n.id ?? '?'} references unknown text node ${n.inputs.prompt[0]}`);
    if (r2vForWindow[w]) throw new Error(`two ReferenceToVideo nodes claim window ${w}`);
    r2vForWindow[w] = n;
  }
  if (r2vForWindow.some((n) => !n)) throw new Error(`template has fewer ReferenceToVideo nodes than ${nWindows} windows`);
  // Drop the template's default all-windows wiring (ref_image_0 -> 2010) so each node carries
  // only its own window's references; 2010 stays in the graph unused if every window uses --refs.
  for (const n of Object.values(wf)) {
    if (n.class_type !== 'MiniMaxH3ReferenceToVideo') continue;
    for (const k of Object.keys(n.inputs)) {
      if (k.startsWith('ref_images.') || k.startsWith('ref_audios.')) delete n.inputs[k];
    }
  }
  const imageNodes = new Map(); // resolved path -> node id
  const audioNodes = new Map(); // filename -> node id
  const videoNodes = new Map(); // filename -> node id
  let nextId = 6000;
  const freeId = () => { while (wf[String(nextId)]) nextId++; return String(nextId++); };
  refs.forEach((r, i) => {
    const node = r2vForWindow[i];
    (r.images ?? []).forEach((path, j) => {
      let id = imageNodes.get(resolve(path));
      if (!id) {
        id = freeId();
        wf[id] = {
          class_type: 'LoadImageFromBase64OrUrl',
          inputs: { image: refAsDataUri(path), on_missing: 'error' },
          _meta: { title: `Reference ${path}` },
        };
        imageNodes.set(resolve(path), id);
      }
      node.inputs[`ref_images.ref_image_${j}`] = [id, 0];
    });
    (r.audios ?? []).forEach((name, j) => {
      let id = audioNodes.get(name);
      if (!id) {
        id = freeId();
        wf[id] = { class_type: 'LoadAudio', inputs: { audio: name }, _meta: { title: `Reference audio ${name}` } };
        audioNodes.set(name, id);
      }
      node.inputs[`ref_audios.ref_audio_${j}`] = [id, 0];
    });
    (r.videos ?? []).forEach((v, j) => {
      // String shorthand = frames only; {file, audio?} = frames + a separately uploaded
      // soundtrack wired as the video's paired ref_video_audio entry.
      const file = typeof v === 'string' ? v : v?.file;
      const soundtrack = typeof v === 'object' && v !== null ? v.audio : undefined;
      if (!file || typeof file !== 'string') throw new Error(`--refs window ${i}: videos entries need a "file"`);
      if (soundtrack != null && typeof soundtrack !== 'string') throw new Error(`--refs window ${i}: video "audio" must be a filename`);
      let id = videoNodes.get(file);
      if (!id) {
        id = freeId();
        wf[id] = {
          class_type: 'VHS_LoadVideo',
          inputs: { video: file, force_rate: 24, custom_width: 0, custom_height: 0, frame_load_cap: 362, skip_first_frames: 0, select_every_nth: 1 },
          _meta: { title: `Reference video ${file}` },
        };
        videoNodes.set(file, id);
      }
      node.inputs[`ref_videos.ref_video_${j}`] = [id, 0];
      if (soundtrack) {
        let aid = audioNodes.get(soundtrack);
        if (!aid) {
          aid = freeId();
          wf[aid] = { class_type: 'LoadAudio', inputs: { audio: soundtrack }, _meta: { title: `Reference audio ${soundtrack}` } };
          audioNodes.set(soundtrack, aid);
        }
        node.inputs[`ref_video_audios.ref_video_audio_${j}`] = [aid, 0];
      }
    });
  });
}

/** Queue one prompt and return its id. */
async function submit(action) {
  const j = await api('/prompt', {
    method: 'POST',
    headers: { 'Content-Type': 'application/json' },
    body: JSON.stringify({ prompt: buildGraph(action), client_id: 'h3-long-video-skill' }),
  });
  console.log(`submitted action=${action} prompt_id=${j.prompt_id}`);
  return j.prompt_id;
}

/** Block until a prompt settles; resolves {ok, status}. */
async function waitFor(promptId, timeoutMs = TIMEOUT_MS) {
  const t0 = Date.now();
  while (Date.now() - t0 < timeoutMs) {
    const h = await api(`/history/${promptId}`);
    const rec = h[promptId];
    if (rec) {
      const st = rec.status || {};
      const ok = st.status_str === 'success' || (!st.status_str && rec.outputs);
      return { ok: !!ok, status: st };
    }
    await new Promise((r) => setTimeout(r, 5000));
  }
  return { ok: false, status: { status_str: `timeout after ${timeoutMs}ms` } };
}

/** @returns {object|null} the server-side director status for this run, or null if unknown. */
async function status() {
  try {
    return await api(`/geiru_window_director/status?run=${encodeURIComponent(RUN)}`);
  } catch (e) {
    console.log(`status error: ${e.message}`);
    return null;
  }
}

/** The finished video's filename for a settled prompt, from node 133's outputs. */
async function finalVideoOf(promptId) {
  const h = await api(`/history/${promptId}`);
  const gifs = h[promptId]?.outputs?.['133']?.gifs;
  if (!gifs?.length) throw new Error(`prompt ${promptId} produced no video output`);
  return gifs[gifs.length - 1];
}

async function downloadVideo(gif, outPath) {
  const q = new URLSearchParams({ filename: gif.filename, subfolder: gif.subfolder || '', type: gif.type || 'output' });
  const r = await fetch(`${BASE}/view?${q}`);
  if (!r.ok) throw new Error(`view -> HTTP ${r.status}`);
  const buf = Buffer.from(await r.arrayBuffer());
  writeFileSync(outPath, buf);
  console.log(`wrote ${outPath} (${gif.metadata?.width ?? '?'}x${gif.metadata?.height ?? '?'}, ${gif.metadata?.duration ?? '?'}s, ${buf.length} bytes)`);
  return { path: outPath, bytes: buf.length, gif };
}

/**
 * Who to send back to: explicit --chat, then the configured reminder/allowed chats, then the
 * most recent numeric chat id in our chat map (Telegram ids are numeric; pseudo-chats like
 * `cli` or `__scheduler__` are not people).
 * @param {object} cfg the bot config
 * @param {string} dataDir
 * @returns {Promise<string|null>}
 */
async function resolveChat(cfg, dataDir) {
  if (CHAT) return CHAT;
  const tg = cfg?.telegram || {};
  for (const list of [tg.reminderChats, tg.allowedChats]) {
    const hit = (list || []).find((c) => /^[0-9]+$/.test(String(c)));
    if (hit) return String(hit);
  }
  const mapFile = join(dataDir, 'harness-chats.sqlite3');
  if (!existsSync(mapFile)) return null;
  const { DatabaseSync } = await import('node:sqlite');
  const db = new DatabaseSync(mapFile, { readOnly: true });
  try {
    const rows = db.prepare('SELECT key FROM durable_chats WHERE key GLOB \'[0-9]*\' ORDER BY created_ms DESC').all();
    return rows[0]?.key ?? null;
  } finally {
    db.close();
  }
}

/** Send the finished take back over Telegram the way generate_image sends its pictures. */
async function sendBack(sent, caption) {
  // Absolute repo paths, not import.meta.url: the skill lives in the guix repo and is reached
  // through a ~/.agents symlink, so only a probed repo root lands in the aiBots checkout.
  const repo = findRepo();
  const { loadBotConfig } = await import(pathToFileURL(join(repo, 'src', 'lib', 'config.mjs')).href);
  const { createTelegram } = await import(pathToFileURL(join(repo, 'src', 'lib', 'telegram.mjs')).href);
  const bot = loadBotConfig({ botDir: join(repo, 'bots', 'Tiffany') });
  const token = await bot.secret('telegram_bot_token');
  const chat = await resolveChat(bot.cfg, bot.dataDir);
  if (!chat) throw new Error('no Telegram chat to send to (pass --chat ID)');
  const tg = createTelegram({ token, allowedChats: [chat] });
  const cap = caption || `H3 long-video take ${RUN}: ${sent.gif.metadata?.duration ?? '?'}s, ${(sent.bytes / 1048576).toFixed(1)} MB.`;
  const res = await tg.sendFile(chat, { path: sent.path, mimeType: 'video/mp4', kind: 'video', duration: Number(sent.gif.metadata?.duration) || undefined, caption: cap });
  console.log(`sent to telegram chat ${chat} as message ${res?.message_id ?? res?.result?.message_id ?? '?'}`);
}

const main = async () => {
  if (verb === 'status') {
    console.log(JSON.stringify(await status(), null, 1));
    return;
  }
  if (verb === 'submit') {
    await submit(ACTION);
    return;
  }
  if (verb === 'wait') {
    if (!PROMPT_ID) throw new Error('wait needs --prompt ID');
    console.log('wait done:', JSON.stringify((await waitFor(PROMPT_ID)).status));
    return;
  }
  if (verb === 'blend') {
    const pid = await submit('blend');
    const r = await waitFor(pid);
    console.log('blend done:', JSON.stringify(r.status));
    console.log('final status:', JSON.stringify(await status(), null, 1));
    if (!r.ok) process.exit(1);
    return;
  }
  if (verb === 'run') {
    // The Direct button's loop, minus the browser: approve until every window exists.
    // 12 iterations cover the 3- and 6-window takes; 30 windows need more headroom.
    const nPrompts = PROMPTS_FILE ? JSON.parse(readFileSync(PROMPTS_FILE, 'utf8')).length : 0;
    const maxApproves = nPrompts > 6 ? 34 : 12;
    for (let i = 1; i <= maxApproves; i++) {
      const before = await status();
      console.log(`status before approve #${i}:`, JSON.stringify(before));
      if (before?.all_made) break;
      const pid = await submit('approve');
      const r = await waitFor(pid);
      if (!r.ok) {
        console.log(`approve #${i} failed or timed out:`, JSON.stringify(r.status));
        process.exit(1);
      }
      const after = await status();
      console.log(`after approve #${i}:`, JSON.stringify(after));
      if (after?.all_made) break;
    }
    const s = await status();
    if (!s?.all_made) {
      console.log('windows never all made; last status:', JSON.stringify(s));
      process.exit(1);
    }
    const pid = await submit('blend');
    const r = await waitFor(pid);
    console.log('blend done:', JSON.stringify(r.status));
    console.log('final status:', JSON.stringify(await status(), null, 1));
    if (!r.ok) process.exit(1);
    const gif = await finalVideoOf(pid);
    const sent = await downloadVideo(gif, OUT || `${RUN}-final.mp4`);
    if (SEND) {
      try {
        await sendBack(sent, CAPTION);
      } catch (err) {
        console.log(`telegram send failed: ${err.message} — the file is on disk at ${sent.path}`);
      }
    }
    return;
  }
  console.error(`unknown verb "${verb}" (run|status|submit|wait|blend)`);
  process.exit(1);
};

await main();