---
name: h3-long-video
description: Render long (multi-window) videos on the ComfyUI server with the H3 Long Auto workflow and its Geiru Window Director node, fully over the HTTP API. Use when asked to make a video longer than one MiniMax H3 window, to redo one window of an existing take, or to blend/approve windows. Picks the LoRAs, writes the window prompts, drives Direct (approve loop) and Blend all, and returns the finished mp4.
---

# H3 long video (Geiru Window Director)

The `H3 Long Auto` workflow renders one continuous video as a series of windows (~9.4 s each) and
blends the joins. Three window counts ship: **3 windows ≈ 25 s** (`assets/workflow-template.json`),
**6 windows ≈ 60 s** (`assets/workflow-template-6w.json`) and **30 windows ≈ 5 min**
(`assets/workflow-template-30w.json`). `scripts/render.mjs` picks the template from the number of
prompts you hand it (3, 6 or 30), so the length of the video you want is decided entirely by how
many window prompts you write. Its `GeiruWindowDirector` node's buttons are browser-side sugar over
one graph input, `action` (`reroll|approve|rewind|blend|replace`), and all take state lives
server-side under `output/geiru_window_director/<run_name>`. So the whole thing — Direct, Blend
all, single-window redos — runs headless over the ComfyUI HTTP API. Measured 2026-12-11: a full
three-window take plus blend in ~10 minutes with no browser and no file staging.

ComfyUI base URL: `https://comfyui.ts.peteches.co.uk` (override with `COMFY_URL`).

## Procedure

1. **Choose LoRAs.** Read `references/lora-index.md` (a cached copy of the server's
   `/media/models/comfyui/loras/minimaxloras/INDEX.md`). Pick 2–4 LoRAs whose motion or look fits
   the scene: one for the primary action, others for the finish or a style. Note each entry's
   trigger word if it has one — **weave trigger words into the prompt text** where they apply
   (e.g. `TADAA` for the swallow LoRA, `CUMOUF` for the oral-creampie LoRA); LoRAs without a
   trigger need none. To refresh the cache:
   `ssh -i /run/secrets/peteches-automation-ssh-key comfyui 'cat /media/models/comfyui/loras/minimaxloras/INDEX.md' > references/lora-index.md`
   Write the picks to a JSON file as `[{ "name": "<path under the loras folder>", "strength": 0.7-1.0 }]`,
   names exactly as in the index, e.g. `minimaxloras/oral-cum/MM-H3 - Blowjob v3.safetensors`.
   Names that do not exist on the server are skipped with a warning, so double-check spelling.

2. **Write the window prompts** to a JSON file as an array of **3 strings (~25 s take), 6 strings
   (~60 s take) or 30 strings (~5 min take)** — the count selects the workflow template, so pick it
   from what was asked: a plain "long video" defaults to 3; anything asking for a minute, or for six
   beats, gets 6; anything asking for ~5 minutes, or thirty beats, gets 30. Each
   prompt must be a complete MiniMax H3 reference-generation prompt with this structure, and all of
   them must read as one continuous scene (same subject, same setting, same lighting, rhythm
   carrying over; the last window carries the ending beat the asker wanted):

   ```
   subject_definitions:
     <Subject 1> is <the person from Picture 1 — describe appearance from the reference image>.
     <Subject 2> is <the setting, consistent across all three windows>.
     <Subject 3> is <any other participant, only as visible>.

     summary:
     [reference generation] Part N of 3 of one continuous <scene>. <what happens in this window>.

     retention_analysis:
     <Subject 1> (appears in every shot): fully_preserved - keep <her features> exactly as in <Picture 1>.
     <Subject 2> (the setting throughout): partially_preserved - the same <place> in every part.

     detailed_description:
     The target video is photorealistic live-action, cinematic, in <palette/tones>.

     [Shot 1] <one medium/close shot, camera behaviour, timed beats with "At about 00:SS.SSS",
     ending state of the window. Include the chosen LoRAs' trigger words here where relevant.>

     overall_soundscape:
     <diegetic sounds>.

     non_diegetic_music:
     <music, consistent across windows, building then resolving in the last one>.
   ```

3. **Render.** From this skill's directory (or by absolute path):

   ```bash
   node scripts/render.mjs run --run <unique_take_name> --prompts prompts.json --loras loras.json --out <name>.mp4
   ```

   The reference image defaults to Tiffany's canonical portrait
   (`$TIFFANY_DATA_DIR/avatar/tiffany-reference.png`, then the dev checkout, then
   `/var/lib/tiffany/avatar/`); pass `--ref <path>` for any other character. A second
   character gets `--ref2 <path>`: it is wired as `ref_images.ref_image_1` on every
   ReferenceToVideo node (that input autogrows, `ref_image_0`..`ref_image_9`), and the
   node's docs say ordinals are 1-based per type, so `--ref` is `<Picture 1>` and
   `--ref2` is `<Picture 2>` in the prompts. The script approves
   **Output shape is not the template's business unless you say so.** Every shipped template
   hard-codes `width: 480, height: 864` on each ReferenceToVideo node, so a take renders portrait
   480x864 no matter what the reference images look like — that is the model's stock shape, not a
   deliberate choice, and the node's own default is 1344x768. Pass `--width 1344 --height 768` (or
   any pair of multiples of 32) for landscape or 768p; without them you get portrait 480p and will
   probably not want it. A 1344x768 three-window take measured ~9 minutes against ~7 for 480x864.

   **Voice timbre needs `--ref-audio1..3`** (max 3), wired as `ref_audios.ref_audio_0`.. on every
   window. The value is a filename already in the server's input directory rather than a local path,
   so upload first: `curl -F "image=@voice.flac" -F "overwrite=true" $COMFY_URL/upload/image`.
   Two traps: `/upload/audio` is GET-only on this server and answers 405, so `/upload/image` is the
   route that works, and it keys on the basename, so two speakers' clips both called `voice.flac`
   silently overwrite each other — give them distinct names. `/object_info`'s cached option list for
   `LoadAudio` stays stale after an upload; validation at `/prompt` time re-reads the directory, so
   a stale list does not mean the file is unusable.

   The script approves
   windows until all of them exist, blends, and writes the mp4. It prints the server-side status after
   every step; exit code 1 means a failed or timed-out run — read its last status line before
   retrying. A whole take takes ~10 minutes; run it in the background and poll, do not block a
   turn on it.

   Add `--send` whenever Peteches is the one asking: the finished clip goes straight back to him on
   Telegram as an inline video (same promise the `generate_image` tool makes for pictures). The
   target chat defaults to the configured reminder/allowed chats, else the most recent numeric chat
   in the bot's chat map; override with `--chat ID`. `--caption TEXT` replaces the default one-line
   caption. A send failure never fails the run — the mp4 stays on disk and the script says so.

   If Tiffany has no shell of her own, delegate the script with the `pi_run` tool (cwd = this repo)
   or ask Peteches to run it; the script needs nothing but node and network.

4. **Deliver** the mp4: with `--send` Telegram already has it — say so and state the take name so
   it can be resumed or redone later. Otherwise say_aloud it or hand the path over.

## Redoing one window

State is per `--run` name and survives restarts. To redo a single window of an existing take
without re-rendering the others, queue one action against the same run name (the script's
`submit`/`wait` verbs, or the browser buttons):

- `approve` — keep the current window, make the next one (this is what Direct loops over).
- `reroll` — make the current window again.
- `rewind` — go back to `rewind_to_window` and make it again; later windows are dropped.
- `replace` — remake only the selected window (2 or later) between its neighbours; later windows
  and their handoffs are kept.
- `blend` — once every window is made, the blended finish over the whole video.

`node scripts/render.mjs status --run <name>` shows `{total, approved, pending, all_made, blended}`.
A fresh `--run` name starts a clean take; reusing a name resumes the existing one.

## Notes and traps

- The queue is serial: never submit the next prompt before the previous settles (the script waits).
- Reference *images* go into the graph as a base64 data URI through `LoadImageFromBase64OrUrl`, so
  nothing is staged on the server; keep reference images under a few MB. Reference *audio* is the
  exception: `LoadAudio` reads a filename out of the server's input directory, so `--ref-audioN`
  files do have to be uploaded and they accumulate there.
- Speech comes out wrong unless it is dictated. A prompt that says a character "speaks a short
  phrase" without giving the words produces invented gibberish, and an unspecified speaker will
  sometimes turn into a narrator over the top of the scene. Either give the exact sentence and say
  it is the only thing said, or say nobody speaks and there is no voice-over.
- Window length is `context_length` in the `H3ClownHybridWindows` node: 226 frames in the 3-window
  template, **277 in the 6-window and 30-window ones** — 6 windows only tile the 1433-frame (~60 s)
  latent when the context is 277 (five windows' worth of the 55-frame stride plus one 82-frame
  window covers 417 video latents; at 226 the same latent tiles into 8 windows and two prompts go
  unused). The `length` values on the prompt nodes (600/1433/6993) are the take's totals, not
  per-window renders. The 30-window template's 6993 frames (~291 s) tile into exactly 30 windows at
  context 277 / overlap 39 (video_latent_t 2059, stride 70; measured 2062 packed latents, 30
  windows, verified 2026-12-16).
- **The 30-window template needs a server-side patch.** MiniMax H3's `length` input is capped at
  3600 frames upstream, and 5 minutes needs ~7000; the comfyui box carries a local commit
  (`raise MiniMax H3 length max 3600 -> 16384`, on top of the upstream checkout at /srv/comfyui)
  raising that cap. It survives `git pull --ff-only` (the update service refuses to run over local
  commits rather than discarding them), but a hard reset of /srv/comfyui would drop it — re-apply
  with `sudo sed -i 's/max=3600, step=17/max=16384, step=17/g'
  /srv/comfyui/comfy_extras/nodes_minimax_h3.py` and `herd restart comfyui` if a 30-window take is
  ever rejected with `Value ... bigger than max of 3600`.
- A 30-window take is ~30x the work of a 6-window one: budget 1.5–2.5 hours for the full
  approve-loop plus blend, and run it in the background. The render script's approve-loop cap is
  raised to 34 iterations for prompt counts above 6.
- **The 30-window template saves through `GeiruStreamVideoSave`, not VAEDecode + VHS_VideoCombine.**
  The stock path decodes the whole 6993-frame take into one float32 buffer (~35 GB at 480x864)
  before encoding, which OOM-killed the 50 GB comfyui box three times on 2026-12-16 (exit 137).
  The custom node (`assets/geiru_stream_video_save.py`, installed on the server at
  `/srv/comfyui/custom_nodes/geiru_stream_video_save/`) reuses the H3 VAE's own chunked decode and
  pipes each finalized chunk straight into ffmpeg, so peak RAM is one decode chunk; it keeps node
  id 133 and the `gifs` output contract so `render.mjs` needs no changes. The 3- and 6-window
  templates still use VHS and blend fine (7.1 GB buffer at 1433 frames).
- If a blend OOMs or the service restarts mid-blend, nothing is lost: per-window clips and the
  director state survive, and the `blend` verb can be resubmitted with
  `--prompts/--loras/--ref` (a bare `blend` submits nothing). As a last resort the per-window mp4s
  (`output/clown_park/<run>_00001..30.mp4`, plus `-audio` companions, fetched via
  `/view?filename=<name>&subfolder=clown_park&type=output`) can be concatenated locally with
  ffmpeg at the measured joins (frames 0-238 of windows 1-29, frame 208 of window 30).
- `bypass_blend: true` on the Director node joins windows as approved without blend steps; leave it
  false for smooth joins.
- If a run is rejected before starting, no `execution_success` ever comes: check the ComfyUI
  error for that prompt id (`/history/<id>`) rather than waiting forever.