---
name: comfyui-image
description: Generate simple images with the Qwen Image 2512 model + Lightning 4-step LoRA on the ComfyUI server (comfyui.ts.peteches.co.uk), fully over the HTTP API. Use when asked to generate/create/make an image (not video — that is h3-long-video). Takes a prompt plus width and height, returns a PNG.
---

# ComfyUI simple image generation (Qwen Image 2512, 4-step)

One script, `scripts/generate.mjs`, drives the exported Qwen Image workflow
(`assets/qwen-image-4step.json`, derived from `image_qwen_Image_2512.json` with the
"Enable 4 Steps LoRA?" switch forced on) over the ComfyUI HTTP API — no browser,
no uploads, no files staged on the server. The 4-step path uses
`Qwen-Image-2512-Lightning-4steps-V1.0-fp32.safetensors` at 4 steps / CFG 1.0,
euler + simple scheduler, so images come back in seconds.

ComfyUI base URL: `https://comfyui.ts.peteches.co.uk` (override with `COMFY_URL`).

## Usage

```bash
node <skill-dir>/scripts/generate.mjs --prompt "..." [--width 1024] [--height 1024] \
    [--seed N] [--out /path/to/file.png] [--timeout MS]
```

- `--prompt` (required): the image prompt. Positive-prompt style works best —
  describe subject, style, lighting. The workflow's built-in negative prompt
  (low-res/deformed-limbs/AI-look boilerplate) is always applied.
- `--width` / `--height`: default 1024×1024. Snapped to multiples of 16
  automatically (ComfyUI's `EmptySD3LatentImage` step requirement); valid range
  256–8192.
- `--seed`: random by default; pass the same seed + prompt to reproduce an image.
- `--out`: default `./qwen-image-<seed>.png`. The script prints the saved path.
- Exit code 0 on success, 1 on failure (server down, bad graph, timeout).

The script submits the graph to `/prompt`, polls `/history/<id>`, and downloads
the PNG via `/view`. Typical wall time for a 1024×1024 image: well under a minute.

## Notes

- **Video, not images:** for multi-window video takes use the `h3-long-video`
  skill instead — different workflow, different script.
- If the server returns a workflow error (e.g. a model file was renamed), the
  script prints the failing node and message; re-check the model names against
  `GET /object_info/UNETLoader` and `/object_info/LoraLoaderModelOnly`.
- The template hard-wires node ids (`238:227` prompt, `238:232` size, `238:230`
  sampler, `238:229` 4-step switch). If you re-export the workflow from the
  ComfyUI UI, keep the switch node (`ComfySwitchNode` "Enable 4 Steps LoRA?")
  set to `true` in the asset so the script's sanity check passes.