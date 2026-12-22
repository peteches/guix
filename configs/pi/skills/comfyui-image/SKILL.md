---
name: comfyui-image
description: Generate images with the MiniMax H3 image model on the ComfyUI server (comfyui.ts.peteches.co.uk), fully over the HTTP API. Use when asked to generate/create/make an image (not video — that is h3-long-video). Supports plain text-to-image and up to 9 numbered reference images (image-to-image / edit), returns a PNG.
---

# ComfyUI image generation (MiniMax H3 image)

One script, `scripts/generate.mjs`, drives two exported MiniMax H3 image
workflows over the ComfyUI HTTP API — no browser, no uploads, no files staged
on the server:

- `assets/minimax_h3_image_t2i.json` — plain text-to-image. **Used automatically
  when no `--ref-N` flags are passed.**
- `assets/minimax_h3_image_ref.json` — reference/image-to-image edit. **Used
  automatically when at least one `--ref-N` is passed.**

ComfyUI base URL: `https://comfyui.ts.peteches.co.uk` (override with `COMFY_URL`).

## Usage

```bash
node <skill-dir>/scripts/generate.mjs --prompt "..." \
    [--ref-0 img0.png] [--ref-1 img1.png] ... [--ref-8 img8.png] \
    [--aspect-ratio "1:1 (Square)"] [--megapixels N] [--multiple N] \
    [--seed N] [--out /path/to/file.png] [--timeout MS]
```

- `--prompt` (required): the image prompt. When reference images are used, they
  are addressable in the prompt as `<Picture N>` (see below).
- `--ref-N` (N = 0..8, up to 9 references): a local image file path or a URL.
  Local files are base64-encoded and fed into the `images.image_N` slot of the
  `MiniMax H3 Image Conditioning` node, so **`--ref-0` is `<Picture 0>` in the
  prompt, `--ref-1` is `<Picture 1>`, and so on** — number them to match how
  you refer to them in the prompt.
- `--aspect-ratio`: must be **exactly** one of the ResolutionSelector's
  options — the server rejects anything else with `value_not_in_list`:
  `1:1 (Square)`, `2:3 (Portrait Photo)`, `3:2 (Photo)`, `3:4 (Portrait Standard)`,
  `4:3 (Standard)`, `9:16 (Portrait Widescreen)`, `16:9 (Widescreen)`,
  `21:9 (Ultrawide)`. Defaults: `1:1 (Square)` (ref workflow),
  `9:16 (Portrait Widescreen)` (t2i workflow).
- `--megapixels`: resolution budget for the ResolutionSelector. Defaults:
  1 (ref), 16 (t2i).
- `--multiple`: pixel-dimension multiple for the ResolutionSelector. Defaults:
  8 (ref), 32 (t2i).
- `--seed`: random by default; pass the same seed + prompt to reproduce an image.
- `--out`: default `./minimax-h3-image-<seed>.png`. The script prints the saved path.
- Exit code 0 on success, 1 on failure (server down, bad graph, timeout).

The script submits the graph to `/prompt`, polls `/history/<id>`, and downloads
the PNG via `/view`.

## Notes

- **Video, not images:** for multi-window video takes use the `h3-long-video`
  skill instead — different workflow, different script.
- Reference slots not passed stay empty; the workflow's
  `LoadImageFromBase64OrUrl` nodes fall back to `transparent_1px` for them.
- If the server returns a workflow error (e.g. a model file was renamed), the
  script prints the failing node and message; re-check the model names against
  `GET /object_info/UNETLoader`, `/object_info/CLIPLoader` and
  `/object_info/VAELoader`.
- Node ids are hard-wired per workflow (ref: `43` prompt, `65` resolution,
  `38` sampler, `32` conditioning, `64`/`66`–`74` image loaders; t2i: `23:5`
  prompt+conditioning, `14` resolution, `23:7` sampler). If you re-export
  either workflow from the ComfyUI UI, update `NODES` in `generate.mjs`.