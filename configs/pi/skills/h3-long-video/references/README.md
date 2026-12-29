# references/

Two upstream sources are cached here. Both are vendored copies, not symlinks — the deployed skill
tree under `~/.pi/agent/skills/` is a read-only store path, so anything the skill needs at prompt
time has to be committed next to `SKILL.md`.

## MiniMax's official H3 prompt-writing guides

From `https://huggingface.co/MiniMaxAI/MiniMax-H3/tree/main/docs` (repo `MiniMaxAI/MiniMax-H3`).
Downloaded 2026-12-30 at commit `12253298adb81e36757eabebb81d2ba1c0cc70cc`.

- **`VIDEO_PROMPT_WRITING_GUIDE_ref_en.md`** — "Full-Reference Mode Rewrite Output Format Guide".
  This is the **"ref guide"** that `SKILL.md` cites by section. It is the authority for the prompt
  format this skill emits, and covers things the template in `SKILL.md` only sketches:
  - §1 the six sections and their order (`subject_definitions`, `summary`,
    `retention_analysis`, `detailed_description`, `overall_soundscape`, `non_diegetic_music`).
  - §2 the four reference labels — `<Subject N>`, `<Picture N>`, `<Video N>`, `<Audio N>` — and the
    rule that a label keeps one meaning across every section; §2.5 covers a video that supplies both
    a visual and an audio track.
  - §3 `summary` task-type prefixes.
  - §4.1 visible-content relationship markers: `fully_preserved`, `partially_preserved`,
    `attribute_transfer`, `weak_reference`. §4.2 audio markers: `fully_copy`, `partially_copy`,
    `reference`, `weak_reference` — note `reference` explicitly covers *dialogue content*, which is
    why an identical-words audio clip is a supported mode rather than a hazard.
  - §5 `detailed_description`: §5.2 the differences from plain T2VA mode, §5.3 how labels are cited
    inside shots, §5.4 speakers, audio sources and dialogue.
  - §6 the two sound sections. §7 a complete worked example.
- **`VIDEO_PROMPT_WRITING_GUIDE_base_en.md`** — "Video Prompt Writing Guide (T2VA / I2VA / FL2VA /
  L2VA)". The base-mode guide the ref guide defers to for shot format, camera motion
  (motion type + amplitude + speed), speakers/dialogue/singing, on-screen text and the sound
  sections. Read it when writing a take with **no** reference image/audio, or when the ref guide's
  §5.1 pointer leaves a shot or camera question open.
- **`QA-about-License.md`** — MiniMax's Q&A on why the open-weight licence is scoped to the EU, UK,
  South Korea and the US. Only relevant if someone asks about usage rights, not about rendering.

To refresh (HF's `resolve` endpoint 302-redirects to a resolve-cache URL, so `-L` is required):

```bash
cd configs/pi/skills/h3-long-video/references   # from the guix repo root
for f in VIDEO_PROMPT_WRITING_GUIDE_base_en.md VIDEO_PROMPT_WRITING_GUIDE_ref_en.md QA-about-License.md; do
  curl -sSL -f -o "$f" "https://huggingface.co/MiniMaxAI/MiniMax-H3/resolve/main/docs/$f"
done
```

## The LoRA index

- **`lora-index.md`** — mirror of `https://huggingface.co/Sentinel7/h3` (a Civitai archive of MiniMax
  H3 LoRAs), with a cached copy of the server's
  `/media/models/comfyui/loras/minimaxloras/INDEX.md` header. Different repo from the MiniMaxAI one
  above: this lists *LoRAs*, that one explains the *prompt format*. Refresh per the command in
  `SKILL.md` step 1.
