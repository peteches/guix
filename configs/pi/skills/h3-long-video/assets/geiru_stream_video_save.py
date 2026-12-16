# Geiru Stream Video Save
#
# Streams a MiniMax H3 video latent to an mp4 chunk by chunk, so the full-length
# float32 video never lives in host RAM. Replaces VAEDecode + VHS_VideoCombine
# for long takes: the stock path decodes the whole video into one full-size
# buffer (6993 frames at 480x864 = ~35 GB of float32) before encoding, which
# OOM-kills a 50 GB box during the final decode/encode of a 30-window take.
#
# The decode reuses the VAE's own chunked machinery (decode_temporal's helpers:
# _decode_temporal_chunks, _adaptive_decode, blend, _finalize_pixels) and pipes
# each finalized chunk straight into ffmpeg as it comes off the decoder, so peak
# memory is one decode chunk instead of the whole video.
#
# Output contract matches VHS_VideoCombine: {"ui": {"gifs": [preview]},
# "result": ((save_output, files),)} so workflows and scripts that read a
# node's .gifs keep working. Audio, when provided, is muxed with a second
# ffmpeg pass exactly like VHS does (f32le pipe, -c:v copy, aac, apad/shortest).

import glob
import os
import shutil
import subprocess

import torch

import folder_paths
import comfy.model_management as mm
import comfy.utils


def _find_ffmpeg():
    # Same resolution order VHS uses: explicit override, imageio_ffmpeg, PATH,
    # then a Guix store glob (the ComfyUI service runs with a minimal PATH that
    # usually lacks ffmpeg).
    p = os.environ.get("VHS_FORCE_FFMPEG_PATH")
    if p and os.path.isfile(p):
        return p
    try:
        from imageio_ffmpeg import get_ffmpeg_exe
        p = get_ffmpeg_exe()
        if p and os.path.isfile(p):
            return p
    except Exception:
        pass
    p = shutil.which("ffmpeg")
    if p:
        return p
    cands = sorted(glob.glob("/gnu/store/*ffmpeg*/bin/ffmpeg"))
    if cands:
        return cands[-1]
    raise RuntimeError("GeiruStreamVideoSave: no ffmpeg found (set VHS_FORCE_FFMPEG_PATH)")


def _next_counter(full_dir, base):
    n = 1
    while (os.path.exists(os.path.join(full_dir, f"{base}_{n:05d}.mp4")) or
           os.path.exists(os.path.join(full_dir, f"{base}_{n:05d}-audio.mp4"))):
        n += 1
    return n


class GeiruStreamVideoSave:
    """Decode + encode a video latent without ever holding the full video in RAM."""

    @classmethod
    def INPUT_TYPES(cls):
        return {
            "required": {
                "samples": ("LATENT",),
                "vae": ("VAE",),
                "frame_rate": ("INT", {"default": 24, "min": 1, "max": 240}),
                "filename_prefix": ("STRING", {"default": "video/flow"}),
                "crf": ("INT", {"default": 16, "min": 0, "max": 51}),
            },
            "optional": {
                "audio": ("AUDIO",),
                "save_output": ("BOOLEAN", {"default": True}),
            },
        }

    RETURN_TYPES = ("VHS_FILENAMES",)
    FUNCTION = "save"
    OUTPUT_NODE = True
    CATEGORY = "Geiru/long video"
    DESCRIPTION = ("Stream-decodes a MiniMax H3 video latent to h264 mp4 chunk by "
                   "chunk (no full-video buffer), optionally muxing audio. Drop-in "
                   "replacement for VAEDecode + VHS_VideoCombine on long takes.")

    def save(self, samples, vae, frame_rate=24, filename_prefix="video/flow",
             crf=16, audio=None, save_output=True):
        z = samples["samples"]
        if getattr(z, "is_nested", False):        # AV latent: video is the first stream
            z = z.unbind()[0]
        z = z.contiguous()

        ffmpeg = _find_ffmpeg()
        m = vae.first_stage_model                 # MiniMaxH3VideoVAE
        if not hasattr(m, "_decode_temporal_chunks"):
            raise RuntimeError("GeiruStreamVideoSave: this VAE is not a MiniMax H3 "
                               "video VAE (no _decode_temporal_chunks); use the "
                               "stock VAEDecode + VHS_VideoCombine instead.")

        # ---- output paths (same layout VHS uses)
        out_dir = (folder_paths.get_output_directory() if save_output
                   else folder_paths.get_temp_directory())
        prefix = str(filename_prefix).replace("\\", "/").strip("/")
        subfolder = os.path.dirname(prefix)
        base = os.path.basename(prefix) or "video"
        full_dir = os.path.join(out_dir, subfolder) if subfolder else out_dir
        os.makedirs(full_dir, exist_ok=True)
        n = _next_counter(full_dir, base)
        video_path = os.path.join(full_dir, f"{base}_{n:05d}.mp4")
        file_name = f"{base}_{n:05d}.mp4"

        # ---- decode + encode, streaming
        with mm.cuda_device_context(vae.device):
            try:
                mm.load_models_gpu([vae.patcher],
                                   memory_required=vae.memory_used_decode(z.shape, vae.vae_dtype))
            except TypeError:
                mm.load_models_gpu([vae.patcher])
            z = z.to(device=vae.device, dtype=vae.vae_dtype)
            # same normalization MiniMaxH3VideoVAE.decode() applies
            mean = m.latents_mean.view(1, -1, 1, 1, 1).to(z)
            std = m.latents_std.view(1, -1, 1, 1, 1).to(z)
            z = z * std + mean

            out_shape = m.decode_output_shape(z.shape)
            T, H, W = int(out_shape[2]), int(out_shape[3]), int(out_shape[4])

            enc_args = [ffmpeg, "-v", "error", "-y",
                        "-f", "rawvideo", "-pix_fmt", "rgb24",
                        "-s", f"{W}x{H}", "-r", str(int(frame_rate)),
                        "-color_range", "pc", "-colorspace", "rgb",
                        "-color_primaries", "bt709", "-color_trc", "bt709",
                        "-i", "-",
                        "-c:v", "libx264", "-pix_fmt", "yuv420p", "-crf", str(int(crf)),
                        "-vf", "scale=out_color_matrix=bt709",
                        "-color_range", "tv", "-colorspace", "bt709",
                        "-color_primaries", "bt709", "-color_trc", "bt709",
                        "-movflags", "faststart",
                        video_path]
            proc = subprocess.Popen(enc_args, stdin=subprocess.PIPE, stderr=subprocess.PIPE)
            pbar = comfy.utils.ProgressBar(T)
            written = 0

            def write_part(part):
                nonlocal written
                part = m._finalize_pixels(part)                    # float32 [0,1]
                frames = (part[0].clamp(0.0, 1.0) * 255.0 + 0.5).to(torch.uint8)  # (3,t,H,W)
                frames = frames.permute(1, 2, 3, 0).contiguous().cpu()    # (t,H,W,3)
                proc.stdin.write(frames.numpy().tobytes())
                written += frames.shape[0]
                pbar.update(frames.shape[0])

            try:
                if z.shape[2] == 1:                                # a still latent
                    dec = m._adaptive_decode(z.repeat(1, 1, m.tokens_chunk_size, 1, 1),
                                             slice(m.frame_pre_padding, m.frame_pre_padding + 1))
                    write_part(dec)
                elif getattr(m, "noncausal", False):
                    for _f0, part in m.decoder.iter_decode(m.post_quant_conv(z)):
                        write_part(part)
                else:
                    # mirrors MiniMaxH3VideoVAE.decode_temporal, minus the full buffer
                    pad_tokens, num_chunks = m._decode_temporal_chunks(z.shape[2])
                    if pad_tokens > 0:
                        z = torch.cat([z, z[:, :, -1:, :, :].repeat(1, 1, pad_tokens, 1, 1)], dim=2)
                    chunk_dec = m.tokens_chunk_size * m.vae_ratio_t
                    split_count = int(m.token_drop > 0) + 1
                    dec_overlap = None
                    for i in range(num_chunks):
                        t0 = i * m.tokens_chunk_size
                        t1 = t0 + m.tokens_chunk_size + m.token_overlap
                        clip_dec = m._adaptive_decode(z[:, :, t0:t1])
                        clip_dec_chunk = None
                        for j in range(split_count):
                            f0 = j * chunk_dec
                            f1 = min(f0 + chunk_dec, clip_dec.shape[2])
                            clip_dec_chunk = clip_dec[:, :, f0:f1, :, :]
                            clip_dec_chunk = clip_dec_chunk[:, :, m.frame_pre_padding:, :, :]
                            if j == 0:
                                if dec_overlap is not None:
                                    clip_dec_chunk = m.blend(dec_overlap, clip_dec_chunk,
                                                             m.frame_overlap, dim=-3)
                                    dec_overlap = None
                                write_part(clip_dec_chunk)
                            else:
                                dec_overlap = clip_dec_chunk.contiguous()
                        del clip_dec
                        if i == num_chunks - 1 and dec_overlap is not None:
                            write_part(dec_overlap)
                            dec_overlap = None
            finally:
                try:
                    proc.stdin.close()
                except Exception:
                    pass
                err = proc.stderr.read()
                rc = proc.wait()
                if rc != 0:
                    raise RuntimeError(f"GeiruStreamVideoSave: ffmpeg exited {rc}: "
                                       f"{err.decode(errors='replace')[-2000:]}")

        if written != T:
            raise RuntimeError(f"GeiruStreamVideoSave: wrote {written} frames, "
                               f"expected {T}")

        out_files = [video_path]
        file = file_name
        # ---- audio mux, same as VHS_VideoCombine's audio pass
        if audio is not None:
            waveform = audio.get("waveform")
            if waveform is not None:
                sample_rate = audio.get("sample_rate", 32000)
                channels = waveform.size(1)
                audio_path = os.path.join(full_dir, f"{base}_{n:05d}-audio.mp4")
                min_audio_dur = written / float(frame_rate) + 1
                mux_args = [ffmpeg, "-v", "error", "-y", "-i", video_path,
                            "-ar", str(sample_rate), "-ac", str(channels),
                            "-f", "f32le", "-i", "-",
                            "-c:v", "copy", "-c:a", "aac",
                            "-movflags", "use_metadata_tags",
                            "-af", f"apad=whole_dur={min_audio_dur}",
                            "-shortest", audio_path]
                audio_data = waveform.squeeze(0).transpose(0, 1).contiguous().numpy().tobytes()
                res = subprocess.run(mux_args, input=audio_data, capture_output=True)
                if res.returncode != 0:
                    raise RuntimeError("GeiruStreamVideoSave: audio mux failed: "
                                       f"{res.stderr.decode(errors='replace')[-2000:]}")
                os.remove(video_path)            # keep the disk clean: only the muxed file
                out_files.append(audio_path)
                file = f"{base}_{n:05d}-audio.mp4"

        preview = {
            "filename": file,
            "subfolder": subfolder,
            "type": "output" if save_output else "temp",
            "format": "video/h264-mp4",
            "frame_rate": frame_rate,
            "fullpath": out_files[-1],
        }
        return {"ui": {"gifs": [preview]}, "result": ((save_output, out_files),)}


NODE_CLASS_MAPPINGS = {"GeiruStreamVideoSave": GeiruStreamVideoSave}
NODE_DISPLAY_NAME_MAPPINGS = {"GeiruStreamVideoSave": "Geiru Stream Video Save"}