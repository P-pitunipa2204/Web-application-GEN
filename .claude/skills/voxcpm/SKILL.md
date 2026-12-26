---
name: voxcpm
description: Generate spoken audio (text-to-speech, voiceover, narration) with OpenBMB VoxCPM2, in 30 languages including Thai and English. Use when the user wants text read aloud, a voiceover for a video or app, a new voice designed from a description, or a consenting speaker's voice cloned from a reference clip. พากย์เสียง, อ่านข้อความเป็นเสียง, สร้างเสียงพูด. For sound effects and ambience use the earshot skill instead.
---

# VoxCPM: text to speech

Wrapper skill for https://github.com/OpenBMB/VoxCPM (Apache-2.0). The upstream project is a Python package and
ships no agent skill; this file only documents how to drive its `voxcpm` command.

## Setup (once per machine or cloud container)

If `voxcpm --help` fails, install it. Python must be 3.10 to 3.12, and torch must be pinned: the newest torch
has no `torch.jit.script`, which voxcpm needs. The script handles both.

```bash
bash .claude/skills/voxcpm/scripts/install.sh
```

The first generation downloads the `openbmb/VoxCPM2` weights from Hugging Face (about 5 GB).
If that download fails on `cas-server.xethub.hf.co`, set `HF_HUB_DISABLE_XET=1` and retry.
A CUDA GPU is recommended. On a 4-core CPU a 2-second clip took about 30 seconds, including loading;
pass `--no-optimize` there and test with one short sentence first.

## Use

Always pass `--no-denoiser` unless `--denoise` is needed (it avoids loading a second model).

```bash
# Design a voice from a description
voxcpm design --text "สวัสดีครับ ยินดีต้อนรับ" --control "Young woman, warm and gentle" \
  --seed 42 --no-denoiser --output out.wav

# Clone a voice from a reference clip
voxcpm clone --text "Hello there." --reference-audio voice.wav --no-denoiser --output out.wav

# Closer clone: also give the clip's exact transcript
voxcpm clone --text "Hello there." --reference-audio voice.wav --prompt-audio voice.wav \
  --prompt-text "transcript of voice.wav" --no-denoiser --output out.wav

# One file per line of a text file
voxcpm batch --input lines.txt --output-dir outs --no-denoiser
```

- `--device cpu|cuda|mps|auto`; `--inference-timesteps` (default 10): lower is faster, higher is finer.
- Results vary between runs. Fix `--seed` to reproduce one; try 1 to 3 seeds to find a good voice.
- Output is 48 kHz WAV. Check that it is not silent or cut short before handing it over.

## Limits

Clone a voice only when the user has that speaker's permission. Never use it for impersonation, fraud or
disinformation, and recommend labelling the output as AI-generated.
