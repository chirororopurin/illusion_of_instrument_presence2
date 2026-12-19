# Stimulus Generation

This directory contains the Python scripts used to generate the experimental stimulus videos.

Each script corresponds to one experimental condition and produces the video used in the experiment.

## File Description

| File | Description |
|------|-------------|
| `making_stimuluA_1.py` | Generates stimulus video output_with_sound_A_1_1.mp4 |
| `making_stimuluA_1_2.py` | Generates stimulus video output_with_sound_A_1_2.mp4|
| `making_stimuluA_1_3.py` | Generates stimulus video output_with_sound_A_1_3.mp4 |
| `making_stimuluB_1_1.py` | Generates stimulus video output_with_sound_B_1_1.mp4 |
| `making_stimuluB_1_3.py` | Generates stimulus video output_with_sound_B_1_3.mp4 |
| `making_stimuluB_1_4.py` | Generates stimulus video output_with_sound_B_1_4.mp4 |

## Stimuli Generated without Python

The following two stimulus videos were not generated using Python scripts:

- **output_with_sound_A_1_4.mp4**
- **output_with_sound_B_1_2.mp4**

These stimuli were created by manually adding environmental sound tracks to the corresponding videos using a video editing application. Since no programmatic processing was involved, no Python scripts are provided for these conditions.

## Audio Files

The following third-party audio files were used for stimulus generation.
The original audio files are not included in this repository due to
licensing considerations. Information about their original sources
is provided below.

| File | Original Sound Name | Source | Description |
|------|---------------------|--------|-------------|
| `ban.wav` | Tsukkomi Dageki 1 (ツッコミ打撃1) | [Springin' Sound Stock](https://www.springin.org/sound-stock/subcategory/tsukkomi/) | Percussive sound used in stimuli A-1 and A-2. |
| `gou1.wav` | Sea Coast | CyberLink PowerDirector (built-in sound effect library) | Ocean wave sound used in stimuli A-3, A-4, B-3, and B-4. |

These audio files were combined with the gesture videos to create
the final experimental stimuli.

To reproduce the stimuli using the provided source code, users
should obtain the audio files from their respective original sources
in accordance with the applicable licensing terms.

## Notes

The generated videos are included in the `stimuli/` directory.
