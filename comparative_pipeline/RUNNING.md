# Runbook

All settings live in `config/config.yaml`. All commands go through `./pipeline.sh`, run from this
folder on Della. A run only does what's missing or out of date, and nothing is ever deleted.

## Commands

| Command | Does |
|---|---|
| `./pipeline.sh setup` | Build the Python environments (once, on a login node). |
| `./pipeline.sh link-models DIR` | Use trained models from another copy instead of retraining. |
| `./pipeline.sh check` | Validate the config; show done / to-run per dataset. |
| `./pipeline.sh dry` | List the jobs a run would submit. |
| `./pipeline.sh run` | Run everything missing or out of date (SLURM). |
| `./pipeline.sh redo DATASET STAGE` | Redo a stage and everything after it. |
| `./pipeline.sh unlock` | Clear the lock after a crash or dropped connection. |

## Setup (once)

```bash
cd /scratch/gpfs/SKOCHER/mw0425
git clone https://github.com/Wolfffff/lbal-circle-tubes.git
cd lbal-circle-tubes/comparative_pipeline
curl -LsSf https://astral.sh/uv/install.sh | sh      # if `uv` is missing
./pipeline.sh setup
./pipeline.sh link-models /scratch/gpfs/SKOCHER/swwolf/comparative_behavior/models
# optional: reuse Scott's finished results instead of recomputing ~275 videos
mkdir -p results && cp -a /scratch/gpfs/SKOCHER/swwolf/comparative_behavior/results/v4_convnext results/
./pipeline.sh check
```

## Run

```bash
tmux new -s bees        # the run must stay open until its jobs finish; reattach: tmux attach -t bees
./pipeline.sh run       # detach: Ctrl-b d
```

If it dies: `./pipeline.sh unlock`, then `run` again. Failed videos don't stop the rest; `check`
lists what's left. Logs: `logs/`.

## Recipes

**More videos for an existing dataset.** Put the `.mp4`s in its `videos:` folder and run. For
melanderi and local_26 (which use a `video_list:`), also add the names to the list.

**A new batch (e.g. 2026).** Add a dataset to the config:

```yaml
  summer_26:
    videos: /scratch/gpfs/SKOCHER/mw0425/KL_summer_26/video_cropping/crop_output
    metadata: metadata/summer_26_videos.tsv
    mm_per_px: 0.0965
```

The metadata file is a tab-separated sheet with one row per crop:

```
video	species	sticker	track
20260701_1210_Camera1_TL	AAUR	1P+2B	yes
20260701_1210_Camera1_BL	empty		no
```

Only rows with `track` = `yes` are run. Extra columns are copied into `behavior.tsv`. For a
single-species batch, set `species:` on the dataset instead of using the column.

**New labeled frames (e.g. oenotherae).** A model is never retrained in place, so new frames need
a new model:

1. In the SLEAP GUI, open `labels/zephyrus.slp` and Save As `labels/oenotherae.slp`. This keeps
   the skeleton the same. Swap in the oenotherae videos, then label about 60 frames from 10 or
   more videos. Include some from the dark 2026-06-22 session.
2. Make sure every labeled video is in that dataset's `videos:` folder. Videos are matched by
   file name.
3. In the config:
   - uncomment `labels: labels/oenotherae.slp`
   - uncomment `v5: *v4`
   - set `infer_model: v5`
4. Run `check`, then `run`. It trains v5 (about a day), then tracks everything again into
   `results/v5/`. The v4 results are kept.

**Changed a setting.** Redo the stage it belongs to, then `run`. Old files move to
`results/<model>/<dataset>/_old/<date>/`.

| Changed | `./pipeline.sh redo DATASET …` |
|---|---|
| `mm_per_px`, `moving_mm_s`, `bout_gap`, interaction model | `behavior` |
| `filter:` | `filtered` |
| `naps:` | `naps` |
| `predict:` / `tracking:`, or a replaced video | `tracked` |

## Outputs: `results/<model>/<dataset>/`

- `behavior.tsv`: one row per video, with:
  - species, date and year
  - per-bee speed in mm/s and fraction of time moving
  - contacts and bouts
  - `immobile_bees`: check these before analysis
  - `status`: `missing` means not run yet
- `qc.tsv`: per-video tracking and identity coverage. Check videos with low `naps_id_coverage`.
- `behavior/`: per-video files for `../scripts/R/`.
- `filtered/`, `naps/`, `tracked/`: trajectories. Open the `.slp` files in SLEAP to check by eye.

Bees are named `ArUcoTag#black` (dark dot) and `ArUcoTag#purple` (bright dot). melanderi has no
identity, so its results stop after tracking. Scratch is not backed up: copy final results
somewhere safe.
