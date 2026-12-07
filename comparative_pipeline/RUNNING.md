# Running the circle-tube pipeline

Everything runs on Della through one script, `./pipeline.sh`, and is set up in one file,
`config/config.yaml`. You never edit the Snakefile or the scripts for normal use.

```
video ─ pose + tracking (GPU) ─ tag brightness ─ NAPS identity ─ smoothing ─ speed + interactions
```

The script reruns only what is missing or out of date. Adding videos or changing a setting and
running again is safe: finished videos are not redone, and nothing is ever deleted.

## Commands

| Command | What it does |
|---|---|
| `./pipeline.sh setup` | Build the Python environments. Once, on a login node (needs internet, ~15 min). |
| `./pipeline.sh link-models DIR` | Use already-trained models from another copy of the pipeline, so you don't retrain. |
| `./pipeline.sh check` | Check the config and the files it points to. Shows, per dataset, how many videos are done and how many will run. |
| `./pipeline.sh dry` | Show the SLURM jobs a run would submit, without submitting anything. |
| `./pipeline.sh run` | Run everything that's missing or out of date. |
| `./pipeline.sh redo DATASET STAGE` | Redo one stage and everything after it, for one dataset (see "Small changes"). |
| `./pipeline.sh unlock` | Clear Snakemake's lock after a crash or a dropped connection. |

## First time (once)

```bash
cd /scratch/gpfs/SKOCHER/mw0425
git clone -b comparative-pipeline https://github.com/Wolfffff/lbal-circle-tubes.git
cd lbal-circle-tubes/comparative_pipeline

curl -LsSf https://astral.sh/uv/install.sh | sh   # only if `uv` isn't installed
./pipeline.sh setup
./pipeline.sh link-models /scratch/gpfs/SKOCHER/swwolf/comparative_behavior/models
```

`link-models` points `models/` at Scott's trained models instead of retraining them (each model takes
about a day of GPU time). The links are read-only in practice: the pipeline never retrains a model
that already exists.

Optional, to skip recomputing the ~275 videos Scott already ran: copy his results in.

```bash
mkdir -p results && cp -a /scratch/gpfs/SKOCHER/swwolf/comparative_behavior/results/v4_convnext results/
```

Then:

```bash
./pipeline.sh check
```

## Running

The run submits SLURM jobs and has to stay open until they finish (a few hours for a full run).
Start it inside `tmux` on the login node so it survives closing your laptop:

```bash
tmux new -s bees          # later: `tmux attach -t bees` to look in again
cd /scratch/gpfs/SKOCHER/mw0425/lbal-circle-tubes/comparative_pipeline
./pipeline.sh run
# detach: Ctrl-b then d
```

If the connection drops or the run is killed, run `./pipeline.sh unlock` and then
`./pipeline.sh run` again. It picks up where it stopped.

A failed video doesn't stop the others. When the run ends, `./pipeline.sh check` shows anything
still left to run. Logs are in `logs/` (per video: `logs/predict/`, `logs/naps/`, `logs/filter/`,
`logs/behavior/`; per SLURM batch: `logs/batches/`).

## Recipes

### More videos for a species that's already in the config

Put the `.mp4`s in that dataset's `videos:` folder (or add another folder to its `videos:` list)
and run. Every `.mp4` in the folders is tracked.

The exception is datasets with a `video_list:` (melanderi, local_26): only the listed videos are
tracked, so add the new names (no `.mp4`) to the list file too.

### A new batch of videos (e.g. the rest of 2026)

Add an entry under `datasets:` in `config/config.yaml`:

```yaml
  summer_26:
    videos: /scratch/gpfs/SKOCHER/mw0425/KL_summer_26/video_cropping/crop_output
    metadata: metadata/summer_26_videos.tsv
    mm_per_px: 0.0965          # which rig? (103.6 px/cm = 0.0965)
```

`metadata/summer_26_videos.tsv` is a tab-separated sheet, one row per crop, like
`metadata/local_26_videos.tsv`:

```
video	species	sticker	track
20260701_1210_Camera1_TL	AAUR	1P+2B	yes
20260701_1210_Camera1_TR	LZEP	3P+4B	yes
20260701_1210_Camera1_BL	empty		no
```

- `video` is the file name without `.mp4`.
- Only rows with `track` = `yes` are run. Use `no` for crops with no arena.
- `species` goes into the results table. For a batch that is all one species, you can instead put
  `species: Lasioglossum zephyrus` on the dataset and leave the column out.
- Any other columns (here `sticker`) are copied into the results table too.

### New labeled frames (oenotherae)

New frames only help once a model is trained with them. Existing models are never retrained in
place, so the old results stay as they are and you can compare.

1. **Label.** In the SLEAP GUI, open an existing labels file (e.g. `labels/zephyrus.slp`) and
   use **File → Save As** to `labels/oenotherae.slp`, then delete the zephyrus videos and add the
   oenotherae ones. That keeps the skeleton identical, which the model needs. About 60 frames
   from at least 10 videos is enough. Include some from the dark 2026-06-22 session.
2. **Make the labeled videos findable.** Every video you labeled must be in the dataset's
   `videos:` folder (Della paths don't need to match your laptop's: files are matched by name).
3. **Config.** Under `oenotherae:`, uncomment `labels: labels/oenotherae.slp`. Under `models:`,
   uncomment `v5: *v4` (same recipe as v4_convnext, trained on every dataset that has labels). Set
   `infer_model: v5`.
4. `./pipeline.sh check` should show the new frames and no errors. Then `./pipeline.sh run`. It
   trains v5 (about a day), then tracks every video again into `results/v5/`. The v4 results stay
   in `results/v4_convnext/`.

Steps 1 and 2 can be repeated for any species. If you add frames again later, add a `v6: *v4` the
same way.

### Small changes (a setting, a fixed video)

Settings changes are not picked up automatically, because a run only redoes missing files.
After changing a setting, use `redo` for the stage it belongs to:

| You changed | Run |
|---|---|
| `mm_per_px`, `moving_mm_s`, `bout_gap`, `vel_node`, the interaction model | `./pipeline.sh redo DATASET behavior` |
| `filter:` (smoothing) | `./pipeline.sh redo DATASET filtered` |
| `naps:` (identity) | `./pipeline.sh redo DATASET naps` |
| `predict:` / `tracking:`, or a video file was replaced | `./pipeline.sh redo DATASET tracked` |

then `./pipeline.sh run`. `redo` moves the old files to `results/<model>/<dataset>/_old/<date>/`
instead of deleting them; delete that folder once the new results look right.

For a single video, it's simplest to move its files out of `results/<model>/<dataset>/*/` by hand
and run.

## Outputs

`results/<model>/<dataset>/`:

| File | What |
|---|---|
| `behavior.tsv` | **The main table.** One row per video: dataset, species, date, year, metadata columns, per-bee median speed (px/s and mm/s), fraction of time moving, interaction counts and bouts, `immobile_bees` (bees moving in < 5 % of frames: check these), `status` (`missing` = no result yet). |
| `qc.tsv` | Per video: frames with exactly 2 bees, tag found rate, NAPS identity coverage. Look at videos with low `naps_id_coverage`. |
| `behavior/` | Per video: `.interactions.tsv`, `_hth_bouts.csv`, `_htb_bouts.csv`, `_vels.csv` (formats of `../data/processed_data`, for `../scripts/R/`), `.summary.json`. |
| `filtered/` | Smoothed trajectories (`.slp` + `.analysis.h5`), named `ArUcoTag#black` / `ArUcoTag#purple`. |
| `naps/`, `tracked/` | Identity and raw tracking (open the `.slp` in SLEAP to check by eye). |

Bee names: black = the dark (nearly invisible) dot, purple = the bright one. melanderi has no
identity (both tags read bright), so it stops after tracking.

## Things to know

- Run everything from `comparative_pipeline/`. `pipeline.sh` does this for you.
- `check` catches most mistakes before anything is submitted (missing folders, listed videos with
  no `.mp4`, labeled videos that can't be found, a different skeleton).
- The SLURM account (`skocher`) and partition are in `profiles/della/config.yaml` and `batch:` in
  the config. GPU jobs use Della's MIG slices: 4 videos per job, ~26 min per video.
- Scratch is not backed up. Copy `results/` somewhere safe when a run is final.
