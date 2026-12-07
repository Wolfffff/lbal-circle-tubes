#!/bin/bash
# One entry point for the circle-tube pipeline. Run from anywhere; see RUNNING.md.
#
#   ./pipeline.sh setup                  build the three Python environments (once; needs internet)
#   ./pipeline.sh link-models DIR        reuse trained models from another copy (no retraining)
#   ./pipeline.sh check                  check the config; show what's done and what will run
#   ./pipeline.sh dry                    list the jobs a run would submit, submit nothing
#   ./pipeline.sh run [TARGET...]        run everything missing or out of date (SLURM)
#   ./pipeline.sh redo DATASET STAGE     redo one stage (+ later stages) for a dataset
#                                        STAGE: tracked | naps | filtered | behavior
#   ./pipeline.sh unlock                 clear a stale lock after a crash / lost connection
set -euo pipefail
cd "$(dirname "$0")"

SMK=".venv-smk/bin/snakemake"
PY=".venv-sleap/bin/python"
PROFILE="--profile profiles/della"
need_envs() {
    [ -x "$SMK" ] && [ -x "$PY" ] || { echo "Environments missing: run ./pipeline.sh setup"; exit 1; }
}
model() { "$PY" -c "import yaml;print(yaml.safe_load(open('config/config.yaml'))['infer_model'])"; }

cmd="${1:-help}"; shift || true
case "$cmd" in
setup)
    bash envs/setup.sh
    ;;
link-models)
    src="${1:?usage: ./pipeline.sh link-models /path/to/other/comparative_pipeline/models}"
    mkdir -p models
    for d in "$src"/*/; do
        n=$(basename "$d")
        [ -f "$d/best.ckpt" ] || continue
        if [ -e "models/$n" ]; then echo "keep   models/$n (already here)"; continue; fi
        ln -s "$(cd "$d" && pwd)" "models/$n" && echo "linked models/$n -> $d"
    done
    ;;
check)
    need_envs
    "$PY" scripts/check.py "$@"
    ;;
dry)
    need_envs
    "$PY" scripts/check.py --quick
    log=$(mktemp)
    if "$SMK" $PROFILE -n "$@" > "$log" 2>&1; then
        awk '/^Job stats/{p=1} p{print} /^total/{if(p) exit}' "$log"
        grep -q '^Job stats' "$log" || tail -3 "$log"   # "Nothing to be done"
    else
        cat "$log"; rm -f "$log"; exit 1
    fi
    rm -f "$log"
    ;;
run)
    need_envs
    "$PY" scripts/check.py
    echo
    echo "Submitting to SLURM. Keep this session open until it finishes (use tmux; see RUNNING.md)."
    # the per-dataset tables are cheap: always rebuild them so they match what's on disk
    "$SMK" $PROFILE --forcerun behavior_table qc "$@"
    ;;
redo)
    need_envs
    ds="${1:?usage: ./pipeline.sh redo DATASET STAGE}"; stage="${2:?STAGE: tracked|naps|filtered|behavior}"
    m=$(model)
    case "$stage" in
        tracked)  stages="tracked naps filtered behavior" ;;
        naps)     stages="naps filtered behavior" ;;
        filtered) stages="filtered behavior" ;;
        behavior) stages="behavior" ;;
        *) echo "STAGE must be tracked, naps, filtered or behavior"; exit 1 ;;
    esac
    dest="results/$m/$ds/_old/$(date +%Y%m%d_%H%M%S)"
    for s in $stages; do
        if [ -d "results/$m/$ds/$s" ]; then
            mkdir -p "$dest"
            mv "results/$m/$ds/$s" "$dest/$s"
            echo "moved results/$m/$ds/$s -> $dest/$s"
        fi
    done
    echo "Nothing deleted: delete $dest yourself once the new run looks right."
    echo "Now: ./pipeline.sh run"
    ;;
unlock)
    need_envs
    "$SMK" $PROFILE --unlock
    ;;
*)
    sed -n '2,13p' "$0" | sed 's/^# \{0,1\}//'
    ;;
esac
