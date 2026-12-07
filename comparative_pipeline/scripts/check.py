"""Check config/config.yaml before a run and show what's done and what will run.

  .venv-sleap/bin/python scripts/check.py [--config config/config.yaml] [--quick]

Errors (exit 1): a dataset's video folder is missing, a listed video has no .mp4, a labels file is
missing, unreadable, uses a different skeleton, or labels frames of videos that can't be found.
Warnings: labels newer than the model in use (the new frames are not in it yet), videos without
species, old outputs. --quick skips opening the label files.
"""
import argparse
import os
import sys
from pathlib import Path

import yaml

ERR, WARN = [], []
MTYPES = ["centroid", "centered_instance"]


def err(msg):
    ERR.append(msg)


def warn(msg):
    WARN.append(msg)


def mtime(p):
    try:
        return os.path.getmtime(p)
    except OSError:
        return None


def as_list(v):
    return [v] if isinstance(v, str) else list(v or [])


def read_meta(f):
    rows = [l.rstrip("\n").split("\t") for l in open(f) if l.strip() and not l.startswith("#")]
    head = rows[0]
    if head[0] != "video":
        err(f"{f}: first column must be `video` (got {head[0]!r})")
    return {r[0]: dict(zip(head, r + [""] * (len(head) - len(r)))) for r in rows[1:]}


def dataset_videos(name, d):
    """Same rules as videos() in the Snakefile."""
    dirs = as_list(d.get("videos"))
    found = {}
    for di in dirs:
        if not Path(di).is_dir():
            err(f"{name}: video folder not found: {di}")
            continue
        for p in sorted(Path(di).glob("*.mp4")):
            found.setdefault(p.stem, p)
    meta = {}
    if d.get("metadata"):
        if not Path(d["metadata"]).exists():
            err(f"{name}: metadata sheet not found: {d['metadata']}")
        else:
            meta = read_meta(d["metadata"])
    if d.get("video_list"):
        if not Path(d["video_list"]).exists():
            err(f"{name}: video_list not found: {d['video_list']}")
            return found, [], meta
        vids = [l.strip() for l in open(d["video_list"]) if l.strip() and not l.startswith("#")]
    elif meta and "track" in next(iter(meta.values())):
        vids = [v for v, r in meta.items()
                if r["track"].strip().lower() in ("yes", "y", "true", "1")]
    else:
        vids = sorted(found)
    return found, vids, meta


def check_labels(name, d, ref_nodes, video_dirs):
    import sleap_io as sio

    f = d["labels"]
    try:
        L = sio.load_slp(f, open_videos=False)
    except Exception as e:  # noqa: BLE001
        err(f"{name}: can't read {f}: {e}")
        return None, ref_nodes
    frames = [lf for lf in L.labeled_frames if lf.user_instances]
    nodes = L.skeleton.node_names if L.skeletons else []
    if ref_nodes is None:
        ref_nodes = nodes
    elif nodes != ref_nodes:
        err(f"{name}: {f} uses a different skeleton ({len(nodes)} nodes: {nodes}) than "
            f"the other label files ({ref_nodes}). Label with the same skeleton (open an "
            "existing labels file, or import its skeleton, before labeling).")
    used = {id(lf.video) for lf in frames}
    missing = []
    for v in L.videos:
        if id(v) not in used:
            continue
        base = Path(v.filename.replace("\\", "/")).name
        if not any(os.access(os.path.join(di, base), os.R_OK) for di in video_dirs):
            missing.append(base)
    if missing:
        err(f"{name}: {len(missing)} labeled videos are not in the dataset's video folders "
            f"(or label_videos), e.g. {missing[:3]}. Copy them there.")
    n_inst = sum(len(lf.user_instances) for lf in frames)
    return f"{len(frames)} frames / {n_inst} bees", ref_nodes


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--config", default="config/config.yaml")
    ap.add_argument("--quick", action="store_true", help="don't open the label files")
    a = ap.parse_args()
    cfg = yaml.safe_load(open(a.config))
    DS, model = cfg["datasets"], cfg["infer_model"]
    if model not in cfg["models"]:
        err(f"infer_model {model!r} is not under models:")

    ckpts = [f"models/{model}.{m}/best.ckpt" for m in MTYPES]
    ck_t = [mtime(c) for c in ckpts]
    trained = all(t is not None for t in ck_t)
    model_t = min(ck_t) if trained else None

    print(f"model in use (infer_model): {model} -> "
          + ("trained" if trained else "NOT trained yet: the run will train it first (~1 day of GPU)"))
    print()
    hdr = f"{'dataset':12s} {'species':24s} {'videos':>6s} {'tracked':>7s} {'done':>5s} {'to run':>6s}  labels"
    print(hdr)
    print("-" * len(hdr))
    ref_nodes = None
    if not a.quick and DS.get("base", {}).get("labels") and Path(DS["base"]["labels"]).exists():
        import sleap_io as sio
        ref_nodes = sio.load_slp(DS["base"]["labels"], open_videos=False).skeleton.node_names

    for name, d in DS.items():
        if not d.get("videos"):
            err(f"{name}: no `videos:` folder")
            continue
        track = d.get("track", True)
        found, vids, meta = dataset_videos(name, d) if track else ({}, [], {})
        nomp4 = [v for v in vids if v not in found]
        if nomp4:
            err(f"{name}: {len(nomp4)} videos to track have no .mp4 in {as_list(d['videos'])}, "
                f"e.g. {nomp4[:3]}")
        if track and not d.get("mm_per_px"):
            warn(f"{name}: no mm_per_px; using the LBAL default {cfg['behavior']['mm_per_px']}")
        species = d.get("species", "")
        if meta and track:
            nosp = [v for v in vids if not meta.get(v, {}).get("species")]
            species = species or "(per video, metadata)"
            if nosp and not d.get("species"):
                warn(f"{name}: {len(nosp)} tracked videos have no species in {d['metadata']}")
        elif track and not species:
            warn(f"{name}: no `species:`; behavior.tsv will have an empty species column")

        ident = d.get("identity", True)
        res = Path(f"results/{model}/{name}")
        n_tr = n_done = n_todo = 0
        for v in vids:
            t = mtime(res / "tracked" / f"{v}.slp")
            final = res / ("behavior" if ident else "tracked") / (
                f"{v}.summary.json" if ident else f"{v}.slp")
            ft = mtime(final)
            tr_ok = t is not None and (model_t is None or t >= model_t)
            done = tr_ok and ft is not None and ft >= t
            n_tr += tr_ok
            n_done += done
            n_todo += not done
        stale = sum(1 for v in vids if (t := mtime(res / "tracked" / f"{v}.slp")) is not None
                    and model_t is not None and t < model_t)
        if stale:
            warn(f"{name}: {stale} videos were tracked with an older version of {model}; "
                 "they will be redone")

        lab = "-"
        if d.get("labels"):
            if not Path(d["labels"]).exists():
                err(f"{name}: labels file not found: {d['labels']}")
                lab = "MISSING"
            else:
                lt = mtime(d["labels"])
                if trained and lt > model_t:
                    warn(f"{name}: {d['labels']} is newer than {model}. Those frames are not in the "
                         "model yet. To use them, add a new model (RUNNING.md, 'New labeled frames').")
                lab = d["labels"]
                if not a.quick:
                    dirs = as_list(d["videos"]) + as_list(d.get("label_videos"))
                    summ, ref_nodes = check_labels(name, d, ref_nodes, dirs)
                    lab += f" ({summ})" if summ else " (unreadable)"
        if not track:
            print(f"{name:12s} {'(training only)':24s} {'':>6s} {'':>7s} {'':>5s} {'':>6s}  {lab}")
            continue
        sp = (species or "?")[:24]
        print(f"{name:12s} {sp:24s} {len(vids):6d} {n_tr:7d} {n_done:5d} {n_todo:6d}  {lab}"
              + ("" if ident else "   [no identity: tracking only]"))

    print()
    for w in WARN:
        print(f"WARNING  {w}")
    for e in ERR:
        print(f"ERROR    {e}")
    if ERR:
        print(f"\n{len(ERR)} error(s): fix config/config.yaml (or the files it points to) first.")
        sys.exit(1)
    print("config OK" + (f" ({len(WARN)} warning(s))" if WARN else ""))


if __name__ == "__main__":
    main()
