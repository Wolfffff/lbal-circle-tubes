"""Collect per-video behavior summaries into one table per dataset.

Adds, per video: dataset, species (from the dataset's `species:` or its metadata sheet), year and
date (from the video name), mm_per_px, per-bee median speed in mm/s, and `immobile_bees` (bees
moving in < 5 % of frames). Videos in --videos without a summary are listed with status=missing.

  python behavior_table.py --out behavior.tsv --dir results/<model>/<ds>/behavior \
      --videos v1 v2 ... [--dataset ds] [--species name] [--metadata sheet.tsv] \
      [--mm-per-px 0.0965] [--fps 20]
"""
import argparse
import json
import re
from pathlib import Path

import pandas as pd

IMMOBILE = 0.05  # moving in < 5 % of frames (median bee: 46 %)


def video_date(name):
    """YYYYMMDD anywhere in the name (2025-26 style), else MM_DD_YY_ at the start (2023 aurata)."""
    m = re.search(r"(20\d\d)(\d\d)(\d\d)", name)
    if m:
        return f"{m[1]}-{m[2]}-{m[3]}"
    m = re.match(r"(\d\d)_(\d\d)_(\d\d)_", name)
    if m:
        return f"20{m[3]}-{m[1]}-{m[2]}"
    return ""


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("summaries", nargs="*", help="summary.json files (alternative to --dir/--videos)")
    ap.add_argument("--dir", help="behavior/ folder holding <video>.summary.json")
    ap.add_argument("--videos", nargs="*", default=[])
    ap.add_argument("--out", required=True)
    ap.add_argument("--dataset", default="")
    ap.add_argument("--species", default="")
    ap.add_argument("--metadata", help="TSV with a `video` column (+ optional species, ...)")
    ap.add_argument("--mm-per-px", type=float)
    ap.add_argument("--fps", type=float, default=20.0)
    a = ap.parse_args()

    files = [Path(f) for f in a.summaries]
    if a.dir:
        files += [Path(a.dir) / f"{v}.summary.json" for v in a.videos]
    rows = []
    for f in sorted(set(files)):
        if f.exists():
            rows.append(json.loads(f.read_text()))
        else:
            rows.append({"video": f.name.removesuffix(".summary.json"), "status": "missing"})
    df = pd.DataFrame(rows)
    if df.empty:
        df = pd.DataFrame(columns=["video", "status"])

    info = pd.DataFrame({"video": df["video"]})
    info["dataset"] = a.dataset
    info["species"] = a.species
    info["date"] = info["video"].map(video_date)
    info["year"] = info["date"].str[:4]
    if a.metadata:
        meta = pd.read_csv(a.metadata, sep="\t", comment="#", dtype=str).fillna("")
        meta = meta.set_index("video")
        if "species" in meta:
            sp = info["video"].map(meta["species"]).fillna("")
            info["species"] = sp.where(sp != "", info["species"])
        extra = [c for c in meta.columns if c not in ("species", "track")]
        for c in extra:
            info[c] = info["video"].map(meta[c]).fillna("")
    info["mm_per_px"] = a.mm_per_px
    df = info.merge(df, on="video", how="left") if len(df) else info

    # px/s -> mm/s for every per-bee speed
    if a.mm_per_px:
        for c in [c for c in df.columns if c.endswith("_median_speed_px_s")]:
            df[c.replace("_px_s", "_mm_s")] = (df[c] * a.mm_per_px).round(4)

    # flag bees that (almost) never move: dead, torpid or stuck -> check before analysis
    frac_cols = [c for c in df.columns if c.endswith("_moving_frac")]
    df["immobile_bees"] = [
        ",".join(c.split("#")[1].replace("_moving_frac", "") for c in frac_cols
                 if pd.notna(r[c]) and r[c] < IMMOBILE)
        for _, r in df.iterrows()
    ] if frac_cols else ""
    df.to_csv(a.out, sep="\t", index=False)
    for _, r in df[df["immobile_bees"].astype(str).str.len() > 0].iterrows():
        print(f"immobile: {r.video}: {r.immobile_bees}")
    missing = (df.get("status") == "missing").sum() if "status" in df else 0
    print(f"{len(df)} videos ({missing} without results) -> {a.out}")


if __name__ == "__main__":
    main()
