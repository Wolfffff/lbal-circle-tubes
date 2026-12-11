"""Clean and smooth NAPS-identified trajectories (keeps the NAPS identities).

Replaces filter_nodes.py, which re-assigned identities by angular continuity around the arena
centre (its first frame named the bees by angle order, so black/purple were arbitrary per video).
Here identity comes only from NAPS; per identity track and per smoothed node:

  1. instances without an identity are dropped (NAPS abstained)
  2. spikes: a point farther than --max-jump px from both its neighbours is removed
  3. gaps of <= --max-gap frames are linearly interpolated; longer gaps stay empty
     (movement.filtering.interpolate_over_time)
  4. NaN-aware running median over --window frames (movement.filtering.rolling_filter);
     frames that were empty after step 3 stay empty

Output: one instance per identity per frame, full skeleton (unsmoothed nodes keep their predicted
positions), same track names (ArUcoTag#black / ArUcoTag#purple).

  python smooth_tracks.py naps.slp out.slp [--nodes tag | --nodes all] [--analysis-h5 out.h5]
"""

import argparse

import numpy as np
import sleap_io as sio
from movement.filtering import interpolate_over_time, rolling_filter
from movement.io import load_poses


def despike(xy, max_jump):
    """Remove points far from both neighbours (single-frame outliers)."""
    out = xy.copy()
    ok = np.isfinite(out).all(1)
    d_prev = np.full(len(out), np.inf)
    d_next = np.full(len(out), np.inf)
    d = np.linalg.norm(np.diff(out, axis=0), axis=1)
    d_prev[1:] = np.where(np.isfinite(d), d, np.inf)
    d_next[:-1] = np.where(np.isfinite(d), d, np.inf)
    spike = ok & (d_prev > max_jump) & (d_next > max_jump)
    # an isolated point (no neighbours at all) is not a spike
    spike &= np.isfinite(np.r_[np.inf, d]) | np.isfinite(np.r_[d, np.inf])
    out[spike] = np.nan
    return out, int(spike.sum())


def smooth(xy, max_gap, window):
    """Interpolate short gaps, then running median, with `movement`. xy: (T, nodes, 2)."""
    pos = load_poses.from_numpy(xy.transpose(0, 2, 1)[..., None]).position  # time, space, keypoint, individual
    pos = interpolate_over_time(pos, max_gap=max_gap)
    filled = pos.values[:, :, :, 0].transpose(0, 2, 1)  # back to (T, nodes, 2)
    n_filled = int((np.isfinite(filled).all(2) & ~np.isfinite(xy).all(2)).sum())
    if window > 1:
        # NaN-pad the ends so the first/last frames use a shorter window (movement reflects)
        h = window // 2
        pos = rolling_filter(pos.pad(time=h), window, statistic="median", min_periods=1)
        pos = pos.isel(time=slice(h, -h))
    out = pos.values[:, :, :, 0].transpose(0, 2, 1)
    out[~np.isfinite(filled).all(2)] = np.nan  # never fill a missing point by smoothing
    return out, n_filled


def main():
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("input")
    ap.add_argument("output")
    ap.add_argument("--nodes", nargs="+", default=["tag"], help="nodes to clean/smooth, or 'all'")
    ap.add_argument("--max-jump", type=float, default=60.0, help="spike threshold (px/frame)")
    ap.add_argument("--max-gap", type=int, default=10, help="longest gap to interpolate (frames)")
    ap.add_argument("--window", type=int, default=5, help="running-median window (frames)")
    ap.add_argument("--analysis-h5", help="also write a SLEAP analysis .h5 (tracks x nodes x frames)")
    a = ap.parse_args()

    labels = sio.load_slp(a.input, open_videos=False)
    sk = labels.skeleton
    names = sk.node_names
    nodes = names if a.nodes == ["all"] else a.nodes
    k_nodes = [names.index(n) for n in nodes]
    # sorted: ArUcoTag#black before ArUcoTag#purple (the R analysis reads columns by position)
    tracks = sorted((t for t in labels.tracks if t.name.startswith("ArUcoTag#")), key=lambda t: t.name)
    lfs = sorted(labels.labeled_frames, key=lambda lf: lf.frame_idx)
    if not lfs or not tracks:
        # no identity anywhere (e.g. no detections): write empty outputs so the batch goes on;
        # behavior.py reports the video as "no identity"
        print(f"WARNING: {a.input}: no identified tracks; writing empty outputs")
        sio.Labels([], videos=labels.videos, skeletons=[sk]).save(
            a.output, restore_original_videos=False)
        if a.analysis_h5:
            import h5py
            with h5py.File(a.analysis_h5, "w") as f:
                f["tracks"] = np.zeros((0, 2, len(names), 0))
                f["track_names"] = np.array([], dtype="S")
                f["node_names"] = np.array([n.encode() for n in names])
        return
    f0, f1 = lfs[0].frame_idx, lfs[-1].frame_idx
    T = f1 - f0 + 1
    pts = {t.name: np.full((T, len(names), 2), np.nan) for t in tracks}
    score = {t.name: np.full(T, -np.inf) for t in tracks}
    for lf in lfs:
        for inst in lf.instances:
            if inst.track is None or inst.track.name not in pts:
                continue
            i = lf.frame_idx - f0
            s = float(getattr(inst, "score", 1.0) or 0.0)
            if s > score[inst.track.name][i]:  # one instance per identity per frame
                score[inst.track.name][i] = s
                pts[inst.track.name][i] = inst.numpy()

    report = []
    for name, p in pts.items():
        raw = int(np.isfinite(p[:, k_nodes[0]]).all(1).sum())
        sp = 0
        for k in k_nodes:
            p[:, k], s = despike(p[:, k], a.max_jump)
            sp += s
        p[:, k_nodes], fi = smooth(p[:, k_nodes], a.max_gap, a.window)
        out = int(np.isfinite(p[:, k_nodes[0]]).all(1).sum())
        report.append(f"{name}: {raw} -> {out} frames ({nodes[0]}); spikes {sp}, filled {fi}")

    video = labels.videos[0]
    track_by = {t.name: t for t in tracks}
    new_lfs = []
    for i in range(T):
        insts = []
        for name, p in pts.items():
            if np.isfinite(p[i]).any():
                insts.append(sio.Instance.from_numpy(p[i], skeleton=sk, track=track_by[name]))
        if insts:
            new_lfs.append(sio.LabeledFrame(video=video, frame_idx=f0 + i, instances=insts))
    out = sio.Labels(new_lfs, videos=labels.videos, skeletons=[sk], tracks=tracks)
    out.save(a.output, restore_original_videos=False)
    if a.analysis_h5:
        sio.save_analysis_h5(out, a.analysis_h5) if hasattr(sio, "save_analysis_h5") else \
            sio.save_file(out, a.analysis_h5, format="analysis_h5")
    print("\n".join(report))
    print(f"wrote {a.output} ({len(new_lfs)} frames, nodes smoothed: {', '.join(nodes)})")


if __name__ == "__main__":
    main()
