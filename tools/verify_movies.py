#!/usr/bin/env python3
"""Verify a complete render or the 15-frame movie-package smoke test."""
import argparse
import csv
import hashlib
import json
from math import isclose
from pathlib import Path
import subprocess


FILMS = {
    1: "btc_iv_animation", 2: "btc_flow_animation", 3: "eth_iv_animation",
    4: "eth_flow_animation", 5: "btc_eth_joint_animation",
}
FLOAT_FIELDS = ("beta1_tfi", "beta2_tfi", "joint_score", "joint_beta2_score", "btc_joint_score", "eth_joint_score")
EXACT_FIELDS = ("joint_burst", "joint_beta2_burst", "category", "has_shared_core")


def read_csv(path):
    with path.open(encoding="utf-8", newline="") as file:
        return list(csv.DictReader(file))


def match_metrics(actual, expected):
    for field in FLOAT_FIELDS:
        if expected.get(field):
            assert isclose(float(actual[field]), float(expected[field]), rel_tol=1e-12, abs_tol=1e-12), field
    for field in EXACT_FIELDS:
        if expected.get(field):
            assert actual[field] == expected[field], field


def verify(output, inputs, film_ids, smoke=False, decode=False):
    references = {
        (row["movie"], int(row["frame"])): row for row in read_csv(inputs / "reference_samples.csv")
    }
    grid = {int(row["frame"]): row for row in read_csv(inputs / "window_grid.csv")}
    count = len(grid)
    source_sample = (1, (count + 1) // 2, count)
    results = {}
    frame_numbers = source_sample if smoke else tuple(range(1, count + 1))
    for film_id in film_ids:
        film = FILMS[film_id]
        movie = output / f"{film}.mp4"
        manifest = read_csv(output / f"{film}_manifest.csv")
        assert [int(row["frame"]) for row in manifest] == list(frame_numbers), film
        for row in manifest:
            number = int(row["frame"])
            assert row["date"] == grid[number]["date"], film
            assert row["source_index"] == grid[number]["source_index"], film
            reference = references.get((film, number))
            if reference:
                match_metrics(row, reference)
        assert manifest[-1]["date"] == grid[count]["date"]
        if smoke:
            assert [int(row["video_frame"]) for row in manifest] == [1, 2, 3]
        info = subprocess.run([
            "ffprobe", "-v", "error", "-select_streams", "v:0", "-show_streams", "-of", "json", movie,
        ], check=True, capture_output=True)
        [stream] = json.loads(info.stdout)["streams"]
        width, height = (2400, 1600) if film_id == 5 else (2402, 1626)
        assert (stream["width"], stream["height"]) == (width, height)
        assert stream["codec_name"] == "h264" and stream["pix_fmt"] == "yuv420p"
        assert stream["r_frame_rate"] == "8/1" and int(stream["nb_frames"]) == len(frame_numbers)
        if decode or smoke:
            subprocess.run([
                "ffmpeg", "-hide_banner", "-loglevel", "error", "-xerror", "-threads", "2",
                "-i", movie, "-f", "null", "-",
            ], check=True)
        with movie.open("rb") as file:
            sha = hashlib.sha256()
            for block in iter(lambda: file.read(1024 * 1024), b""):
                sha.update(block)
        results[film] = {
            "encoded_frames": len(frame_numbers),
            "width": width,
            "height": height,
            "fps": 8,
            "source_frames_checked": list(source_sample),
            "sample_dates": [grid[k]["date"] for k in source_sample],
            "sample_metrics_match_reference": True,
            "full_decode_checked": decode or smoke,
            "sha256": sha.hexdigest(),
        }
    return {"mode": "smoke" if smoke else "full", "movies": results}


if __name__ == "__main__":
    here = Path(__file__).resolve().parent
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", nargs="?", type=Path, default=here / "output")
    parser.add_argument("--input-dir", type=Path, default=here / "inputs")
    parser.add_argument("--films", default="1,2,3,4,5")
    parser.add_argument("--smoke", action="store_true")
    parser.add_argument("--decode", action="store_true")
    args = parser.parse_args()
    ids = [int(part) for part in args.films.split(",")]
    assert ids and all(film_id in FILMS for film_id in ids)
    data = verify(args.output, args.input_dir, ids, smoke=args.smoke, decode=args.decode)
    result = args.output / ("smoke_validation.json" if args.smoke else "movie_reproduction_validation.json")
    result.write_text(json.dumps(data, indent=2) + "\n", encoding="utf-8")
    print(f"Verified {len(data['movies'])} {data['mode']} MP4 files.")
