"""Append December R5 and direct CoinGecko USD closes to the audited November panel."""

import argparse
import csv
from datetime import date, datetime, time, timedelta, timezone
import gzip
import json
from pathlib import Path
import shutil
import sys
import time as clock
from urllib.error import HTTPError, URLError
from urllib.parse import quote, urlencode
from urllib.request import Request, urlopen


API = "https://api.coingecko.com/api/v3"
DAY = timedelta(days=1)


def json_state(path, data):
    temp = path.with_name(path.name + ".tmp")
    temp.write_text(json.dumps(data, indent=2, ensure_ascii=False) + "\n", encoding="utf-8")
    temp.replace(path)


def modules(prior):
    sys.path.insert(0, str(prior))
    import calibrate_coingecko as calibration
    import probe_public_coingecko as probe
    return calibration, probe


def utc_seconds(day):
    return int(datetime.combine(day, time(0), tzinfo=timezone.utc).timestamp())


def find_candidates(prior):
    with gzip.open(prior / "r5_market_daily.csv.gz", "rt", encoding="utf-8", newline="") as f:
        previous = [row for row in csv.DictReader(f) if row["date"] == "2026-11-30"]
    sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "market_index"))
    from asset_rules import classify

    sorted_previous = sorted(previous, key=lambda row: float(row["market_cap"] or 0), reverse=True)
    return [row["slug"] for row in sorted_previous if not classify(row["slug"])]


def request_one(url, target, wait):
    if target.exists():
        with gzip.open(target, "rt", encoding="utf-8") as f:
            return json.load(f), {"status": "cache", "attempts": []}
    details = {"status": None, "attempts": []}
    for attempt in range(2):
        try:
            query = Request(url, headers={"User-Agent": "Mozilla/5.0", "Accept": "application/json"})
            with urlopen(query, timeout=15) as response:
                raw = response.read()
                payload = json.loads(raw)
            for key in ("prices", "market_caps", "total_volumes"):
                if key not in payload:
                    raise ValueError(f"Missing CoinGecko field {key}")
            temp = target.with_name(target.name + ".tmp")
            with gzip.open(temp, "wb") as file:
                file.write(raw)
            temp.replace(target)
            details["status"] = 200
            clock.sleep(wait)
            return payload, details
        except HTTPError as error:
            details["status"] = error.code
            retry = error.headers.get("Retry-After")
            details["attempts"].append({
                "status": error.code, "retry_after": retry, "response": error.read(500).decode(errors="replace"),
            })
            if error.code != 429:
                clock.sleep(wait)
                return None, details
            if attempt == 0:
                try:
                    delay = float(retry) if retry else 30
                except ValueError:
                    delay = 30
                if delay > 60:
                    return None, details
                clock.sleep(max(delay, wait))
        except (URLError, TimeoutError, ValueError) as error:
            details["status"] = "network_or_payload_error"
            details["attempts"].append({"error": repr(error)})
            clock.sleep(wait)
    return None, details


def cache_recent(args, candidates, probe, r5_end):
    directory = args.out / "public_api_responses"
    directory.mkdir(parents=True, exist_ok=True)
    pull_start = args.start - timedelta(days=95)
    params = urlencode({
        "vs_currency": "usd", "from": utc_seconds(pull_start),
        "to": utc_seconds(args.end + DAY), "interval": "daily",
    })
    observations = {}
    attempts = {}
    for slug in candidates:
        url = f"{API}/coins/{quote(slug)}/market_chart/range?{params}"
        path = directory / f"{slug}_{pull_start}_{args.end + DAY}.json.gz"
        if args.focus and slug not in args.focus and not path.exists():
            continue
        if args.cache_only:
            if not path.exists():
                continue
            with gzip.open(path, "rt", encoding="utf-8") as f:
                data = json.load(f)
            info = {"status": "cache"}
        else:
            data, info = request_one(url, path, args.pause)
        api_rows = list(probe.parse(slug, data, args.start.isoformat(), args.end.isoformat(),
                                   "coingecko_public_daily_exact_midnight")) if data else []
        observations.update({(row[0], row[1]): row for row in api_rows})
        info.update(
            url=url, complete_eod_days=sum(all(x[2:5]) for x in api_rows),
            complete_eod_days_after_r5=sum(all(x[2:5]) and x[1] > r5_end.isoformat() for x in api_rows),
        )
        attempts[slug] = info
        if not args.cache_only:
            json_state(args.out / "december_coingecko_attempts.json", attempts)
        print(slug, info["status"], info["complete_eod_days_after_r5"], flush=True)
        if info["status"] == 429:
            print("CoinGecko throttling persisted after waiting. Keeping observed responses.", flush=True)
            break
    return observations


def website_value(text):
    """Parse the USD values printed by CoinGecko's public historical table."""
    if not text.startswith("$"):
        return None
    try:
        return float(text[1:].replace(",", ""))
    except ValueError:
        return None


def website_rows(path, r5_end, recent, candidates, calibration, output):
    if not path.exists():
        return {}
    pages = json.loads(path.read_text())
    eligible = set(candidates)
    rows = {}
    audit = {}
    for slug, page in pages.items():
        if slug not in eligible:
            continue
        raw = {
            date.fromisoformat(day): tuple(map(website_value, (cap, volume, close)))
            for day, cap, volume, close in page["rows"]
        }
        align = {}
        for date_key, (_, _, close) in raw.items():
            next_day = date_key + DAY
            if next_day not in raw:
                continue
            cap, volume, _ = raw[next_day]
            if all((close, cap, volume)) and min(close, cap, volume) > 0:
                align[date_key] = (close, cap, volume)
        anchor = recent.get((slug, r5_end.isoformat()))
        web_close = align.get(r5_end)
        checked = bool(anchor and all(anchor[2:5]) and web_close)
        relative_errors = (
            [abs(a / b - 1) for a, b in zip(web_close, anchor[2:5], strict=True)]
            if checked else []
        )
        eligible_page = checked and all(
            error <= limit for error, limit in zip(relative_errors, (0.003, 0.005, 0.005), strict=True)
        )
        new_days = [day for day in align if day > r5_end]
        audit[slug] = {
            "url": page["url"], "anchor_date": r5_end.isoformat(),
            "anchor_absolute_relative_error_price_cap_volume": relative_errors,
            "accepted": eligible_page,
            "new_complete_days": sorted(day.isoformat() for day in new_days),
        }
        if not eligible_page:
            continue
        for day in new_days:
            timestamp = datetime.combine(day + DAY, time(0))
            rows[(slug, day.isoformat())] = (
                slug, day.isoformat(), *align[day],
                "coingecko_public_historical_table", calibration.iso_utc(timestamp),
                "web_utc_eod_aligned|web_display_precision", "coingecko_website_candidate",
            )
    json_state(output, audit)
    return rows


def append_panel(prior, out, new):
    temp = out.with_name(out.name + ".tmp")
    shutil.copyfile(prior, temp)
    # Appending a new gzip member retains the prior file byte for byte and adds no header.
    with gzip.open(temp, "at", encoding="utf-8", newline="", compresslevel=4) as f:
        csv.writer(f).writerows(new[key] for key in sorted(new))
    temp.replace(out)


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--prior", type=Path, required=True)
    p.add_argument("--out", type=Path, default=Path(__file__).resolve().parent)
    p.add_argument("--workbook", type=Path, required=True)
    p.add_argument("--start", type=date.fromisoformat, default=date(2026, 12, 1))
    p.add_argument("--end", type=date.fromisoformat, default=date(2026, 12, 17))
    p.add_argument("--pause", type=float, default=3.5)
    p.add_argument("--cache-only", action="store_true")
    p.add_argument("--focus", nargs="+", help="Only fetch these uncached candidates, retaining all cached observations.")
    p.add_argument("--website-rows", type=Path)
    args = p.parse_args()
    args.out.mkdir(parents=True, exist_ok=True)
    calibration, probe = modules(args.prior.resolve())
    calibration.END = args.end.isoformat()
    recent, quarantine = calibration.read_r5(args.workbook)
    r5 = {(slug, day): row for slug, rows in recent.items() for day, row in rows.items()
          if args.start.isoformat() <= day <= args.end.isoformat()}
    if not r5:
        raise ValueError("No December observations in the R5 workbook")
    r5_end = date.fromisoformat(max(day for _, day in r5))
    candidates = find_candidates(args.prior)
    with calibration.csv_output(args.out / "r5_december_daily.csv.gz", calibration.FIELDS) as w:
        w.writerows(r5[key] for key in sorted(r5))
    print(f"R5 December rows {len(r5):,}; through {r5_end}; request {len(candidates)} held candidates", flush=True)
    api = cache_recent(args, candidates, probe, r5_end)
    with calibration.csv_output(args.out / "coingecko_direct_december_daily.csv.gz", calibration.FIELDS) as w:
        w.writerows(api[key] for key in sorted(api))

    path = args.website_rows or args.out / "coingecko_website_december_source_rows.json"
    website = website_rows(
        path, r5_end, r5, candidates, calibration, args.out / "coingecko_website_alignment_audit.json",
    )
    with calibration.csv_output(args.out / "coingecko_website_december_daily.csv.gz", calibration.FIELDS) as w:
        w.writerows(website[key] for key in sorted(website))
    direct_errors = {}
    eligible_direct = set()
    for slug in candidates:
        key = slug, r5_end.isoformat()
        if key not in api or key not in r5 or not all(api[key][2:5]) or not all(r5[key][2:5]):
            continue
        errors = [abs(a / b - 1) for a, b in zip(api[key][2:5], r5[key][2:5], strict=True)]
        accepted = all(err <= threshold for err, threshold in zip(errors, (0.003, 0.005, 0.005), strict=True))
        direct_errors[slug] = {"accepted": accepted, "absolute_relative_error_price_cap_volume": errors}
        if accepted:
            eligible_direct.add(slug)
    json_state(args.out / "coingecko_direct_alignment_audit.json", direct_errors)
    accepted_api = {key: row for key, row in api.items() if key[0] in eligible_direct}
    edition = r5.copy()
    for key, row in (website | accepted_api).items():
        if key not in edition and key not in quarantine and all(row[2:5]):
            edition[key] = row
    append_panel(args.prior / "calibrated_market_daily.csv.gz",
                 args.out / "calibrated_market_daily.csv.gz", edition)

    date_counts = {}
    for delta in range((args.end - args.start).days + 1):
        day = (args.start + timedelta(days=delta)).isoformat()
        all_rows = [row for (_, key_date), row in edition.items() if key_date == day]
        date_counts[day] = {
            "r5": sum(row[-1] == "r5_fixed_candidate" for row in all_rows),
            "direct_api": sum(row[-1] == "public_api_candidate" for row in all_rows),
            "website_fallback": sum(row[-1] == "coingecko_website_candidate" for row in all_rows),
            "all_positive": sum(all(row[2:5]) for row in all_rows),
        }
    json_state(args.out / "coingecko_extension_summary.json", {
        "prior_panel": str((args.prior / "calibrated_market_daily.csv.gz").resolve()),
        "r5_workbook": str(args.workbook),
        "r5_max_date": r5_end.isoformat(), "requested_original_candidate_count": len(candidates),
        "complete_new_rows": len(edition), "dates": date_counts,
    })


if __name__ == "__main__":
    main()
