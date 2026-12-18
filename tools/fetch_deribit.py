"""Download complete UTC days of public inverse-option trades from Deribit's archive."""
import argparse
from concurrent.futures import ThreadPoolExecutor
import csv
from datetime import date, datetime, timedelta, timezone
import fcntl
import gzip
import hashlib
import json
import math
import socket
from http.client import HTTPSConnection, IncompleteRead
import os
from pathlib import Path
import threading
import time
from urllib.error import HTTPError, URLError
from urllib.parse import urlencode
from urllib.request import HTTPSHandler, Request, build_opener

BASE = "https://history.deribit.com/api/v2/public/get_last_trades_by_currency_and_time"
RATE = 3
LIMIT = 10000
DAY_MS = 86400000
SHANGHAI = timezone(timedelta(hours=8))
COLUMNS = (
    "trade_id", "timestamp", "timestamp_utc", "timestamp_Asia_Shanghai", "instrument_name", "trade_seq",
    "direction", "amount", "price", "block_rfq_id", "block_trade_id", "block_trade_leg_count",
    "combo_id", "combo_trade_id", "contracts", "index_price", "iv", "liquidation", "mark_price",
    "tick_direction",
)
REQUIRED = ("trade_id", "timestamp", "instrument_name", "trade_seq", "direction",
            "amount", "price", "index_price", "iv", "mark_price")
rate_lock = threading.Lock()
next_request = 0.0


class IPv4HTTPSConnection(HTTPSConnection):
    """Use the working IPv4 route while preserving the URL hostname for TLS validation."""

    def __init__(self, host, **kwargs):
        super().__init__(host, **kwargs)
        self._create_connection = self.connect_ipv4

    @staticmethod
    def connect_ipv4(address, timeout=socket._GLOBAL_DEFAULT_TIMEOUT, source_address=None):
        host, port = address
        return socket.create_connection((socket.gethostbyname(host), port), timeout, source_address)


class IPv4HTTPSHandler(HTTPSHandler):
    def https_open(self, request):
        return self.do_open(IPv4HTTPSConnection, request, context=self._context)


urlopen = build_opener(IPv4HTTPSHandler()).open


def checksum(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def write_json(path, data):
    temporary = path.with_suffix(".partial")
    temporary.write_text(json.dumps(data, indent=2) + "\n", encoding="utf-8")
    os.replace(temporary, path)


def stamp(ms, zone=timezone.utc):
    return datetime.fromtimestamp(ms / 1000, timezone.utc).astimezone(zone).isoformat(timespec="milliseconds")


def send_request(url):
    global next_request
    for attempt in range(7):
        with rate_lock:
            time.sleep(max(0, next_request - time.monotonic()))
            next_request = time.monotonic() + 1 / RATE
        try:
            request = Request(url, headers={"User-Agent": "GLMYResearchGapFetch/2.0"})
            with urlopen(request, timeout=25) as response:
                payload = json.load(response)
            if payload.get("error"):
                if payload["error"].get("code") != 10028:
                    raise RuntimeError(payload["error"])
                retry = 2
            else:
                return payload
        except HTTPError as error:
            if error.code not in (429, 500, 502, 503, 504):
                raise
            retry_header = error.headers.get("Retry-After", "0")
            retry = float(retry_header) if retry_header.isdecimal() else 0
        except (URLError, TimeoutError, ConnectionError, IncompleteRead, json.JSONDecodeError) as error:
            retry = 0
            print(f"Transport error: {error!r}", flush=True)
        delay = max(retry, min(2 ** attempt, 24))
        with rate_lock:
            next_request = max(next_request, time.monotonic() + delay)
        print(f"retry {attempt + 1} in {delay}s {url}", flush=True)
    raise RuntimeError(f"No valid response after retries: {url}")


def get_page(cache, asset, lo, hi, sort):
    path = cache / f"{asset}_{lo}_{hi}_{sort}.json.gz"
    query = dict(currency=asset, kind="option", start_timestamp=lo, end_timestamp=hi,
                 count=LIMIT, sorting=sort, include_old="true")
    url = BASE + "?" + urlencode(query)
    if path.exists():
        with gzip.open(path, "rt") as stream:
            record = json.load(stream)
        if record["url"] != url:
            raise ValueError(f"Unexpected cached request: {path}")
    else:
        record = {"url": url, "retrieved_at": datetime.now(timezone.utc).isoformat(),
                  "response": send_request(url)}
    result = record["response"].get("result", {})
    if not isinstance(result.get("has_more"), bool) or not isinstance(result.get("trades"), list):
        raise ValueError(f"Invalid API response: {url}")
    trades = result["trades"]
    timestamps = [int(trade["timestamp"]) for trade in trades]
    if timestamps != sorted(timestamps, reverse=(sort == "desc")):
        raise ValueError(f"API ignored timestamp ordering: {url}")
    if any(not lo <= timestamp <= hi for timestamp in timestamps):
        raise ValueError(f"API ignored timestamp bounds: {url}")
    if not path.exists():
        tmp = path.with_suffix(".partial")
        with gzip.open(tmp, "wt", compresslevel=3) as stream:
            json.dump(record, stream, separators=(",", ":"))
        os.replace(tmp, path)
    return trades, result["has_more"], path


def collect(cache, asset, lo, hi, sort, checks):
    # The earlier October downloader bisects capped windows into disjoint inclusive intervals.
    rows, has_more, path = get_page(cache, asset, lo, hi, sort)
    checks.append({"file": path.name, "start_timestamp": lo, "end_timestamp": hi, "rows": len(rows),
                   "has_more": has_more, "sha256": checksum(path)})
    if not has_more and len(rows) < LIMIT:
        return rows
    if lo == hi:
        raise RuntimeError(f"Trade count at a single millisecond reached the cap: {asset} {lo}")
    midpoint = (lo + hi) // 2
    return collect(cache, asset, lo, midpoint, sort, checks) + collect(cache, asset, midpoint + 1, hi, sort, checks)


def fetch_day(out, asset, day, sort):
    directory = out / "days"
    filename = f"{asset}_{day.isoformat()}"
    csv_path = directory / f"{filename}.csv"
    json_path = directory / f"{filename}.json"
    if json_path.exists():
        report = json.loads(json_path.read_text())
        if report["sha256"] != checksum(csv_path) or report["sort"] != sort or report.get("limit", 10000) != LIMIT:
            raise ValueError(f"Day output checksum or method mismatch: {csv_path}")
        return report
    lo = (day - date(1970, 1, 1)).days * DAY_MS
    checks = []
    rows = collect(out / ".api-pages", asset, lo, lo + DAY_MS - 1, sort, checks)
    if not rows:
        raise RuntimeError(f"Official endpoint returned no rows for {asset} {day}")
    seen = set()
    unknown_fields = set()
    for row in rows:
        name = row["instrument_name"]
        if not name.startswith(asset + "-") or not name.endswith(("-P", "-C")):
            raise ValueError(f"Unexpected instrument: {name}")
        missing = [key for key in REQUIRED if row.get(key) in (None, "")]
        non_finite = [key for key in ("amount", "price", "index_price", "iv", "mark_price")
                      if key not in missing and not math.isfinite(row[key])]
        if missing or non_finite or row["direction"] not in ("buy", "sell"):
            raise ValueError(f"Invalid trade fields: {row['trade_id']}, {missing}, {non_finite}")
        if row["trade_id"] in seen:
            raise ValueError(f"Duplicate ID within day: {row['trade_id']}")
        seen.add(row["trade_id"])
        unknown_fields.update(row.keys() - set(COLUMNS))
    rows.sort(key=lambda trade: (trade["timestamp"], str(trade["trade_id"])))
    temporary = csv_path.with_suffix(".partial")
    with temporary.open("w", encoding="utf-8-sig", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=COLUMNS)
        writer.writeheader()
        for trade in rows:
            row = {key: trade.get(key, "") for key in COLUMNS}
            row["timestamp_utc"] = stamp(trade["timestamp"])
            row["timestamp_Asia_Shanghai"] = stamp(trade["timestamp"], SHANGHAI)
            writer.writerow(row)
    os.replace(temporary, csv_path)
    report = {"asset": asset, "day": str(day), "rows": len(rows), "file": csv_path.name,
              "sha256": checksum(csv_path), "first_utc": stamp(rows[0]["timestamp"]),
              "last_utc": stamp(rows[-1]["timestamp"]), "instruments": len({row["instrument_name"] for row in rows}),
              "unknown_fields_preserved_in_api_pages": sorted(unknown_fields), "sort": sort, "limit": LIMIT, "pages": checks}
    write_json(json_path, report)
    print(f"{asset} {day}: {len(rows)} rows, {len(checks)} pages", flush=True)
    return report


def main():
    global RATE, LIMIT
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--start", type=date.fromisoformat, default=date(2026, 10, 31))
    parser.add_argument("--end", type=date.fromisoformat, default=date(2026, 11, 30))
    parser.add_argument("--currency", choices=("BTC", "ETH"), nargs="+", default=["BTC", "ETH"])
    parser.add_argument("--rate", type=float, default=RATE)
    parser.add_argument("--count", type=int, default=LIMIT)
    parser.add_argument("--sort", choices=("asc", "desc"), default="asc")
    parser.add_argument("--selection", type=Path, help="Optional JSON asset-to-UTC-date-list mapping")
    args = parser.parse_args()
    if args.rate <= 0 or args.count < 2 or args.count > 10000:
        parser.error("Invalid request rate or count")
    RATE, LIMIT = args.rate, args.count
    args.out.mkdir(parents=True, exist_ok=True)
    for directory in ("days", ".api-pages"):
        (args.out / directory).mkdir(exist_ok=True)
    with (args.out / ".lock").open("w") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        if args.selection:
            selected = json.loads(args.selection.read_text())
            keys = sorted({(asset, date.fromisoformat(day)) for asset, days in selected.items() for day in days})
        else:
            days = [args.start + timedelta(days=idx) for idx in range((args.end - args.start).days + 1)]
            keys = [(asset, day) for day in days for asset in args.currency]
        if not keys:
            parser.error("No UTC dates selected")
        failed = []
        reports = []
        with ThreadPoolExecutor(max_workers=4) as pool:
            futures = {key: pool.submit(fetch_day, args.out, *key, args.sort) for key in keys}
            for (asset, day), future in futures.items():
                try:
                    reports.append(future.result())
                except Exception as error:
                    failed.append({"asset": asset, "day": str(day), "error": str(error)})
                    print(f"ERROR {asset} {day}: {error}", flush=True)
        write_json(args.out / "download-status.json", {"endpoint": BASE, "selection": str(args.selection or ""),
                                                        "days": reports, "errors": failed})
        if failed:
            raise SystemExit(1)


if __name__ == "__main__":
    main()
