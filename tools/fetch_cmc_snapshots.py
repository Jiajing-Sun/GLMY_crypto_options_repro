"""Cache public historical rank snapshots with the original USD quote timestamp."""

import argparse
import concurrent.futures
import datetime as dt
import gzip
import json
import re
import sys
import threading
import time
from pathlib import Path
from urllib.error import HTTPError
from urllib.request import Request, urlopen


ORIGIN = "https://coinmarketcap.com/historical/"
NEXT_DATA = re.compile(r'<script id="__NEXT_DATA__"[^>]*>(.*?)</script>', re.S)
REQUEST_LOCK = threading.Lock()
THROTTLED = threading.Event()
LAST_REQUEST = 0.0


def fetch(day, folder, pause):
    global LAST_REQUEST
    path = folder / f"{day.isoformat()}.json.gz"
    if path.is_file():
        return day, "cached"
    if THROTTLED.is_set():
        return day, "paused_by_provider"
    address = f"{ORIGIN}{day:%Y%m%d}/"
    for attempt in range(3):
        try:
            with REQUEST_LOCK:
                if THROTTLED.is_set():
                    return day, "paused_by_provider"
                time.sleep(max(0.0, pause - (time.monotonic() - LAST_REQUEST)))
                LAST_REQUEST = time.monotonic()
            with urlopen(Request(address, headers={"User-Agent": "Mozilla/5.0"}),
                         timeout=15) as response:
                match = NEXT_DATA.search(response.read().decode("utf-8"))
            outer = json.loads(match[1])["props"]
            page_date = outer["pageProps"]["dateWithHyphens"]
            if page_date != day.isoformat():
                raise ValueError(f"Snapshot redirect to {page_date}")
            entries = json.loads(outer["initialState"])["cryptocurrency"]["listingHistorical"]["data"]
            ids = {entry["id"] for entry in entries}
            if len(entries) != len(ids) or len(entries) < 100:
                raise ValueError(f"Expected unique historical rows, saw {len(ids)}")
            if not all(entry["quote"]["USD"]["lastUpdated"][:10] == page_date for entry in entries):
                raise ValueError("Quote dates differ from snapshot")
            temp = path.with_suffix(".incomplete")
            with gzip.open(temp, "wt", encoding="utf-8") as stream:
                json.dump({"date": page_date, "url": address, "entries": entries}, stream)
            temp.replace(path)
            return day, len(entries)
        except Exception as error:
            if isinstance(error, HTTPError) and error.code == 429:
                THROTTLED.set()
                return day, f"HTTP 429; Retry-After: {error.headers.get('Retry-After', 'unspecified')}"
            if attempt == 2:
                return day, repr(error)
            time.sleep(2 ** (attempt + 1))


def main():
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument("directory", type=Path)
    cli.add_argument("--start", type=dt.date.fromisoformat, required=True)
    cli.add_argument("--end", type=dt.date.fromisoformat, required=True)
    cli.add_argument("--pause", type=float, default=0.5)
    args = cli.parse_args()
    args.directory.mkdir(parents=True, exist_ok=True)
    days = [args.end - dt.timedelta(days=i)
            for i in range((args.end - args.start).days + 1)]
    complete, failures, deferred = 0, {}, 0
    with concurrent.futures.ThreadPoolExecutor(max_workers=4) as executor:
        for day, state in executor.map(
            lambda day: fetch(day, args.directory, args.pause), days
        ):
            if state == "cached" or isinstance(state, int):
                complete += 1
                if complete == 1 or complete % 30 == 0:
                    print(f"{complete}/{len(days)} through {day}", flush=True)
            elif state == "paused_by_provider":
                deferred += 1
            else:
                failures[day.isoformat()] = state
                print(f"{day}: {state}", file=sys.stderr, flush=True)
    print(json.dumps({"ok": complete, "expected": len(days),
                      "failed": failures, "deferred": deferred}, indent=2))
    return bool(failures or deferred)


if __name__ == "__main__":
    raise SystemExit(main())
