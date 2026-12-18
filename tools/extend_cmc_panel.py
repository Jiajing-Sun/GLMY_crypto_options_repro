"""Append new dated CMC public snapshots, preserving prior USD rows and ID mappings."""

import argparse
import csv
from datetime import date, timedelta
import gzip
import json
from pathlib import Path

from calibrate_cmc_snapshots import ALIASES, exclusion, unpack


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("prior", type=Path)
    p.add_argument("snapshots", type=Path)
    p.add_argument("output", type=Path)
    p.add_argument("--start", type=date.fromisoformat, default=date(2026, 12, 1))
    p.add_argument("--end", type=date.fromisoformat, default=date(2026, 12, 17))
    args = p.parse_args()
    prior_rows = 0
    slug_by_id = {}
    id_by_slug = {}
    temp = args.output.with_name(args.output.name + ".tmp")
    with gzip.open(args.prior, "rt", encoding="utf-8", newline="") as f, gzip.open(
        temp, "wt", encoding="utf-8", newline="", compresslevel=4,
    ) as out:
        previous = csv.DictReader(f)
        writer = csv.DictWriter(out, fieldnames=previous.fieldnames)
        writer.writeheader()
        for row in previous:
            if row["date"] >= args.start.isoformat():
                raise ValueError(f"Prior CMC export overlaps new dates at {row['date']}")
            cid = int(row["asset_id"])
            if slug_by_id.setdefault(cid, row["slug"]) != row["slug"]:
                raise ValueError(f"Unstable prior CMC normalization for {cid}")
            if id_by_slug.setdefault(row["slug"], cid) != cid:
                raise ValueError(f"Prior CMC slug collision for {row['slug']}")
            writer.writerow(row)
            prior_rows += 1
        seen = {}
        new_rows = 0
        for offset in range((args.end - args.start).days + 1):
            day = (args.start + timedelta(days=offset)).isoformat()
            file = args.snapshots / f"{day}.json.gz"
            if not file.exists():
                seen[day] = 0
                continue
            snap = unpack(file)
            ids = set()
            for record in snap["entries"]:
                if snap["date"] != day:
                    raise ValueError(f"Snapshot date mismatch for {file.name}")
                cid = record["id"]
                if cid in ids:
                    raise ValueError(f"Duplicate CMC ID {cid} on {day}")
                ids.add(cid)
                provider_slug = record["slug"]
                if cid not in slug_by_id:
                    slug = ALIASES.get(cid, provider_slug)
                    if slug in id_by_slug:
                        slug += f"--cmc-{cid}"
                    slug_by_id[cid] = slug
                    id_by_slug[slug] = cid
                quote = record["quote"]["USD"]
                if quote["lastUpdated"][:10] != day:
                    raise ValueError(f"Provider quote timestamp mismatch for {cid} on {day}")
                tags = set(record.get("tags", []))
                reason = exclusion(provider_slug, record["symbol"].upper(), tags)
                flags = ["nominal_eod_snapshot"]
                if any(quote.get(f) is None for f in ("price", "marketCap", "volume24h")):
                    flags.append("missing_quote_field")
                if reason:
                    flags.append(reason)
                writer.writerow({
                    "slug": slug_by_id[cid], "date": day, "price": quote.get("price"),
                    "market_cap": quote.get("marketCap"), "total_volume": quote.get("volume24h"),
                    "source": snap["url"], "source_timestamp_utc": quote["lastUpdated"],
                    "quality_flags": "|".join(flags), "input_tier": "cmc_public_dated_snapshot_top200",
                    "asset_id": cid, "symbol": record["symbol"], "display_name": record["name"],
                    "provider_slug": provider_slug, "category_tags": "|".join(sorted(tags)),
                    "rank": record.get("cmcRank", record.get("rank")), "exclusion_reason": reason,
                })
                new_rows += 1
            seen[day] = len(ids)
    if not new_rows:
        raise ValueError("No new CMC snapshots")
    temp.replace(args.output)
    summary = {"prior_panel": str(args.prior.resolve()), "preserved_rows": prior_rows,
               "added_rows": new_rows, "new_rows_by_snapshot_date": seen}
    args.output.with_name("cmc_extension_summary.json").write_text(
        json.dumps(summary, indent=2) + "\n"
    )
    print(json.dumps(summary, indent=2))


if __name__ == "__main__":
    main()
