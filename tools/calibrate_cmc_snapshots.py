"""Normalize historical USD snapshots and retain all rows for review."""

import argparse
import collections
import csv
import datetime as dt
import gzip
import json
import re
from pathlib import Path


ALIASES = {
    1839: "binancecoin", 52: "ripple", 512: "stellar", 3717: "wrapped-bitcoin",
    74: "dogecoin", 2010: "cardano", 1958: "tron", 6535: "near",
    11419: "the-open-network", 11840: "optimism", 3602: "bitcoin-cash-sv",
    1376: "neo", 4256: "klay-token", 3890: "polygon-ecosystem-token",
}
STABLE_SYMBOLS = frozenset(
    "USDT USDC DAI TUSD USDD FDUSD USDS SUSDS USD1 PYUSD USDP BUSD USDE SUSDE "
    "GUSD USDD USDC.E USD0 USDT0 USDSC RLUSD USYC FRAX USDG GHO EURC EURS EURI "
    "EURS XSGD EUSD USDX BFUSD SDAI USTC UST USN USDTB SUSD DOLA MIM FEI LUSD "
    "HUSD USDS UDSC USDK USDJ USDB USDL USDF USDTZ SUUSD UUSD CRVUSD USDAO".split()
)
WRAPPER_SYMBOLS = frozenset(
    "WBTC WETH WBNB WTRX WAVAX MSOL JITOSOL STSOL BNSOL JUPSOL JLSOL STETH "
    "WSTETH RETH CBETH WEETH EETH EZETH RSETH SWETH ANKRETH WSTETH OSETH RSWETH "
    "SOLVBTC XSOLVBTC LBTC FBTC TBTC CBBTC BTC.B BTCB WBTC.E WBTCE BTC.E UNI-V2 "
    "XAUT PAXG KAU EUTBL BUIDL BUIDL-I OUSG USTB USDY".split()
)
WRAPPER_NAME = re.compile(
    r"(^|-)(wrapped|bridged|staked|restaked|restaking|vault|liquidity-provider|"
    r"bitcoin-bep2|binance-peg|solvbtc|tokenized-gold)(-|$)"
)


def exclusion(slug, symbol, tags):
    if symbol in STABLE_SYMBOLS or any(
        tag == "stablecoin" or tag.endswith("-stablecoin") for tag in tags
    ):
        return "stablecoin_or_pegged_cash"
    if (symbol in WRAPPER_SYMBOLS or WRAPPER_NAME.search(slug)
            or any(tag in {"wrapped-tokens", "rehypothecated-tokens", "tokenized-gold",
                           "liquid-staking-tokens", "liquid-restaking-tokens",
                           "tokenized-commodities", "tokenized-treasuries"} for tag in tags)):
        return "wrapper_derivative_or_tokenized_asset"
    return ""


def unpack(path):
    with gzip.open(path, "rt", encoding="utf-8") as stream:
        return json.load(stream)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("cache", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--asof", type=dt.date.fromisoformat, default=dt.date(2026, 11, 30))
    args = parser.parse_args()
    files = sorted(path for path in args.cache.glob("*.json.gz")
                   if dt.date.fromisoformat(path.name[:10]) <= args.asof)
    metadata = {}
    for path in files:
        for row in unpack(path)["entries"]:
            prior = metadata.setdefault(row["id"], {"tags": set()})
            prior["slug"] = row["slug"]
            prior["tags"].update(row.get("tags", []))
    reverse = collections.Counter(ALIASES.get(asset, data["slug"]) for asset, data in metadata.items())
    fields = ["slug", "date", "price", "market_cap", "total_volume", "source",
              "source_timestamp_utc", "quality_flags", "input_tier", "asset_id",
              "symbol", "display_name", "provider_slug", "category_tags", "rank", "exclusion_reason"]
    temp = args.output.with_name(args.output.name + ".incomplete")
    excluded = collections.Counter()
    with gzip.open(temp, "wt", encoding="utf-8", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=fields)
        writer.writeheader()
        for path in files:
            data = unpack(path)
            for row in data["entries"]:
                asset, provider_slug = row["id"], row["slug"]
                info = metadata[asset]
                slug = ALIASES.get(asset, info["slug"])
                if reverse[slug] > 1:
                    slug += f"--cmc-{asset}"
                quote = row["quote"]["USD"]
                tags = info["tags"]
                reason = exclusion(provider_slug, row["symbol"].upper(), tags)
                excluded[reason or "eligible_type"] += 1
                flags = ["nominal_eod_snapshot"]
                price = quote.get("price")
                cap = quote.get("marketCap")
                volume = quote.get("volume24h")
                if price is None or price <= 0:
                    price = None
                    flags.append("missing_or_nonpositive_price")
                if cap is None or cap <= 0:
                    cap = None
                    flags.append("missing_or_nonpositive_market_cap")
                if volume is None or volume <= 0:
                    volume = None
                    flags.append("missing_or_nonpositive_vol")
                if reason:
                    flags.append(reason)
                writer.writerow({
                    "slug": slug, "date": data["date"], "price": price,
                    "market_cap": cap, "total_volume": volume,
                    "source": data["url"], "source_timestamp_utc": quote["lastUpdated"],
                    "quality_flags": "|".join(flags), "input_tier": "cmc_public_dated_snapshot_top200",
                    "asset_id": asset, "symbol": row["symbol"], "display_name": row["name"],
                    "provider_slug": provider_slug, "category_tags": "|".join(sorted(tags)),
                    "rank": row.get("cmcRank", row.get("rank")), "exclusion_reason": reason,
                })
    temp.replace(args.output)
    print(json.dumps({"snapshots": len(files), "distinct_assets": len(metadata),
                      "rows_by_asset_type": excluded}, indent=2))


if __name__ == "__main__":
    main()
