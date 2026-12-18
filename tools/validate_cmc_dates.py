"""Check CoinMarketCap snapshot date labels against independent Binance closes."""

import argparse
import json
from pathlib import Path

import pandas as pd


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("workdir", type=Path)
    args = parser.parse_args()
    root = args.workdir
    candidates = pd.read_csv(
        root / "cmc_calibrated_daily.csv.gz",
        usecols=["asset_id", "date", "price", "market_cap", "total_volume"],
        parse_dates=["date"],
    )
    if candidates.duplicated(["asset_id", "date"]).any():
        raise ValueError("Duplicate asset-date in the snapshot panel")
    day_counts = candidates.groupby("date").size()
    if not day_counts.eq(200).all():
        raise ValueError("A downloaded public snapshot does not contain 200 rows")
    fields = ["price", "market_cap", "total_volume"]
    if candidates[fields].le(0).any().any():
        raise ValueError("Nonpositive market fields require review")
    external = pd.read_csv(
        root / "binance/daily/binance_official_spot_daily.csv",
        usecols=["symbol", "date", "close"],
        parse_dates=["date"],
    )
    anchors = candidates[candidates.asset_id.isin([1, 1027])].copy()
    anchors["symbol"] = anchors.asset_id.map({1: "BTCUSDT", 1027: "ETHUSDT"})
    errors = []
    december_errors = []
    for lag in (-1, 0, 1):
        shifted = anchors.assign(binance_date=anchors.date + pd.Timedelta(days=lag))
        paired = shifted.merge(
            external.rename(columns={"date": "binance_date"}), on=["binance_date", "symbol"],
            validate="one_to_one",
        )
        paired["relative_error"] = (paired.price / paired.close - 1).abs()
        report = paired.groupby("symbol").relative_error.agg(["size", "median", "max"])
        for symbol, values in report.iterrows():
            errors.append({"day_shift": lag, "symbol": symbol, **values.to_dict()})
        december = paired.loc[paired.date.between("2026-12-01", "2026-12-17")]
        recent_report = december.groupby("symbol").relative_error.agg(["size", "median", "max"])
        for symbol, values in recent_report.iterrows():
            december_errors.append({"day_shift": lag, "symbol": symbol, **values.to_dict()})
    dt = day_counts.index.sort_values()
    missing = pd.date_range(dt[0], dt[-1]).difference(dt)
    continuous_start = dt[0] if len(missing) == 0 else missing[-1] + pd.Timedelta(days=1)
    result = {"first_downloaded_date": str(dt[0].date()), "last_date": str(dt[-1].date()),
              "continuous_start": str(continuous_start.date()), "downloaded_dates": len(dt),
              "continuous_dates": len(day_counts.loc[continuous_start:]),
              "assets_per_date": 200, "asset_date_pairs": len(candidates),
              "masked_or_missing_fields": candidates[fields].isna().sum().to_dict(),
              "abs_close_relative_error": errors, "december_abs_close_relative_error": december_errors}
    (root / "cmc_date_validation.json").write_text(json.dumps(result, indent=2))
    print(json.dumps(result, indent=2))


if __name__ == "__main__":
    main()
