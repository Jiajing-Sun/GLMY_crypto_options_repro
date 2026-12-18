"""Rebuild GLMY's market-pressure index and compare archived option regimes."""

import argparse
import json
from pathlib import Path

import numpy as np
import pandas as pd

from asset_rules import ALWAYS_ELIGIBLE_TYPE, LINEAGE_BY_SLUG, classify

METHODS = ("dynamic_top50", "dynamic_top100", "fixed100_clean")
CATEGORIES = ("quiet", "BTC-only", "ETH-only", "synchronized")
COMPONENTS = (
    "down_share",
    "crash_share_10",
    "drawdown20_share",
    "median_abs_return",
    "market_cap_shrink",
)
DATA_COLUMNS = [
    "slug", "date", "price", "market_cap", "total_volume", "source",
    "source_timestamp_utc", "input_tier",
]
QUOTE_COLUMNS = ["price", "market_cap", "total_volume"]
OLD_END = pd.Timestamp("2026-02-28")
CMC_FIXED_ID_ALIASES = {
    6536: "mantra-dao", 6636: "polkadot", 7278: "aave", 4642: "hedera-hashgraph",
    11092: "bitget-token", 23095: "bonk", 7950: "flare-networks", 10804: "floki",
    4269: "gatechain-token", 8425: "jasmycoin", 3957: "leo-token",
    28321: "polygon-ecosystem-token", 23149: "sei-network", 35626: "story-2",
    24647: "berachain-bera",
}


def read_market(path, end, cmc):
    columns = DATA_COLUMNS + (["exclusion_reason", "quality_flags", "asset_id"] if cmc else [])
    if path.suffix == ".parquet":
        data = pd.read_parquet(path, columns=columns)
    else:
        data = pd.read_csv(
            path, usecols=columns, parse_dates=["date"],
            dtype={
                "slug": "category", "source": "category",
                "input_tier": "category", "source_timestamp_utc": "str",
                **{c: "float64" for c in QUOTE_COLUMNS},
            },
        )
    data["date"] = pd.to_datetime(data.date)
    data = data.loc[data.date.le(end)]
    if data[["slug", "date"]].duplicated().any():
        raise ValueError(f"Nonunique slug-date keys in {path}")
    for col in QUOTE_COLUMNS:
        valid = np.isfinite(data[col]) & data[col].gt(0)
        data.loc[~valid, col] = np.nan
    return data


def read_fixed(original_market):
    fixed = pd.read_csv(original_market / "core_universe_top100.csv")
    fixed["original_rank"] = range(1, len(fixed) + 1)
    fixed["exclusion"] = fixed.slug.map(classify)
    return fixed


def read_overrides(path, end):
    if path is None or not path.exists():
        return pd.DataFrame(columns=["slug", "date", *QUOTE_COLUMNS, "source_timestamp_utc"])
    if path.suffix == ".parquet":
        data = pd.read_parquet(path)
    else:
        data = pd.read_csv(path)
    missing = set(["slug", "date", *QUOTE_COLUMNS, "source_timestamp_utc"]) - set(data.columns)
    if missing:
        raise ValueError(f"Missing override columns {missing}")
    data["date"] = pd.to_datetime(data.date)
    if data[["slug", "date"]].duplicated().any():
        raise ValueError("Nonunique rank override slug-date keys")
    return data.loc[data.date.le(end)]


def month_roster(
    month, history, override, fixed_roster, volumes, min_volume_days, cmc_fixed_alias, cmc,
):
    cutoff_day = month.start_time - pd.Timedelta(days=1)
    expected = (cutoff_day + pd.Timedelta(days=1)).tz_localize("UTC")
    quotes = history.loc[history.date.eq(cutoff_day)].copy()
    quotes["quote_timestamp"] = pd.to_datetime(
        quotes.source_timestamp_utc, format="mixed", utc=True, errors="coerce",
    )
    prior = quotes.quote_timestamp.between(expected - pd.Timedelta(minutes=90), expected)
    if cmc:
        # Historical page values align with the nominal date's Binance UTC close.
        # The provider's midnight timestamp denotes the date label in these rows.
        nominal_stamp = expected - pd.Timedelta(days=1)
        labeled_eod = quotes.quality_flags.str.contains("nominal_eod_snapshot", na=False)
        prior |= labeled_eod & quotes.quote_timestamp.eq(nominal_stamp)
    quotes = quotes.loc[prior].drop(columns="quote_timestamp")
    close_overrides = override.loc[override.date.eq(cutoff_day)].copy()
    if not close_overrides.empty:
        override_timestamp = pd.to_datetime(
            close_overrides.source_timestamp_utc, format="mixed", utc=True, errors="coerce",
        )
        close_overrides = close_overrides.loc[
            override_timestamp.between(expected - pd.Timedelta(minutes=90), expected)
            & ~close_overrides.slug.isin(quotes.slug)
        ]
        quotes = pd.concat([quotes, close_overrides], ignore_index=True)
    quotes["slug"] = quotes.slug.astype(str)
    type_slug = quotes.slug.str.replace(r"--cmc-\d+$", "", regex=True)
    quotes["exclusion"] = type_slug.map(classify)
    if cmc:
        use_provider = quotes.exclusion.eq("") & ~type_slug.isin(ALWAYS_ELIGIBLE_TYPE)
        quotes.loc[use_provider, "exclusion"] = quotes.loc[use_provider, "exclusion_reason"].fillna("")
    quotes["economic_lineage"] = type_slug.map(LINEAGE_BY_SLUG).fillna(quotes.slug)
    if cutoff_day >= pd.Timestamp("2024-07-01"):
        asi = quotes.slug.isin(["ocean-protocol", "singularitynet", "singularitynet-2"])
        quotes.loc[asi, "economic_lineage"] = "fetch-artificial-superintelligence"
    quotes["fixed_key"] = quotes.slug.replace(cmc_fixed_alias)
    if cmc:
        known_equivalents = quotes.asset_id.map(CMC_FIXED_ID_ALIASES)
        quotes["fixed_key"] = known_equivalents.fillna(quotes.fixed_key)
    quotes = quotes.loc[quotes.price.gt(0) & quotes.market_cap.gt(0)].copy()
    quotes["month"] = month.start_time
    quotes["ranking_date"] = cutoff_day
    quotes["member_source"] = quotes.source.astype("string").fillna("archive_hourly_pre_cutoff")
    quotes["member_input_tier"] = quotes.input_tier.astype("string").fillna("archive_hourly_pre_cutoff")
    result = []
    for threshold in volumes:
        eligible = quotes.copy()
        positive = history.loc[
            history.total_volume.gt(0)
            & history.slug.isin(eligible.slug)
            & history.date.lt(cutoff_day),
            ["slug", "total_volume"],
        ]
        # At the rebalance close, use exactly the month-end volume known by cutoff.
        positive = pd.concat(
            [positive, eligible.loc[eligible.total_volume.gt(0), ["slug", "total_volume"]]],
            ignore_index=True,
        )
        liquidity = positive.groupby("slug", observed=True).total_volume.agg(
            median_volume_30d="median", positive_volume_days_30d="size",
        )
        eligible = eligible.join(liquidity, on="slug")
        eligible["lagged_median_volume_floor_usd"] = threshold
        passes = (
            eligible.exclusion.eq("")
            & eligible.median_volume_30d.ge(threshold)
            & eligible.positive_volume_days_30d.ge(min_volume_days)
        )
        eligible["passes_asset_and_liquidity"] = passes
        eligible = eligible.sort_values(["market_cap", "slug"], ascending=[False, True])
        eligible["pre_screen_rank"] = np.arange(1, len(eligible) + 1)
        cleared = eligible.loc[passes]
        dynamic = cleared.drop_duplicates("economic_lineage")
        fixed = fixed_roster.assign(
            month=month.start_time, lagged_median_volume_floor_usd=threshold,
        )
        output = {"dynamic_top50": dynamic.head(50), "dynamic_top100": dynamic.head(100),
                  "fixed100_clean": fixed}
        selections = []
        for method, members in output.items():
            members = members.copy()
            members["method"] = method
            members["member_rank"] = np.arange(1, len(members) + 1)
            selections.append(members)
        counts = {
            "month": month.start_time, "ranking_date": cutoff_day,
            "lagged_median_volume_floor_usd": threshold,
            "candidate_cap_price_known_by_cutoff_n": len(eligible),
            "candidate_type_excluded_n": int(eligible.exclusion.ne("").sum()),
            "candidate_passed_liquidity_and_type_n": len(cleared),
            "candidate_migration_duplicates_removed_n": len(cleared) - len(dynamic),
            "eligible_distinct_n": len(dynamic),
            "eligible_archive_wide_n": int(dynamic.member_input_tier.str.contains("archive").sum()),
            "eligible_r5_candidate_n": int(dynamic.member_input_tier.str.contains("r5_fixed").sum()),
            "eligible_cmc_top200_n": int(dynamic.member_input_tier.str.contains("cmc_public").sum()),
            **{method + "_members": len(member_data) for method, member_data in output.items()},
        }
        result.append((pd.concat(selections, ignore_index=True), counts, eligible.head(180)))
    return result


def frozen_fixed_roster(fixed, data, cmc_aliases):
    roster = fixed.loc[fixed.exclusion.eq("")].copy()
    roster["fixed_key"] = roster.slug
    roster["economic_lineage"] = roster.slug.map(LINEAGE_BY_SLUG).fillna(roster.slug)
    roster = roster.drop_duplicates("economic_lineage")
    if cmc_aliases:
        ids = data.groupby(["slug", "asset_id"], observed=True).size().rename("n_days").reset_index()
        ids["slug"] = ids.slug.astype(str)
        aliases = ids.slug.replace(cmc_aliases)
        verified_keys = ids.asset_id.map(CMC_FIXED_ID_ALIASES)
        ids["fixed_key"] = verified_keys.fillna(aliases)
        ids["verified_mapping"] = verified_keys.notna()
        ids = ids.sort_values(
            ["verified_mapping", "n_days", "slug"], ascending=[False, False, True],
        ).drop_duplicates("fixed_key")
        provider_by_fixed = ids.set_index("fixed_key").slug
        roster["slug"] = roster.fixed_key.map(provider_by_fixed).fillna(roster.slug)
    roster["ranking_date"] = pd.Timestamp("2025-03-02")
    roster["source_timestamp_utc"] = roster.latest_date
    roster["member_source"] = "archive_original_fixed_snapshot"
    roster["member_input_tier"] = "frozen_original_coingecko_roster"
    roster["market_cap"] = roster.latest_market_cap
    roster["median_volume_30d"] = np.nan
    roster["positive_volume_days_30d"] = np.nan
    roster["pre_screen_rank"] = roster.original_rank
    return roster


def select_rosters(data, overrides, fixed, args):
    data = data.sort_values("date")
    calendar = pd.period_range(args.start, args.end, freq="M")
    dates = data.date.to_numpy()
    all_selections = []
    all_counts = []
    review_candidates = []
    cmc_fixed_alias = {
        "bnb": "binancecoin", "xrp": "ripple", "toncoin": "the-open-network",
        "avalanche": "avalanche-2", "cronos": "crypto-com-chain",
        "bittensor": "bittensor", "internet-computer": "internet-computer",
        "zero-knowledge-rollup-zksync": "zksync", "near-protocol": "near",
        "okb": "okb", "gate-token": "gatechain-token", "gatechain-token": "gatechain-token",
        "unus-sed-leo": "leo-token", "vechain": "vechain", "fetch": "fetch-ai",
        "artificial-superintelligence-alliance": "fetch-ai", "render": "render-token",
        "theta-network": "theta-token", "tezos": "tezos", "stellar": "stellar",
        "injective": "injective-protocol", "stacks": "blockstack", "iota": "iota",
        "autonomi": "autonomi", "immutable-x": "immutable-x", "immutable": "immutable-x",
        "kaspa": "kaspa", "worldcoin-org": "worldcoin-wld", "worldcoin": "worldcoin-wld",
        "bitget-token": "bitget-token", "kucoin-token": "kucoin-shares",
        "mantle": "mantle", "xdc-network": "xdce-crowd-sale", "whitebit-token": "whitebit",
        "whitebit-token": "whitebit", "quant": "quant-network", "the-graph": "the-graph",
        "story": "story-2", "sonic": "sonic-3", "jupiter-ag": "jupiter-exchange-solana",
        "jupiter": "jupiter-exchange-solana", "official-trump": "official-trump",
        "pol-ex-matic": "polygon-ecosystem-token",
        "bittorrent-new": "bittorrent", "bittorrent": "bittorrent",
        "berachain": "berachain-bera",
        "tokenize-xchange": "tokenize-xchange", "starknet-token": "starknet",
        "jito": "jito-governance-token", "eos": "eos", "bitcoin-sv": "bitcoin-cash-sv",
    }
    if args.provider != "cmc":
        cmc_fixed_alias = {}
    fixed_roster = frozen_fixed_roster(fixed, data, cmc_fixed_alias)
    for month in calendar:
        first = month.start_time - pd.Timedelta(days=30)
        lim = month.start_time
        left = np.searchsorted(dates, first.to_datetime64(), side="left")
        right = np.searchsorted(dates, lim.to_datetime64(), side="left")
        history = data.iloc[left:right]
        results = month_roster(
            month, history, overrides, fixed_roster, args.volume_floors,
            args.min_volume_days, cmc_fixed_alias, args.provider == "cmc",
        )
        for selections, counts, review in results:
            all_selections.append(selections)
            all_counts.append(counts)
            review_candidates.append(review)
    rosters = pd.concat(all_selections, ignore_index=True)
    columns = [
        "month", "method", "lagged_median_volume_floor_usd", "member_rank", "slug",
        "fixed_key", "economic_lineage", "ranking_date", "source_timestamp_utc",
        "member_source", "member_input_tier", "market_cap", "median_volume_30d", "positive_volume_days_30d",
        "pre_screen_rank",
    ]
    review = pd.concat(review_candidates, ignore_index=True)
    review = review.drop_duplicates(["month", "slug"])
    return rosters[columns], pd.DataFrame(all_counts), review, fixed_roster


def daily_components(data, rosters, counts, args):
    held_ids = rosters.slug.unique()
    panel = data.loc[data.slug.isin(held_ids)].copy()
    panel["slug"] = panel.slug.astype(str)
    panel = panel.sort_values(["slug", "date"])
    panel["valid_price"] = panel.price.where(panel.total_volume.gt(0))
    by_coin = panel.groupby("slug", sort=False, observed=True)
    gap = (panel.date - by_coin.date.shift()).dt.days
    panel["ret"] = (panel.valid_price / by_coin.valid_price.shift() - 1).where(gap.eq(1))
    panel["previous_cap"] = by_coin.market_cap.shift().where(gap.eq(1))
    # Use full observed pre-entry price history, including genuine pre-delisting marks.
    peak = by_coin.valid_price.cummax()
    panel["drawdown"] = panel.valid_price / peak - 1
    comparable_source = "source" if args.provider == "coingecko" else "input_tier"
    panel["source_changed"] = panel[comparable_source].ne(by_coin[comparable_source].shift()) & gap.eq(1)
    panel["month"] = panel.date.dt.to_period("M").dt.start_time
    eligible = panel.loc[
        panel.date.ge(args.start) & panel.ret.notna(),
        ["slug", "date", "month", "ret", "previous_cap", "market_cap", "drawdown", "source_changed"],
    ].copy()
    sampled = eligible.merge(
        rosters[["slug", "month", "method", "lagged_median_volume_floor_usd"]],
        on=["slug", "month"], how="inner", validate="many_to_many",
    )
    sampled["down"] = sampled.ret.lt(0)
    sampled["crash10"] = sampled.ret.le(-0.10)
    sampled["drawdown20"] = sampled.drawdown.le(-0.20)
    sampled["abs_ret"] = sampled.ret.abs()
    matched_cap = sampled.market_cap.notna() & sampled.previous_cap.notna()
    sampled["cur_cap_matched"] = sampled.market_cap.where(matched_cap)
    sampled["prev_cap_matched"] = sampled.previous_cap.where(matched_cap)
    keys = ["method", "lagged_median_volume_floor_usd", "date"]
    values = sampled.groupby(keys, observed=True).agg(
        n_returns=("ret", "size"),
        n_cap_pairs=("cur_cap_matched", "count"),
        n_changed_source=("source_changed", "sum"),
        down_share=("down", "mean"),
        crash_share_10=("crash10", "mean"),
        drawdown20_share=("drawdown20", "mean"),
        median_abs_return=("abs_ret", "median"),
        matched_market_cap=("cur_cap_matched", "sum"),
        matched_previous_market_cap=("prev_cap_matched", "sum"),
    )
    cap_ratio = values.matched_market_cap / values.matched_previous_market_cap
    values["market_cap_shrink"] = (1 - cap_ratio).clip(lower=0)
    days = pd.date_range(args.start, args.end)
    index = pd.MultiIndex.from_product(
        [METHODS, args.volume_floors, days], names=keys,
    )
    values = values.reindex(index).reset_index()
    values["month"] = values.date.dt.to_period("M").dt.start_time
    roster_count = rosters.groupby(
        ["method", "lagged_median_volume_floor_usd", "month"], observed=True,
    ).slug.size().rename("n_members")
    values = values.join(roster_count, on=["method", "lagged_median_volume_floor_usd", "month"])
    rank_counts = counts.set_index(["month", "lagged_median_volume_floor_usd"])
    values = values.join(
        rank_counts[["candidate_cap_price_known_by_cutoff_n", "eligible_distinct_n"]],
        on=["month", "lagged_median_volume_floor_usd"],
    )
    count_columns = ["n_returns", "n_cap_pairs", "n_changed_source", "n_members"]
    values[count_columns] = values[count_columns].fillna(0).astype(int)
    values["n_eligible_ratio"] = values.n_returns.div(values.n_members.where(values.n_members.gt(0)))
    values["cap_pair_ratio"] = values.n_cap_pairs.div(values.n_members.where(values.n_members.gt(0)))
    enough = values.n_returns.ge(args.min_daily_n) & values.n_cap_pairs.ge(args.min_daily_n)
    is_fixed = values.method.eq("fixed100_clean")
    enough &= is_fixed | values.n_eligible_ratio.ge(args.min_daily_fraction)
    enough &= is_fixed | values.cap_pair_ratio.ge(args.min_daily_fraction)
    values["pressure_valid"] = enough
    return values


def pressure_scores(values, original_market, args):
    archived = pd.read_csv(
        original_market / "daily_market_breadth_index.csv", parse_dates=["date"],
    )
    historical = archived.loc[:, COMPONENTS]
    legacy_parameters = historical.agg(["mean", "std"])
    calculated = ((historical - legacy_parameters.loc["mean"]) / legacy_parameters.loc["std"]).mean(axis=1)
    exact = float((calculated - archived.market_stress_index).abs().max())
    if exact > 1e-10:
        raise ValueError(f"Failed to reproduce archived daily index, maximal difference {exact}")
    base = values.loc[
        values.method.eq("dynamic_top100")
        & values.lagged_median_volume_floor_usd.eq(args.volume_floors[0])
        & values.date.between(args.scale_start, args.scale_end)
        & values.pressure_valid,
        COMPONENTS,
    ]
    if args.reference_file:
        reference = pd.read_csv(args.reference_file, parse_dates=["start", "end"])
        reference = reference.loc[reference.scaler.eq("reference")].set_index("component")
        primary_parameters = reference.loc[:, ["mean", "std"]].T
        primary_parameters = primary_parameters.loc[:, list(COMPONENTS)]
        reference_start = reference.start.iloc[0]
        reference_end = reference.end.iloc[0]
        reference_n = int(reference.n_base_days.iloc[0])
    else:
        if len(base) < 30:
            raise ValueError(f"Only {len(base)} usable primary standardization days")
        primary_parameters = base.agg(["mean", "std"])
        reference_start = args.scale_start
        reference_end = args.scale_end
        reference_n = len(base)
    if primary_parameters.loc["std"].le(0).any():
        raise ValueError("Zero variation in an index component in reference period")
    parameters = []
    for tag, moments, period_start, period_end, n in [
        ("reference", primary_parameters, reference_start, reference_end, reference_n),
        ("archived", legacy_parameters, archived.date.min(), archived.date.max(), len(archived)),
    ]:
        z = (values.loc[:, COMPONENTS] - moments.loc["mean"]) / moments.loc["std"]
        values["pressure_" + tag] = z.mean(axis=1, skipna=False).where(values.pressure_valid)
        each = moments.T.reset_index(names="component")
        each["scaler"] = tag
        each["start"] = period_start
        each["end"] = period_end
        each["n_base_days"] = n
        parameters.append(each)
    archive_reference = (
        (historical - primary_parameters.loc["mean"]) / primary_parameters.loc["std"]
    ).mean(axis=1, skipna=True)
    archived["pressure_reference"] = archive_reference
    return values, archived, pd.concat(parameters, ignore_index=True), exact


def paper_join(windows_file, values, archived):
    windows = pd.read_csv(windows_file, parse_dates=["date"])
    windows = windows.loc[windows.date.le(OLD_END)].copy()
    windows = windows.loc[windows.market_stress_index.notna() & windows.stablecoin_stress_z.notna()]
    actual_counts = windows.category.value_counts().reindex(CATEGORIES)
    if actual_counts.tolist() != [540, 56, 62, 10]:
        raise ValueError(f"Unexpected originally paired group counts: {actual_counts.to_dict()}")
    windows = windows.merge(
        archived[["date", "market_stress_index", "pressure_reference", "n_assets"]].rename(
            columns={
                "market_stress_index": "archive_check", "pressure_reference": "legacy_reference",
                "n_assets": "legacy_n_assets",
            },
        ),
        on="date", how="left", validate="one_to_one",
    )
    max_error = (windows.archive_check - windows.market_stress_index).abs().max()
    if not np.isfinite(max_error) or max_error > 1e-10:
        raise ValueError(f"Legacy daily and paper values disagree: {max_error}")
    windows = windows.drop(columns="archive_check")
    paper_cols = [
        "date", "category", "market_stress_index", "legacy_reference", "legacy_n_assets",
        "stablecoin_stress_z", "btc_future_min_drawdown30", "eth_future_min_drawdown30",
    ]
    fields = [
        "date", "n_members", "n_returns", "n_cap_pairs", "pressure_archived", "pressure_reference",
    ]
    for (volume, method), frame in values.groupby(
        ["lagged_median_volume_floor_usd", "method"], observed=True,
    ):
        suffix = f"{method}_{int(volume)}"
        selected = frame[fields].rename(
            columns={field: f"{field}_{suffix}" for field in fields if field != "date"},
        )
        windows = windows.merge(selected, on="date", how="left", validate="one_to_one")
        paper_cols.extend(column for column in selected if column != "date")
    return windows[paper_cols], float(max_error)


def cluster_estimates(table, series, base, cluster_days):
    table = table[["date", "category", series, base]].dropna()
    # Use calendar blocks so bursts a few days apart stay together when in the same block.
    # Repeat at 14 days to expose the dependence on block length.
    if table.empty:
        return []
    # Duplicate names would make pandas select a two-column value in rows.
    table = table.iloc[:, :4].set_axis(["date", "category", "target", "old"], axis=1)
    first = pd.Timestamp("2020-09-01")
    table["cluster"] = ((table.date - first).dt.days // cluster_days).astype(int)
    cluster_totals = table.groupby(["cluster", "category"]).agg(
        counts=("target", "size"),
        target_total=("target", "sum"),
        old_total=("old", "sum"),
    )
    idx = pd.MultiIndex.from_product([sorted(table.cluster.unique()), CATEGORIES])
    cluster_totals = cluster_totals.reindex(idx, fill_value=0)
    counts, target, old = (
        cluster_totals[col].to_numpy().reshape(-1, len(CATEGORIES))
        for col in ["counts", "target_total", "old_total"]
    )
    generator = np.random.default_rng(20261218 + cluster_days)
    trial_count = 4999
    b = len(counts)
    weights = generator.multinomial(b, np.full(b, 1.0 / b), trial_count)
    draw_n = weights @ counts
    with np.errstate(invalid="ignore", divide="ignore"):
        trial_target = (weights @ target) / draw_n
        trial_old = (weights @ old) / draw_n
        means = target.sum(axis=0) / counts.sum(axis=0)
        means_old = old.sum(axis=0) / counts.sum(axis=0)
    rows = []
    for i, category in enumerate(CATEGORIES):
        diff = trial_target[:, i] - trial_target[:, 0]
        baseline_diff = trial_old[:, i] - trial_old[:, 0]
        boot = diff[np.isfinite(diff)]
        delta = (diff - baseline_diff)[np.isfinite(diff - baseline_diff)]
        lo, hi = np.quantile(boot, [0.025, 0.975]) if len(boot) else [np.nan, np.nan]
        dlo, dhi = np.quantile(delta, [0.025, 0.975]) if len(delta) else [np.nan, np.nan]
        gap = means[i] - means[0]
        base_gap = means_old[i] - means_old[0]
        rows.append({
            "category": category, "n": counts[:, i].sum(), "n_quiet": counts[:, 0].sum(),
            "clusters_with_category": int((counts[:, i] > 0).sum()), "calendar_block_days": cluster_days,
            "bootstrap_valid": len(boot), "mean": means[i], "quiet_mean": means[0],
            "minus_quiet": gap, "ci95_low": lo, "ci95_high": hi,
            "legacy_mean_paired": means_old[i], "legacy_minus_quiet_paired": base_gap,
            "change_in_gap_vs_legacy": gap - base_gap,
            "change_ci95_low": dlo, "change_ci95_high": dhi,
        })
    return rows


def compare_windows(windows, args):
    rows = []
    for scale, base in [("archived", "market_stress_index"), ("reference", "legacy_reference")]:
        for threshold in args.volume_floors:
            columns = [f"pressure_{scale}_{method}_{int(threshold)}" for method in METHODS]
            common = windows.dropna(subset=columns)
            for coverage, table in [("original_668", windows), ("common_all_methods", common)]:
                for method, field in zip(["legacy", *METHODS], [base, *columns], strict=True):
                    if coverage == "original_668" and method != "legacy":
                        coverage_name = "available_original_windows"
                    else:
                        coverage_name = coverage
                    for days in [30, 14]:
                        estimates = cluster_estimates(table, field, base, days)
                        for x in estimates:
                            x.update(
                                method=method, window_set=coverage_name, scaler=scale,
                                lagged_median_volume_floor_usd=threshold,
                            )
                            rows.append(x)
    return pd.DataFrame(rows)


def series_comparison(values, args):
    main = values.loc[values.lagged_median_volume_floor_usd.eq(args.volume_floors[0])]
    wide = main.pivot(index="date", columns="method", values="pressure_reference")
    rows = []
    intervals = [
        ("pre_paper_cutoff", "2020-09-06", "2026-02-28"),
        ("post_paper_cutoff", "2026-03-01", "2026-11-30"),
        ("november_2026", "2026-11-01", "2026-11-30"),
        ("december_2026", "2026-12-01", "2026-12-17"),
    ]
    for label, first, last in intervals:
        for i, method in enumerate(METHODS):
            for other in METHODS[:i]:
                sample = wide.loc[first:last, [method, other]].dropna()
                n = len(sample)
                if n < 2:
                    continue
                high_a = sample[method].nlargest(int(np.ceil(0.10 * n))).index
                high_b = sample[other].nlargest(int(np.ceil(0.10 * n))).index
                rows.append({
                    "period": label, "series_a": method, "series_b": other,
                    "n_common_days": n, "pearson_r": sample[method].corr(sample[other]),
                    "n_highest_days_each": len(high_a), "n_highest_days_overlap": len(high_a.intersection(high_b)),
                })
    return pd.DataFrame(rows)


def parse_args():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--daily", type=Path, required=True)
    parser.add_argument("--overrides", type=Path, default=None)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--original-market", type=Path, required=True)
    parser.add_argument("--windows", type=Path)
    parser.add_argument("--membership-only", action="store_true", help="Export monthly baskets for the R index calculation.")
    parser.add_argument("--provider", choices=["coingecko", "cmc"], default="coingecko")
    parser.add_argument("--volume-floors", nargs="+", type=float, default=[1_000_000, 5_000_000])
    parser.add_argument("--min-volume-days", type=int, default=20)
    parser.add_argument("--min-daily-fraction", type=float, default=0.60)
    parser.add_argument("--min-daily-n", type=int, default=20)
    parser.add_argument("--start", type=pd.Timestamp)
    parser.add_argument("--end", type=pd.Timestamp, default=pd.Timestamp("2026-12-17"))
    parser.add_argument("--reference-file", type=Path)
    parser.add_argument("--scale-start", type=pd.Timestamp, default=pd.Timestamp("2018-01-01"))
    parser.add_argument("--scale-end", type=pd.Timestamp, default=pd.Timestamp("2019-12-31"))
    args = parser.parse_args()
    if args.start is None:
        args.start = pd.Timestamp("2025-08-01" if args.provider == "cmc" else "2018-01-01")
    return args


def main():
    args = parse_args()
    if not args.membership_only and args.windows is None:
        raise SystemExit("--windows is required for the archived comparison mode.")
    args.out.mkdir(parents=True, exist_ok=True)
    fixed = read_fixed(args.original_market)
    print(f"Reading {args.daily}", flush=True)
    data = read_market(args.daily, args.end, args.provider == "cmc")
    override = read_overrides(args.overrides if args.provider == "coingecko" else None, args.end)
    print(f"Read {len(data):,} market rows; using {len(override):,} rank supplements", flush=True)
    rosters, counts, review, frozen_roster = select_rosters(data, override, fixed, args)
    print(f"Selected {len(rosters):,} member-month-method rows", flush=True)
    review_key = [
        "month", "slug", "pre_screen_rank", "market_cap", "exclusion", "economic_lineage",
        "median_volume_30d", "positive_volume_days_30d", "passes_asset_and_liquidity",
        "member_source", "source_timestamp_utc",
    ]
    review[review_key].to_csv(args.out / "monthly_asset_screen_review.csv.gz", index=False)
    rosters.to_csv(args.out / "monthly_membership.csv.gz", index=False)
    counts.to_csv(args.out / "monthly_candidate_counts.csv", index=False)
    fixed = fixed.merge(
        frozen_roster[["fixed_key", "slug", "economic_lineage"]].rename(
            columns={"slug": "matched_provider_slug"},
        ), left_on="slug", right_on="fixed_key", how="left", validate="one_to_one",
    )
    fixed.to_csv(args.out / "original_fixed_membership_screen.csv", index=False)
    if args.membership_only:
        return
    values = daily_components(data, rosters, counts, args)
    values, archive, parameters, archive_error = pressure_scores(values, args.original_market, args)
    windows, archived_joint_error = paper_join(args.windows, values, archive)
    comparison = compare_windows(windows, args)
    values.to_csv(args.out / "daily_market_pressure.csv", index=False)
    windows.to_csv(args.out / "original_668_windows.csv", index=False)
    comparison.to_csv(args.out / "paper_regime_pressure_comparison.csv", index=False)
    parameters.to_csv(args.out / "standardization_reference.csv", index=False)
    series_comparison(values, args).to_csv(args.out / "daily_series_agreement.csv", index=False)
    audit = {
        **{k: str(v) if isinstance(v, (Path, pd.Timestamp)) else v for k, v in vars(args).items()},
        "normalized_input_rows": len(data), "input_unique_ids": int(data.slug.nunique()),
        "input_min_date": str(data.date.min()), "input_max_date": str(data.date.max()),
        "input_tier_rows": data.input_tier.value_counts(dropna=False).to_dict(),
        "within_month_missingness_minimum_fraction": args.min_daily_fraction,
        "fixed_pre_filter_n": len(fixed), "fixed_clean_frozen_n": len(frozen_roster),
        "legacy_reproduction_max_abs_error": archive_error,
        "legacy_regime_max_abs_error": archived_joint_error,
    }
    (args.out / "market_index_run.json").write_text(json.dumps(audit, indent=2, default=str) + "\n")
    print(f"Wrote pressure index through {args.end.date()} with {len(windows)} paper windows", flush=True)


if __name__ == "__main__":
    main()
