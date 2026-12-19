# GLMY path homology in cryptocurrency options markets

Code for *GLMY Path Homology Reveals Structural Reorganization in Cryptocurrency Options Markets*. This release reproduces the analysis through 17 December 2026 UTC. The 45-day rolling networks advance every three days. The final network date is 16 December 2026.

R estimates the BTC and ETH networks, path homology, signed and recurrent-edge diagnostics, benchmarks, randomization tests, regressions, regime contrasts, and the shared-core analysis. The R movie renderer produces all five companion MP4s. The path-homology routines use C++ through Rcpp. Python helpers reproduce vendor-file normalization, monthly eligibility screening and some published figure layouts. The repository contains source code and documentation.

## Obtain the input data

Keep the inputs in a local directory outside the repository. Use authorized source files and retain provider IDs, UTC cutoffs, and historical observations before delisting. Current coin lists and historical market lists are different populations.

| Input in the local directory | How to obtain or prepare it |
| --- | --- |
| `trades/BTC/` and `trades/ETH/` | Authorized monthly inverse-option transaction CSV exports from the Blockchain Research Center Data Platform, supplemented with the [Deribit historical trade archive](https://statics.deribit.com/files/DeribitInstitutionalSetupGuide.pdf#page=32). Use BTC and ETH inverse options, `get_last_trades_by_currency_and_time`, and UTC millisecond boundaries. Reconcile overlapping trade IDs before aggregation. See `tools/fetch_deribit.py --help` for the public-history downloader. |
| `daily/BTC_daily.csv.gz` and `daily/ETH_daily.csv.gz` | Optional replacements for the trade exports. Use the corresponding day-by-option-bucket output from the R `aggregate` stage. Each day and bucket must have a unique key. |
| `binance_official_spot_daily.csv` | Build the BTCUSDT and ETHUSDT UTC spot panel from [Binance Public Data](https://data.binance.vision/) or [Binance spot klines](https://developers.binance.com/docs/binance-spot-api-docs/rest-api/market-data-endpoints). Include `symbol,date,close` and retain the 1 January 2020 to 17 December 2026 calendar. |
| `binance_official_funding_daily.csv` | Use the dated BTCUSDT and ETHUSDT histories from [Binance funding-rate history](https://developers.binance.com/docs/derivatives/usds-margined-futures/market-data/rest-api/Get-Funding-Rate-History) for the external-series coverage check. Include the fields `symbol,date,funding_mean` for both markets on every window date. |
| `stablecoin_daily.csv` or `stablecoin_components.csv` | Use source Ethereum records for [Uniswap](https://docs.uniswap.org/), [Curve](https://docs.curve.finance/) and [Aave](https://aave.com/docs). Supply the validated daily `stablecoin_stress_z` with `date`, or provide `date,uniswap_depeg_bps,curve_imbalance,aave_liquidation_usd` to compute the index. The components are mean absolute Uniswap depeg over observed pool-hours, peak Curve reserve imbalance, and daily USD Aave liquidations. Enter zero for Aave only on covered days. Joint coverage starts 1 January 2022. |
| `coingecko_pressure.csv` and `coinmarketcap_pressure.csv` | Either supply your calibrated daily pressure series with `date,method,lagged_median_volume_floor_usd,pressure_reference`, or build those series via the market preparation described below. Both use aligned daily USD histories. |
| `event_dictionary.csv` | Enter the historical dates and English labels from SI Appendix S9. Columns are `event_id,event_date,label`. Use keys E007 for the futures ETF, E017 for early FTX pressure, E022 for spot ETF approval, and E024 for post-ETF repricing. The script selects E027 from the synchronized windows. |

### Market baskets

Use the archived [CoinGecko historical data](https://docs.coingecko.com/reference/coins-id-market-chart-range) and [CoinMarketCap historical snapshots](https://coinmarketcap.com/historical/). The quote builders expect aligned daily files `coingecko_quotes.csv.gz` and `cmc_quotes.csv.gz`. They use `slug,date,price,market_cap,total_volume,source,source_timestamp_utc,input_tier`, plus `exclusion_reason,quality_flags,asset_id` for CoinMarketCap. A CoinGecko month-end hourly supplement can be supplied as `coingecko_month_end_overrides.csv.gz`.

Supply `historical_market/core_universe_top100.csv` for the original fixed roster and `market_reference.csv` for the frozen 2018–2019 component means and standard deviations. Both providers use the same reference scaling. The R stage calculates daily pressure from eligible membership and historical quotes. The Python audit tool retains an optional comparison with the earlier breadth series and option window file. The code ranks eligible assets by prior month-end market capitalization, requires recent volume, filters wrapped assets and repeated exposure, and compares the dynamic top 50, dynamic top 100 and the 88 eligible assets in the fixed basket. See `python3 tools/market_index.py --help` for the complete input arguments. Provider revisions or a differently defined archive can change the reproduced figures.

## Run the analysis

Use R, a C++ compiler supported by Rcpp, FFmpeg with `libx264`, and Python 3 for the vendor and figure utilities. Recommended R packages:

~~~r
install.packages(c("data.table", "stringi", "ggplot2", "patchwork", "igraph",
                   "ggraph", "tidygraph", "scales", "Rcpp", "Matrix", "sandwich",
                   "jsonlite", "R.utils", "ggrepel", "ragg"))
~~~

The Python tools use pandas, NumPy, matplotlib, and openpyxl. Use an isolated Python environment. If needed, set `GLMY_PYTHON` to its Python executable.

~~~sh
Rscript run.R check /path/to/inputs /path/to/glmy-work
Rscript run.R all /path/to/inputs /path/to/glmy-work 4
~~~

Select an individual stage to run stages separately:

~~~text
aggregate -> core -> regimes
market
signed -> benchmarks -> nulls
bridge -> events -> tables -> sensitivity -> figures
movie-inputs -> movies
~~~

`run.R --help` lists the stage names. In the complete workflow, `market` and `regimes` precede the empirical tables and `signed` precedes the event diagnostics and animation inputs. The scripts write tables under `WORK/tables/`, paper figures under `WORK/paper/figures/`, SI figures under `WORK/supplement/figures/`, and MP4s under `WORK/movies/rendered/`. Work directories are separate from the repository. Use a fresh work directory when changing the data snapshot. The 4,999-replicate randomization tests and full video rendering can take considerably longer than the basic tables.

### Randomization tests

Run `Rscript run.R nulls INPUT WORK 12` after `core`. The last argument sets the maximum number of concurrent workers. The two market bundles remain in memory. For Table S7, the 278 dates are every third window on the three-day grid. The maximum in each observed or randomized series is taken on this grid. The three designs permute ten-day blocks separately for each node, permute node labels within dates, or rewire directed edges separately at each threshold while preserving both degrees.

For each market and design, the code generates 4,999 replicates. With market index 0 for BTC and 1 for ETH, design index 1 to 3 in the order above and replicate index 1 to 4,999, the seed is `20260406 + 10000 * (3 * market + design) + replicate`. The search and RNG are independent of worker order. To resume an interrupted analysis, run the same command against the same work directory. Completed batches are checked against the inputs and source files. A different data or code snapshot requires a fresh work directory.

The upper-tail p-value counts ties as exceedances and adds one to the numerator and denominator. The family of 36 tests spans both markets, the three designs and all six statistics. `WORK/tables/peak_randomization.csv` reports counts, raw p-values, Holm-adjusted p-values for family-wise error control and Benjamini–Hochberg adjusted values for exploratory comparison. Per-market maxima, dates and seeds are in `WORK/topology/outputs/{btc,eth}_validated/same_grid/`. To draw Fig. S1 alone, run `python3 tools/plot_peaks.py` from WORK after the null tests.

The Diebold–Yilmaz benchmark uses the transpose of the row-regression coefficient matrix for column-vector responses. Backbone density uses a pooled correlation cutoff. Forman curvature uses a fixed number of pairs per window. The two forward outcomes require 30 and 14 complete days, respectively.

The gold points in Movies S1–S4 require both family indices to reach their own top deciles. Movie S5 shows the sum of the two standardized family indices for each asset. The regime labels use the top decile of this sum. The table `circular_overlap.csv` counts simultaneous exceedances at every circular offset of the ETH series.

The R block bootstrap uses 4,999 draws. NumPy supplies the original multinomial resampling counts with seed 20261218 plus the block length in days. The first CoinMarketCap comparison month is August 2025, after a complete 30-day volume lookback. The R code calculates all group differences and percentile intervals.

## File guide

| File | Purpose |
| --- | --- |
| `run.R` | Checks dependencies and dispatches the R analysis and auxiliary utilities. |
| `R/config.R` | Sets the study end date and resolves optional local configuration. |
| `R/repo_paths.R` | Resolves the analysis workspace. |
| `R/common.R`, `R/common_clean.R` | Shared configuration, data checks, numerical and plot utilities. |
| `R/runner_bootstrap.R` | Initializes the local context for figure and sensitivity scripts. |
| `R/run_full_pipeline.R` | Runs the transaction aggregation stage and its original file checks. |
| `R/parse_deribit_trades.R` | Recognizes instrument strings and structured historical trade exports. |
| `R/stream_deribit_daily.R` | Streams monthly option transactions into UTC daily bucket totals. |
| `R/stream_binance_daily.R` | Provides Binance readers for the analysis helpers. |
| `R/pathhomology_clean.R` | Implements the baseline directed path-homology utilities. |
| `R/build_topology_monitoring.R` | Selects option buckets, fits rolling directed networks and integrates the Betti curves. |
| `R/run_validated_analysis.R` | Runs the BTC and ETH baseline calculation with the validated rank routine. |
| `R/solver.R`, `R/lag.R` | Bind the rank and fast lag-one routines to the R workflow. |
| `src/betti01.cpp`, `src/betti012.cpp` | Compute path-homology Betti numbers over directed edge thresholds. |
| `src/granger.cpp` | Calculates lag-one partial F-test weights and coefficient signs. |
| `R/extended.R` | Dispatches benchmark calculations and sign and persistence extensions. |
| `R/build_signed_persistent_extensions.R` | Calculates positive, negative and recurrent-edge topology and beta-2 summaries. |
| `R/build_benchmark_null_evidence.R`, `R/fast_benchmark.R` | Calculate structural benchmarks and support the randomization models. |
| `R/peaks.R` | Finds peaks on 278 common dates, runs all 29,994 randomizations and adjusts 36 p-values with Holm and Benjamini–Hochberg. |
| `R/density.R` | Calculates network density at fixed pooled correlation thresholds. |
| `R/spot.R` | Aligns Binance spot prices and daily returns and drawdowns to UTC dates. |
| `R/stablecoin_index.R` | Standardizes and combines locally prepared chain components. |
| `R/market_pressure.R` | Calculates daily breadth, matched capitalization contraction and reference-standardized pressure in R. |
| `R/paper_results.R` | Produces the aligned regime table, market-pressure comparisons, block intervals, AUCs, coverage tables and nine HAC regressions. |
| `R/s4_final.R` | Re-estimates the window, threshold, bucket-count and lag variants in SI S4. |
| `R/check_sensitivity.R` | Reports the effect sizes and sign agreement on the aligned grids. |
| `R/build_two_asset_system_extension.R`, `R/summarize_btc_eth_system_results.R` | Define the shared-core panel and cross-market diagnostic helpers. |
| `R/refresh_two_asset_figures.R` | Defines the shared-core visualization styles. |
| `R/build_bridge_cycles.R` | Estimates mixed-asset cycles and directional bridges and writes the joint movie inputs. |
| `R/anatomy.R` | Calculates event-window Betti numbers, route overlap and edge-count diagnostics. |
| `R/final_build_event_anatomy_figure.R`, `R/final_build_si_event_backbone_figures.R` | Render the paper and supplementary network snapshots. |
| `R/make_movie_inputs.R` | Extracts the local fitted network payloads and dates for all five movies. |
| `R/render_movies.R`, `R/movie_plot_helpers.R` | Render the network panels, timelines and MP4s. |
| `R/movie_check_requirements.R` | Checks the rendering dependencies. |
| `tools/run_movies.sh`, `tools/verify_movies.py` | Run the R renderer in parallel and compare encoded frames against local manifests. |
| `tools/block_counts.py` | Generates reproducible calendar-block resampling counts for the R estimation stage. |
| `tools/fetch_deribit.py` | Retrieves public trade history for the requested dates and currencies. |
| `tools/fetch_cmc_snapshots.py`, `tools/calibrate_cmc_snapshots.py` | Obtain and normalize CoinMarketCap snapshots and their asset identifiers. |
| `tools/extend_cmc_panel.py`, `tools/validate_cmc_dates.py` | Extend the calibrated panel and audit its UTC date convention against Binance. |
| `tools/extend_coingecko.py` | Aligns later API observations and the user-supplied monthly workbook with the prior snapshot. |
| `tools/asset_rules.py`, `tools/market_index.py` | Define economic-asset eligibility and build the monthly membership files used by the R index. |
| `tools/draw.py`, `tools/plot_peaks.py` | Render publication figures from local topology and outcome tables. |
| `.gitignore`, `LICENSE` | Keep data and generated outputs private and specify terms for the code. |

## Data use

The license applies to the code. Access to and use of transaction records and provider data remain subject to the terms of the respective providers. The author list and study claims are specified in the manuscript.
