#!/usr/bin/env Rscript
# Run the GLMY analysis in a writable local directory outside the code tree.
args <- commandArgs(trailingOnly = TRUE)
stages <- c("check", "aggregate", "core", "regimes", "market", "signed", "benchmarks",
            "nulls", "bridge", "events", "tables", "sensitivity", "figures", "movie-inputs", "movies", "all")
usage <- paste("Usage: Rscript run.R STAGE INPUT_DIRECTORY WORK_DIRECTORY [WORKERS]",
               "Stages:", paste(stages, collapse = ", "), sep = "\n")
if (!length(args) || args[1] %in% c("-h", "--help")) { cat(usage, "\n"); quit(save = "no") }
if (!length(args) %in% 3:4 || !args[1] %in% stages) stop(usage, call. = FALSE)
stage <- args[1]
source_file <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])
repo <- dirname(normalizePath(gsub("~+~", " ", source_file, fixed = TRUE), mustWork = TRUE))
inputs <- normalizePath(args[2], mustWork = TRUE)
dir.create(args[3], recursive = TRUE, showWarnings = FALSE)
work <- normalizePath(args[3], mustWork = TRUE)
if (work == repo || startsWith(paste0(work, "/"), paste0(repo, "/"))) {
  stop("Choose a work directory outside the public code tree.", call. = FALSE)
}
if (work == inputs) stop("Use separate input and work directories.", call. = FALSE)
workers <- if (length(args) == 4L) as.integer(args[4L]) else 4L
if (is.na(workers) || workers < 1L) stop("WORKERS must be a positive integer.")
if (.Platform$OS.type == "windows") workers <- 1L
Sys.setenv(TZ = "UTC", GLMY_END_DATE = "2026-12-17", GLMY_OUTPUT_DIR = work,
           GLMY_WORKERS = workers, VECLIB_MAXIMUM_THREADS = "1", OMP_NUM_THREADS = "1",
           OPENBLAS_NUM_THREADS = "1", R_DATATABLE_NUM_THREADS = "1")
requirements <- c("data.table","stringi","ggplot2","patchwork","igraph","ggraph","tidygraph",
                  "scales","Rcpp","Matrix","sandwich","jsonlite","R.utils","ggrepel","ragg")
missing <- requirements[!vapply(requirements, requireNamespace, quietly = TRUE, FUN.VALUE = logical(1L))]
if (length(missing)) stop("Install missing R packages: ", paste(missing,collapse=", "), call. = FALSE)
if (stage == "check") {
  message("R dependencies available. FFmpeg: ", if (nzchar(Sys.which("ffmpeg"))) "available" else "needed for movies")
  quit(save = "no")
}

rscript <- file.path(R.home("bin"), "Rscript")
python <- Sys.getenv("GLMY_PYTHON", unset = "python3")
topology <- file.path(work,"topology")
for (d in c("topology/R","topology_fast","tables","paper/figures","supplement/figures",
            "movies/R","market_index/cmc","chain","binance/daily","option_sources","tools")) {
  dir.create(file.path(work,d), recursive = TRUE, showWarnings = FALSE)
}
copy <- function(file, where) {
  if (!file.exists(file)) stop("Missing source file: ", file)
  if (!file.copy(file, where, overwrite = TRUE)) stop("Cannot copy ", file, " to ", where)
}
publish <- function(dir, name, target = name) copy(file.path(repo,dir,name), file.path(work,target))
setwd(work)
# The legacy analysis paths exist only inside the generated work directory.
# The public source tree has one level of modules.
top_modules <- c("repo_paths","common","common_clean","pathhomology_clean","parse_deribit_trades",
                 "stream_deribit_daily","stream_binance_daily","runner_bootstrap","build_topology_monitoring",
                 "build_benchmark_null_evidence","fast_benchmark","build_signed_persistent_extensions",
                 "build_two_asset_system_extension","refresh_two_asset_figures","summarize_btc_eth_system_results",
                 "s4_final","final_build_event_anatomy_figure","final_build_si_event_backbone_figures")
for (n in top_modules) publish("R",paste0(n,".R"),file.path("topology","R",paste0(n,".R")))
publish("R","config.R","topology/00_config.R")
publish("R","run_full_pipeline.R","topology/run_full_pipeline.R")
writeLines("# Local analysis workspace", "topology/README.md")
writeLines('stop("Launch from the source tree with run.R.")', "topology/run_all.R")
for(n in c("solver.R","lag.R","run_validated_analysis.R")) publish("R",n,file.path("topology_fast",n))
for(n in c("betti01.cpp","betti012.cpp","granger.cpp")) publish("src",n,file.path("topology_fast",n))
for(n in c("extended","peaks","density","anatomy","spot","paper_results","check_sensitivity","stablecoin_index","market_pressure")) {
  publish("R",paste0(n,".R"))
}
for(n in c("make_movie_inputs.R","render_movies.R","build_bridge_cycles.R")) publish("R",n,file.path("movies",n))
for(n in c("plot_helpers.R","check_requirements.R")) publish("R",paste0("movie_",n),file.path("movies","R",n))
for(n in c("run_movies.sh","verify_movies.py")) publish("tools",n,file.path("movies",n))
for(n in c("market_index.py","asset_rules.py","block_counts.py","draw.py","plot_peaks.py")) publish("tools",n,file.path("tools",n))

stage_input <- function(name, target = name) {
  private <- file.path(inputs, name)
  target <- file.path(work, target)
  if (!file.exists(private)) return(invisible(FALSE))
  if (file.exists(target)) {
    if (identical(Sys.readlink(target),private) || (!dir.exists(private) && identical(unname(tools::md5sum(private)),unname(tools::md5sum(target))))) {
      return(invisible(TRUE))
    }
    stop("Local input already points to a different file: ", target)
  }
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
  if (!file.symlink(private,target)) {
    if (!file.copy(private,dirname(target),recursive=TRUE)) stop("Unable to stage local input: ", private)
    fallback <- file.path(dirname(target),basename(private))
    if (fallback != target && !file.rename(fallback,target)) stop("Unable to name the staged local input: ", target)
  }
  invisible(TRUE)
}
for (asset in c("BTC","ETH")) {
  stage_input(file.path("trades", asset), file.path("option_sources", asset))
  dir.create(file.path(work,"option_sources",asset), recursive = TRUE, showWarnings = FALSE)
  stage_input(file.path("daily", paste0(asset,"_daily.csv.gz")),
              file.path("topology","cache",tolower(asset),"daily_bucket_aggregate_dual_graphs.csv.gz"))
}
stage_input("binance_official_spot_daily.csv","binance/daily/binance_official_spot_daily.csv")
stage_input("binance_official_funding_daily.csv","binance/daily/binance_official_funding_daily.csv")
stage_input("stablecoin_daily.csv","chain/stablecoin_daily.csv")
stage_input("stablecoin_components.csv","chain/stablecoin_components.csv")
stage_input("event_dictionary.csv","tables/event_dictionary.csv")
stage_input("coingecko_pressure.csv","market_index/daily_market_pressure.csv")
stage_input("coinmarketcap_pressure.csv","market_index/cmc/daily_market_pressure.csv")

run <- function(command, arguments) {
  status <- system2(command, shQuote(arguments))
  if (!identical(status,0L)) stop("Failed: ", command, " ", paste(arguments,collapse=" "), call. = FALSE)
}
run_r <- function(script,...) run(rscript,c("--vanilla",script,...))
in_topology <- function(expression) {
  old <- getwd()
  on.exit(setwd(old))
  setwd(topology)
  Sys.setenv(DERIBIT_ANALYSIS_ROOT=topology,MANUSCRIPT_ROOT=work)
  force(expression)
}
require_file <- function(path) if (!file.exists(path)) stop("Missing local input or prior-stage result: ", path, call.=FALSE)

execute <- function(which) {
  message("GLMY stage: ", which)
  switch(which,
    aggregate = for (asset in c("BTC","ETH")) {
      daily <- file.path("topology","cache",tolower(asset),"daily_bucket_aggregate_dual_graphs.csv.gz")
      if (!file.exists(daily)) {
        trade <- file.path(work,"option_sources",asset)
        if (!length(list.files(trade, pattern="\\.csv$"))) stop("Supply ", asset, " trade CSV files or a daily bucket panel.")
        in_topology(run_r("run_full_pipeline.R", paste0("--data_dir=",trade),
                          paste0("--underlier=",asset), paste0("--run_tag=",tolower(asset)),
                          "--stage=aggregate", paste0("--file_workers=",workers),
                          "--use_binance=false"))
      }
    },
    core = run_r("topology_fast/run_validated_analysis.R", work),
    regimes = run_r("paper_results.R", "regimes"),
    market = {
      if (!file.exists("chain/stablecoin_daily.csv")) run_r("stablecoin_index.R")
      for (provider in c("coingecko","cmc")) {
        output <- if (provider=="coingecko") "market_index" else "market_index/cmc"
        if (file.exists(file.path(output,"daily_market_pressure.csv"))) next
        quotes <- file.path(inputs,paste0(provider,"_quotes.csv.gz"))
        original <- file.path(inputs,"historical_market")
        ref <- file.path(inputs,"market_reference.csv")
        for (path in c(quotes, file.path(original,"core_universe_top100.csv"), ref)) require_file(path)
        options <- c("tools/market_index.py", "--provider",provider,"--daily",quotes,
                     "--original-market",original,"--out",output,"--membership-only")
        # The daily CMC archive starts on June 7. August is the first rebalance
        # with a full 30-day lagged volume history.
        if (provider == "cmc") options <- c(options, "--start", "2025-08-01")
        overrides <- file.path(inputs,"coingecko_month_end_overrides.csv.gz")
        if (provider=="coingecko" && file.exists(overrides)) options <- c(options,"--overrides",overrides)
        run(python,options)
        run_r("market_pressure.R", quotes, file.path(output,"monthly_membership.csv.gz"), ref,
              file.path(output,"daily_market_pressure.csv"))
      }
    },
    signed = for (asset in c("BTC","ETH")) run_r("extended.R",asset,"signed"),
    benchmarks = {
      for (asset in c("BTC","ETH")) run_r("extended.R",asset,"metrics")
      run_r("density.R")
    },
    nulls = for (asset in c("BTC","ETH")) run_r("peaks.R",asset),
    bridge = run_r("movies/build_bridge_cycles.R",work,file.path(work,"movies")),
    events = {
      require_file("tables/event_dictionary.csv")
      run_r("anatomy.R")
      in_topology({
        Sys.setenv(MANUSCRIPT_ROOT=topology)
        run_r("R/final_build_event_anatomy_figure.R")
        run_r("R/final_build_si_event_backbone_figures.R")
      })
    },
    tables = run_r("paper_results.R"),
    sensitivity = {
      in_topology(run_r("R/s4_final.R"))
      run_r("check_sensitivity.R")
    },
    figures = {
      run(python,"tools/draw.py")
      run(python,"tools/plot_peaks.py")
    },
    `movie-inputs` = run_r("movies/make_movie_inputs.R",work,file.path(work,"movies","inputs")),
    movies = {
      run("bash",c("movies/run_movies.sh",file.path(work,"movies","rendered"),as.character(workers)))
      run(python,c("movies/verify_movies.py",file.path(work,"movies","rendered"),
                   "--input-dir",file.path(work,"movies","inputs"),"--decode"))
    })
}
if (stage == "all") {
  for (step in c("aggregate","core","regimes","market","signed","benchmarks","nulls","bridge",
                 "events","tables","sensitivity","figures","movie-inputs","movies")) execute(step)
} else execute(stage)
