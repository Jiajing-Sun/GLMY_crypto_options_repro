args=commandArgs(TRUE);asset=args[1];tag=paste0(tolower(asset),"_validated")
root=getwd();setwd('topology');Sys.setenv(DERIBIT_ANALYSIS_ROOT=getwd(),GLMY_END_DATE="2026-12-17")
source("00_config.R");glmy_load_config(getwd());source("R/common.R")
library(data.table);setDTthreads(1)
source("R/build_signed_persistent_extensions.R")
source("../topology_fast/solver.R")
config=override_config_from_args(make_default_config(),list(data_dir=file.path(root,'option_sources',asset),underlier=asset,run_tag=tag,topology_workers="4",use_binance="false"))
initialize_analysis(config,reset_status_log=FALSE)
if(args[2]=="signed"){
 config$max_path_dim=2L
 run_signed_persistent_extensions(config,lookback=6L,min_prop=.6,workers=as.integer(Sys.getenv("GLMY_WORKERS", "4")),summary_only=FALSE)
}else{
 source('R/build_benchmark_null_evidence.R')
 source('R/fast_benchmark.R')
 source('../topology_fast/solver.R');source('../topology_fast/lag.R')
 source('../spot.R')
 bun=readRDS(config$analysis_bundle_path)
 bun$market_daily=asset_prices(asset)
 if (args[2] == 'metrics') {
  metrics=compute_benchmark_metrics(bun,config,workers=2)
  higher <- fread(file.path(config$output_dir, "higher_order_joint_beta2_summary.csv"))
  ids <- match(as.Date(metrics$date), as.Date(higher$date))
  stopifnot(!anyNA(ids), !anyDuplicated(higher$date))
  metrics[, `:=`(iv_beta2_tfi = higher$iv_spillover[ids], flow_beta2_tfi = higher$flow_pressure[ids],
                 joint_beta2_score = higher$joint_beta2_score[ids])]
  fwrite(metrics,file.path(config$output_dir,'benchmark_metrics.csv'))
  # Confirm in-memory and on-disk rankings agree, including tied graph metrics.
  ev=evaluate_benchmarks(metrics)
  reloaded <- evaluate_benchmarks(fread(file.path(config$output_dir, "benchmark_metrics.csv")))
  ids <- match(ev$metric, reloaded$metric)
  stopifnot(!anyNA(ids),
            isTRUE(all.equal(ev$auc_severe_drawdown, reloaded$auc_severe_drawdown[ids], tolerance=1e-12)),
            isTRUE(all.equal(ev$auc_high_rv14, reloaded$auc_high_rv14[ids], tolerance=1e-12)))
  fwrite(ev,file.path(config$output_dir,'benchmark_dominance_table.csv'))
  plot_benchmark_rankings(ev,config)

 } else stop('Choose signed or metrics. Run peaks.R for the paper’s randomization analysis.')
}
