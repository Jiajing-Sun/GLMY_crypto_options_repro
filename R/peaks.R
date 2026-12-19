# Table S7 and Fig. S1. Run both markets together to define the testing family.
library(data.table)
setDTthreads(1)
root <- getwd()
setwd("topology")
Sys.setenv(DERIBIT_ANALYSIS_ROOT = getwd(), GLMY_END_DATE = "2026-12-17")
source("00_config.R")
glmy_load_config(getwd())
source("R/common.R")
source("R/build_benchmark_null_evidence.R")
source("R/fast_benchmark.R")
source("../topology_fast/solver.R")
source("../topology_fast/lag.R")
B <- 4999L
assets <- c("BTC","ETH")
models <- c("block_shuffle","bucket_label_randomization","degree_preserving_graph")
terms <- c("iv_tfi","flow_tfi","joint_score","iv_beta2_tfi","flow_beta2_tfi","joint_beta2_score")
workers <- as.integer(Sys.getenv("GLMY_WORKERS", "4"))
if (.Platform$OS.type == "windows") workers <- 1L
stopifnot(workers > 0, B < 10000L)
RNGkind("Mersenne-Twister","Inversion","Rejection")
cfg <- lapply(assets, function(a) override_config_from_args(make_default_config(),
  list(data_dir=file.path(root,"option_sources",a), underlier=a,
       run_tag=paste0(tolower(a),"_validated"), topology_workers="1", use_binance="false")))
paths <- vapply(cfg, function(x) x$analysis_bundle_path, character(1))
bundles <- lapply(paths,readRDS)
idx <- seq.int(1L,833L,by=3L)
dates <- seq(as.Date("2020-02-15"),by="3 days",length.out=833L)
families <- c("iv_spillover","flow_pressure")
for (b in bundles) for (f in families) {
  net <- b$network_map[[f]]
  stopifnot(length(net$W_list)==833L, all(as.Date(net$network_dates)==dates),
            ncol(net$series_matrix)==18L)
}
rm(b,net)
out <- vapply(cfg, function(x) file.path(x$output_dir,"same_grid"), character(1))
for (folder in out) dir.create(folder,showWarnings=FALSE,recursive=TRUE)
# A unique seed for each (market, model, replicate), independent of scheduling.
seed_for <- function(a,t,r) cfg[[a]]$seed + (3L*(a-1L)+t)*10000L + r
seeds <- unlist(lapply(1:2, function(a) lapply(1:3, function(t) seed_for(a,t,seq_len(B)))))
stopifnot(length(seeds)==6L*B, !anyDuplicated(seeds))

peak <- function(a,t,r) {
  config <- cfg[[a]]
  b <- bundles[[a]]
  seed <- if (t==0L) config$seed else seed_for(a,t,r)
  set.seed(seed)
  series <- lapply(families,function(f) {
    n <- b$network_map[[f]]
    grid <- b$topology_map[[f]]$lambda_grid
    grid <- grid[grid >= quantile(grid,.70)]
    stopifnot(length(grid)==11L)
    if (t==0L) return(compute_tfi_series_from_weight_list(n$W_list[idx],grid,config,2L))
    if (t==3L) return(degree_preserving_tfi_null_series(n$W_list[idx],grid,config,2L))
    X <- if (t==1L) block_shuffle_series(n$series_matrix,10L) else bucket_label_randomize_series(n$series_matrix)
    compute_strong_tfi_for_series(X,n,config,grid,idx,2L)
  })
  v <- series[[1L]]
  w <- series[[2L]]
  y <- cbind(v$beta1_tfi,w$beta1_tfi,compute_joint_index(v$beta1_tfi,w$beta1_tfi),
             v$beta2_tfi,w$beta2_tfi,compute_joint_index(v$beta2_tfi,w$beta2_tfi))
  stopifnot(all(is.finite(y)), nrow(y)==278L)
  data.table(asset=assets[a],null_type=if (t==0L) "observed" else models[t],
             statistic=terms,replicate=r,seed=seed,peak=apply(y,2,max),
             date=dates[idx][apply(y,2,which.max)])
}

# Checkpoints are keyed to the frozen inputs, algorithm, R version and RNG.
checkpoint <- file.path("cache","peak_checks_B4999")
dir.create(checkpoint,recursive=TRUE,showWarnings=FALSE)
inputs <- c(paths,"../peaks.R","00_config.R","R/common.R","R/fast_benchmark.R",
            "R/build_benchmark_null_evidence.R","R/pathhomology_clean.R",
            "../topology_fast/solver.R","../topology_fast/lag.R",
            "../topology_fast/betti012.cpp","../topology_fast/granger.cpp")
signature <- list(md5=unname(tools::md5sum(inputs)),rng=RNGkind(),version=R.version.string,
                  seeds=range(seeds),count=B)
stopifnot(!anyNA(signature$md5))
write_atomic <- function(x,file) {
  tmp <- tempfile(tmpdir=dirname(file))
  saveRDS(x,tmp,compress=FALSE)
  if (!file.rename(tmp,file)) stop("Could not publish checkpoint ",file)
}
manifest <- file.path(checkpoint,"manifest.rds")
if (file.exists(manifest)) {
  if (!identical(readRDS(manifest),signature)) stop("Checkpoint mismatch. Use a fresh work directory.")
} else write_atomic(signature,manifest)
message(format(Sys.time())," starting ",6L*B," simulations on ",workers," workers")
observed <- rbindlist(lapply(1:2,function(a) peak(a,0L,0L)))
for (a in 1:2) fwrite(observed[asset==assets[a],.(statistic,replicate,peak,date)],file.path(out[a],"observed.csv"))
# Each task covers all three nulls for one market and one replicate.
one_task <- function(j) {
  a <- (j-1L) %% 2L + 1L
  r <- (j+1L) %/% 2L
  rbindlist(lapply(1:3, function(t) peak(a,t,r)))
}
check_chunk <- function(x,jobs) {
  stopifnot(is.data.table(x), nrow(x)==18L*length(jobs),all(is.finite(x$peak)),
            all(x$date %in% dates[idx]),all(x$statistic %in% terms),
            !anyDuplicated(x,by=c("asset","null_type","statistic","replicate")))
  a <- match(x$asset,assets)
  t <- match(x$null_type,models)
  stopifnot(!anyNA(a), !anyNA(t),all((2L*(x$replicate-1L)+a) %in% jobs),
            all(x$seed==cfg[[1]]$seed + (3L*(a-1L)+t)*10000L+x$replicate))
}
jobs <- seq_len(2L*B)
chunks <- split(jobs, (jobs-1L) %/% 60L)
parts <- character(length(chunks))
for (i in seq_along(chunks)) {
  ids <- chunks[[i]]
  dest <- file.path(checkpoint,sprintf("batch_%04d.rds",i))
  parts[i] <- dest
  if (file.exists(dest)) {
    x <- as.data.table(readRDS(dest))
    check_chunk(x,ids)
    next
  }
  ans <- parallel::mclapply(ids,one_task,mc.cores=workers,mc.preschedule=FALSE,mc.set.seed=FALSE)
  if (!all(vapply(ans,is.data.table,logical(1L)))) stop("Failed job in batch ",i)
  x <- rbindlist(ans)
  check_chunk(x,ids)
  write_atomic(x,dest)
  message(format(Sys.time())," completed ",3L*max(ids),"/",6L*B)
}
pool <- rbindlist(lapply(parts,readRDS))
check_chunk(pool,jobs)
stopifnot(uniqueN(pool$seed)==6L*B)
comparison <- merge(pool,observed[,.(asset,statistic,observed_peak=peak,observed_date=date)],
                    by=c("asset","statistic"))
# Compare unrounded values. Treat a tie as an exceedance.
results <- comparison[,.(replicates=.N,at_or_above=sum(peak>=observed_peak),
  null_mean_peak=mean(peak), null_q95_peak=as.numeric(quantile(peak,.95)),
  null_sd_peak=sd(peak),observed_peak=observed_peak[1],observed_date=observed_date[1]),
  by=.(asset,null_type,statistic)]
stopifnot(nrow(results)==36L,all(results$replicates==B))
results[, p_value_peak := (1+at_or_above)/(B+1)]
results[, p_holm := p.adjust(p_value_peak,method="holm",n=36L)]
results[, p_bh := p.adjust(p_value_peak,method="BH",n=36L)]
for (a in 1:2) {
  for (ty in models) {
    data <- pool[asset==assets[a] & null_type==ty,.(statistic,replicate,peak,date,seed)]
    fwrite(data,file.path(out[a],paste0(ty,".csv")))
  }
  fwrite(results[asset==assets[a],!"asset"],file.path(out[a],"summary.csv"))
}
fwrite(results,file.path(root,"tables","peak_randomization.csv"))
message(format(Sys.time())," completed 36 peak tests, Holm and BH across both markets")
