fast_dir <- file.path(dirname(normalizePath(Sys.getenv("DERIBIT_ANALYSIS_ROOT"))),"topology_fast")
Rcpp::sourceCpp(file.path(fast_dir,"betti012.cpp"),cacheDir=file.path(fast_dir,"compiled"))
betti_from_weightmat <- function(W,lambda_grid,max_path_dim,ph) {
 if (max_path_dim==1L) return(betti01_weights(W,lambda_grid))
 if (max_path_dim==2L) return(betti012_weights(W,lambda_grid))
 stop("Unsupported dimension")
}
betti_from_adjacency <- function(adj,max_path_dim,ph) betti_from_weightmat(adj*1.0,0.5,max_path_dim,ph)[1L,]
