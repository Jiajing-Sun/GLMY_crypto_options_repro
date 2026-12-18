Rcpp::sourceCpp(file.path(fast_dir,"granger.cpp"),cacheDir=file.path(fast_dir,"compiled"))
ols_original <- compute_weight_sign_matrix
compute_weight_sign_matrix <- function(X_window,p=1L) {
 if(p!=1L||anyNA(X_window)) return(ols_original(X_window,p))
 granger1(X_window)
}
