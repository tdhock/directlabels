#include <Rcpp.h>
#include "isoreg_dp.h"

// [[Rcpp::export]]
Rcpp::List isoreg_dp_interface
(const Rcpp::NumericVector data_vec){
  int N_data = data_vec.size();
  if(N_data<1){
    Rcpp::stop("no data");
  }
  Rcpp::IntegerVector cluster_size_vec(N_data);
  Rcpp::NumericVector cluster_mean_vec(N_data);
  int status = isoreg_dp
    (data_vec.size(), data_vec.begin(),
     // inputs above, outputs below.
     cluster_size_vec.begin(), cluster_mean_vec.begin());
  if(status == ERROR_DATA_MUST_BE_FINITE){
    Rcpp::stop("data must be finite"); 
  }
  return Rcpp::List::create
    (Rcpp::Named("cluster_size", cluster_size_vec),
     Rcpp::Named("cluster_mean", cluster_mean_vec));
}

// [[Rcpp::export]]
Rcpp::DataFrame isoreg_dp_weights_interface
(const Rcpp::NumericVector data_vec,
 const Rcpp::NumericVector weights_vec,
 const std::string verbose_file_str){
  int N_data = data_vec.size();
  if(N_data != weights_vec.size()){
    Rcpp::stop("data_vec size must equal weights_vec size");
  }
  Rcpp::IntegerVector cluster_size_vec(N_data);  
  Rcpp::NumericVector cluster_mean_vec(N_data);
  Rcpp::NumericVector cluster_weights_vec(N_data);
  int status = isoreg_dp_weights
    (verbose_file_str.c_str(),
     N_data,
     data_vec.begin(),
     weights_vec.begin(),
     // inputs above
     cluster_weights_vec.begin(), // workspace
     // outputs below
     cluster_size_vec.begin(),
     cluster_mean_vec.begin());
  if(status == ERROR_DATA_MUST_BE_FINITE){
    Rcpp::stop("data must be finite"); 
  }
  if(status == ERROR_UNABLE_TO_OPEN_VERBOSE_FILE){
    Rcpp::stop("unable to open verbose file"); 
  }
  if(status == ERROR_WEIGHT_MUST_BE_POSITIVE){
    Rcpp::stop("weight must be positive"); 
  }
  return Rcpp::DataFrame::create
    (Rcpp::Named("cluster_size", cluster_size_vec),
     Rcpp::Named("cluster_mean", cluster_mean_vec));
}
