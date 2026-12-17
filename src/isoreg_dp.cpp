#include "isoreg_dp.h"
#include <math.h>//isfinite
#include <fstream>
#include <string.h>

int isoreg_dp
(const int N_data,
 const double *data_ptr, // size=N_data.
 // inputs above, outputs below.
 // all arrays should be allocated to the right sizes before calling this function.
 int *size_ptr, // size=N_data.
 double *mean_ptr // size=N_data.
 ){
  int last_cluster = -1;
  for(int i=0; i<N_data; i++){
    int samples=1;
    double total=data_ptr[i];
    if(!isfinite(total))return ERROR_DATA_MUST_BE_FINITE;
    while(last_cluster >= 0 && total/samples <= mean_ptr[last_cluster]){
      samples += size_ptr[last_cluster];
      total += size_ptr[last_cluster] * mean_ptr[last_cluster];
      last_cluster--;
    }
    last_cluster++;
    size_ptr[last_cluster] = samples;
    mean_ptr[last_cluster] = total/samples;
  }
  for(int i=last_cluster+1; i<N_data; i++){
    size_ptr[i]=0;
    mean_ptr[i]=INFINITY;
  }
  return 0;
}    

int isoreg_dp_weights
(const char *verbose_file_name, const int N_data,
 const double *x, const double *w,
 // inputs above
 double *weight_ptr, // workspace
 //outputs below
 int *size_ptr, double *mean_ptr){
  int last_cluster = -1;
  double cum_w = 0, cum_wx = 0, cum_wxx = 0;
  bool verbose = strcmp(verbose_file_name, "") != 0;
  std::ofstream verbose_file; // ofstream supports output only.
  if(verbose){
    verbose_file.open(verbose_file_name);
    if(!verbose_file.is_open()){
      return ERROR_UNABLE_TO_OPEN_VERBOSE_FILE;
    }
    verbose_file << "data" << "\t" << "piece" << "\t" << "size" << "\t" << "mean" << "\t" << "weight" << "\t" << "quadratic" << "\t" << "linear" << "\t" << "constant" << "\n";
  }
  for(int i=0; i < N_data; i++){
    size_t samples=1;
    double mean=x[i];
    double numerator=x[i]*w[i];
    double denominator=w[i];
    if(!(isfinite(mean) && isfinite(denominator)))return ERROR_DATA_MUST_BE_FINITE;
    if(denominator <= 0)return ERROR_WEIGHT_MUST_BE_POSITIVE;
    cum_w += denominator;
    cum_wx += numerator;
    cum_wxx += numerator*mean;
    while(last_cluster >= 0 && mean <= mean_ptr[last_cluster]){
      samples += size_ptr[last_cluster];
      numerator += weight_ptr[last_cluster] * mean_ptr[last_cluster];
      denominator += weight_ptr[last_cluster];
      mean = numerator/denominator;
      last_cluster--;
    }
    last_cluster++;
    size_ptr[last_cluster] = samples;
    mean_ptr[last_cluster] = mean;
    weight_ptr[last_cluster] = denominator;
    if(verbose){
      double quadratic = cum_w;
      double linear = -2*cum_wx;
      double constant = cum_wxx;
      for(int cluster=0; cluster<=last_cluster; cluster++){
	verbose_file << i << "\t" << cluster << "\t" << size_ptr[cluster] << "\t" << mean_ptr[cluster] << "\t" << weight_ptr[cluster] << "\t" << quadratic << "\t" << linear << "\t" << constant << "\n";
	constant -= weight_ptr[cluster]*mean_ptr[cluster]*mean_ptr[cluster];
	quadratic -= weight_ptr[cluster];
	linear += 2*weight_ptr[cluster]*mean_ptr[cluster];
      }
      verbose_file << i << "\t" << last_cluster+1 << "\t" << 0 << "\t" << "Inf" << "\t" << 0 << "\t" << 0 << "\t" << 0 << "\t" << constant << "\n";
    }
  }
  for(int i=last_cluster+1; i<N_data; i++){
    size_ptr[i]=0;
    mean_ptr[i]=INFINITY;
  }
  return 0;
}
