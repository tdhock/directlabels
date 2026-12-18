#define ERROR_DATA_MUST_BE_FINITE 1
#define ERROR_UNABLE_TO_OPEN_VERBOSE_FILE 2
#define ERROR_WEIGHT_MUST_BE_POSITIVE 3

int isoreg_dp
(const int N_data,
 const double *data_ptr,
// inputs above, outputs below
 int *size_ptr,
 double *mean_ptr);

int isoreg_dp_weights
(const char *verbose_file_name, const int n_data,
 const double *x, const double *w,
 // inputs above
 double *weight_ptr, // workspace
 //outputs below
 int *size_ptr, double *mean_ptr);
