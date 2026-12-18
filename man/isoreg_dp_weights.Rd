\name{isoreg_dp_weights}
\alias{isoreg_dp_weights}
\alias{isoreg_dp_weights_interface}
\title{isoreg dp weights}
\description{Dynamic programming for weighted isotonic regression}
\usage{isoreg_dp_weights(data_vec, 
    weights_vec = rep(1, 
        length(data_vec)), 
    verbose_file = "", 
    points_per_piece = 21, 
    expand = 1)}
\arguments{
  \item{data_vec}{vector of numeric input data}
  \item{weights_vec}{vector of positive weights}
  \item{verbose_file}{path to file for verbose output}
  \item{points_per_piece}{number of grid points on which each loss function piece is evaluated}
  \item{expand}{amount to \code{expand} grid past min/max of data}
}

\value{For isoreg_dp_weights, named list (solution, rle, verbose). For \code{\link{isoreg_dp_weights_interface}}, the rle data frame, which has two columns: cluster_mean and cluster_size, with Inf/0 at the end for any unused elements.}

\author{Toby Dylan Hocking <toby.hocking@r-project.org> [aut, cre] (ORCID: <https://orcid.org/0000-0002-3146-0865>)}




\examples{

data.vec <- c(-1, 2, 4, -3, 5)
only.model <- directlabels::isoreg_dp_weights(data.vec)
plot(only.model)

with.funs <- directlabels::isoreg_dp_weights(data.vec, verbose_file = tempfile())
plot(with.funs)

}
