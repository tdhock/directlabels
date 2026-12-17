isoreg_dp_weights <- function
### Dynamic programming for weighted isotonic regression
##alias<< isoreg_dp_weights_interface
(data_vec,
### vector of numeric input data
  weights_vec=rep(1, length(data_vec)),
### vector of positive weights
  verbose_file="",
### path to file for verbose output
  points_per_piece=21,
### number of grid points on which each loss function piece is evaluated
  expand=1
### amount to expand grid past min/max of data
){
  rle.df <- isoreg_dp_weights_interface(data_vec, weights_vec, verbose_file)
  out.list <- list(
    input=data.table(index=seq_along(data_vec), value=data_vec),
    solution=with(rle.df, rep(cluster_mean, cluster_size)),
    rle=data.table(rle.df)[cluster_size>0][
    , end := cumsum(cluster_size)][
    , start := end-cluster_size+1L])
  if(verbose_file != ""){
    out.list$min.less <- fread(verbose_file)
    out.list$min.less[, let(
      min = c(-Inf, mean[-.N]),
      Piece=factor(piece)
    ), by=data]
    compute_loss <- function(DT)DT[
    , loss := quadratic*mean^2+linear*mean+constant
    ][]
    out.list$points <- out.list$min.less[mean<Inf]
    out.list$total <- data.table(out.list$points)[
      c(diff(data)==1, TRUE), mean := Inf]
    fun.levs <- c("total", "min.less")
    out.list$pieces <- data.table(
      fun=factor(fun.levs, fun.levs)
    )[, out.list[[paste(fun)]], by=fun]
    out.list$loss <- out.list$pieces[, {
      grid.vec <- seq(
        if(min == -Inf)min(data_vec)-expand else min,
        if(mean == Inf)max(data_vec)+expand else mean,
        length.out=points_per_piece)
      compute_loss(data.table(mean=grid.vec, quadratic, linear, constant))
    }, by=.(fun, data, Piece)]
    compute_loss(out.list$points)
  }
  class(out.list) <- c("isoreg_dp_weights", class(out.list))
  out.list
### For isoreg_dp_weights, named list (solution, rle, verbose). For isoreg_dp_weights_interface, the rle data frame, which has two columns: cluster_mean and cluster_size, with Inf/0 at the end for any unused elements.
}

plot.isoreg_dp_weights <- function(x, ...){
  fun <- if(is.null(x$loss))isoreg_dp_weights_plot_data else isoreg_dp_weights_plot_loss
  fun(x)
}

isoreg_dp_weights_plot_loss <- function(x, ...){
  if(requireNamespace("ggplot2")){
    ggplot2::ggplot()+
      ggplot2::geom_line(ggplot2::aes(
        mean, loss, color=Piece),
        data=x$loss)+
      ggplot2::facet_grid(fun ~ data, labeller=ggplot2::label_both)+
      ggplot2::geom_point(ggplot2::aes(
        mean, loss),
        data=x$points)
  }
}

isoreg_dp_weights_plot_data <- function(x){
  if(requireNamespace("ggplot2")){
    ggplot2::ggplot()+
      ggplot2::geom_segment(ggplot2::aes(
        start-0.5, cluster_mean,
        color=type,
        xend=end+0.5, yend=cluster_mean),
        data=data.table(x$rle, type="mean"))+
      ggplot2::geom_point(ggplot2::aes(
        index, value, color=type),
        data=data.table(x$input, type="input"))
  }
}

isoreg_dp <- function
### Dynamic programming for isotonic regression
##alias<< isoreg_dp_interface
(data_vec
### vector of numeric input data
){
  out.list <- isoreg_dp_interface(data_vec)
  with(out.list, rep(cluster_mean, cluster_size))
### For isoreg_dp, vector of numeric output data, same size as input, but containing non-decreasing mean values closest to inputs. For isoreg_dp_interface, list of two numeric vectors: cluster_mean and cluster_size, with Inf/0 at the end for any unused elements.
}

aligned_labels_dp <- function
### Dynamic programming for aligned label positions
(target,
### numeric vector of ideal label positions
  half.size,
### numeric vector, half size of each label
  B.lo,
### finite numeric lower bound of plotting area
  B.hi
### finite numeric upper bound of plotting area
){
  N <- length(target)
  if(any(diff(target)<0)){
    stop("target must be non-decreasing")
  }
  if(length(half.size) != N){
    stop("target and half.size should have same length")
  }
  if(!(is.numeric(B.lo) && length(B.lo)==1 && is.finite(B.lo))){
    stop("B.lo must be finite numeric lower bound")
  }
  if(!(is.numeric(B.hi) && length(B.hi)==1 && is.finite(B.hi))){
    stop("B.hi must be finite numeric upper bound")
  }
  if(B.hi-B.lo < sum(half.size)*2){
    stop("half.size values too large for B limits")
  }
  lo.vec <- cumsum(c(B.lo, half.size[-N]) + half.size)
  diff.target <- target-lo.vec
  diff.opt <- isoreg_dp(diff.target)
  hi <- B.hi-half.size[N]-lo.vec[N]
  diff.bounded <- fcase(
    diff.opt < 0, 0,
    hi < diff.opt, hi,
    default=diff.opt)
  diff.bounded+lo.vec
### numeric vector of label positions which are closest to targets, but overlapping neither the bounds nor any neighbors.
}
