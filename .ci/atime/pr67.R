verbose.list <- list(true=tempfile(), false="")
(ares <- atime::atime(
  N=2^seq(0, 30),
  setup={
    set.seed(1)
    t <- sort(runif(N, 0, 2 * N))
    h <- rep(0.5, N) # 1 for all stuck together
    L <- cumsum(c(0,h[-N])+h)
    d <- t - L
  },
  seconds.limit=1,
  verbose=TRUE,
  expr.list=atime::atime_grid(
    list(verbose=names(verbose.list)),
    isoreg_dp_weights={
      lout <- directlabels::isoreg_dp_weights(d, verbose_file=verbose.list[[verbose]])
      data.frame(
        nrow.rle=nrow(lout$rle),
        nrow.clusters=if(is.null(lout$clusters))0L else nrow(lout$clusters))
    })))
plot(ares)
aref <- atime::references_best(ares)
plot(aref)
