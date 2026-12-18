verbose.list <- list(true=tempfile(), false="")
case.list <- list(worst=0.5, best=1)
(ares <- atime::atime(
  N=2^seq(0, 30),
  setup={
    set.seed(1)
    t <- sort(runif(N, 0, 2 * N))
    data.list <- list()
    for(case in names(case.list)){
      h <- rep(case.list[[case]], N)
      L <- cumsum(c(0,h[-N])+h)
      data.list[[case]] <- t - L
    }
  },
  seconds.limit=1,
  verbose=TRUE,
  expr.list=atime::atime_grid(
    list(
      case=names(case.list),
      verbose=names(verbose.list)),
    isoreg_dp_weights={
      lout <- directlabels::isoreg_dp_weights(
        data.list[[case]],
        verbose_file=verbose.list[[verbose]])
      data.frame(
        nrow.rle=nrow(lout$rle),
        nrow.clusters=if(is.null(lout$clusters))0L else nrow(lout$clusters))
    })))
plot(ares)
aref <- atime::references_best(ares)
plot(aref)
