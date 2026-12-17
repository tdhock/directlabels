library(testthat)
library(data.table)

test_that("isotonic dp result increasing", {
  input <- c(4,3,7)
  out <- directlabels::isoreg_dp(input)
  expect_equal(out, c(3.5, 3.5, 7))
})
test_that("isotonic dp interface result", {
  input <- c(4,3,7)
  computed <- directlabels::isoreg_dp_interface(input)
  expected <- list(
    cluster_size=2:0,
    cluster_mean=c(3.5, 7, Inf))
  expect_equal(computed, expected)
})
test_that("isotonic dp error for Inf", {
  input <- c(4,Inf,7)
  expect_error({
    directlabels::isoreg_dp(input)
  }, "data must be finite")
})
test_that("isotonic dp weights result increasing", {
  input <- c(4,3,7)
  computed <- directlabels::isoreg_dp_weights(input)
  expected <- list(
    solution=c(3.5, 3.5, 7),
    rle=data.table(cluster_size=2:1, cluster_mean=c(3.5, 7)))
  expect_equal(computed, expected)
})
test_that("isotonic dp weights result increasing verbose", {
  data_vec <- c(4,1,7)
  weights_vec <- c(1,2,1)
  computed <- directlabels::isoreg_dp_weights(data_vec, weights_vec, verbose_file=tempfile())
  computed$verbose[
  , end := cumsum(size), by=data
  ][
  , start := end-size+1L, by=data
  ]
  cum.list <- list(
    quadratic=weights_vec,
    linear=-2*weights_vec*data_vec,
    constant=weights_vec*data_vec^2)
  for(col.name in names(cum.list)){
    cum <- c(0, cumsum(cum.list[[col.name]]))
    computed$verbose[, (col.name) := cum[end+1L] ]
  }
  grid.vec <- seq(min(data_vec)-1, max(data_vec)+1, length.out=101)
  computed$loss <- computed$verbose[, data.table(
    mean=grid.vec,
    loss=quadratic*grid.vec^2+linear*grid.vec+constant
  ), by=.(data, cluster, start, end)]

  ggplot()+
    geom_line(aes(
      mean, loss, color=paste(start, end)),
      data=computed$loss)+
    facet_wrap("data")
  
  expected <- list(
    solution=c(2, 2, 7),
    rle=data.table(cluster_size=2:1, cluster_mean=c(2, 7)),
    verbose=rowwiseDT(
      data=, cluster=, size=, mean=, weight=,
      0,     0,        1,     4,     1,
      1,     0,        2,     2,     3,
      2,     0,        2,     2,     3,
      2,     1,        1,     7,     1))
  expect_equal(computed, expected)
  
})
test_that("isotonic dp weights interface result", {
  input <- c(4,3,7)
  computed <- directlabels::isoreg_dp_weights_interface(input, c(1,1,1), "")
  expected <- data.frame(
    cluster_size=2:0,
    cluster_mean=c(3.5, 7, Inf))
  expect_equal(computed, expected)
})
test_that("isotonic dp weights error for Inf", {
  input <- c(4,Inf,7)
  expect_error({
    directlabels::isoreg_dp_weights(input)
  }, "data must be finite")
})
test_that("aligned labels no diff", {
  input <- c(1,3,7)
  out <- directlabels::aligned_labels_dp(input, c(1,1,1), -100, 100)
  expect_equal(out, input)
})
test_that("aligned labels bounds", {
  out <- directlabels::aligned_labels_dp(c(-10, -10, 9, 10), c(1,2,1,1), -10, 10)
  expect_equal(out, c(-9, -6, 7, 9))
})
test_that("aligned labels error for no data", {
  expect_error({
    directlabels::aligned_labels_dp(c(), c(), -100, 100)
  }, "no data")
})
test_that("aligned labels error for different sizes", {
  expect_error({
    directlabels::aligned_labels_dp(1:2, 1:3, -100, 100)
  }, "target and half.size should have same length")
})
test_that("aligned labels error for decreasing data", {
  expect_error({
    directlabels::aligned_labels_dp(1:0, 1:2, -100, 100)
  }, "target must be non-decreasing")
})
test_that("aligned labels error for bad lower bound", {
  expect_error({
    directlabels::aligned_labels_dp(1:2, 1:2, -Inf, 100)
  }, "B.lo must be finite numeric lower bound")
  expect_error({
    directlabels::aligned_labels_dp(1:2, 1:2, numeric(), 100)
  }, "B.lo must be finite numeric lower bound")
  expect_error({
    directlabels::aligned_labels_dp(1:2, 1:2, NA_real_, 100)
  }, "B.lo must be finite numeric lower bound")
  expect_error({
    directlabels::aligned_labels_dp(1:2, 1:2, 1:2, 100)
  }, "B.lo must be finite numeric lower bound")
  expect_error({
    directlabels::aligned_labels_dp(1:2, 1:2, "1", 100)
  }, "B.lo must be finite numeric lower bound")
})
test_that("aligned labels error for bad upper bound", {
  expect_error({
    directlabels::aligned_labels_dp(1:2, 1:2, -100, Inf)
  }, "B.hi must be finite numeric upper bound")
  expect_error({
    directlabels::aligned_labels_dp(1:2, 1:2, -100, numeric())
  }, "B.hi must be finite numeric upper bound")
  expect_error({
    directlabels::aligned_labels_dp(1:2, 1:2, -100, NA_real_)
  }, "B.hi must be finite numeric upper bound")
  expect_error({
    directlabels::aligned_labels_dp(1:2, 1:2, -100, 1:2)
  }, "B.hi must be finite numeric upper bound")
  expect_error({
    directlabels::aligned_labels_dp(1:2, 1:2, -100, "1")
  }, "B.hi must be finite numeric upper bound")
})
