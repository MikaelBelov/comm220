# Tests for plot_history() and plot_graph()
# Run with: testthat::test_file("tests/test_plot_functions.R")

library(testthat)
library(igraph)

if (!exists("plot_history")) {
  source("R/functions.R")
}

context("plot_history()")

test_that("plot_history runs without error with default colors", {
  history <- matrix(runif(30), nrow = 10, ncol = 3)
  expect_no_error(plot_history(history))
})

test_that("plot_history runs without error with custom colors", {
  history <- matrix(runif(20), nrow = 10, ncol = 2)
  expect_no_error(plot_history(history, colors = c("red", "blue")))
})

test_that("plot_history handles single-agent history", {
  history <- matrix(runif(10), nrow = 10, ncol = 1)
  expect_no_error(plot_history(history))
})

context("plot_graph()")

test_that("plot_graph runs without error on simple network", {
  cm <- matrix(c(0, 1, 0, 0, 0, 1, 1, 0, 0), nrow = 3)
  sizes <- c(0.5, 0.3, 0.8)
  colors <- c("red", "green", "blue")
  expect_no_error(plot_graph(cm, sizes, colors))
})
