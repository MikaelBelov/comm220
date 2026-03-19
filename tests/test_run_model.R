# Tests for run_model()
# Run with: testthat::test_file("tests/test_run_model.R")

library(testthat)

if (!exists("run_model")) {
  source("R/functions.R")
}

context("run_model()")

test_that("returns a matrix with correct dimensions", {
  set.seed(42)
  n <- 5
  rounds <- 10
  agent_states <- rep(0, n)
  agent_states[1] <- 1
  cm <- make_connections(n, type = 'ones', n_delete = 0)
  el <- which(cm > 0, arr.ind = TRUE)

  history <- run_model(agent_states, el, rounds, influence_rate = 0.5, connection_matrix = cm)

  expect_equal(nrow(history), rounds)
  expect_equal(ncol(history), n)
})

test_that("agent states never exceed 1", {
  set.seed(42)
  n <- 5
  agent_states <- rep(0.9, n)
  agent_states[1] <- 1
  cm <- make_connections(n, type = 'ones', n_delete = 0)
  el <- which(cm > 0, arr.ind = TRUE)

  history <- run_model(agent_states, el, 100, influence_rate = 1.0, connection_matrix = cm)

  expect_true(all(history <= 1))
})

test_that("with zero influence rate, states don't change", {
  set.seed(42)
  n <- 4
  agent_states <- c(1, 0, 0, 0)
  cm <- make_connections(n, type = 'ones', n_delete = 0)
  el <- which(cm > 0, arr.ind = TRUE)

  history <- run_model(agent_states, el, 20, influence_rate = 0, connection_matrix = cm)

  # All rows should be the same as initial state
  for (i in 1:nrow(history)) {
    expect_equal(history[i, ], agent_states)
  }
})

test_that("information spreads from informed to uninformed agents", {
  set.seed(1)
  n <- 3
  agent_states <- c(1, 0, 0)
  cm <- make_connections(n, type = 'ones', n_delete = 0)
  el <- which(cm > 0, arr.ind = TRUE)

  history <- run_model(agent_states, el, 50, influence_rate = 0.5, connection_matrix = cm)

  # After 50 rounds with full connectivity and influence, at least one other agent
  # should have gained some information
  final_states <- history[nrow(history), ]
  expect_true(sum(final_states > 0) > 1)
})

test_that("all-zero initial states remain zero regardless of influence", {
  set.seed(42)
  n <- 4
  agent_states <- rep(0, n)
  cm <- make_connections(n, type = 'ones', n_delete = 0)
  el <- which(cm > 0, arr.ind = TRUE)

  history <- run_model(agent_states, el, 20, influence_rate = 1.0, connection_matrix = cm)

  expect_true(all(history == 0))
})

test_that("history preserves initial state in first row", {
  set.seed(42)
  n <- 3
  agent_states <- c(1, 0.5, 0)
  cm <- make_connections(n, type = 'ones', n_delete = 0)
  el <- which(cm > 0, arr.ind = TRUE)

  history <- run_model(agent_states, el, 1, influence_rate = 0, connection_matrix = cm)

  expect_equal(as.numeric(history[1, ]), agent_states)
})
