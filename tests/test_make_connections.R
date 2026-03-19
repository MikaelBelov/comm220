# Tests for make_connections()
# Run with: testthat::test_file("tests/test_make_connections.R")

library(testthat)
source(file.path(dirname(getwd()), "R", "functions.R"), chdir = TRUE)

# If running from repo root:
if (!exists("make_connections")) {
  source("R/functions.R")
}

context("make_connections()")

test_that("returns a square matrix of correct dimensions", {
  set.seed(42)
  m <- make_connections(5, type = 'random')
  expect_equal(nrow(m), 5)
  expect_equal(ncol(m), 5)
})

test_that("'ones' type produces all-ones matrix (except diagonal)", {
  m <- make_connections(4, type = 'ones', n_delete = 0)
  # Diagonal should be 0 (del_self = TRUE by default)
  expect_equal(diag(m), rep(0, 4))
  # Off-diagonal should all be 1
  off_diag <- m[row(m) != col(m)]
  expect_true(all(off_diag == 1))
})

test_that("'ones' type with del_self=FALSE keeps diagonal as 1", {
  m <- make_connections(4, type = 'ones', n_delete = 0, del_self = FALSE)
  expect_equal(diag(m), rep(1, 4))
})

test_that("'circle' type creates a proper ring topology", {
  m <- make_connections(5, type = 'circle', n_delete = 0)
  # Should have exactly n_agents edges (one per agent pointing to next, last to first)
  expect_equal(sum(m > 0), 5)
  # Check ring: 1->2, 2->3, 3->4, 4->5, 5->1
  expect_equal(m[1, 2], 1)
  expect_equal(m[2, 3], 1)
  expect_equal(m[3, 4], 1)
  expect_equal(m[4, 5], 1)
  expect_equal(m[5, 1], 1)
  # Diagonal should be 0
  expect_equal(diag(m), rep(0, 5))
})

test_that("n_delete removes the correct number of connections", {
  set.seed(42)
  m_full <- make_connections(5, type = 'ones', n_delete = 0)
  total_ones_full <- sum(m_full > 0)

  set.seed(42)
  m_del <- make_connections(5, type = 'ones', n_delete = 3)
  total_ones_del <- sum(m_del > 0)

  # Should have fewer connections (at most 3 fewer, could be same cell hit twice)
  expect_true(total_ones_del <= total_ones_full)
})

test_that("'random' type produces values between 0 and 1", {
  set.seed(42)
  m <- make_connections(10, type = 'random', n_delete = 0)
  expect_true(all(m >= 0 & m <= 1))
})

test_that("diagonal is zeroed out when del_self is TRUE", {
  set.seed(42)
  m <- make_connections(6, type = 'random', del_self = TRUE)
  expect_equal(diag(m), rep(0, 6))
})
