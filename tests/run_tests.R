# Run all tests
# Usage: Rscript tests/run_tests.R (from repo root)

library(testthat)

# Source the functions
source("R/functions.R")

# Run all test files
test_results <- test_dir("tests", reporter = "summary")

# Print results
print(test_results)
