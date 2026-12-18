context("clustering helpers")

test_that("solution_meets_constraints", {
  data <- Matrix::sparseMatrix(
    i = c(1, 1, 2, 2), j = c(1, 2, 2, 3), x = c(1, 2, 3, 4)
  )
  # held amounts are 3 and 3
  x <- c(1, 1, 0)
  expect_true(solution_meets_constraints(x, data, c(3, 3), c(">=", "<=")))
  expect_false(solution_meets_constraints(x, data, c(4, 3), c(">=", "<=")))
  expect_false(solution_meets_constraints(x, data, c(3, 2), c(">=", "<=")))
  # small numerical differences are allowed
  expect_true(
    solution_meets_constraints(x, data, c(3 + 1e-7, 3 - 1e-7), c(">=", "<="))
  )
})

test_that("clustering_warning_message", {
  msg <- clustering_warning_message(area_budget = FALSE, gurobi = TRUE)
  expect_false(grepl("budget", msg))
  expect_false(grepl("Gurobi", msg))
  msg <- clustering_warning_message(area_budget = TRUE, gurobi = FALSE)
  expect_true(grepl("budget", msg))
  expect_true(grepl("Gurobi", msg))
})
