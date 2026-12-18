context("acknowledge_package")

test_that("works", {
  skip_if_not_installed("htmltools")
  skip_if_not_installed("shiny")
  expect_is(acknowledge_packages(c("htmltools", "shiny")), "shiny.tag")
})
