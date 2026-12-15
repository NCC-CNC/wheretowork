context("app_packages")

test_that("front-end packages are suggested, not imported", {
  # parse DESCRIPTION fields
  parse_field <- function(field) {
    x <- utils::packageDescription("wheretowork", fields = field)
    x <- gsub("\\s+", " ", x)
    x <- trimws(strsplit(x, ",", fixed = TRUE)[[1]])
    x[nzchar(x)]
  }
  x <- app_packages()
  s <- parse_field("Suggests")
  i <- sub("\\s*\\(.*$", "", c(parse_field("Imports"), parse_field("Depends")))
  # run tests
  expect_gt(length(x), 0)
  ## every front-end package (and version requirement) must also be listed in
  ## Suggests, and vice versa for renv to lock it (see renv/settings.json)
  expect_equal(setdiff(x, s), character(0))
  ## no front-end package is imported
  expect_equal(intersect(sub("\\s*\\(.*$", "", x), i), character(0))
})
