context("min_shortfall_result")

test_that("no spatial clustering", {
  skip_on_ci()
  # create object
  ## create dataset
  rd <- simulate_binary_spatial_data(import_simple_raster_data(), 6)
  d <- new_dataset_from_auto(rd)
  ## create variables
  v1 <- new_variable(
    dataset = d, index = 1, total = 12, units = "ha",
    legend = simulate_continuous_legend()
  )
  v2 <- new_variable(
    dataset = d, index = 2, total = 14, units = "ha",
    legend = simulate_continuous_legend()
  )
  v3 <- new_variable(
    dataset = d, index = 3, total = 78, units = "ha",
    legend = simulate_continuous_legend()
  )
  v4 <- new_variable(
    dataset = d, index = 4, total = 90, units = "ha",
    legend = simulate_continuous_legend()
  )
  v5 <- new_variable(
    dataset = d, index = 5, total = 90, units = "ha",
    legend = simulate_include_legend()
  )
  v6 <- new_variable(
    dataset = d, index = 6, total = 90, units = "ha",
    legend = simulate_exclude_legend()
  )  
  ## create a weight using dataset
  w <- new_weight(
    name = "Human Footprint Index", variable = v1,
    factor = -90, status = TRUE, id = "W1"
  )
  ## create an include using dataset
  incl <- new_include(
    name = "Protected areas", variable = v5,
    status = FALSE, id = "I1"
  )
  ## create an exclude using dataset
  excl <- new_exclude(
    name = "Urban areas", variable = v6,
    status = FALSE, id = "E1"
  )  
  ## create features using dataset
  f1 <- new_feature(
    name = "Possum", variable = v2,
    goal = 0.2, status = FALSE, current = 0.5, id = "F1"
  )
  f2 <- new_feature(
    name = "Forests", variable = v3,
    goal = 0.3, status = FALSE, current = 0.9, id = "F2"
  )
  f3 <- new_feature(
    name = "Shrubs", variable = v4,
    goal = 0.6, status = TRUE, current = 0.4, id = "F3"
  )
  ## create themes using the features
  t1 <- new_theme("Species", f1, id = "T1")
  t2 <- new_theme("Ecoregions", list(f2, f3), id = "T2")
  ## create parameter
  p1 <- new_parameter("Spatial clustering", id = "P1")
  p2 <- new_parameter("Gap", id = "P2")
  ## create result setting
  ss <- new_solution_settings(
    themes = list(t1, t2), weights = list(w), includes = list(incl),
    excludes = list(excl), parameters = list(p1, p2)
  )
  ## create cache
  cache <- cachem::cache_mem()
  ## create object (run analysis without using cache)
  x1 <- min_shortfall_result(
    id = "R1",
    area_budget_proportion = 0.7,
    area_data = d$get_planning_unit_areas(),
    boundary_data = d$get_boundary_data(),
    theme_data = ss$get_theme_data(),
    weight_data = ss$get_weight_data(),
    include_data = ss$get_include_data(),
    exclude_data = ss$get_exclude_data(),
    theme_settings = ss$get_theme_settings(),
    weight_settings = ss$get_weight_settings(),
    include_settings = ss$get_include_settings(),
    exclude_settings = ss$get_exclude_settings(),
    parameters = ss$parameters,
    overlap = FALSE,
    gap_1 = ss$get_parameter("P2")$value * ss$get_parameter("P2")$status,
    boundary_gap = ss$get_parameter("P1")$value * ss$get_parameter("P1")$status,
    cache = cache
  )
  ## create object (run analysis and use results from cache)
  x2 <- min_shortfall_result(
    id = "R1",
    area_budget_proportion = 0.7,
    area_data = d$get_planning_unit_areas(),
    boundary_data = d$get_boundary_data(),
    theme_data = ss$get_theme_data(),
    weight_data = ss$get_weight_data(),
    include_data = ss$get_include_data(),
    exclude_data = ss$get_exclude_data(),
    theme_settings = ss$get_theme_settings(),
    weight_settings = ss$get_weight_settings(),
    include_settings = ss$get_include_settings(),
    exclude_settings = ss$get_exclude_settings(),
    parameters = ss$parameters,
    overlap = FALSE,
    gap_1 = ss$get_parameter("P2")$value * ss$get_parameter("P2")$status,
    boundary_gap = ss$get_parameter("P1")$value * ss$get_parameter("P1")$status,
    cache = cache
  )
  # run tests
  expect_is(x1, "Result")
  expect_is(x2, "Result")
  expect_equal(x1$values, x2$values)
})

test_that("spatial clustering", {
  skip_on_ci()
  # create object
  ## create dataset
  rd <- simulate_binary_spatial_data(import_simple_raster_data(), 6)
  d <- new_dataset_from_auto(rd)
  ## create variables
  v1 <- new_variable(
    dataset = d, index = 1, total = 12, units = "ha",
    legend = simulate_continuous_legend()
  )
  v2 <- new_variable(
    dataset = d, index = 2, total = 14, units = "ha",
    legend = simulate_continuous_legend()
  )
  v3 <- new_variable(
    dataset = d, index = 3, total = 78, units = "ha",
    legend = simulate_continuous_legend()
  )
  v4 <- new_variable(
    dataset = d, index = 4, total = 90, units = "ha",
    legend = simulate_continuous_legend()
  )
  v5 <- new_variable(
    dataset = d, index = 5, total = 90, units = "ha",
    legend = simulate_include_legend()
  )
  v6 <- new_variable(
    dataset = d, index = 6, total = 90, units = "ha",
    legend = simulate_exclude_legend()
  )  
  ## create a weight using dataset
  w <- new_weight(
    name = "Human Footprint Index", variable = v1,
    factor = -90, status = TRUE, id = "W1"
  )
  ## create an include using dataset
  incl <- new_include(
    name = "Protected areas", variable = v5,
    status = FALSE, id = "I1"
  )
  ## create an exclude using dataset
  excl <- new_exclude(
    name = "Urban areas", variable = v6,
    status = FALSE, id = "E1"
  )  
  ## create features using dataset
  f1 <- new_feature(
    name = "Possum", variable = v2,
    goal = 0.2, status = FALSE, current = 0.5, id = "F1"
  )
  f2 <- new_feature(
    name = "Forests", variable = v3,
    goal = 0.3, status = FALSE, current = 0.9, id = "F2"
  )
  f3 <- new_feature(
    name = "Shrubs", variable = v4,
    goal = 0.6, status = TRUE, current = 0.4, id = "F3"
  )
  ## create themes using the features
  t1 <- new_theme("Species", f1, id = "T1")
  t2 <- new_theme("Ecoregions", list(f2, f3), id = "T2")
  ## create parameter
  p1 <- new_parameter("Spatial clustering", value = 30, id = "P1")
  p2 <- new_parameter("Gap", id = "P2")
  ## create result setting
  ss <- new_solution_settings(
    themes = list(t1, t2), weights = list(w), includes = list(incl),
    excludes = list(excl), parameters = list(p1, p2)
  )
  ## create object
  x <- min_shortfall_result(
    id = "R1",
    area_budget_proportion = 0.7,
    area_data = d$get_planning_unit_areas(),
    boundary_data = d$get_boundary_data(),
    theme_data = ss$get_theme_data(),
    weight_data = ss$get_weight_data(),
    include_data = ss$get_include_data(),
    exclude_data = ss$get_exclude_data(),
    theme_settings = ss$get_theme_settings(),
    weight_settings = ss$get_weight_settings(),
    include_settings = ss$get_include_settings(),
    exclude_settings = ss$get_exclude_settings(),
    parameters = ss$parameters,
    overlap = FALSE,
    gap_1 = ss$get_parameter("P2")$value * ss$get_parameter("P2")$status,
    boundary_gap =
      (ss$get_parameter("P1")$value * ss$get_parameter("P1")$status) / 100
  )
  # run tests
  expect_is(x, "Result")
})

test_that("no includes", {
  skip_on_ci()
  # create object
  ## create dataset
  rd <- simulate_binary_spatial_data(import_simple_raster_data(), 6)
  d <- new_dataset_from_auto(rd)
  ## create variables
  v1 <- new_variable(
    dataset = d, index = 1, total = 12, units = "ha",
    legend = simulate_continuous_legend()
  )
  v2 <- new_variable(
    dataset = d, index = 2, total = 14, units = "ha",
    legend = simulate_continuous_legend()
  )
  v3 <- new_variable(
    dataset = d, index = 3, total = 78, units = "ha",
    legend = simulate_continuous_legend()
  )
  v4 <- new_variable(
    dataset = d, index = 4, total = 90, units = "ha",
    legend = simulate_continuous_legend()
  )
  v5 <- new_variable(
    dataset = d, index = 5, total = 90, units = "ha",
    legend = simulate_include_legend()
  )
  v6 <- new_variable(
    dataset = d, index = 5, total = 90, units = "ha",
    legend = simulate_exclude_legend()
  )  
  ## create a weight using dataset
  w <- new_weight(
    name = "Human Footprint Index", variable = v1,
    factor = -90, status = TRUE, id = "W1"
  )
  ## create an exclude using dataset
  excl <- new_exclude(
    name = "Urban areas", variable = v6,
    status = FALSE, id = "E1"
  )    
  ## create features using dataset
  f1 <- new_feature(
    name = "Possum", variable = v2,
    goal = 0.2, status = FALSE, current = 0.5, id = "F1"
  )
  f2 <- new_feature(
    name = "Forests", variable = v3,
    goal = 0.3, status = FALSE, current = 0.9, id = "F2"
  )
  f3 <- new_feature(
    name = "Shrubs", variable = v4,
    goal = 0.6, status = TRUE, current = 0.4, id = "F3"
  )
  ## create themes using the features
  t1 <- new_theme("Species", f1, id = "T1")
  t2 <- new_theme("Ecoregions", list(f2, f3), id = "T2")
  ## create parameter
  p1 <- new_parameter("Spatial clustering", id = "P1")
  p2 <- new_parameter("Gap", id = "P2")
  ## create result setting
  ss <- new_solution_settings(
    themes = list(t1, t2), weights = list(w), includes = list(),
    excludes = list(excl), parameters = list(p1, p2)
  )
  ## create object
  x <- min_shortfall_result(
    id = "R1",
    area_budget_proportion = 0.7,
    area_data = d$get_planning_unit_areas(),
    boundary_data = d$get_boundary_data(),
    theme_data = ss$get_theme_data(),
    weight_data = ss$get_weight_data(),
    include_data = ss$get_include_data(),
    exclude_data = ss$get_exclude_data(),
    theme_settings = ss$get_theme_settings(),
    weight_settings = ss$get_weight_settings(),
    include_settings = ss$get_include_settings(),
    exclude_settings = ss$get_exclude_settings(),
    parameters = ss$parameters,
    overlap = FALSE,
    gap_1 = ss$get_parameter("P2")$value * ss$get_parameter("P2")$status,
    boundary_gap = ss$get_parameter("P1")$value * ss$get_parameter("P1")$status
  )
  # run tests
  expect_is(x, "Result")
})

test_that("no excludes", {
  skip_on_ci()
  # create object
  ## create dataset
  rd <- simulate_binary_spatial_data(import_simple_raster_data(), 6)
  d <- new_dataset_from_auto(rd)
  ## create variables
  v1 <- new_variable(
    dataset = d, index = 1, total = 12, units = "ha",
    legend = simulate_continuous_legend()
  )
  v2 <- new_variable(
    dataset = d, index = 2, total = 14, units = "ha",
    legend = simulate_continuous_legend()
  )
  v3 <- new_variable(
    dataset = d, index = 3, total = 78, units = "ha",
    legend = simulate_continuous_legend()
  )
  v4 <- new_variable(
    dataset = d, index = 4, total = 90, units = "ha",
    legend = simulate_continuous_legend()
  )
  v5 <- new_variable(
    dataset = d, index = 5, total = 90, units = "ha",
    legend = simulate_include_legend()
  )
  v6 <- new_variable(
    dataset = d, index = 5, total = 90, units = "ha",
    legend = simulate_exclude_legend()
  )  
  ## create a weight using dataset
  w <- new_weight(
    name = "Human Footprint Index", variable = v1,
    factor = -90, status = TRUE, id = "W1"
  )
  ## create an include using dataset
  incl <- new_include(
    name = "Protected areas", variable = v5,
    status = FALSE, id = "I1"
  )   
  ## create features using dataset
  f1 <- new_feature(
    name = "Possum", variable = v2,
    goal = 0.2, status = FALSE, current = 0.5, id = "F1"
  )
  f2 <- new_feature(
    name = "Forests", variable = v3,
    goal = 0.3, status = FALSE, current = 0.9, id = "F2"
  )
  f3 <- new_feature(
    name = "Shrubs", variable = v4,
    goal = 0.6, status = TRUE, current = 0.4, id = "F3"
  )
  ## create themes using the features
  t1 <- new_theme("Species", f1, id = "T1")
  t2 <- new_theme("Ecoregions", list(f2, f3), id = "T2")
  ## create parameter
  p1 <- new_parameter("Spatial clustering", id = "P1")
  p2 <- new_parameter("Gap", id = "P2")
  ## create result setting
  ss <- new_solution_settings(
    themes = list(t1, t2), weights = list(w), includes = list(incl),
    excludes = list(), parameters = list(p1, p2)
  )
  ## create object
  x <- min_shortfall_result(
    id = "R1",
    area_budget_proportion = 0.7,
    area_data = d$get_planning_unit_areas(),
    boundary_data = d$get_boundary_data(),
    theme_data = ss$get_theme_data(),
    weight_data = ss$get_weight_data(),
    include_data = ss$get_include_data(),
    exclude_data = ss$get_exclude_data(),
    theme_settings = ss$get_theme_settings(),
    weight_settings = ss$get_weight_settings(),
    include_settings = ss$get_include_settings(),
    exclude_settings = ss$get_exclude_settings(),
    parameters = ss$parameters,
    gap_1 = ss$get_parameter("P2")$value * ss$get_parameter("P2")$status,
    boundary_gap = ss$get_parameter("P1")$value * ss$get_parameter("P1")$status
  )
  # run tests
  expect_is(x, "Result")
})

test_that("no weights", {
  skip_on_ci()
  # create object
  ## create dataset
  rd <- simulate_binary_spatial_data(import_simple_raster_data(), 6)
  d <- new_dataset_from_auto(rd)
  ## create variables
  v1 <- new_variable(
    dataset = d, index = 1, total = 12, units = "ha",
    legend = simulate_continuous_legend()
  )
  v2 <- new_variable(
    dataset = d, index = 2, total = 14, units = "ha",
    legend = simulate_continuous_legend()
  )
  v3 <- new_variable(
    dataset = d, index = 3, total = 78, units = "ha",
    legend = simulate_continuous_legend()
  )
  v4 <- new_variable(
    dataset = d, index = 4, total = 90, units = "ha",
    legend = simulate_continuous_legend()
  )
  v5 <- new_variable(
    dataset = d, index = 5, total = 90, units = "ha",
    legend = simulate_include_legend()
  )
  v6 <- new_variable(
    dataset = d, index = 6, total = 90, units = "ha",
    legend = simulate_exclude_legend()
  )  
  ## create an include using dataset
  incl <- new_include(
    name = "Protected areas", variable = v5,
    status = FALSE, id = "I1"
  )
  ## create an exclude using dataset
  excl <- new_exclude(
    name = "Urban areas", variable = v6,
    status = FALSE, id = "E1"
  )  
  ## create features using dataset
  f1 <- new_feature(
    name = "Possum", variable = v2,
    goal = 0.2, status = FALSE, current = 0.5, id = "F1"
  )
  f2 <- new_feature(
    name = "Forests", variable = v3,
    goal = 0.3, status = FALSE, current = 0.9, id = "F2"
  )
  f3 <- new_feature(
    name = "Shrubs", variable = v4,
    goal = 0.6, status = TRUE, current = 0.4, id = "F3"
  )
  ## create themes using the features
  t1 <- new_theme("Species", f1, id = "T1")
  t2 <- new_theme("Ecoregions", list(f2, f3), id = "T2")
  ## create parameter
  p1 <- new_parameter("Spatial clustering", id = "P1")
  p2 <- new_parameter("Gap", id = "P2")
  ## create result setting
  ss <- new_solution_settings(
    themes = list(t1, t2), weights = list(), includes = list(incl),
    excludes = list(excl), parameters = list(p1, p2)
  )
  ## create object
  x <- min_shortfall_result(
    id = "R1",
    area_budget_proportion = 0.7,
    area_data = d$get_planning_unit_areas(),
    boundary_data = d$get_boundary_data(),
    theme_data = ss$get_theme_data(),
    weight_data = ss$get_weight_data(),
    include_data = ss$get_include_data(),
    exclude_data = ss$get_exclude_data(),
    theme_settings = ss$get_theme_settings(),
    weight_settings = ss$get_weight_settings(),
    include_settings = ss$get_include_settings(),
    exclude_settings = ss$get_exclude_settings(),
    parameters = ss$parameters,
    overlap = FALSE,
    gap_1 = ss$get_parameter("P2")$value * ss$get_parameter("P2")$status,
    boundary_gap = ss$get_parameter("P1")$value * ss$get_parameter("P1")$status
  )
  # run tests
  expect_is(x, "Result")
})

test_that("mixed weights", {
  skip_on_ci()
  # create object
  ## create dataset
  rd <- simulate_binary_spatial_data(import_simple_raster_data(), 7)
  d <- new_dataset_from_auto(rd)
  ## create variables
  v1 <- new_variable(
    dataset = d, index = 1, total = 12, units = "ha",
    legend = simulate_continuous_legend()
  )
  v2 <- new_variable(
    dataset = d, index = 2, total = 14, units = "ha",
    legend = simulate_continuous_legend()
  )
  v3 <- new_variable(
    dataset = d, index = 3, total = 78, units = "ha",
    legend = simulate_continuous_legend()
  )
  v4 <- new_variable(
    dataset = d, index = 4, total = 90, units = "ha",
    legend = simulate_continuous_legend()
  )
  v5 <- new_variable(
    dataset = d, index = 5, total = 90, units = "ha",
    legend = simulate_include_legend()
  )
  v6 <- new_variable(
    dataset = d, index = 6, total = 90, units = "ha",
    legend = simulate_include_legend()
  )
  v7 <- new_variable(
    dataset = d, index = 6, total = 90, units = "ha",
    legend = simulate_exclude_legend()
  )  
  ## create a weight using dataset
  w1 <- new_weight(
    name = "Human Footprint Index", variable = v1,
    factor = -90, status = TRUE, id = "W1"
  )
  w2 <- new_weight(
    name = "Naturalness", variable = v5,
    factor = 90, status = TRUE, id = "W2"
  )
  ## create an include using dataset
  incl <- new_include(
    name = "Protected areas", variable = v6,
    status = FALSE, id = "I1"
  )
  ## create an exclude using dataset
  excl <- new_exclude(
    name = "Urban areas", variable = v7,
    status = FALSE, id = "E1"
  )  
  ## create features using dataset
  f1 <- new_feature(
    name = "Possum", variable = v2,
    goal = 0.2, status = FALSE, current = 0.5, id = "F1"
  )
  f2 <- new_feature(
    name = "Forests", variable = v3,
    goal = 0.3, status = FALSE, current = 0.9, id = "F2"
  )
  f3 <- new_feature(
    name = "Shrubs", variable = v4,
    goal = 0.6, status = TRUE, current = 0.4, id = "F3"
  )
  ## create themes using the features
  t1 <- new_theme("Species", f1, id = "T1")
  t2 <- new_theme("Ecoregions", list(f2, f3), id = "T2")
  ## create parameter
  p1 <- new_parameter("Spatial clustering", id = "P1")
  p2 <- new_parameter("Gap", id = "P2")
  ## create solution setting
  ss <- new_solution_settings(
    themes = list(t1, t2), weights = list(w1, w2), includes = list(incl),
    excludes = list(excl), parameters = list(p1, p2)
  )
  ## create object
  x <- min_shortfall_result(
    id = "R1",
    area_budget_proportion = 0.7,
    area_data = d$get_planning_unit_areas(),
    boundary_data = d$get_boundary_data(),
    theme_data = ss$get_theme_data(),
    weight_data = ss$get_weight_data(),
    include_data = ss$get_include_data(),
    exclude_data = ss$get_exclude_data(),
    theme_settings = ss$get_theme_settings(),
    weight_settings = ss$get_weight_settings(),
    include_settings = ss$get_include_settings(),
    exclude_settings = ss$get_exclude_settings(),
    parameters = ss$parameters,
    overlap = FALSE,
    gap_1 = ss$get_parameter("P2")$value * ss$get_parameter("P2")$status,
    boundary_gap = ss$get_parameter("P1")$value * ss$get_parameter("P1")$status
  )
  # run tests
  expect_is(x, "Result")
})

# helper function to create inputs for the weight tests
create_weight_test_inputs <- function(factors) {
  ## create dataset
  rd <- simulate_continuous_spatial_data(import_simple_raster_data(), 5)
  d <- new_dataset_from_auto(rd)
  ## create variables
  totals <- terra::global(rd, "sum", na.rm = TRUE)[[1]]
  v <- lapply(seq_len(5), function(i) {
    new_variable(
      dataset = d, index = i, total = totals[[i]], units = "ha",
      legend = simulate_continuous_legend()
    )
  })
  ## create weights
  w <- lapply(seq_along(factors), function(i) {
    new_weight(
      name = paste("Weight", i), variable = v[[i]],
      factor = factors[[i]], status = TRUE, id = paste0("W", i)
    )
  })
  ## create features
  f1 <- new_feature(
    name = "Possum", variable = v[[4]],
    goal = 0.2, status = TRUE, current = 0, id = "F1"
  )
  f2 <- new_feature(
    name = "Forests", variable = v[[5]],
    goal = 0.3, status = TRUE, current = 0, id = "F2"
  )
  ## create solution settings
  ss <- new_solution_settings(
    themes = list(new_theme("Species", list(f1, f2), id = "T1")),
    weights = w, includes = list(), excludes = list(),
    parameters = list(new_parameter("Spatial clustering", id = "P1"))
  )
  list(d = d, ss = ss)
}

# helper function to run min_shortfall_result with weight test inputs
## optimality gaps match the app (see inst/golem-config.yml), and the time
## limits are short so that a hard instance cannot stall the test suite
run_weight_test <- function(x, area_budget_proportion, cache, boundary_gap = 0,
                            gap_1 = get_golem_config("solver_gap_1"),
                            gap_2 = get_golem_config("solver_gap_2"),
                            time_limit_1 = 60, time_limit_2 = 60,
                            ...) {
  min_shortfall_result(
    id = "R1",
    area_budget_proportion = area_budget_proportion,
    area_data = x$d$get_planning_unit_areas(),
    boundary_data = x$d$get_boundary_data(),
    theme_data = x$ss$get_theme_data(),
    weight_data = x$ss$get_weight_data(),
    include_data = x$ss$get_include_data(),
    exclude_data = x$ss$get_exclude_data(),
    theme_settings = x$ss$get_theme_settings(),
    weight_settings = x$ss$get_weight_settings(),
    include_settings = x$ss$get_include_settings(),
    exclude_settings = x$ss$get_exclude_settings(),
    parameters = x$ss$parameters,
    boundary_gap = boundary_gap,
    cache = cache,
    gap_1 = gap_1,
    gap_2 = gap_2,
    time_limit_1 = time_limit_1,
    time_limit_2 = time_limit_2,
    ...
  )
}

test_that("positive and negative weights with area budget (#414)", {
  skip_on_ci()
  # create object
  x <- create_weight_test_inputs(c(100, -100))
  r1 <- run_weight_test(x, 0.1, cachem::cache_mem())
  r2 <- run_weight_test(x, 0.1, cachem::cache_mem(), boundary_gap = 0.2)
  # run tests
  expect_is(r1, "Result")
  expect_is(r2, "Result")
})

test_that("negative weights do not restrict area budget (#446)", {
  skip_on_ci()
  # create object
  ## note that the area budget is too small to meet the goals
  x <- create_weight_test_inputs(c(-99, -99, -99))
  r <- run_weight_test(x, 0.1, cachem::cache_mem())
  # run tests
  area <- x$d$get_planning_unit_areas()
  ts <- x$ss$get_theme_settings()
  held <- as.numeric(x$ss$get_theme_data() %*% r$values)
  expect_true(any(held < ts$goal * ts$total))
  expect_gte(sum(r$values * area), 0.1 * sum(area) - max(area))
  expect_lte(sum(r$values * area), 0.1 * sum(area) + 1e-6)
})

test_that("min_budget_proportion", {
  skip_on_ci()
  # create object
  ## note that the area budget is too small to meet the goals
  x <- create_weight_test_inputs(c(-99, -99, -99))
  r1 <- run_weight_test(x, 0.1, cachem::cache_mem())
  r2 <- run_weight_test(
    x, 0.1, cachem::cache_mem(), min_budget_proportion = 0.8
  )
  # run tests
  area <- x$d$get_planning_unit_areas()
  expect_gte(sum(r1$values * area), 0.99 * 0.1 * sum(area) - max(area))
  expect_lte(sum(r1$values * area), 0.1 * sum(area) + 1e-6)
  expect_gte(sum(r2$values * area), 0.8 * 0.1 * sum(area) - max(area))
  expect_lte(sum(r2$values * area), 0.1 * sum(area) + 1e-6)
})

test_that("min_budget_proportion not used when budget is larger than needed", {
  skip_on_ci()
  # create object
  ## note that the area budget is large enough to meet the goals
  x <- create_weight_test_inputs(c(-99))
  r <- run_weight_test(x, 0.8, cachem::cache_mem())
  # run tests
  area <- x$d$get_planning_unit_areas()
  ts <- x$ss$get_theme_settings()
  held <- as.numeric(x$ss$get_theme_data() %*% r$values)
  expect_true(all(held >= ts$goal * ts$total - 1e-6))
  expect_lt(sum(r$values * area), 0.99 * 0.8 * sum(area))
})

test_that("weights prefer high values and avoid low values", {
  skip_on_ci()
  # create object
  x <- create_weight_test_inputs(c(100, -100))
  r <- run_weight_test(x, 0.3, cachem::cache_mem())
  # run tests
  wd <- x$ss$get_weight_data()
  selected <- r$values > 0.5
  expect_gt(mean(wd[1, selected]), mean(wd[1, ]))
  expect_lt(mean(wd[2, selected]), mean(wd[2, ]))
})

test_that("weight_importance", {
  skip_on_ci()
  # create object
  ## note that the area budget is too small to meet the goals
  x <- create_weight_test_inputs(c(100))
  ## a tight gap is used so that the comparisons between solutions are
  ## not obscured by the solver stopping early
  r1 <- run_weight_test(
    x, 0.1, cachem::cache_mem(), weight_importance = 0.01, gap_1 = 0.01
  )
  r2 <- run_weight_test(
    x, 0.1, cachem::cache_mem(), weight_importance = 1, gap_1 = 0.01
  )
  # run tests
  ts <- x$ss$get_theme_settings()
  td <- x$ss$get_theme_data()
  wd <- x$ss$get_weight_data()
  shortfall <- function(r) {
    held <- as.numeric(td %*% r$values)
    sum(pmax(ts$goal * ts$total - held, 0) / (ts$goal * ts$total))
  }
  ## higher importance holds more of the weight, at the expense of the goals
  expect_gt(sum(wd[1, ] * r2$values), sum(wd[1, ] * r1$values))
  expect_gt(shortfall(r2), shortfall(r1))
  ## values outside (0, 1] are not supported
  expect_error(
    run_weight_test(x, 0.1, cachem::cache_mem(), weight_importance = 0)
  )
  expect_error(
    run_weight_test(x, 0.1, cachem::cache_mem(), weight_importance = 2)
  )
})

test_that("primary problem result is cached", {
  skip_on_ci()
  # create object
  x <- create_weight_test_inputs(c(50, -50))
  cache <- cachem::cache_mem()
  r1 <- run_weight_test(x, 0.3, cache)
  n1 <- length(cache$keys())
  x$ss$weights[[1]]$set_factor(80)
  r2 <- run_weight_test(x, 0.3, cache)
  n2 <- length(cache$keys())
  # run tests
  expect_is(r1, "Result")
  expect_is(r2, "Result")
  ## solution, the primary problem's result, and the best and worst values
  ## for each of the three objectives
  expect_equal(n1, 5)
  ## only a new solution is cached, since the primary problem is reused
  expect_equal(n2, 6)
})

test_that("best and worst values are cached for each objective (#507)", {
  skip_on_ci()
  # helper function to extract best and worst values from the cache,
  # which are the only cached values with a length of two
  ref_values <- function(cache) {
    k <- cache$keys()
    k <- k[vapply(k, function(i) length(cache$get(i)) == 2, logical(1))]
    stats::setNames(lapply(k, cache$get), k)
  }
  # create object
  x <- create_weight_test_inputs(c(50, -50))
  cache <- cachem::cache_mem()
  r1 <- run_weight_test(x, 0.3, cache, gap_1 = 0)
  n1 <- length(ref_values(cache))
  ## changing a weight's importance reuses the best and worst values
  x$ss$weights[[1]]$set_factor(80)
  r2 <- run_weight_test(x, 0.3, cache, gap_1 = 0)
  n2 <- length(ref_values(cache))
  ## changing a weight's sign changes its objective
  x$ss$weights[[2]]$set_factor(50)
  r3 <- run_weight_test(x, 0.3, cache, gap_1 = 0)
  n3 <- length(ref_values(cache))
  ## de-selecting a weight does not affect the other objectives
  x$ss$weights[[1]]$set_status(FALSE)
  r4 <- run_weight_test(x, 0.3, cache, gap_1 = 0)
  n4 <- length(ref_values(cache))
  ## generate the same solution without using the cache
  fresh_cache <- cachem::cache_mem()
  r5 <- run_weight_test(x, 0.3, fresh_cache, gap_1 = 0)
  ## changing the area budget changes the constraints
  r6 <- run_weight_test(x, 0.2, cache, gap_1 = 0)
  n6 <- length(ref_values(cache))
  # run tests
  ## primary objective and the two weights
  expect_equal(n1, 3)
  expect_equal(n2, 3)
  ## second weight with a positive sign
  expect_equal(n3, 4)
  expect_equal(n4, 4)
  ## cached values match those calculated without the cache
  fresh_values <- ref_values(fresh_cache)
  expect_true(all(fresh_cache$keys() %in% cache$keys()))
  expect_equal(ref_values(cache)[names(fresh_values)], fresh_values)
  expect_equal(r4$values, r5$values)
  ## primary objective and the second weight with the new area budget
  expect_equal(n6, 6)
})

test_that("cached best and worst values are used (#507)", {
  skip_on_ci()
  # count the number of times the solver is run
  ## the counter is stored in an environment, since the tracer is evaluated
  ## inside the solver function
  counter <- new.env()
  counter$n <- 0
  suppressMessages(trace(
    "cbc_solve", where = asNamespace("rcbc"), print = FALSE,
    tracer = bquote(assign("n", .(counter)$n + 1, envir = .(counter)))
  ))
  withr::defer(suppressMessages(
    untrace("cbc_solve", where = asNamespace("rcbc"))
  ))
  # create object
  x <- create_weight_test_inputs(c(50, -50))
  cache <- cachem::cache_mem()
  run_weight_test(x, 0.3, cache)
  ## changing a weight's importance reuses the cached values
  x$ss$weights[[1]]$set_factor(80)
  counter$n <- 0
  run_weight_test(x, 0.3, cache)
  n_cached <- counter$n
  ## the same settings without the cache
  counter$n <- 0
  run_weight_test(x, 0.3, cachem::cache_mem())
  n_fresh <- counter$n
  # run tests
  ## without the cache, the primary problem is solved and the best and worst
  ## values are calculated for each of the three objectives
  expect_equal(n_fresh - n_cached, 7)
})

test_that("best and worst values are only reused for the same objectives with Gurobi (#507)", {
  skip_on_ci()
  skip_if_not_installed("gurobi")
  # helper function to extract best and worst values from the cache,
  # which are the only cached values with a length of two
  ref_values <- function(cache) {
    k <- cache$keys()
    k <- k[vapply(k, function(i) length(cache$get(i)) == 2, logical(1))]
    stats::setNames(lapply(k, cache$get), k)
  }
  # create object
  x <- create_weight_test_inputs(c(50, -50))
  cache <- cachem::cache_mem()
  run_weight_test(x, 0.3, cache, try_gurobi = TRUE)
  n1 <- length(ref_values(cache))
  ## changing a weight's importance reuses the best and worst values
  x$ss$weights[[1]]$set_factor(80)
  run_weight_test(x, 0.3, cache, try_gurobi = TRUE)
  n2 <- length(ref_values(cache))
  ## changing a weight's sign recalculates the values for all objectives
  x$ss$weights[[2]]$set_factor(50)
  run_weight_test(x, 0.3, cache, try_gurobi = TRUE)
  n3 <- length(ref_values(cache))
  ## de-selecting a weight recalculates the values for all objectives
  x$ss$weights[[1]]$set_status(FALSE)
  run_weight_test(x, 0.3, cache, try_gurobi = TRUE)
  n4 <- length(ref_values(cache))
  ## re-selecting the weight reuses the values from before
  x$ss$weights[[1]]$set_status(TRUE)
  run_weight_test(x, 0.3, cache, try_gurobi = TRUE)
  n5 <- length(ref_values(cache))
  # run tests
  ## primary objective and the two weights
  expect_equal(n1, 3)
  expect_equal(n2, 3)
  expect_equal(n3, 6)
  ## primary objective and the second weight
  expect_equal(n4, 8)
  expect_equal(n5, 8)
})

test_that("spatial clustering is not reused from the cache", {
  skip_on_ci()
  # create object
  x <- create_weight_test_inputs(c(50))
  x$ss$weights[[1]]$set_status(FALSE)
  cache <- cachem::cache_mem()
  r1 <- run_weight_test(x, 0.3, cache, boundary_gap = 0)
  n1 <- length(cache$keys())
  r2 <- run_weight_test(x, 0.3, cache, boundary_gap = 0.5)
  n2 <- length(cache$keys())
  r3 <- run_weight_test(x, 0.3, cachem::cache_mem(), boundary_gap = 0.5)
  # run tests
  ## spatial clustering reduces the budget for the initial solution,
  ## so a new initial solution is generated
  expect_equal(n1, 1)
  expect_equal(n2, 2)
  expect_equal(r2$values, r3$values)
  ## clustered is only set when spatial clustering is performed
  expect_identical(r1$clustered, NA)
  expect_true(r2$clustered %in% c(TRUE, FALSE))
})
