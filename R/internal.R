#' All elements inherit
#'
#' Check if all elements in a `list` object inherit from a class.
#'
#' @param x `list` object.
#'
#' @param class `character` class name.
#
#' @return `logical` indicating if all elements in `x` inherit from `class`.
#'
#' @noRd
all_list_elements_inherit <- function(x, class) {
  assertthat::assert_that(
    is.list(x),
    is.character(class),
    assertthat::noNA(class)
  )
  all(vapply(x, inherits, logical(1), class))
}

assertthat::on_failure(all_list_elements_inherit) <- function(call, env) {
  paste0("all ", deparse(call$x), " do not inherit from", deparse(call$class))
}

# Return the correct new line character symbol for the system
nl <- function() {
  ifelse(identical(.Platform$OS.type, "unix"), "\n", "\n\r")
}

# alias for dplyr::n_distinct()
n_distinct <- function(x) {
  length(unique(x))
}

# alias for dplyr::last()
last <- function(x) {
  x[[length(x)]]
}

# alias for roxygen2:::`%||%`
`%||%` <- function(a, b) {
  if (length(a) > 0) {
    return(a)
  } else {
    return(b)
  }
}

# alias for (x - mean(x)) / sd(x)
zscale <- function(x) {
  sdx <- stats::sd(x, na.rm = TRUE)
  if (!is.finite(sdx) || isTRUE(sdx < 1e-5)) {
    sdx <- 1
  }
  (x - mean(x, na.rm = TRUE)) / sdx
}

#' Example include names
#'
#' Import example include names for simulating [Include] objects.
#'
#' @return A [tibble()] object.
#'
#' @noRd
example_include_names <- function() {
  # import data
  out <- tibble::as_tibble(
    utils::read.table(
      system.file(
        "extdata",
        "data",
        "example-includes.csv",
        package = "wheretowork"
      ),
      stringsAsFactors = FALSE,
      sep = ",",
      header = TRUE
    )
  )
  # return only valid names
  out[!grepl(".", out$name, fixed = TRUE), , drop = TRUE]
}

#' Example exclude names
#'
#' Import example exclude names for simulating [Exclude] objects.
#'
#' @return A [tibble()] object.
#'
#' @noRd
example_exclude_names <- function() {
  # import data
  out <- tibble::as_tibble(
    utils::read.table(
      system.file(
        "extdata",
        "data",
        "example-excludes.csv",
        package = "wheretowork"
      ),
      stringsAsFactors = FALSE,
      sep = ",",
      header = TRUE
    )
  )
  # return only valid names
  out[!grepl(".", out$name, fixed = TRUE), , drop = TRUE]
}

#' Example weight names
#'
#' Import example weight names for simulating [Weight] objects.
#'
#' @return A [tibble()] object.
#'
#' @noRd
example_weight_names <- function() {
  # import data
  out <- tibble::as_tibble(
    utils::read.table(
      system.file(
        "extdata",
        "data",
        "example-weights.csv",
        package = "wheretowork"
      ),
      stringsAsFactors = FALSE,
      sep = ",",
      header = TRUE
    )
  )
  # return only valid names
  out[!grepl(".", out$name, fixed = TRUE), , drop = TRUE]
}

#' Example theme names
#'
#' Import species data and prepare it for simulating [Theme] objects.
#'
#' @return A [tibble()] object.
#'
#' @noRd
example_theme_names <- function() {
  # import data
  suppressMessages({
    d <-
      readxl::read_excel(
        system.file(
          "extdata",
          "data",
          "Clements-Checklist-v2019-August-2019.xlsx",
          package = "wheretowork"
        ),
        sheet = 1
      )
  })
  # format column names
  d <- stats::setNames(d, gsub(" ", "_", tolower(names(d)), fixed = TRUE))
  d <- tibble::as_tibble(d)
  # select relevant columns
  d <- d[, c("english_name", "family")]
  # subset to include only species with English common names
  d <- stats::na.omit(d)
  # remove invalid names
  valid <- c(
    !grepl(".", d$english_name, fixed = TRUE) &
      !grepl(".", d$family, fixed = TRUE)
  )
  d <- d[valid, , drop = FALSE]
  # remove duplicates
  d <- d[!duplicated(d$english_name), ]
  # extract English family names
  d$family <-
    gsub(
      "[\\(\\)]",
      "",
      regmatches(d$family, gregexpr("\\(.*?\\)", d$family))
    )
  # rename columns for output
  d <- stats::setNames(d, c("feature", "theme"))
  # return result
  d
}

#' Make valid names
#'
#' Coerce a `character` vector to valid field/layer names for a spatial or
#' raster dataset.
#'
#' @param x `character` object.
#'
#' @return `character` object.
#'
#' @noRd
make_valid_names <- function(x) {
  assertthat::assert_that(
    is.character(x),
    assertthat::noNA(x)
  )
  x <- make.names(x)
  x <- gsub(pattern = ".", replacement = "_", x, fixed = TRUE)
  x <- gsub(pattern = "(_)\\1+", replacement = "\\1", x)
  x <- gsub(pattern = ".", replacement = "_", x, fixed = TRUE)
  x
}

#' Extract color opacity
#'
#' Extract the opacity from a hexadecimal color (i.e.`#RRGGBBAA`).
#'
#' @param x `character` object.
#'
#' @return `numeric` values between zero and one.
#'
#' @noRd
color_opacity <- function(x) {
  assertthat::assert_that(is.character(x))
  nc <- nchar(x)
  nc9 <- nc == 9
  out <- numeric(length(x))
  out[nc == 7] <- 1
  out[nc9] <- strtoi(substr(x[nc9], 8, 9), base = 16) / 255
  out
}

#' Wrap text
#'
#' Wrap text for displaying in the application.
#'
#' @param x `character` vector
#'
#' @return `character` vector
#'
#' @noRd
wrap_text <- function(x) {
  paste0(
    "<div class=\"cell-text\"><span>",
    gsub("[^[:alnum:]\\%\\s]", "</span>&nbsp;<span>", x),
    "</span></div>"
  )
}

#' Convert object to ASCII characters
#'
#' Convert characters in an object to ASCII. Special characters (e.g. accented
#' characters such as \code{é}, \code{è}, \code{ç}, \code{ê}, \code{ù},
#' \code{ì}) are transliterated to their closest ASCII equivalents using ICU
#' rules. Any remaining non-ASCII characters are stripped.
#'
#' @param x Object (e.g. `list` or `character` vector).
#'
#' @return Object with character values converted to ASCII.
#'
#' @noRd
enc2ascii <- function(x) {
  if (inherits(x, "character")) {
    x <- stringi::stri_trans_general(x, "Latin-ASCII")
    iconv(x, from = "UTF-8", to = "ascii", sub = "")
  } else if (inherits(x, "list")) {
    lapply(x, enc2ascii)
  } else {
    x
  }
}

#' Add solver
#'
#' Add a solver to a prioritization problem, using Gurobi if requested
#' and CBC otherwise.
#'
#' @param x [prioritizr::problem()] or [prioritizr::multi_problem()] object.
#'
#' @param try_gurobi `logical` value indicating if Gurobi should be used.
#'
#' @param ... arguments passed to the solver.
#'
#' @return An updated version of `x` with the solver added.
#'
#' @noRd
add_wtw_solver <- function(x, try_gurobi, ...) {
  if (isTRUE(try_gurobi)) {
    prioritizr::add_gurobi_solver(x, ...)
  } else {
    prioritizr::add_cbc_solver(x, ...)
  }
}

#' Check solution meets constraints
#'
#' Check that a solution meets a set of linear constraints, allowing for
#' small numerical differences. This is used to check that the solution from
#' the spatial clustering pass is valid, because a solver that reaches its
#' time limit without finding a feasible solution can return values
#' that do not meet the constraints (#469).
#'
#' @param solution `numeric` vector with the solution values for each
#'   planning unit.
#'
#' @param data `matrix` or `Matrix` object with a row for each constraint
#'   and a column for each planning unit.
#'
#' @param threshold `numeric` vector with the threshold for each constraint.
#'
#' @param sense `character` vector with the sense for each constraint
#'   (`">="` or `"<="`).
#'
#' @return A `logical` value indicating if all constraints are met.
#'
#' @noRd
solution_meets_constraints <- function(solution, data, threshold, sense) {
  held <- as.numeric(data %*% solution)
  tol <- 1e-6 * pmax(1, abs(threshold))
  all(ifelse(sense == ">=", held >= threshold - tol, held <= threshold + tol))
}

#' Calculate clustering radius
#'
#' Calculate the number of times that a solution is averaged over
#' neighboring planning units when calculating clustering scores (see
#' [cluster_solution()]), based on the spatial clustering setting. This
#' increases geometrically from 4 (when `boundary_gap` is close to 0) to 32
#' (when `boundary_gap` is 1), so that higher settings promote larger
#' clusters. Values below 4 are not used because they can produce less
#' clustering than a radius of 4 (#469).
#'
#' @param boundary_gap `numeric` spatial clustering setting (proportion,
#'   ranging between 0 and 1).
#'
#' @return An `integer` radius.
#'
#' @noRd
clustering_radius <- function(boundary_gap) {
  as.integer(round(4 * 8^min(max(boundary_gap, 0), 1)))
}

#' Promote spatial clustering in a solution
#'
#' Improve the spatial clustering of a solution by re-selecting planning
#' units, whilst ensuring that the new solution performs no worse than the
#' original solution (within a tolerance). Each planning unit is given a
#' clustering score by repeatedly averaging the solution over the planning
#' unit and its neighbors, so that planning units in and around dense
#' clusters of selected planning units have higher scores. A new solution
#' is then generated by maximizing the total score of the selected planning
#' units (using [prioritizr::add_linear_penalties()]), subject to the
#' feature targets, a cost budget, any additional linear constraints, and
#' the locked in/out planning units. Since the scores depend on the
#' solution, this is repeated using the new solution until it no longer
#' changes, or `max_passes` is reached. Because the scores are linear
#' (unlike pair-wise connectivity penalties), each pass can be solved
#' quickly by CBC as well as Gurobi (#469).
#'
#' Each pass uses the previous solution as a starting solution, which always
#' meets the constraints. If a pass fails or returns a solution that does
#' not meet the constraints (e.g. if the solver reaches its time limit),
#' then the previous solution is returned.
#'
#' @param solution `numeric` vector with the solution to improve (binary
#'   values for each planning unit). It must meet all of the constraints.
#'
#' @param boundary_data [Matrix::sparseMatrix()] containing the boundary data,
#'   used to identify neighboring planning units.
#'
#' @param theme_data [Matrix::sparseMatrix()] containing the theme data.
#'
#' @param targets `numeric` vector with the target (goal) for each feature
#'   (row) in `theme_data`.
#'
#' @param tolerance `numeric` proportion that the amount held for a feature
#'   can be reduced by, for features that do not meet their target in
#'   `solution`. Features that meet their target in `solution` must
#'   continue to meet it.
#'
#' @param cost `numeric` vector with the cost of each planning unit.
#'
#' @param budget `numeric` maximum total cost of the new solution.
#'
#' @param data `matrix` or `Matrix` object with a row for each additional
#'   linear constraint (e.g. for weights) and a column for each planning
#'   unit.
#'
#' @param threshold `numeric` vector with the threshold for each row in
#'   `data`.
#'
#' @param sense `character` vector with the sense for each row in `data`
#'   (`">="` or `"<="`).
#'
#' @param locked_in `logical` vector indicating which planning units must
#'   be selected.
#'
#' @param locked_out `logical` vector indicating which planning units must
#'   not be selected.
#'
#' @param try_gurobi `logical` value indicating if Gurobi should be used.
#'
#' @param verbose `logical` value indicating if solver output should be
#'   displayed.
#'
#' @param gap `numeric` relative optimality gap for each pass.
#'
#' @param time_limit `numeric` total time limit (seconds) for all passes.
#'
#' @param radius `integer` number of times that the solution is averaged
#'   over neighboring planning units to calculate the clustering scores.
#'   Larger values promote larger clusters (see [clustering_radius()]).
#'
#' @param max_passes `integer` maximum number of passes. Defaults to 3.
#'
#' @return A `numeric` vector with the new solution.
#'
#' @noRd
cluster_solution <- function(solution,
                             boundary_data,
                             theme_data,
                             targets,
                             tolerance,
                             cost,
                             budget,
                             data,
                             threshold,
                             sense,
                             locked_in,
                             locked_out,
                             try_gurobi,
                             verbose,
                             gap,
                             time_limit,
                             radius,
                             max_passes = 3) {
  # a problem cannot be built without any features
  if (nrow(theme_data) == 0) return(solution)

  # prepare adjacency data for neighboring planning units
  adj_data <- methods::as(boundary_data, "generalMatrix")
  Matrix::diag(adj_data) <- 0
  adj_data <- Matrix::drop0(adj_data)
  adj_data@x <- rep(1, length(adj_data@x))
  n_neighbors <- Matrix::rowSums(adj_data)

  # calculate feature targets, so that features that meet their targets
  # continue to meet them, and other features can only be reduced by
  # the tolerance (never requiring more than the solution already holds)
  held <- as.numeric(theme_data %*% solution)
  main_targets <- ifelse(
    held >= targets,
    targets,
    floor(held * (1 - tolerance) * 1e+3) / 1e+3
  )
  main_targets <- pmax(pmin(main_targets, held), 0)

  # prepare feature data
  features <- data.frame(
    id = seq_len(nrow(theme_data)),
    name = paste0("F", seq_len(nrow(theme_data)))
  )
  manual_targets <- tibble::tibble(
    feature = features$name,
    type = "absolute",
    sense = ">=",
    target = main_targets
  )

  # set time limit for each pass
  pass_time_limit <- max(1, floor(time_limit / max_passes))

  # improve solution
  curr_solution <- solution
  for (i in seq_len(max_passes)) {
    ## calculate clustering scores
    score <- curr_solution
    for (j in seq_len(radius)) {
      score <- as.numeric((adj_data %*% score + score) / (n_neighbors + 1))
    }
    score_range <- range(score)
    if (diff(score_range) < 1e-10) break
    score <- (score - score_range[1]) / diff(score_range)
    ## build problem
    p <-
      suppressWarnings(prioritizr::problem(
        rep(0, length(cost)), features, theme_data
      )) %>%
      prioritizr::add_min_set_objective() %>%
      prioritizr::add_manual_targets(manual_targets) %>%
      prioritizr::add_linear_penalties(penalty = -1, data = score) %>%
      prioritizr::add_linear_constraints(
        threshold = budget, sense = "<=", data = cost
      ) %>%
      prioritizr::add_binary_decisions()
    for (k in seq_len(nrow(data))) {
      p <- prioritizr::add_linear_constraints(
        p, threshold = threshold[[k]], sense = sense[[k]],
        data = as.numeric(data[k, ])
      )
    }
    if (any(locked_in)) {
      p <- prioritizr::add_locked_in_constraints(p, locked_in)
    }
    if (any(locked_out)) {
      p <- prioritizr::add_locked_out_constraints(p, locked_out)
    }
    p <- add_wtw_solver(
      p, try_gurobi = try_gurobi, verbose = verbose,
      gap = gap, time_limit = pass_time_limit,
      start_solution = curr_solution
    )
    ## generate solution
    new_solution <- try(
      round(c(prioritizr::solve.ConservationProblem(p, run_checks = FALSE))),
      silent = TRUE
    )
    ## if the solver failed or returned a solution that does not meet the
    ## constraints, then keep the previous solution
    if (
      inherits(new_solution, "try-error") ||
      !solution_meets_constraints(
        new_solution,
        rbind(theme_data, cost, data),
        c(main_targets, budget, threshold),
        c(rep(">=", nrow(theme_data)), "<=", sense)
      ) ||
      any(new_solution[locked_in] < 0.5) ||
      any(new_solution[locked_out] > 0.5)
    ) {
      break
    }
    ## stop if the solution no longer changes
    if (all(new_solution == curr_solution)) break
    curr_solution <- new_solution
  }

  # return solution
  curr_solution
}
