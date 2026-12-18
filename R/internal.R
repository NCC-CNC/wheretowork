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

# copied from prioritizr::internal_eval_rare_richness_importance
prioritizr_internal_eval_rare_richness_importance <- function(
  x,
  indices,
  rescale
) {
  assertthat::assert_that(
    inherits(x, "ConservationProblem"),
    prioritizr::number_of_zones(x) == 1,
    is.integer(indices),
    length(indices) > 0,
    assertthat::is.flag(rescale)
  )
  # calculate rarity weighted richness for each selected planning unit
  out <- rare_richness_values(x, indices)
  # rescale values if specified
  if (rescale) {
    rescale_ind <- is.finite(out) & (abs(out) > 1e-10)
    out[rescale_ind] <- scales::rescale(out[rescale_ind], to = c(0.01, 1))
  }
  # return result
  out
}

#' Rarity weighted richness values
#'
#' Unscaled rarity weighted richness of planning units, calculated as
#' `prioritizr::eval_rare_richness_importance()` does, but on the non-zero
#' values of the sparse feature data only. prioritizr makes dense
#' features x planning units matrices (`apply()` over the rows, and the
#' row maxima and totals repeated for every planning unit), which do not fit
#' in memory at national scale. Each non-zero value is divided by its
#' feature's maximum and then by its feature's total, in the same order as
#' prioritizr, and zero values stay zero, so the results are the same.
#'
#' @param x [prioritizr::problem()] object with a single zone.
#'
#' @param indices `integer` planning unit indices.
#'
#' @return `numeric` vector with a value for each planning unit in `indices`.
#'
#' @noRd
rare_richness_values <- function(x, indices) {
  rij <- x$data$rij_matrix[[1]]
  rs <- x$feature_abundances_in_total_units()
  # row maxima, as apply(rij, 1, max, na.rm = TRUE) (implicit zeros count
  # unless a row has a value in every column)
  rij_t <- Matrix::t(rij)
  m <- vapply(seq_len(nrow(rij)), function(i) {
    v <- rij_t@x[seq.int(rij_t@p[i] + 1, length.out = rij_t@p[i + 1] -
                           rij_t@p[i])]
    if (length(v) < ncol(rij)) v <- c(v, 0)
    max(v, na.rm = TRUE)
  }, numeric(1))
  rm(rij_t)
  # select planning units (no copy if all of them, in order)
  if (identical(as.integer(indices), seq_len(ncol(rij)))) {
    out <- rij
  } else {
    out <- rij[, indices, drop = FALSE]
  }
  out <- methods::as(out, "dgCMatrix")
  r <- out@i + 1L
  ## account for divide by zero issues result in NaNs
  v <- out@x / m[r]
  v[!is.finite(v)] <- 0
  ## account for divide by zero issues result in NaNs
  v <- v / rs[r, 1]
  v[!is.finite(v)] <- 0
  out@x <- v
  Matrix::colSums(out)
}

#' Rarity weighted richness importance
#'
#' Same as `prioritizr::eval_rare_richness_importance(x, solution)` for a
#' `numeric` solution, using [rare_richness_values()] so it fits in memory
#' at national scale.
#'
#' @param x [prioritizr::problem()] object with a single zone.
#'
#' @param solution `numeric` solution vector.
#'
#' @return `numeric` vector of importance values for each planning unit.
#'
#' @noRd
eval_rare_richness_importance_sparse <- function(x, solution) {
  assertthat::assert_that(
    inherits(x, "ConservationProblem"),
    prioritizr::number_of_zones(x) == 1,
    is.numeric(solution),
    length(solution) == x$number_of_planning_units()
  )
  indices <- which(solution > 1e-10)
  out <- rare_richness_values(x, indices)
  rescale_ind <- is.finite(out) & (abs(out) > 1e-10)
  out[rescale_ind] <- scales::rescale(out[rescale_ind], to = c(0.01, 1))
  status <- rep(0, x$number_of_planning_units())
  status[indices] <- out
  status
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
#' @param threads `integer` number of threads for Gurobi. Ignored by CBC.
#'   Defaults to 1, which is also Gurobi's default in prioritizr.
#'
#' @param control `list` of extra Gurobi parameters (e.g.
#'   `list(Method = 2, NoRelHeurTime = 3600)`). Ignored by CBC.
#'   Defaults to an empty list (Gurobi's defaults).
#'
#' @param ... arguments passed to the solver.
#'
#' @return An updated version of `x` with the solver added.
#'
#' @noRd
add_wtw_solver <- function(x, try_gurobi, threads = 1, control = list(),
                           ...) {
  if (isTRUE(try_gurobi)) {
    prioritizr::add_gurobi_solver(x, threads = threads, control = control,
                                  ...)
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
