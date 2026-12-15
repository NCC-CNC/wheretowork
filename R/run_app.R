#' Run the Shiny Application
#'
#' @param ... arguments to pass to golem_opts.
#' See `?golem::get_golem_options` for more details.
#' @inheritParams shiny::shinyApp
#'
#' @export
run_app <- function(onStart = purrr::partial(
                      eval, expr = app_global, envir = globalenv()
                    ),
                    options = list(),
                    enableBookmarking = "disable",
                    uiPattern = "/",
                    ...) {
  # check front-end packages are installed
  check_app_installed()
  # launch app
  golem::with_golem_options(
    app = shiny::shinyApp(
      ui = app_ui,
      server = app_server,
      onStart = onStart,
      options = options,
      enableBookmarking = enableBookmarking,
      uiPattern = uiPattern
    ),
    golem_opts = list(...)
  )
}

#' Front-end packages
#'
#' Packages needed to run the application, as listed in the
#' `Config/Needs/app` field of the package `DESCRIPTION` file. These are
#' suggested rather than imported so that the package can be installed for
#' scripted workflows without the front end.
#'
#' @return `character` vector of package names with version requirements
#'   (e.g., `"shiny (>= 1.9.1)"`).
#'
#' @noRd
app_packages <- function() {
  x <- utils::packageDescription("wheretowork", fields = "Config/Needs/app")
  ## R CMD build re-wraps long DESCRIPTION fields, which can insert line
  ## breaks inside an entry (e.g., "DT (>=\n0.33)"), so normalize whitespace
  x <- gsub("\\s+", " ", x)
  x <- trimws(strsplit(x, ",", fixed = TRUE)[[1]])
  x[nzchar(x)]
}

#' Check front-end packages are installed
#'
#' Throw an error (or, in an interactive session, offer to install them) if
#' packages needed by the front end are not installed.
#'
#' @param pkgs `character` packages to check, optionally with version
#'   requirements. Defaults to all front-end packages (`app_packages()`).
#'
#' @param call `environment` used in error messages.
#'
#' @return Invisible `TRUE`.
#'
#' @noRd
check_app_installed <- function(pkgs = app_packages(),
                                call = rlang::caller_env()) {
  rlang::check_installed(
    pkgs,
    reason = "for the Where To Work front end.",
    call = call
  )
  invisible(TRUE)
}
