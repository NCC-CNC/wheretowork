# skip tests that need the front-end packages, which are suggested rather than
# imported (see the Config/Needs/app field in DESCRIPTION)
skip_if_app_not_installed <- function() {
  pkgs <- sub("\\s*\\(.*$", "", app_packages())
  for (p in pkgs) {
    testthat::skip_if_not_installed(p)
  }
}
