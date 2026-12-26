# Development versions of easystats packages (TEST-7)
#
# A bug that is fixed only in a development version is still in the CRAN
# version, so its test must not run for development versions.

is_dev_version <- function(package) {
  # Development versions of easystats have a fourth number (e.g., 0.32.0.1)
  length(unlist(utils::packageVersion(package))) > 3
}

skip_if_dev_version <- function(package) {
  testthat::skip_if(is_dev_version(package), paste(package, "is a development version, which has the fix"))
}
