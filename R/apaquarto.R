# APA-style documents with apaquarto ----

#' Run shiny app to make a document in APA style via Quarto
#'
#' A wrapper for `shiny::runGitHub` Note that running this function will install any missing packages needed to run the app: bsicons, bslib, conflicted, dplyr, fresh, purrr, ragg, rclipboard, readr, shiny, shinyWidgets, snakecase, svglite, tibble, tidyr, tippy, toastui, yaml
#' @param launch.browser run shiny app in default browser
#' @param ask if `TRUE` (default), ask before installing missing packages. If `FALSE`, install missing packages without asking.
#' @returns Runs a shiny app that creates apaquarto documents
#' @export
#'
#' @examples
#' \dontrun{
#' make_apaquarto()
#' }
make_apaquarto <- function(launch.browser = TRUE, ask = TRUE) {
  # nocov start
  install_missing_packages(
    c(
      "conflicted",
      "toastui",
      "shiny",
      "dplyr",
      "tippy",
      "bslib",
      "bsicons",
      "shinyWidgets",
      "tidyr",
      "purrr",
      "yaml",
      "rclipboard",
      "readr",
      "snakecase",
      "tibble",
      "fresh",
      "ragg",
      "svglite"
    ),
    ask = ask
  )

  shiny::runGitHub(
    repo = "apa7maker",
    username = "wjschne",
    launch.browser = launch.browser
  )
} # nocov end

#' Install the apaquarto extension
#'
#' A wrapper for `quarto::quarto_add_extension`
#' Two separate questions can be asked: whether to install R packages that
#' apaquarto needs (quarto, ragg, and svglite), controlled by `ask`, and
#' whether to trust and download the extension from GitHub, a question Quarto
#' itself asks, controlled by `no_prompt`.
#'
#' @param no_prompt if `TRUE`, Quarto installs the extension without asking
#'   you to confirm the download. If `FALSE` (default), it asks.
#' @param quiet if `TRUE`, Quarto's messages and warnings are suppressed
#' @param quarto_args character vector of other Quarto command-line arguments, appended to the `quarto add` command
#' @param ask if `TRUE` (default), ask before installing missing R packages (quarto, ragg, and svglite). If `FALSE`, install them without asking.
#'
#' @returns installs the apaquarto Quarto extension
#' @export
#'
#' @examples
#' \dontrun{
#' install_apaquarto()
#' }
install_apaquarto <- function(
  no_prompt = FALSE,
  quiet = FALSE,
  quarto_args = NULL,
  ask = TRUE
) {
  # nocov start
  install_missing_packages(c("quarto", "ragg", "svglite"), ask = ask)

  quarto::quarto_add_extension(
    extension = "wjschne/apaquarto",
    no_prompt = no_prompt,
    quiet = quiet,
    quarto_args = quarto_args
  )
} # nocov end

#' Check whether a project's apaquarto extension is current
#'
#' Compares the version of the apaquarto extension in a project with the latest
#' version on GitHub. Each project has its own copy of the extension, which
#' stays as it is until you update it with [install_apaquarto()].
#'
#' The check needs an internet connection. It downloads one small public file
#' from GitHub, and changes nothing in the project. Without a connection, or if
#' the project does not have the extension, a message says so.
#'
#' @param path folder of the project or of a document in it. The default is the
#'   working directory.
#' @returns A list, invisibly, with the `installed` and `latest` versions
#'   (`NA` if not found) and `current`: `TRUE`, `FALSE`, or `NA` if either
#'   version was not found.
#' @export
#'
#' @examples
#' \dontrun{
#' check_apaquarto()
#' }
check_apaquarto <- function(path = ".") {
  if (!rlang::is_string(path) || !dir.exists(path)) {
    cli::cli_abort("{.arg path} must be a folder that exists.")
  }
  file <- find_apaquarto(path)
  installed <- if (is.null(file)) NA_character_ else extension_version(readLines(file, warn = FALSE))
  result <- list(installed = installed, latest = NA_character_, current = NA)

  if (is.null(file)) {
    cli::cli_inform(c(
      "!" = "The apaquarto extension was not found in {.path {normalizePath(path, winslash = '/')}}.",
      i = "Install it with {.run apa7::install_apaquarto()}."
    ))
    return(invisible(result))
  }
  if (is.na(installed)) {
    cli::cli_inform(c("!" = "{.file {file}} does not say which version of apaquarto it is."))
    return(invisible(result))
  }

  result$latest <- latest_apaquarto_version()
  if (is.na(result$latest)) {
    cli::cli_inform(c(
      "!" = "This project has apaquarto {installed}. The latest version could not be read from GitHub.",
      i = "Check your internet connection."
    ))
    return(invisible(result))
  }

  result$current <- numeric_version(installed) >= numeric_version(result$latest)
  if (result$current) {
    cli::cli_inform(c(v = "apaquarto {installed} is current."))
  } else {
    # The extension is installed in the working directory
    root <- sub("/_extensions/.*$", "", file)
    elsewhere <- root != normalizePath(getwd(), winslash = "/")
    cli::cli_inform(c(
      "!" = "This project has apaquarto {installed}, but {result$latest} is available.",
      # (No link to click if it would install the extension somewhere else)
      i = if (elsewhere) {
        "To update it, make {.path {root}} the working directory, and then run {.code apa7::install_apaquarto()}."
      } else {
        "Update it with {.run apa7::install_apaquarto()}."
      }
    ))
  }
  invisible(result)
}

#' The apaquarto extension that a document in a folder would use
#'
#' Quarto looks in the document's folder, and then in the folders above it, up
#' to the folder of the project (the one with `_quarto.yml`).
#' @returns path of the extension's `_extension.yml`, or `NULL`
#' @keywords internal
#' @noRd
find_apaquarto <- function(path) {
  folder <- normalizePath(path, winslash = "/")
  folders <- folder
  while (dirname(folder) != folder) {
    folder <- dirname(folder)
    folders <- c(folders, folder)
  }
  is_project <- file.exists(file.path(folders, "_quarto.yml")) |
    file.exists(file.path(folders, "_quarto.yaml"))
  # Without a project, only the document's folder counts
  folders <- folders[seq_len(if (any(is_project)) which(is_project)[1] else 1)]
  files <- as.vector(t(outer(
    folders,
    c("wjschne/apaquarto", "apaquarto"),
    \(folder, extension) file.path(folder, "_extensions", extension, "_extension.yml")
  )))
  files <- files[file.exists(files)]
  if (length(files) == 0) NULL else files[1]
}

#' The version in the lines of an extension's `_extension.yml`
#' @returns string, or `NA` if there is no version that can be compared
#' @keywords internal
#' @noRd
extension_version <- function(lines) {
  line <- grep("^version:", lines, value = TRUE)
  if (length(line) == 0) {
    return(NA_character_)
  }
  version <- gsub("^version:|#.*$|[\"'[:space:]]", "", line[1])
  if (is.na(numeric_version(version, strict = FALSE))) NA_character_ else version
}

#' The latest version of apaquarto on GitHub
#' @returns string, or `NA` if it cannot be read
#' @keywords internal
#' @noRd
latest_apaquarto_version <- function() {
  # nocov start
  # (Do not wait a minute, R's default, for a slow connection)
  old <- options(timeout = 10)
  on.exit(options(old))
  lines <- tryCatch(
    suppressWarnings(readLines(
      "https://raw.githubusercontent.com/wjschne/apaquarto/HEAD/_extensions/apaquarto/_extension.yml",
      warn = FALSE
    )),
    error = \(e) character(0)
  )
  extension_version(lines)
} # nocov end

# Installing missing packages ----

# nocov start
# Check for missing packages and offer to install them.
# The list of packages is printed as a message, and the question itself is
# kept short so that it fits on one line in any console (e.g., R on macOS,
# where askYesNo prompts in the console rather than in a dialog box).
install_missing_packages <- function(pkgs, ask = TRUE) {
  need <- pkgs[!vapply(pkgs, rlang::is_installed, logical(1))]
  if (length(need) == 0) {
    return(invisible(need))
  }

  install_call <- paste0(
    "install.packages(c(",
    paste0('"', need, '"', collapse = ", "),
    "))"
  )

  if (ask) {
    if (!interactive()) {
      cli::cli_abort(c(
        "These packages are needed but not installed: {.pkg {need}}.",
        i = "Install them with {.code {install_call}}."
      ), call = NULL)
    }
    cli::cli_inform("These packages are needed but not installed: {.pkg {need}}.")
    response <- utils::askYesNo("Install them now?")
  } else {
    response <- TRUE
  }

  if (isTRUE(response)) {
    utils::install.packages(need)
  } else {
    cli::cli_abort(c(
      "Installation cancelled.",
      i = "To install the missing packages, run {.code {install_call}}."
    ), call = NULL)
  }
  invisible(need)
}
# nocov end
