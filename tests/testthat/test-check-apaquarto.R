# check_apaquarto() (the tests do not use the internet)

make_project <- function(version = "version: 7.0.2", extension = "wjschne/apaquarto", env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  folder <- file.path(root, "_extensions", extension)
  dir.create(folder, recursive = TRUE)
  writeLines(c("title: APA", version, "quarto-required: \">=1.9.0\""), file.path(folder, "_extension.yml"))
  root
}

test_that("check_apaquarto() compares versions", {
  skip_if_not_installed("withr")
  root <- make_project()
  local_mocked_bindings(latest_apaquarto_version = \() "7.10.0")
  # (7.10 is later than 7.9)
  expect_message(check_apaquarto(root), "apaquarto 7.0.2, but 7.10.0 is available")
  expect_message(check_apaquarto(root), "install_apaquarto()", fixed = TRUE)
  expect_message(check_apaquarto(root), "the working directory")
  expect_message(check_apaquarto(make_project("version: 7.10.0")), "7.10.0 is current")
  expect_message(check_apaquarto(make_project("version: 7.11")), "is current")
  result <- suppressMessages(check_apaquarto(root))
  expect_equal(result, list(installed = "7.0.2", latest = "7.10.0", current = FALSE))
})

test_that("check_apaquarto() gives no error when a version cannot be found", {
  skip_if_not_installed("withr")
  local_mocked_bindings(latest_apaquarto_version = \() NA_character_)
  expect_message(check_apaquarto(make_project()), "could not be read from GitHub")
  expect_identical(suppressMessages(check_apaquarto(make_project()))$current, NA)
  expect_message(check_apaquarto(withr::local_tempdir()), "was not found")
  expect_message(check_apaquarto(make_project("author: Someone")), "does not say which version")
  expect_error(check_apaquarto("no such folder"), "must be a folder")
})

test_that("the extension is found from a document's folder", {
  skip_if_not_installed("withr")
  root <- make_project(extension = "apaquarto")
  chapter <- file.path(root, "chapters", "one")
  dir.create(chapter, recursive = TRUE)
  # Without a project, Quarto does not look in the folders above
  expect_null(find_apaquarto(chapter))
  file.create(file.path(root, "_quarto.yml"))
  expect_match(find_apaquarto(chapter), "_extensions/apaquarto/_extension.yml", fixed = TRUE)
  # Folders above the project do not count
  file.create(file.path(chapter, "_quarto.yml"))
  expect_null(find_apaquarto(chapter))
})

test_that("versions are read from _extension.yml", {
  expect_equal(extension_version("version: \"7.3.3\" # latest"), "7.3.3")
  expect_equal(extension_version("version: 7.3.3"), "7.3.3")
  expect_identical(extension_version("version: next"), NA_character_)
  expect_identical(extension_version(character(0)), NA_character_)
})
