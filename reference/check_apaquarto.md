# Check whether a project's apaquarto extension is current

Compares the version of the apaquarto extension in a project with the
latest version on GitHub. Each project has its own copy of the
extension, which stays as it is until you update it with
[`install_apaquarto()`](https://wjschne.github.io/apa7/reference/install_apaquarto.md).

## Usage

``` r
check_apaquarto(path = ".")
```

## Arguments

- path:

  folder of the project or of a document in it. The default is the
  working directory.

## Value

A list, invisibly, with the `installed` and `latest` versions (`NA` if
not found) and `current`: `TRUE`, `FALSE`, or `NA` if either version was
not found.

## Details

The check needs an internet connection. It downloads one small public
file from GitHub, and changes nothing in the project. Without a
connection, or if the project does not have the extension, a message
says so.

## Examples

``` r
if (FALSE) { # \dontrun{
check_apaquarto()
} # }
```
