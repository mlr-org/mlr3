# Install (Missing) Packages

`extract_pkgs()` extracts required package from various objects,
including
[TaskGenerator](https://mlr3.mlr-org.com/dev/reference/TaskGenerator.md),
[Learner](https://mlr3.mlr-org.com/dev/reference/Learner.md),
[Measure](https://mlr3.mlr-org.com/dev/reference/Measure.md) and objects
from extension packages such as
[mlr3pipelines](https://CRAN.R-project.org/package=mlr3pipelines) or
[mlr3filters](https://CRAN.R-project.org/package=mlr3filters). If
applied on a list, the function is called recursively on all elements.

`install_pkgs()` calls `extract_pkgs()` internally and proceeds with the
installation of extracted packages.

## Usage

``` r
install_pkgs(x, ...)

extract_pkgs(x)

# S3 method for class 'character'
extract_pkgs(x)

# Default S3 method
extract_pkgs(x)

# S3 method for class 'R6'
extract_pkgs(x)

# S3 method for class 'list'
extract_pkgs(x)

# S3 method for class 'ResampleResult'
extract_pkgs(x)

# S3 method for class 'BenchmarkResult'
extract_pkgs(x)
```

## Arguments

- x:

  (any)  
  Object with package information (or a list of such objects).

- ...:

  (any)  
  Additional arguments passed down to
  [`pak::pkg_install()`](https://pak.r-lib.org/reference/pkg_install.html).
  Arguments `lib`, `upgrade`, and `ask` are often important in this
  context.

## Value

`extract_pkgs()` returns a
[`character()`](https://rdrr.io/r/base/character.html) of package
strings, `install_pkgs()` returns the names of the packages passed to
[pak](https://CRAN.R-project.org/package=pak) invisibly.

## Details

The packages are installed with
[`pak::pkg_install()`](https://pak.r-lib.org/reference/pkg_install.html),
so every package reference understood by
[pak](https://CRAN.R-project.org/package=pak) can be used. A plain
package name is installed from CRAN. A reference with a forward slash
('/') is a repository on GitHub in the format `"<user>/<repo>"`,
optionally followed by a branch, tag, or commit
(`"<user>/<repo>@<ref>"`) or a pull request
(`"<user>/<repo>#<number>"`). If a package is given both by its name and
as a repository, the repository is installed.

[mlr3](https://CRAN.R-project.org/package=mlr3) itself is never
installed or updated, unless it is requested with an explicit reference,
e.g. `"mlr-org/mlr3@main"`.

## Examples

``` r
extract_pkgs(lrns(c("regr.rpart", "regr.featureless")))
#> [1] "mlr3"  "rpart" "stats"
```
