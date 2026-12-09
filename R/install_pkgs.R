#' @title Install (Missing) Packages
#'
#' @description
#' `extract_pkgs()` extracts required package from various objects, including
#' [TaskGenerator], [Learner], [Measure] and objects from
#' extension packages such as \CRANpkg{mlr3pipelines} or \CRANpkg{mlr3filters}.
#' If applied on a list, the function is called recursively on all elements.
#'
#' `install_pkgs()` calls `extract_pkgs()` internally and proceeds with the
#' installation of extracted packages.
#'
#' @details
#' The packages are installed with [pak::pkg_install()], so every package reference understood by \CRANpkg{pak} can be
#' used.
#' A plain package name is installed from CRAN.
#' A reference with a forward slash ('/') is a repository on GitHub in the format `"<user>/<repo>"`,
#' optionally followed by a branch, tag, or commit (`"<user>/<repo>@<ref>"`) or a pull request (`"<user>/<repo>#<number>"`).
#' If a package is given both by its name and as a repository, the repository is installed.
#'
#' \CRANpkg{mlr3} itself is never installed or updated, unless it is requested with an explicit reference,
#' e.g. `"mlr-org/mlr3@main"`.
#'
#' @param x (any)\cr
#'   Object with package information (or a list of such objects).
#' @param ... (any)\cr
#'   Additional arguments passed down to [pak::pkg_install()].
#'   Arguments `lib`, `upgrade`, and `ask` are often important in this context.
#'
#' @return `extract_pkgs()` returns a `character()` of package strings,
#'   `install_pkgs()` returns the names of the packages passed to \CRANpkg{pak} invisibly.
#'
#' @export
#' @examples
#' extract_pkgs(lrns(c("regr.rpart", "regr.featureless")))
install_pkgs = function(x, ...) {
  require_namespaces("pak")

  # build initial table
  tab = data.table(pkg = extract_pkgs(x))
  set(tab, j = "github", value = grepl("/", tab$pkg, fixed = TRUE))
  # a reference is a branch, tag, or commit after "@" or a pull request after "#"
  set(tab, j = "reference", value = grepl("[@#]", tab$pkg))
  set(tab, j = "name", value = sub("[@#].*$", "", map_chr(strsplit(tab$pkg, "/", fixed = TRUE), tail, 1L)))

  # filter duplicates, keep github versions
  setkeyv(tab, c("github", "reference", "name"))
  tab = unique(tab, by = "name", fromLast = TRUE)

  # never update self, unless a reference is requested explicitly
  tab = tab[get("name") != "mlr3" | get("reference")]

  if (nrow(tab)) {
    pak::pkg_install(tab$pkg, ...)
  }

  # return names of extracted packages
  invisible(tab$name)
}

#' @rdname install_pkgs
#' @export
extract_pkgs = function(x) {
  UseMethod("extract_pkgs")
}

#' @rdname install_pkgs
#' @export
extract_pkgs.character = function(x) {
  x
}

#' @rdname install_pkgs
#' @export
extract_pkgs.default = function(x) {
  error_input("Cannot extract packages from an object of class '%s'", class(x)[1L])
}

#' @rdname install_pkgs
#' @export
# nolint next
extract_pkgs.R6 = function(x) {
  get0("packages", envir = x, inherits = FALSE, ifnotfound = character())
}

#' @rdname install_pkgs
#' @export
# nolint next
extract_pkgs.list = function(x) {
  unique(unlist(lapply(x, extract_pkgs), recursive = FALSE, use.names = FALSE)) %??% character()
}

#' @rdname install_pkgs
#' @export
# nolint next
extract_pkgs.ResampleResult = function(x) {
  extract_pkgs(x$learner)
}

#' @rdname install_pkgs
#' @export
# nolint next
extract_pkgs.BenchmarkResult = function(x) {
  extract_pkgs(x$learners$learner)
}
