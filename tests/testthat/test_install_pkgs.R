test_that("extract_pkgs works", {
  skip_if_not_installed("pak")

  # this is a noop, mlr3 is stripped from required packages
  expect_character(install_pkgs("mlr3"), len = 0)

  expect_set_equal(
    extract_pkgs("rpart"),
    "rpart"
  )

  expect_set_equal(
    extract_pkgs(lrn("classif.rpart")),
    c("mlr3", "rpart")
  )

  expect_set_equal(
    extract_pkgs(msr("classif.auc")),
    c("mlr3", "mlr3measures")
  )

  expect_set_equal(
    extract_pkgs(tgen("xor")),
    c("mlr3", "mlbench")
  )

  rr = resample(tsk("mtcars"), lrn("regr.featureless"), rsmp("holdout"))
  expect_set_equal(
    extract_pkgs(rr),
    c("mlr3", "stats")
  )

  bmr = as_benchmark_result(rr)
  expect_set_equal(
    extract_pkgs(bmr),
    c("mlr3", "stats")
  )

  expect_set_equal(
    extract_pkgs(list(lrns(c("regr.rpart", "regr.featureless")))),
    c("mlr3", "rpart", "stats")
  )
})

test_that("extract_pkgs and install_pkgs work on empty input", {
  skip_if_not_installed("pak")

  expect_identical(extract_pkgs(list()), character())
  expect_identical(extract_pkgs(list(list())), character())
  expect_character(install_pkgs(list()), len = 0L)
  expect_character(install_pkgs(character()), len = 0L)
})

test_that("extract_pkgs fails for unsupported objects", {
  expect_error(extract_pkgs(NULL), "class 'NULL'", class = "Mlr3ErrorInput")
  expect_error(extract_pkgs(list(lrn("regr.rpart"), 1)), "class 'numeric'", class = "Mlr3ErrorInput")
})

test_that("install_pkgs filters duplicates and mlr3", {
  skip_if_not_installed("pak")

  installed = NULL
  local_mocked_bindings(pkg_install = function(pkg, ...) installed <<- pkg, .package = "pak")

  expect_character(install_pkgs(c("mlr3", "mlr-org/mlr3")), len = 0L)
  expect_null(installed)

  res = install_pkgs(c("rpart", "mlr3", "mlr-org/mlr3learners", "mlr3learners"))
  expect_set_equal(res, c("rpart", "mlr3learners"))
  expect_set_equal(installed, c("rpart", "mlr-org/mlr3learners"))

  res = install_pkgs(c("mlr-org/mlr3learners", "mlr-org/mlr3learners@some_branch", "mlr-org/mlr3filters#1"))
  expect_set_equal(res, c("mlr3learners", "mlr3filters"))
  expect_set_equal(installed, c("mlr-org/mlr3learners@some_branch", "mlr-org/mlr3filters#1"))

  res = install_pkgs(c("mlr3", "mlr-org/mlr3@some_branch"))
  expect_identical(res, "mlr3")
  expect_identical(installed, "mlr-org/mlr3@some_branch")
})
