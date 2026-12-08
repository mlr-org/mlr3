test_that("extract_pkgs works", {
  skip_if_not_installed("remotes")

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
    extract_pkgs(rr),
    c("mlr3", "stats")
  )

  expect_set_equal(
    extract_pkgs(list(lrns(c("regr.rpart", "regr.featureless")))),
    c("mlr3", "rpart", "stats")
  )
})

test_that("extract_pkgs and install_pkgs work on empty input", {
  skip_if_not_installed("remotes")

  expect_identical(extract_pkgs(list()), character())
  expect_identical(extract_pkgs(list(list())), character())
  expect_character(install_pkgs(list()), len = 0L)
  expect_character(install_pkgs(character()), len = 0L)
})

test_that("extract_pkgs fails for unsupported objects", {
  expect_error(extract_pkgs(NULL), "class 'NULL'", class = "Mlr3ErrorInput")
  expect_error(extract_pkgs(list(lrn("regr.rpart"), 1)), "class 'numeric'", class = "Mlr3ErrorInput")
})

test_that("install_pkgs does not update mlr3 from a repository with a reference", {
  skip_if_not_installed("remotes")

  expect_character(install_pkgs(c("mlr-org/mlr3@main", "mlr-org/mlr3#1", "mlr3")), len = 0L)
})
