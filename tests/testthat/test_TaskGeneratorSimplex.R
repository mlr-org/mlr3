test_that("simplex reports the number of rows", {
  skip_if_not_installed("mlbench")
  task = tgen("simplex")$generate(30)
  expect_equal(task$nrow, 16L)
  expect_equal(task$id, "simplex_16")

  task = tgen("simplex", d = 1)$generate(3)
  expect_equal(task$nrow, 4L)
  expect_equal(task$id, "simplex_4")

  expect_error(tgen("simplex")$generate(3), "0 for n = 3 and d = 3", class = "Mlr3ErrorInput")
  expect_error(tgen("simplex", d = 10)$generate(500), "0 for n = 500 and d = 10", class = "Mlr3ErrorInput")
})
