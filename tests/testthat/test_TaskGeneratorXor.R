test_that("xor requires at least two dimensions", {
  skip_if_not_installed("mlbench")
  gen = tgen("xor")
  expect_equal(gen$param_set$default$d, 2L)
  expect_equal(gen$generate(10)$feature_names, c("x1", "x2"))
  expect_error(tgen("xor", d = 1), "d")
  expect_equal(tgen("xor", d = 3)$generate(10)$feature_names, c("x1", "x2", "x3"))
})
