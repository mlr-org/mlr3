test_that("moons checks the required parameter", {
  gen = tgen("moons")
  expect_equal(gen$generate(10)$nrow, 10L)
  gen$param_set$values$sigma = NULL
  expect_error(gen$generate(10), "sigma")
})
