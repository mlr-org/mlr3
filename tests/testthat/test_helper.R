test_that("weighted_mean_sd", {
  x = c(1, 2, 4, 8)
  expect_equal(weighted_mean_sd(x, NULL), list(mean = mean(x), sd = sd(x)))
  expect_equal(weighted_mean_sd(x, rep(3, 4)), list(mean = mean(x), sd = sd(x)))

  res = weighted_mean_sd(x, c(1, 1, 2, 0))
  expect_equal(res$mean, weighted.mean(x, c(1, 1, 2, 0)))
  expect_equal(res$sd, sqrt(sum(c(1, 1, 2) * (c(1, 2, 4) - 2.75)^2) / (4 - 6 / 4)))
})

test_that("clone_without", {
  learner = lrn("classif.featureless")$train(tsk("iris"))
  learner_clone = clone_without(learner, "state")
  expect_null(learner_clone$state)
  expect_class(learner$model, "classif.featureless_model")
  learner_clone$param_set$values$method = "sample"
  expect_identical(learner$param_set$values$method, "mode")
})

test_that("row_any_na", {
  x = matrix(c(1, NA, 3, 4, 5, 6), nrow = 3L)
  expect_identical(row_any_na(x), c(FALSE, TRUE, FALSE))
  expect_identical(row_any_na(matrix(1:4, nrow = 2L)), c(FALSE, FALSE))
  expect_identical(row_any_na(matrix(numeric(), nrow = 0L, ncol = 2L)), logical())
})

test_that("assert_ordered_set", {
  expect_identical(assert_ordered_set(c("c", "a"), c("a", "b", "c")), c("a", "c"))
  expect_identical(assert_ordered_set(character(), c("a", "b")), character())
  expect_error(assert_ordered_set("d", c("a", "b")), "subset")
})

test_that("translate_types", {
  x = translate_types(c("numeric", "factor", "logical"))
  expect_factor(x, levels = names(mlr_reflections$task_feature_types))
  expect_identical(as.character(x), c("dbl", "fct", "lgl"))
})

test_that("format_angle_brackets", {
  expect_identical(format_angle_brackets(tsk("iris")), "<<TaskClassif:iris>>")
})
