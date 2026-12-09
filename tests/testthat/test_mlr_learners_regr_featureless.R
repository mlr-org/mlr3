test_that("autotest", {
  learner = lrn("regr.featureless")
  expect_learner(learner)
  result = run_autotest(learner, exclude = "sanity")
  expect_true(result, info = result$error)
})

test_that("regr.featureless works on featureless task", {
  task = tsk("mtcars")$select(character())
  learner = lrn("regr.featureless")
  rr = resample(task, learner, rsmp("holdout"))
  expect_resample_result(rr)
  expect_number(rr$aggregate())
})

test_that("regr.featureless is not robust by default", {
  task = tsk("mtcars")
  learner = lrn("regr.featureless")
  expect_false(learner$param_set$default$robust)
  expect_equal(learner$param_set$values, named_list())
  expect_equal(learner$train(task)$model$location, mean(task$truth()))

  learner$param_set$values$robust = NULL
  expect_equal(learner$train(task)$model$location, mean(task$truth()))

  learner$param_set$values$robust = TRUE
  expect_equal(unname(learner$train(task)$model$location), median(task$truth()))
})

test_that("regr.featureless quantile prediction works", {
  task = tsk("mtcars")

  learner = lrn("regr.featureless", predict_type = "quantiles", quantiles = c(0.1, 0.5, 0.9), quantile_response = 0.5)

  learner$train(task)
  expect_numeric(learner$model$quantiles, len = 3L)

  pred = learner$predict(task)
  expect_prediction(pred)
  expect_subset("quantiles", pred$predict_types)
  expect_matrix(pred$quantiles, ncols = 3L, nrows = task$nrow, any.missing = FALSE)
  expect_names(colnames(pred$quantiles), identical.to = c("q0.1", "q0.5", "q0.9"))
  expect_equal(pred$response, pred$quantiles[, 2L])

  learner = lrn("regr.featureless", predict_type = "quantiles")
  expect_error(learner$train(task), "Quantiles must be set")

  learner$quantiles = c(0.25, 0.5, 0.75)
  expect_error(learner$train(task), "Quantile response must be set")
})

test_that("regr.featureless does not relabel quantiles after training", {
  task = tsk("mtcars")
  learner = lrn("regr.featureless", predict_type = "quantiles", quantiles = c(0.1, 0.5, 0.9), quantile_response = 0.5)
  learner$train(task)
  expect_equal(learner$model$quantile_probs, c(0.1, 0.5, 0.9))

  learner$quantiles = c(0.25, 0.5, 0.75)
  expect_error(learner$predict(task), "trained for the quantiles", class = "Mlr3ErrorConfig")

  learner$quantiles = c(0.1, 0.5, 0.9)
  learner$quantile_response = 0.1
  expect_error(learner$predict(task), "trained with the quantile response", class = "Mlr3ErrorConfig")

  learner$quantile_response = 0.5
  learner$quantiles = c(0.1, 0.5, 0.9)
  expect_prediction(learner$predict(task))

  learner = lrn("regr.featureless")$train(task)
  learner$predict_type = "quantiles"
  learner$quantiles = c(0.1, 0.5)
  learner$quantile_response = 0.5
  expect_error(learner$predict(task), "not trained to predict quantiles", class = "Mlr3ErrorConfig")
})

test_that("weights are respected", {
  # Task with weights_learner role defined in helper_misc.R
  task = cars_weights_learner
  learner = lrn("regr.featureless")

  # Check learner property
  expect_true("weights" %in% learner$properties)

  # --- Test robust = FALSE ---
  learner$param_set$values$robust = FALSE
  learner$predict_type = "response" # Reset to default for training
  learner$train(task)

  # Calculate expected weighted mean and sd manually
  dt = task$data()
  w = task$weights_learner$weight
  expected_mean = weighted.mean(dt$dist, w)

  expected_sd = sqrt(sum(w * (dt$dist - expected_mean)^2) / (sum(w) - sum(w^2) / sum(w)))

  # Check model components
  expect_equal(learner$model$location, expected_mean)
  expect_equal(learner$model$dispersion, expected_sd)

  learner$predict_type = "se"
  p = learner$train(task)$predict(task)
  expect_equal(p$se, rep(expected_sd, task$nrow))

  # Test quantiles with robust = FALSE
  learner$predict_type = "quantiles"
  learner$quantiles = c(0.2, 0.8)
  learner$quantile_response = 0.5 # Needs to be set, even if not used here
  learner$train(task)
  expected_quantiles_nonrobust = quantile_weighted(dt$dist, probs = c(0.2, 0.5, 0.8), weights = w)
  expect_equal(learner$model$quantiles, expected_quantiles_nonrobust)

  # --- Test robust = TRUE ---
  learner$param_set$values$robust = TRUE
  learner$predict_type = "response" # Reset for training
  learner$train(task)

  # Calculate expected weighted median and mad manually
  expected_median = quantile_weighted(dt$dist, probs = 0.5, weights = w, continuous = FALSE)
  expected_mad = quantile_weighted(abs(dt$dist - expected_median), probs = 0.5, weights = w, continuous = FALSE) *
    1.4826

  # Check model components
  expect_equal(learner$model$location, expected_median)
  expect_equal(learner$model$dispersion, expected_mad)

  # Test quantiles with robust = TRUE (should be the same as non-robust)
  learner$predict_type = "quantiles"
  learner$quantiles = c(0.3, 0.7)
  learner$quantile_response = 0.5 # Needs to be set
  learner$train(task)
  expected_quantiles_robust = quantile_weighted(dt$dist, probs = c(0.3, 0.5, 0.7), weights = w)
  expect_equal(learner$model$quantiles, expected_quantiles_robust)
})


test_that("weighted quantile helper function", {
  wq = quantile_weighted(
    c(0, 1),
    weights = c(1, 2),
    probs = c(-.Machine$double.eps, 0, 1 / 6, 1 / 3, 0.5, 1, 1 + .Machine$double.eps)
  )

  expect_equal(unname(wq), c(0, 0, 1 / 3, 2 / 3, 3 / 4, 1, 1))

  wqdisc = quantile_weighted(
    c(0, 1),
    weights = c(1, 2),
    probs = c(-.Machine$double.eps, 0, 1 / 6, 1 / 3, 0.5, 1, 1 + .Machine$double.eps),
    continuous = FALSE
  )
  expect_equal(unname(wqdisc), c(0, 0, 0, 2 / 3, 1, 1, 1))

  expect_equal(unname(quantile_weighted(c(3, 4, 1, 2), weights = c(1, 1, 1, 1), probs = 0.5, continuous = FALSE)), 2.5)
  expect_equal(unname(quantile_weighted(c(3, 4, 1, 2), weights = c(1, 1, 1, 2), probs = 0.5, continuous = FALSE)), 2)
  expect_equal(unname(quantile_weighted(c(3, 4, 1, 2), weights = c(2, 1, 1, 2), probs = 0.5, continuous = FALSE)), 2.5)
  expect_equal(
    unname(quantile_weighted(c(3, 4, 1, 2), weights = c(1, 2, 1, 2), probs = 0.5, continuous = FALSE)),
    2 + 1 / 3
  )
})

test_that("weighted quantile helper function ignores observations with weight 0", {
  probs = c(0, 0.25, 0.5, 1)
  expected = quantile_weighted(c(1, 2, 4), probs, weights = c(1, 2, 1))
  expect_equal(quantile_weighted(c(-100, 1, 2, 4), probs, weights = c(0, 1, 2, 1)), expected)
  expect_equal(quantile_weighted(c(1, 2, 3, 4), probs, weights = c(1, 2, 0, 1)), expected)
  expect_equal(quantile_weighted(c(1, 2, 4, 100), probs, weights = c(1, 2, 1, 0)), expected)
  expect_equal(quantile_weighted(c(1, 2, 100), probs, weights = c(1, 1, 0)), quantile(c(1, 2), probs))

  expected = quantile_weighted(c(1, 2, 4), probs, weights = c(1, 2, 1), continuous = FALSE)
  expect_equal(quantile_weighted(c(-100, 1, 2, 4, 100), probs, weights = c(0, 1, 2, 1, 0), continuous = FALSE), expected)

  expect_equal(quantile_weighted(c(1, 2, 3), probs, weights = c(0, 0, 0)), quantile(c(1, 2, 3), probs))

  task = as_task_regr(data.table(y = c(1, 2, 1e6), x = 1:3, w = c(1, 1, 0)), target = "y")
  task$set_col_roles("w", "weights_learner")
  learner = lrn("regr.featureless", predict_type = "quantiles", quantiles = c(0.5, 1), quantile_response = 0.5)
  learner$train(task)
  expect_equal(unname(learner$model$quantiles), c(1.5, 2))
})

test_that("weighted quantile helper function finds ties independent of the scale of the weights", {
  w = c(0.4, 0.2, 0.1, 0.5)
  expect_equal(unname(quantile_weighted(1:4, 0.5, weights = w, continuous = FALSE)), 7 / 3)
  for (scale in c(0.1, 3, 10, 1e6)) {
    expect_equal(
      quantile_weighted(1:4, 0.5, weights = w * scale, continuous = FALSE),
      quantile_weighted(1:4, 0.5, weights = w, continuous = FALSE)
    )
  }
  expect_equal(unname(quantile_weighted(1:3, 0.5, weights = c(0.1, 0.2, 0.3), continuous = FALSE)), 2.6)
  expect_equal(unname(quantile_weighted(1:3, c(0, NA, 1), weights = c(0.1, 0.2, 0.3), continuous = FALSE)), c(1, NA, 3))

  locations = map_dbl(c(1, 10), function(scale) {
    task = as_task_regr(data.table(y = c(1, 2, 3, 4), x = 1:4, w = w * scale), target = "y")
    task$set_col_roles("w", "weights_learner")
    lrn("regr.featureless", robust = TRUE)$train(task)$model$location
  })
  expect_equal(locations, c(7 / 3, 7 / 3))
})

test_that("regr.featureless matches mean, sd, median, and mad", {
  task = tsk("mtcars")
  y = task$truth()

  learner = lrn("regr.featureless", predict_type = "se")$train(task)
  expect_equal(learner$model$location, mean(y))
  expect_equal(learner$model$dispersion, sd(y))

  learner = lrn("regr.featureless", predict_type = "se", robust = TRUE)$train(task)
  expect_equal(unname(learner$model$location), median(y))
  expect_equal(unname(learner$model$dispersion), mad(y))
  p = learner$predict(task)
  expect_equal(p$response, rep(median(y), task$nrow))
  expect_equal(p$se, rep(mad(y), task$nrow))

  expect_equal(learner$importance(), set_names(rep(0, task$n_features), task$feature_names))
  expect_equal(learner$selected_features(), character())
})
