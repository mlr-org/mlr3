test_that("train fails gracefully", {
  task = tsk("iris")
  learner = lrn("classif.debug", error_train = 1)
  expect_error(learner$train(task), "classif.debug")
})

test_that("predict fails gracefully", {
  task = tsk("iris")
  learner = lrn("classif.debug", error_predict = 1)
  learner$train(task)
  expect_error(learner$predict(task), "classif.debug")
})

test_that("fail during train", {
  task = tsk("iris")
  learner = lrn("classif.debug", error_train = 1)
  learner$encapsulate("evaluate", lrn("classif.featureless"))
  expect_class(learner$fallback, "LearnerClassifFeatureless")
  learner$train(task)

  expect_s3_class(learner$state$fallback_state$model, "classif.featureless_model")
  expect_null(learner$state$model)
  expect_number(learner$state$train_time, lower = 0)

  expect_prediction(learner$predict(task))
})

test_that("fail during predict", {
  task = tsk("iris")
  learner = lrn("classif.debug", error_predict = 1)
  learner$encapsulate("evaluate", lrn("classif.featureless"))
  expect_class(learner$fallback, "LearnerClassifFeatureless")
  learner$train(task)

  expect_s3_class(learner$state$fallback_state$model, "classif.featureless_model")
  expect_s3_class(learner$state$model, "classif.debug_model")
  expect_number(learner$state$train_time, lower = 0)

  expect_prediction(learner$predict(task))
})

test_that("fail during resample", {
  task = tsk("iris")
  learner = lrn("classif.debug", error_predict = 1)
  learner$encapsulate("evaluate", lrn("classif.featureless"))
  expect_class(learner$fallback, "LearnerClassifFeatureless")

  rr = resample(tsk("iris"), learner, rsmp("cv", folds = 3))
  expect_data_table(rr$errors, nrows = 3)
  expect_number(rr$aggregate(msr("classif.ce")))
})

test_that("incomplete predictions", {
  task = tsk("iris")
  learner = lrn("classif.debug", predict_type = "prob", predict_missing = 0.5)
  learner$encapsulate("evaluate", lrn("classif.featureless", predict_type = "prob"))
  expect_class(learner$fallback, "LearnerClassifFeatureless")

  learner$train(task)
  p = learner$predict(task)
  expect_prediction(p)
  expect_factor(p$response, any.missing = FALSE)
  expect_matrix(p$prob, any.missing = FALSE)

  rr = resample(tsk("iris"), learner, rsmp("cv", folds = 3))
  expect_prediction(rr$prediction())
  expect_factor(rr$prediction()$response, any.missing = FALSE)
  expect_matrix(rr$prediction()$prob, any.missing = FALSE)
})

test_that("fallback uses the quantiles of the learner (#1646)", {
  task = tsk("mtcars")
  quantiles = c(0.1, 0.5, 0.9)

  # quantiles are set after the fallback is created
  learner = lrn("regr.debug", predict_type = "quantiles", error_train = 1)
  learner$encapsulate("try", default_fallback(learner))
  learner$quantiles = quantiles
  learner$quantile_response = 0.5
  hash = learner$hash

  learner$train(task)
  p = learner$predict(task)
  expect_equal(attr(p$quantiles, "probs"), quantiles)
  expect_equal(p$response, p$quantiles[, 2L])
  expect_equal(attr(learner$predict_newdata_fast(task$data())$quantiles, "probs"), quantiles)
  expect_identical(learner$hash, hash)
  expect_null(learner$fallback$quantiles)

  # missing predictions are imputed with the quantiles of the learner
  learner = lrn("regr.debug", predict_type = "quantiles", predict_missing = 0.5)
  learner$encapsulate("try", default_fallback(learner))
  learner$quantiles = quantiles
  learner$quantile_response = 0.5

  learner$train(task)
  p = learner$predict(task)
  expect_matrix(p$quantiles, any.missing = FALSE, ncols = 3L)
  expect_equal(attr(p$quantiles, "probs"), quantiles)

  rr = resample(task, learner, rsmp("cv", folds = 3L))
  expect_matrix(rr$prediction()$quantiles, any.missing = FALSE, ncols = 3L)
})

test_that("fallback that does not support the predict type of the learner only errs if needed", {
  task = tsk("mtcars")
  learner = lrn("regr.debug")
  learner$encapsulate("try", lrn("regr.rpart"))
  learner$predict_type = "quantiles"
  learner$quantiles = c(0.1, 0.9)
  learner$quantile_response = 0.1

  learner$train(task)
  expect_matrix(learner$predict(task)$quantiles, any.missing = FALSE, ncols = 2L)
  expect_identical(learner$fallback$predict_type, "response")

  learner$param_set$set_values(error_train = 1)
  learner$train(task)
  expect_error(learner$predict(task), "does not support predict type 'quantiles'")
})

test_that("fallback properties are checked", {
  learner = lrn("classif.featureless")
  fallback = lrn("classif.debug")

  expect_warning(learner$encapsulate("evaluate", fallback), "The fallback learner")
})

test_that("fail during train, weights are used", {
  task = iris_weights_learner
  learner = lrn("classif.debug", error_train = 1, predict_type = "prob")
  learner$encapsulate("evaluate", lrn("classif.featureless", predict_type = "prob"))
  expect_class(learner$fallback, "LearnerClassifFeatureless")
  learner$train(task)

  expect_equal(
    unname(learner$predict(task)$prob),
    matrix(c(1 / 111, 10 / 111, 100 / 111), byrow = TRUE, ncol = 3, nrow = 150)
  )

  expect_equal(learner$predict(iris_weights_measure)$weights, rep(c(1, 10, 100), each = 50))
})
