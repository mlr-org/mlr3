task = tsk("iris")
learner = lrn("classif.featureless")
resampling = rsmp("cv", folds = 3)
rr = resample(task, learner, resampling)

test_that("resample", {
  expect_resample_result(rr)

  scores = rr$score(msr("classif.ce"), predictions = TRUE)
  expect_list(scores$prediction_test, "Prediction")
  expect_numeric(scores$classif.ce, any.missing = FALSE)
  expect_number(rr$aggregate(msr("classif.ce")))
  learners = rr$learners
  expect_different_address(learners[[1L]], learners[[2L]])
  expect_equal(uniqueN(hashes(learners)), 1L)

  rr = rr$clone(TRUE)$filter(2:3)
  tab = as.data.table(rr)
  expect_data_table(tab, nrows = 2L)
  expect_data_table(tab, nrows = 2L)
  expect_equal(tab$iteration, 2:3)
  expect_resample_result(rr, allow_incomplete = TRUE)
})

test_that("filter keeps the result sorted and removes unused objects", {
  rr = resample(task, learner, resampling)
  rr2 = resample(task, lrn("classif.rpart"), resampling)

  rr$filter(c(3, 1))
  expect_resample_result(rr, allow_incomplete = TRUE)
  expect_equal(as.data.table(rr)$iteration, c(1L, 3L))
  expect_equal(map(rr$predictions(), "row_ids"), list(rr$resampling$test_set(1), rr$resampling$test_set(3)))
  expect_equal(key(get_private(rr)$.data$data$fact), c("uhash", "iteration"))

  bmr = c(rr, rr2)
  expect_benchmark_result(bmr)
  expect_equal(bmr$aggregate(msr("classif.ce"))$iters, c(2L, 3L))

  bmr = benchmark(benchmark_grid(tsks(c("iris", "sonar")), lrns(c("classif.featureless", "classif.rpart")), resampling))
  rr = bmr$resample_result(1)$filter(1)
  data = get_private(rr)$.data$data
  expect_equal(unname(map_int(data, nrow)), c(1L, 1L, 1L, 1L, 1L, 1L, 0L))
  expect_equal(nrow(as.data.table(bmr)), 12L)

  rr$filter(2)
  expect_equal(rr$iters, 0L)
  expect_resample_result(rr$filter(1))
  expect_resample_result(ResampleResult$new()$filter(1))
})

test_that("empty RR", {
  rr = ResampleResult$new()
  expect_resample_result(rr)
})

test_that("prediction checks predict sets and iters is read-only", {
  expect_error(rr$prediction("foo"), "predict_sets")
  expect_prediction(rr$prediction("test"))
  expect_equal(rr$prediction("train"), list())
  expect_equal(ResampleResult$new()$prediction(), list())
  expect_error(
    {
      rr$iters = 1L
    },
    "read-only"
  )
})

test_that("resample with no or multiple measures", {
  for (measures in list(mlr_measures$mget(c("classif.ce", "classif.acc")), list())) {
    tab = rr$score(measures, ids = FALSE, predictions = TRUE)
    expect_data_table(
      tab,
      ncols = length(mlr_reflections$rr_names) + length(learner$predict_sets) + length(measures),
      nrows = 3L
    )
    expect_names(
      names(tab),
      permutation.of = c(mlr_reflections$rr_names, ids(measures), paste0("prediction_", learner$predict_sets))
    )
    perf = rr$aggregate(measures)
    expect_numeric(perf, any.missing = FALSE, len = length(measures), names = "unique")
    expect_names(names(perf), identical.to = unname(ids(measures)))
  }
})

test_that("as_benchmark_result.ResampleResult", {
  measures = list(msr("classif.ce"), msr("classif.acc"))
  bmr = as_benchmark_result(rr)
  expect_benchmark_result(bmr)
  expect_identical(nrow(get_private(bmr)$.data), nrow(get_private(rr)$.data))
  expect_set_equal(bmr$uhashes, rr$uhash)
  aggr = bmr$aggregate()
  expect_data_table(aggr, nrows = 1)
  expect_set_equal(bmr$uhashes, rr$uhash)
})


test_that("as.data.table.ResampleResult respects its arguments", {
  rr = resample(task, lrn("classif.rpart"), resampling, store_models = TRUE)

  tab = as.data.table(rr)
  expect_list(tab$prediction, "Prediction")
  expect_false(some(map(tab$learner, "model"), is.null))

  tab = as.data.table(rr, reassemble_learners = FALSE, convert_predictions = FALSE)
  expect_true(every(tab$learner, function(l) is.null(l$state)))
  walk(tab$prediction, function(p) expect_list(p, "PredictionData", names = "unique"))
})

test_that("discarding model", {
  expect_equal(map(as.data.table(rr)$learner, "model"), vector("list", 3L))
})

test_that("discarding model also discards the fallback model", {
  rr = resample(tsk("iris"), lrn("classif.rpart"), rsmp("holdout"), encapsulate = "evaluate")
  state = rr$learners[[1L]]$state
  expect_null(state$model)
  expect_null(state$fallback_state$model)
  expect_null(state$fallback_state$train_task)
  expect_null(state$fallback_state$data_prototype)
  expect_data_table(state$fallback_state$log)
  expect_class(state$fallback_state, "learner_state")

  rr = resample(tsk("iris"), lrn("classif.rpart"), rsmp("holdout"), encapsulate = "evaluate", store_models = TRUE)
  expect_class(rr$learners[[1L]]$state$fallback_state$model, "classif.featureless_model")
})

test_that("inputs are cloned", {
  expect_different_address(task, get_private(rr)$.data$data$tasks$task[[1]])
  expect_different_address(learner, get_private(rr)$.data$data$learners$learner[[1]])
  expect_different_address(resampling, get_private(rr)$.data$data$resamplings$resampling[[1]])
})

test_that("discarding backends does not modify shared tasks", {
  task = tsk("iris")
  task$internal_valid_task = 1:10
  rr = resample(task, lrn("classif.rpart"), rsmp("holdout"))

  rr2 = rr$clone(deep = TRUE)
  rr2$discard(backends = TRUE)
  expect_null(get_private(rr2$task)$.backend)
  expect_null(get_private(rr2$task$internal_valid_task)$.backend)
  expect_equal(rr2$task$hash, rr$task$hash)
  expect_backend(rr$task$backend)
  expect_backend(rr$task$internal_valid_task$backend)

  bmr = as_benchmark_result(rr)
  bmr$discard(backends = TRUE)
  expect_null(get_private(bmr$tasks$task[[1L]])$.backend)
  expect_backend(rr$task$backend)
})

test_that("memory footprint", {
  expect_shape(get_private(rr)$.data$data$learners, nrow = 1L)
  expect_shape(get_private(rr)$.data$data$tasks, nrow = 1L)
  expect_shape(get_private(rr)$.data$data$resamplings, nrow = 1L)
})

test_that("predict_type is checked", {
  task = tsk("sonar")
  learner = lrn("classif.featureless")
  resampling = rsmp("cv", folds = 3L)
  measure = msr("classif.auc")
  rr = resample(task, learner, resampling)

  expect_warning(rr$score(measure), "predict type", fixed = TRUE)
  expect_warning(rr$aggregate(measure), "predict type", fixed = TRUE)
})

test_that("empty train/predict sets", {
  task = tsk("mtcars")
  learner = lrn("regr.rpart")

  expect_error(learner$train(task, integer()))

  learner$train(task)
  expect_prediction(learner$predict(task, integer()))

  resampling = rsmp("holdout", ratio = 0)
  suppressWarnings(expect_error(resample(task, learner, resampling)))

  resampling = rsmp("holdout", ratio = 1)
  expect_prediction(resample(task, learner, resampling)$predictions()[[1]])
})

test_that("conditions are returned", {
  expect_true(all(c("warnings", "errors") %chin% names(rr$score(conditions = TRUE))))
})

test_that("conditions and obs_loss report the resampling iteration", {
  learner = lrn("classif.debug", warning_train = 1, error_predict = 1)
  learner$encapsulate("evaluate", lrn("classif.featureless"))
  rr = suppressWarnings(resample(tsk("iris"), learner, rsmp("cv", folds = 3)))
  rr$filter(2:3)

  expect_equal(rr$warnings$iteration, 2:3)
  expect_equal(rr$errors$iteration, 2:3)
  expect_set_equal(rr$obs_loss(msr("classif.ce"))$iteration, 2:3)

  expect_data_table(ResampleResult$new()$warnings, nrows = 0, ncols = 2)
  expect_names(names(ResampleResult$new()$errors), identical.to = c("iteration", "condition"))
  expect_error(rr$obs_loss(msr("classif.ce"), predict_sets = "train"), "No predictions available")
})

test_that("save/load roundtrip", {
  path = tempfile()
  saveRDS(rr, file = path)

  rr2 = readRDS(path)
  expect_resample_result(rr2)
})

test_that("debug branch", {
  task = tsk("iris")
  learner = lrn("classif.featureless")
  resampling = rsmp("cv", folds = 2)
  rr = invoke(resample, task = task, learner = learner, resampling = resampling, .opts = list(mlr3.debug = TRUE))
  expect_resample_result(rr)
})

test_that("encapsulation", {
  task = tsk("iris")
  learner = lrn("classif.debug", error_train = 1)
  resampling = rsmp("holdout")

  suppressWarnings(expect_error(resample(task, learner, resampling), "classif.debug->train()"))

  rr = resample(task, learner, resampling, encapsulate = "evaluate")
  expect_data_table(rr$errors, nrows = 1L)
  expect_class(rr$learner$fallback, "LearnerClassifFeatureless")
  expect_equal(rr$learner$encapsulation[["train"]], "evaluate")
  expect_equal(rr$learner$encapsulation[["predict"]], "evaluate")
})

test_that("encapsulation works for learners inheriting directly from Learner", {
  LearnerGeneric = R6Class(
    "LearnerGeneric",
    inherit = Learner,
    private = list(.train = function(task) stop("train failed"))
  )
  learner = LearnerGeneric$new(
    "generic",
    task_type = "classif",
    feature_types = "numeric",
    predict_types = "response",
    properties = "multiclass"
  )

  rr = resample(tsk("iris"), learner, rsmp("holdout"), encapsulate = "evaluate")
  expect_data_table(rr$errors, nrows = 1L)
  expect_class(rr$learner$fallback, "LearnerClassifFeatureless")
})

test_that("encapsulation keeps configured fallback", {
  learner = lrn("classif.debug", error_train = 1)
  learner$encapsulate("evaluate", fallback = lrn("classif.rpart", id = "my_fallback"))

  rr = resample(tsk("iris"), learner, rsmp("holdout"), encapsulate = "evaluate", store_models = TRUE)
  expect_equal(rr$learners[[1L]]$fallback$id, "my_fallback")
})

test_that("encapsulate = 'none' works", {
  rr = resample(tsk("iris"), lrn("classif.featureless"), rsmp("holdout"), encapsulate = "none")
  expect_equal(rr$learner$encapsulation[["train"]], "none")
  expect_null(rr$learner$fallback)
})

test_that("disable cloning", {
  task = tsk("iris")
  learner = lrn("classif.featureless")
  resampling = rsmp("holdout")

  rr = resample(task, learner, resampling, clone = c())

  expect_same_address(task, rr$task)
  expect_same_address(learner, get_private(rr)$.data$data$learners$learner[[1]])
  expect_same_address(resampling, rr$resampling)

  expect_identical(task$hash, rr$task$hash)
  expect_identical(learner$hash, rr$learner$hash)
  expect_true(resampling$is_instantiated)
  expect_identical(resampling$hash, rr$resampling$hash)
})

test_that("as_result_data validates iterations and predictions", {
  task = tsk("iris")
  resampling = rsmp("cv", folds = 3)$instantiate(task)
  learners = map(1:3, function(i) lrn("classif.rpart")$train(task, resampling$train_set(i)))
  predictions = map(1:3, function(i) list(test = learners[[i]]$predict(task, resampling$test_set(i))))

  rr = ResampleResult$new(as_result_data(task, learners, resampling, c(1, 2, 3), predictions))
  expect_resample_result(rr)
  expect_number(rr$aggregate(msr("classif.ce")), na.ok = FALSE)

  expect_error(as_result_data(task, learners, resampling, 1:3, map(predictions, unname)), "names of predictions")
  expect_error(
    as_result_data(task, learners, resampling, 1:3, map(predictions, set_names, "tst")),
    "names of predictions"
  )
  rr = ResampleResult$new(as_result_data(task, learners, resampling, 1:3, list(list(), list(), list())))
  expect_equal(rr$predictions(), list(list(), list(), list()))

  expect_error(as_resample_result(predictions, task, learners), "resampling")
  expect_error(as_resample_result(predictions, task, learners, rsmp("cv", folds = 3)), "instantiated")
})

test_that("as_resample_result works for result data", {
  task = tsk("iris")
  learner = lrn("classif.featureless")
  resampling = rsmp("holdout")

  rr = resample(task, learner, resampling, clone = c())

  result_data = get_private(rr)$.data

  rr2 = as_resample_result(result_data)
  expect_class(rr2, "ResampleResult")
})

test_that("as_result_data does not reset the learners", {
  task = tsk("iris")
  resampling = rsmp("cv", folds = 3)$instantiate(task)
  learners = map(1:3, function(i) lrn("classif.rpart")$train(task, resampling$train_set(i)))
  predictions = map(1:3, function(i) list(test = learners[[i]]$predict(task, resampling$test_set(i))))
  models = map(learners, "model")

  rr = ResampleResult$new(as_result_data(task, learners, resampling, 1:3, predictions))
  expect_equal(map(learners, "model"), models)
  expect_equal(map(rr$learners, "model"), models)
  expect_null(rr$learner$state)

  rr = as_resample_result(predictions, task, learners, resampling)
  expect_equal(map(learners, "model"), models)
})

test_that("encapsulation triggers marshaling correctly", {
  learner1 = lrn("classif.debug", count_marshaling = TRUE)
  learner1$encapsulate("callr", fallback = lrn("classif.featureless"))
  learner2 = lrn("classif.debug", count_marshaling = TRUE)
  learner2$encapsulate("none")
  task = tsk("iris")
  resampling = rsmp("holdout")
  rr1 = resample(task, learner1, resampling, store_models = TRUE, unmarshal = FALSE)
  expect_true(rr1$learners[[1]]$marshaled)
  rr2 = resample(task, learner2, resampling, store_models = TRUE, unmarshal = FALSE)
  expect_true(rr2$learners[[1]]$marshaled)
})

test_that("parallel execution automatically triggers marshaling", {
  learner = lrn("classif.debug", count_marshaling = TRUE)
  task = tsk("iris")
  resampling = rsmp("holdout")
  rr = with_future(future::multisession, {
    resample(task, learner, resampling, store_models = TRUE, unmarshal = TRUE)
  })
  expect_equal(rr$learners[[1]]$model$marshal_count, 1)
  expect_false(rr$learners[[1]]$marshaled)
})

test_that("sequential execution does not trigger marshaling", {
  learner = lrn("classif.debug", count_marshaling = TRUE)
  task = tsk("iris")
  resampling = rsmp("holdout")
  rr = with_future(future::sequential, {
    resample(task, learner, resampling, store_models = TRUE, unmarshal = TRUE)
  })
  expect_equal(rr$learners[[1]]$model$marshal_count, 0)
})

test_that("parallel execution and callr marshal once", {
  learner = lrn("classif.debug", count_marshaling = TRUE)
  learner$encapsulate("callr", lrn("classif.featureless"))
  task = tsk("iris")
  resampling = rsmp("holdout")
  rr = with_future(future::multisession, {
    resample(task, learner, resampling, store_models = TRUE, unmarshal = TRUE)
  })
  expect_equal(rr$learners[[1]]$model$marshal_count, 1)
  expect_false(rr$learners[[1]]$marshaled)
})

test_that("marshaling works when store_models is FALSE", {
  learner = lrn("classif.debug", count_marshaling = FALSE)
  learner$encapsulate("callr", lrn("classif.featureless"))
  task = tsk("iris")
  resampling = rsmp("holdout")
  rr = with_future(future::multisession, {
    resample(task, learner, resampling, store_models = FALSE, unmarshal = TRUE)
  })
  expect_resample_result(rr)
  expect_null(rr$learners[[1]]$model)

  rr1 = with_future(future::sequential, {
    resample(task, learner, resampling, store_models = FALSE, unmarshal = TRUE)
  })
  expect_resample_result(rr1)
  expect_null(rr1$learners[[1]]$model)
})


test_that("unmarshal parameter is respected", {
  learner = lrn("classif.debug", count_marshaling = TRUE)
  learner$encapsulate("callr", lrn("classif.featureless"))
  task = tsk("iris")
  resampling = rsmp("holdout")
  rr = with_future(future::multisession, {
    list(
      marshaled = resample(task, learner, resampling, store_models = TRUE, unmarshal = FALSE),
      unmarshaled = resample(task, learner, resampling, store_models = TRUE, unmarshal = TRUE)
    )
  })
  expect_false(rr$unmarshaled$learners[[1]]$marshaled)
  expect_true(rr$marshaled$learners[[1]]$marshaled)
})

test_that("ResampleResult can be (un)marshaled", {
  rr = resample(tsk("iris"), lrn("classif.debug"), rsmp("holdout"), store_models = TRUE)
  expect_false(rr$learners[[1]]$marshaled)
  rr$marshal()
  expect_true(rr$learners[[1]]$marshaled)
  rr$unmarshal()
  expect_false(rr$learners[[1]]$marshaled)

  # also works with non-marshalable learner
  rr1 = resample(tsk("iris"), lrn("classif.featureless"), rsmp("holdout"), store_models = TRUE)
  model = rr1$learners[[1]]$model
  rr1$unmarshal()
  expect_equal(rr1$learners[[1]]$model, model)
})

test_that("does not unnecessarily clone state", {
  task = tsk("iris")
  learner = R6Class(
    "LearnerTest",
    inherit = LearnerClassifDebug,
    private = list(
      deep_clone = function(name, value) {
        if (name == "state" && !is.null(value)) {
          stop("Buggy bug bug")
        } else {
          super$deep_clone(name, value)
        }
      }
    )
  )$new()
  learner$train(task)
  expect_resample_result(resample(task, learner, rsmp("holdout")))
})

test_that("task hashes differ depending on whether test set is used", {
  task = tsk("iris")
  resampling = rsmp("holdout")
  learner1 = lrn("classif.debug")
  learner2 = lrn("classif.debug", validate = "test")
  rr1 = resample(task, learner1, resampling)
  rr2 = resample(task, learner2, resampling)
  expect_false(rr1$learners[[1]]$state$task_hash == rr2$learners[[1]]$state$task_hash)
})

test_that("can make predictions for internal_valid_task", {
  task = tsk("iris")
  learner = lrn("classif.debug", validate = 0.5, predict_sets = c("train", "internal_valid"))
  rr = resample(task, learner, rsmp("insample"))
  expect_equal(length(rr$predictions("internal_valid")[[1L]]$row_ids), task$nrow / 2)
})

test_that("learner's validate cannot be 'test' if internal_valid_set is present", {
  # otherwise, predict_set = "internal_valid" would be ambiguous
  learner = lrn("classif.debug", validate = "test", predict_sets = c("train", "internal_valid"))
  task = tsk("iris")
  task$internal_valid_task = 1
  expect_error(resample(task, learner, rsmp("holdout")), "cannot be set to ")
})

test_that("learner's validate cannot be a ratio if internal_valid_set is present", {
  # otherwise, predict_set = "internal_valid" would be ambiguous
  learner = lrn("classif.debug", validate = 0.5, predict_sets = c("train", "internal_valid"))
  task$internal_valid_task = 1
  expect_error(resample(task, learner, rsmp("holdout")), "cannot be set to")
})

test_that("internal_valid and train predictions", {
  task = tsk("iris")
  task$internal_valid_task = 1:2
  learner = lrn("classif.debug", validate = "predefined", predict_sets = c("train", "internal_valid", "test"))
  rr = resample(task, learner, rsmp("insample"))
  measure_valid = msr("classif.acc")
  measure_valid$predict_sets = "internal_valid"
  expect_equal(
    rr$score(measure_valid)$classif.acc,
    rr$learners[[1L]]$internal_valid_scores$acc
  )

  # if valid = "test", internal_valid and test predictions are the same
  task = tsk("iris")
  learner = lrn("classif.debug", validate = "test", predict_sets = c("train", "internal_valid", "test"))
  rr2 = resample(task, learner, rsmp("holdout"))

  expect_equal(
    rr2$score(measure_valid)$classif.acc,
    rr2$score(msr("classif.acc"))$classif.acc
  )
  expect_equal(
    rr2$predictions("internal_valid")[[1L]]$response,
    rr2$predictions("test")[[1L]]$response
  )

  # train predictions include the validation data
  learner = lrn("classif.debug", validate = 0.5, predict_sets = c("train", "internal_valid", "test"))
  task = tsk("iris")$filter(1:10)
  rr2 = resample(task, learner, rsmp("insample"))
  expect_equal(length(rr2$predictions("train")[[1L]]$row_ids), 10L)

  rr3 = resample(task, learner, rsmp("holdout", ratio = 0.8))

  expect_equal(length(rr3$predictions("train")[[1L]]$row_ids), 8L)
  expect_subset(
    rr3$predictions("internal_valid")$row_ids,
    rr3$predictions("internal_valid")$row_ids
  )
  expect_equal(length(rr3$predictions("internal_valid")[[1L]]$row_ids), 4L)
  expect_equal(length(rr3$predictions("test")[[1L]]$row_ids), 2L)
})

test_that("properties are also checked on validation task", {
  task = tsk("iris")
  row = task$data(1)
  row[[1]][1] = NA
  row$..row_id = 151
  task$rbind(row)
  task$internal_valid_task = 151
  learner = lrn("classif.debug", validate = "predefined")
  learner$properties = setdiff(learner$properties, "missings")

  suppressWarnings(expect_error(resample(task, learner, rsmp("holdout")), "missing values"))
})

test_that("marshaling does not change class of learner state when reassembling", {
  rr = resample(tsk("iris"), lrn("classif.debug"), rsmp("holdout"), encapsulate = "callr", store_models = TRUE)
  expect_class(rr$learners[[1]]$state, "learner_state")
})

test_that("marshaled model is sent back, when unmarshal is FALSE, sequential exec and callr", {
  learner = lrn("classif.debug", count_marshaling = TRUE)
  rr = resample(tsk("iris"), learner, rsmp("holdout"), store_models = TRUE, encapsulate = "callr", unmarshal = FALSE)
  expect_true(rr$learners[[1L]]$marshaled)
})

test_that("predict_set internal_valid throws error when none is available", {
  suppressWarnings(expect_error(
    resample(tsk("iris"), lrn("classif.debug", predict_sets = "internal_valid"), rsmp("holdout")),
    "Cannot set the predict_type"
  ))
})

test_that("can even use internal_valid predict set on learners that don't support validation", {
  task = tsk("mtcars")
  task$internal_valid_task = 1:10
  rr = resample(task, lrn("regr.debug", predict_sets = "internal_valid"), rsmp("holdout"))
  expect_warning(rr$score(), "predicted on sets 'internal_valid'")
})

test_that("callr during prediction triggers marshaling", {
  learner1 = lrn("classif.debug", count_marshaling = TRUE)
  learner1$encapsulate("callr", lrn("classif.featureless"))
  learner2 = lrn("classif.debug", count_marshaling = TRUE)
  learner2$encapsulate("callr", lrn("classif.featureless"))

  rr1 = with_future(future::multisession, {
    resample(tsk("iris"), learner1, rsmp("holdout"), unmarshal = FALSE, store_models = TRUE)
  })
  l1 = rr1$learners[[1L]]
  expect_true(l1$marshaled)
  expect_equal(l1$model$marshaled$marshal_count, 1L)

  rr2 = with_future(future::sequential, {
    resample(tsk("iris"), learner1, rsmp("holdout"), unmarshal = FALSE, store_models = TRUE)
  })
  l2 = rr2$learners[[1L]]
  expect_true(l2$marshaled)
  expect_equal(l2$model$marshaled$marshal_count, 1L)

  rr3 = with_future(future::multisession, {
    resample(tsk("iris"), learner2, rsmp("holdout"), unmarshal = FALSE, store_models = TRUE)
  })
  l3 = rr3$learners[[1L]]
  expect_true(l3$marshaled)
  expect_equal(l3$model$marshaled$marshal_count, 1L)

  rr4 = with_future(future::sequential, {
    resample(tsk("iris"), learner2, rsmp("holdout"), unmarshal = FALSE, store_models = TRUE)
  })
  l4 = rr4$learners[[1L]]
  expect_true(l4$marshaled)
  expect_equal(l4$model$marshaled$marshal_count, 1L)

  rr5 = with_future(future::multisession, {
    resample(tsk("iris"), learner1, rsmp("holdout"), unmarshal = TRUE, store_models = TRUE)
  })
  l5 = rr5$learners[[1L]]
  expect_false(l5$marshaled)
  expect_equal(l5$model$marshal_count, 1L)

  rr6 = with_future(future::sequential, {
    resample(tsk("iris"), learner1, rsmp("holdout"), unmarshal = TRUE, store_models = TRUE)
  })
  l6 = rr6$learners[[1L]]
  expect_false(l6$marshaled)
  expect_equal(l6$model$marshal_count, 1L)

  rr7 = with_future(future::multisession, {
    resample(tsk("iris"), learner2, rsmp("holdout"), unmarshal = TRUE, store_models = TRUE)
  })
  l7 = rr7$learners[[1L]]
  expect_false(l7$marshaled)
  expect_equal(l7$model$marshal_count, 1L)

  rr8 = with_future(future::sequential, {
    resample(tsk("iris"), learner2, rsmp("holdout"), unmarshal = TRUE, store_models = TRUE)
  })
  l8 = rr8$learners[[1L]]
  expect_false(l8$marshaled)
  expect_equal(l8$model$marshal_count, 1L)
})

test_that("multiple named measures", {
  rr = resample(tsk("iris"), lrn("classif.featureless"), rsmp("holdout"))
  res = rr$aggregate(c(acc = msr("classif.acc"), ce = msr("classif.ce")))
  expect_numeric(res[["classif.acc"]])
  expect_numeric(res[["classif.ce"]])
})

test_that("empty predictions", {
  rr = resample(tsk("iris"), lrn("classif.debug", validate = 0.3, predict_sets = NULL), rsmp("holdout"))
  preds = rr$predictions()
  expect_equal(preds, list(list()))
  pred = rr$prediction()
  expect_equal(pred, list())
})

test_that("resample result works with not predicted predict set", {
  learner = lrn("classif.debug", predict_sets = "train")
  task = tsk("iris")
  resampling = rsmp("holdout")

  rr = resample(task, learner, resampling)

  expect_list(rr$prediction(predict_sets = "test"), len = 0)
  expect_list(rr$predictions(predict_sets = "test"), len = 1)
  expect_list(rr$predictions(predict_sets = "test")[[1L]], len = 0)

  tab = as.data.table(rr)
  expect_list(tab$prediction, len = 1)
  expect_list(tab$prediction[[1]], len = 0)

  expect_warning(
    {
      tab = rr$score(msr("classif.ce", predict_sets = "test"))
    },
    "Measure"
  )
  expect_equal(tab$classif.ce, NaN)
})

test_that("resample results works with no predicted predict set", {
  learner = lrn("classif.debug", predict_sets = NULL)
  task = tsk("iris")
  resampling = rsmp("holdout")

  rr = resample(task, learner, resampling)

  expect_list(rr$prediction(predict_sets = "test"), len = 0)
  expect_list(rr$predictions(predict_sets = "test"), len = 1)
  expect_list(rr$predictions(predict_sets = "test")[[1L]], len = 0)

  tab = as.data.table(rr)
  expect_list(tab$prediction, len = 1)
  expect_list(tab$prediction[[1]], len = 0)

  expect_warning(
    {
      tab = rr$score(msr("classif.ce", predict_sets = "test"))
    },
    "Measure"
  )
  expect_equal(tab$classif.ce, NaN)
})

test_that("predict_time is 0 if no predict_set is specified", {
  learner = lrn("classif.featureless", predict_sets = NULL)
  rr = resample(task, learner, resampling)
  times = rr$score(msr("time_predict"))$time_predict
  expect_true(all(times == 0))
})

test_that("resampling instantiated on a different task throws an error", {
  task = tsk("spam")
  resampling = rsmp("cv", folds = 3)
  resampling$instantiate(task)

  expect_error(resample(tsk("sonar"), lrn("classif.rpart"), resampling), "not instantiated")
})

test_that("resampling task row hash validation", {
  task = tsk("iris")
  resampling = rsmp("cv", folds = 3)
  resampling$instantiate(task)

  # Should work with same task
  expect_resample_result(resample(task, lrn("classif.rpart"), resampling))

  # Should fail if task is filtered
  task$filter(1:100)
  expect_error(resample(task, lrn("classif.rpart"), resampling), "not instantiated on task")
})

test_that("$score() checks for models", {
  rr = resample(tsk("mtcars"), lrn("regr.debug"), rsmp("holdout"))
  expect_error(rr$score(msr("aic")), "requires the trained model")
})

test_that("can change the threshold", {
  task = tsk("iris")$filter(1:80)$droplevels("Species")
  rr = resample(task, lrn("classif.featureless", predict_type = "prob"), rsmp("insample"))
  expect_true(all(rr$prediction()$response == "setosa"))
  rr$set_threshold(0.9)
  expect_true(all(rr$prediction()$response == "versicolor"))
  rr$set_threshold(0.1)
  expect_true(all(rr$prediction()$response == "setosa"))
  rr$set_threshold(0.625, ties_method = "first")
  expect_true(all(rr$prediction()$response == "setosa"))
  rr$set_threshold(0.625, ties_method = "last")
  expect_true(all(rr$prediction()$response == "versicolor"))
  # nolint next
  with_seed(1, {
    rr$set_threshold(0.625, ties_method = "random")
    expect_true("setosa" %in% rr$prediction()$response && "versicolor" %in% rr$prediction()$response)
  })
})

test_that("can change the threshold with multiple iterations", {
  task = tsk("sonar")
  rr = resample(task, lrn("classif.rpart", predict_type = "prob"), rsmp("cv", folds = 3))
  expected = map(rr$predictions(), function(p) p$clone()$set_threshold(0.9, ties_method = "first")$response)

  expect_invisible(rr$set_threshold(0.9, ties_method = "first"))
  expect_r6(rr$set_threshold(0.9, ties_method = "first"), "ResampleResult")
  expect_equal(map(rr$predictions(), "response"), expected)
  expect_prediction(rr$prediction())
  expect_number(rr$aggregate(msr("classif.ce")), na.ok = FALSE)
  expect_numeric(rr$score(msr("classif.ce"))$classif.ce, any.missing = FALSE, len = 3)

  expect_error(ResampleResult$new()$set_threshold(0.5), "classification problems")
})

test_that("hashes work", {
  task = tsk("spam")
  learner = lrn("classif.debug")
  resampling = rsmp("cv", folds = 3)

  rr = resample(task, learner, resampling)
  task_hashes = map(rr$learners, function(learner) learner$state$task_hash)
  expect_length(unique(task_hashes), 3)
})

test_that("obs_loss works", {
  task = tsk("iris")
  learner = lrn("classif.rpart", predict_type = "prob")
  resampling = rsmp("cv", folds = 3)
  rr = resample(task, learner, resampling)

  obs_loss = rr$obs_loss(msr("classif.logloss"))
  expect_data_table(obs_loss, nrows = task$nrow)
  expect_numeric(obs_loss$classif.logloss, len = task$nrow, any.missing = FALSE)
  expect_set_equal(obs_loss$iteration, seq(3))

  obs_loss = rr$obs_loss(msrs(c("classif.acc", "classif.logloss", "classif.auc")))
  expect_data_table(obs_loss, nrows = task$nrow)
  expect_numeric(obs_loss$classif.acc, len = task$nrow, any.missing = FALSE)
  expect_numeric(obs_loss$classif.logloss, len = task$nrow, any.missing = FALSE)
  expect_true(all(is.na(obs_loss$classif.auc)))
})
