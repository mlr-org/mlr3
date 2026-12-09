test_that("construction", {
  l = Learner$new("test-learner", task_type = "classif", predict_types = "prob")
  expect_class(l, "Learner")
  expect_error(
    Learner$new("test-learner", task_type = "classif", predict_types = "prob", param_set = list(a = 1)),
    "Assertion on .param_set. failed"
  )
})

test_that("clone", {
  l1 = lrn("classif.rpart")$train(tsk("iris"))
  l2 = l1$clone(deep = TRUE)

  expect_different_address(l1$state$log, l2$state$log)
  expect_different_address(l1$param_set, l2$param_set)

  l1$param_set$values = list(xval = 10L)
  expect_equal(l1$param_set$values$xval, 10L)
  expect_equal(l2$param_set$values$xval, 0L)
})

test_that("Learners are called with invoke / small footprint of call", {
  task = tsk("california_housing")
  learner = lrn("regr.rpart")
  learner$train(task)
  call = as.character(learner$model$call)
  expect_character(call, min.len = 1L, any.missing = FALSE)
  expect_match(call, "task$formula()", fixed = TRUE, all = FALSE)
  expect_match(call, "task$data", fixed = TRUE, all = FALSE)
  expect_lt(sum(nchar(call)), 1000)
})

test_that("Extra data slots of learners are kept / reset", {
  task = tsk("california_housing")
  learner = lrn("regr.rpart")
  learner$train(task)
  learner$state$foo = "bar"
  expect_equal(learner$state$foo, "bar")
  learner$predict(task)
  expect_equal(learner$state$foo, "bar")

  learner$train(task)
  expect_null(learner$state$foo)
})

test_that("task is checked in train() / predict()", {
  learner = lrn("regr.rpart")
  expect_error(learner$train(tsk("sonar")), "type")
  expect_error(learner$predict(tsk("sonar")), "type")
})

test_that("learner timings", {
  learner = lrn("regr.rpart")
  t = learner$timings
  expect_equal(unname(t), as.double(c(NA, NA)))
  expect_names(names(t), identical.to = c("train", "predict"))

  learner$train(tsk("mtcars"))
  t = learner$timings
  expect_number(t[["train"]])
  expect_equal(t[["predict"]], NA_real_)

  learner$predict(tsk("mtcars"))
  t = learner$timings
  expect_number(t[["train"]])
  expect_number(t[["predict"]])
})

test_that("predict on newdata works / classif", {
  task = tsk("iris")$filter(1:120)
  learner = lrn("classif.featureless")
  expect_error(learner$predict(task), "trained")
  learner$train(task)
  expect_task(learner$state$train_task, null_backend_ok = TRUE)
  newdata = tsk("iris")$filter(121:150)$data()

  # passing the task
  p = learner$predict_newdata(newdata = newdata, task = task)
  expect_data_table(as.data.table(p), nrows = 30)
  expect_set_equal(as.data.table(p)$row_ids, 1:30)
  expect_factor(p$truth, any.missing = FALSE, levels = task$class_names)

  # rely on internally stored task representation
  p = learner$predict_newdata(newdata = newdata, task = NULL)
  expect_data_table(as.data.table(p), nrows = 30)
  expect_set_equal(as.data.table(p)$row_ids, 1:30)
  expect_factor(p$truth, any.missing = FALSE, levels = task$class_names)

  # with missing target column
  newdata$Species = NULL
  p = learner$predict_newdata(newdata = newdata, task = task)
  expect_data_table(as.data.table(p), nrows = 30)
  expect_set_equal(as.data.table(p)$row_ids, 1:30)
  expect_factor(p$truth, levels = task$class_names)
  expect_true(allMissing(p$truth))
})

test_that("train task is properly cloned (#383)", {
  lr = lrn("classif.rpart")$train(tsk("iris"))
  p = lr$predict_newdata(iris[1:3, 1:4])
  expect_equal(length(p$row_ids), 3)
  p = lr$predict_newdata(iris[1:3, 1:4])
  expect_equal(length(p$row_ids), 3)
})

test_that("predict on newdata works / regr", {
  task = tsk("california_housing")
  train = which(seq_len(task$nrow) %% 2 == 0L)
  test = setdiff(seq_len(task$nrow), train)

  learner = lrn("regr.featureless")
  learner$train(task)

  newdata = task$clone()$filter(test)$data()
  p = learner$predict_newdata(newdata)

  expect_data_table(as.data.table(p), nrows = length(test))
  expect_set_equal(as.data.table(p)$row_ids, seq_along(test))
})


test_that("predict on newdata works / no target column", {
  task = tsk("california_housing")
  train = which(seq_len(task$nrow) %% 2 == 0L)
  test = setdiff(seq_len(task$nrow), train)

  learner = lrn("regr.featureless")
  learner$train(task$clone()$filter(train))

  newdata = remove_named(task$clone()$filter(test)$data(), task$target_names)
  p = learner$predict_newdata(newdata = newdata)

  expect_data_table(as.data.table(p), nrows = length(test))
  expect_set_equal(as.data.table(p)$row_ids, seq_along(test))

  # newdata with 1 col and learner that does not support missings
  xdt = data.table(x = 1, y = 1)
  task = as_task_regr(xdt, target = "y")
  learner = lrn("regr.featureless")
  learner$properties = setdiff(learner$properties, "missings")
  learner$train(task)
  learner$predict_newdata(xdt[, 1])
})

test_that("predict on newdata works / empty data frame", {
  task = tsk("mtcars")
  splits = partition(task)
  learner = lrn("regr.featureless")
  learner$train(task$clone()$filter(splits$train))

  newdata = as_data_backend(task$data(rows = integer()))
  p = learner$predict_newdata(newdata = newdata)

  expect_data_table(as.data.table(p), nrows = 0)
  expect_set_equal(as.data.table(p)$row_ids, integer())
})

test_that("predict on newdata works / data backend input", {
  task = tsk("mtcars")
  splits = partition(task)
  learner = lrn("regr.featureless")
  learner$train(task$clone()$filter(splits$train))

  newdata = task$data(rows = splits$test)
  newdata$new_row_id = sample(1e4, nrow(newdata))
  backend = as_data_backend(newdata, primary_key = "new_row_id")
  p = learner$predict_newdata(newdata = backend)

  expect_data_table(as.data.table(p), nrows = backend$nrow)
  expect_set_equal(as.data.table(p)$row_ids, backend$rownames)
})


test_that("predict on newdata works / titanic use case", {
  skip_if_not_installed("mlr3data")
  data("titanic", package = "mlr3data")
  drop = c("cabin", "name", "ticket", "passenger_id")
  data = setDT(remove_named(titanic, drop))
  task = TaskClassif$new(id = "titanic", data[!is.na(survived), ], target = "survived")

  learner = lrn("classif.rpart")$train(task)
  p = learner$predict_newdata(newdata = data[is.na(survived)])
  expect_prediction_classif(p)
  expect_factor(p$response, levels = task$class_names, any.missing = FALSE)
  expect_factor(p$truth, levels = task$class_names)
  expect_true(allMissing(p$truth))
})

test_that("predict train + test set", {
  task = tsk("iris")
  m1 = msr("debug_classif", id = "tr", predict_sets = "train")
  m2 = msr("debug_classif", id = "te", predict_sets = "test")
  m3 = msr("debug_classif", id = "trte", predict_sets = c("train", "test"))
  measures = list(m1, m2, m3)
  hout = rsmp("holdout")$instantiate(task)
  n_train = length(hout$train_set(1))
  n_test = length(hout$test_set(1))

  learner = lrn("classif.rpart")
  rr = resample(task, learner, hout)
  expect_warning(expect_warning(rr$aggregate(measures = measures), "predict sets", fixed = TRUE))

  learner = lrn("classif.rpart", predict_sets = "train")
  rr = resample(task, learner, hout)
  expect_warning(expect_warning(rr$aggregate(measures = measures), "predict sets", fixed = TRUE))

  learner = lrn("classif.rpart", predict_sets = c("train", "test"))
  rr = resample(task, learner, hout)
  aggr = rr$aggregate(measures = measures)
  expect_equal(unname(is.na(aggr)), c(FALSE, FALSE, FALSE))
  expect_equal(unname(aggr), c(n_train, n_test, n_train + n_test))
})

test_that("assertions work (#357)", {
  measures = lapply(c("classif.auc", "classif.acc"), msr)
  task = tsk("iris")
  lrn = lrn("classif.featureless")
  p = lrn$train(task)$predict(task)

  expect_error(p$score(msr("classif.auc"), "predict.type"))
  expect_error(p$score(msr("regr.mse"), "task.type"))
})

test_that("reset()", {
  task = tsk("iris")
  lrn = lrn("classif.rpart")

  lrn$train(task)
  expect_list(lrn$state, names = "unique")
  expect_learner(lrn$reset())
  expect_null(lrn$state)
})

test_that("empty predict set (#421)", {
  task = tsk("iris")
  learner = lrn("classif.featureless")
  resampling = rsmp("holdout", ratio = 1)
  hout = resampling$instantiate(task)
  learner$train(task, hout$train_set(1))
  pred = learner$predict(task, hout$test_set(1))
  expect_prediction(pred)
  expect_match(map_chr(learner$log$condition, conditionMessage), "No data to predict on", all = FALSE)
})

test_that("fallback learner is deep cloned (#511)", {
  l = lrn("classif.rpart")
  l$encapsulate("evaluate", lrn("classif.featureless"))
  expect_different_address(l$fallback, l$clone(deep = TRUE)$fallback)
})

test_that("encapsulate() validates before changing the learner", {
  learner = lrn("classif.rpart")
  hash = learner$hash

  expect_error(learner$encapsulate("evaluate", lrn("regr.featureless"), when = function(cond, stage) TRUE))
  expect_identical(learner$hash, hash)
  expect_null(learner$fallback)
  expect_equal(learner$encapsulation, c(train = "none", predict = "none"))

  expect_error(learner$encapsulate("none", when = function(cond, stage) TRUE), "must be `NULL`")
  expect_error(learner$encapsulate("none", fallback = lrn("classif.featureless")), "must be `NULL`")
  expect_identical(learner$hash, hash)
})

test_that("encapsulate() rejects a fallback that does not support the predict type", {
  LearnerResponseOnly = R6Class(
    "LearnerResponseOnly",
    inherit = LearnerClassifFeatureless,
    public = list(
      initialize = function() {
        super$initialize()
        private$.predict_types = "response"
      }
    )
  )

  learner = lrn("classif.debug", predict_type = "prob")
  expect_error(learner$encapsulate("evaluate", LearnerResponseOnly$new()), "does not support the predict type")
  expect_null(learner$fallback)

  learner$predict_type = "response"
  expect_no_error(learner$encapsulate("evaluate", LearnerResponseOnly$new()))
})

test_that("learner cannot be trained with TuneToken present", {
  task = tsk("california_housing")
  learner = lrn("regr.rpart", cp = paradox::to_tune(0.1, 0.3))
  expect_error(
    learner$train(task),
    regexp = "<LearnerRegrRpart:regr.rpart> cannot be trained with TuneToken present",
    fixed = TRUE
  )
})

test_that("integer<->numeric conversion in newdata (#533)", {
  data = data.table(y = runif(10), x = 1:10)
  newdata1 = data.table(y = runif(10), x = as.double(1:10))
  newdata2 = data.table(y = runif(10), x = 1:10 + 0.1)

  task = TaskRegr$new("test", data, "y")
  learner = lrn("regr.featureless")
  learner$train(task)
  expect_prediction(learner$predict_newdata(data))
  expect_prediction(learner$predict_newdata(newdata1))
  expect_error(learner$predict_newdata(newdata2), "class 'numeric' to class 'integer'")
})

test_that("weights", {
  data = cbind(iris, w = rep(c(1, 100, 1), each = 50))
  task = TaskClassif$new("weighted_task", data, "Species")
  task$set_col_roles("w", "weights_learner")

  learner = lrn("classif.rpart", use_weights = "use")
  learner$train(task)

  conf = learner$predict(task)$confusion
  expect_equal(unname(conf[, 2]), c(0, 50, 0)) # no errors in class with weight 100

  expect_prediction(learner$predict_newdata(data[1:3, ]))
  expect_prediction(learner$predict_newdata(iris[1:3, ]))

  learner$use_weights = "error"
  expect_error(learner$train(task), "'use_weights' was set to 'error'")

  ll = R6Class(
    "dummy",
    inherit = LearnerClassif,
    public = list(
      initialize = function() {
        super$initialize(
          id = "dummy",
          param_set = ps(),
          feature_types = "numeric",
          predict_types = "response",
          properties = c("twoclass", "multiclass")
        )
      }
    ),
    private = list(
      .train = function(task, ...) {
        task
      }
    )
  )$new()
  expect_error(ll$train(task), "Learner does not support weights") # different error message from above!

  ll$use_weights = "ignore"
  expect_no_error(ll$train(task))
})

test_that("mandatory properties", {
  task = tsk("iris")
  learner = lrn("classif.rpart")
  learner$properties = setdiff(learner$properties, "multiclass")
  resample = rsmp("holdout")

  expect_error(learner$train(task), "multiclass")
  expect_error(resample(task, learner, resample), "multiclass")
  expect_error(benchmark(benchmark_grid(task, learner, resample)), "multiclass")
})

test_that("train task is cloned (#382)", {
  train_task = tsk("iris")
  lr = lrn("classif.rpart")$train(train_task)
  expect_different_address(lr$state$train_task, train_task)

  lrc = lr$clone(deep = TRUE)
  expect_different_address(lr$state$train_task, lrc$state$train_task)
})

test_that("Error on missing data (#413)", {
  task = tsk("diabetes")
  learner = lrn("classif.rpart")
  learner$properties = setdiff(learner$properties, "missings")
  expect_error(learner$train(task), "missing values")
})

test_that("Task prototype is stored in state", {
  task = tsk("california_housing")
  learner = lrn("regr.rpart")
  learner$train(task)

  prototype = learner$state$data_prototype
  expect_data_table(prototype, nrows = 0, ncols = 10)
  expect_names(names(prototype), permutation.of = c(task$feature_names, task$target_names))
})

test_that("Models can be replaced", {
  task = tsk("california_housing")
  learner = lrn("regr.featureless")
  learner$train(task)

  learner$model$location = 1
  expect_equal(learner$model$location, 1)
})

test_that("validation task's backend is removed", {
  learner = lrn("regr.rpart")
  task = tsk("mtcars")
  task$internal_valid_task = 1:10
  learner$train(task)
  expect_null(learner$state$train_task$internal_valid_task$backend)
})

test_that("manual $train() stores validation hash and validation ids", {
  task = tsk("iris")
  l = lrn("classif.debug", validate = 0.2)
  l$train(task)
  expect_character(l$state$internal_valid_task_hash)

  l = lrn("classif.debug", validate = "predefined")
  task = tsk("iris")
  task$internal_valid_task = 1:10
  l$train(task)
  expect_equal(l$state$internal_valid_task_hash, task$internal_valid_task$hash)

  # nothing is stored for learners that don't do it
  l2 = lrn("classif.featureless")
  l2$train(task)
  expect_null(l2$state$internal_valid_task_hash)
})

test_that("error when training a learner that sets valiadte to 'predefined' on a task without a validation task", {
  task = tsk("iris")
  learner = lrn("classif.debug", validate = "predefined")
  expect_error(learner$train(task), "is set to 'predefined'")
  task$internal_valid_task = 1:10
  expect_class(learner, "Learner")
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
  expect_error(learner$train(task), "missing values")
})

test_that("assert_validate checks the bounds of the ratio", {
  expect_equal(assert_validate(0.3), 0.3)
  expect_equal(assert_validate("test"), "test")
  expect_equal(assert_validate("predefined"), "predefined")
  expect_null(assert_validate(NULL))
  expect_error(assert_validate(0), "larger than 0 and smaller than 1", class = "Mlr3ErrorConfig")
  expect_error(assert_validate(1), "larger than 0 and smaller than 1", class = "Mlr3ErrorConfig")
  expect_error(assert_validate(1.5), "larger than 0 and smaller than 1", class = "Mlr3ErrorConfig")
  expect_error(assert_validate(NA_real_))
  expect_error(assert_validate(c(0.2, 0.3)))
  expect_error(assert_validate("train"))
  expect_error(lrn("classif.debug", validate = 1), "larger than 0 and smaller than 1", class = "Mlr3ErrorConfig")
})

test_that("validate changes phash and hash", {
  l1 = lrn("classif.debug")
  l2 = lrn("classif.debug")
  l2$validate = 0.2
  expect_false(l1$hash == l2$hash)
})

test_that("predict_sets change phash and hash", {
  l1 = lrn("classif.rpart")
  l2 = lrn("classif.rpart", predict_sets = c("train", "test"))
  expect_false(l1$hash == l2$hash)
  expect_false(l1$phash == l2$phash)
})

test_that("timeout, deadline, and encapsulation change phash and hash", {
  base = lrn("classif.debug")

  l = lrn("classif.debug")
  l$timeout = c(train = 5)
  expect_false(l$hash == base$hash)
  expect_false(l$phash == base$phash)

  l = lrn("classif.debug")
  l$deadline = c(train = as.POSIXct("2030-01-01", tz = "UTC"))
  expect_false(l$hash == base$hash)
  expect_false(l$phash == base$phash)

  l = lrn("classif.debug")
  l$encapsulate("evaluate", lrn("classif.featureless"))
  l_when = lrn("classif.debug")
  l_when$encapsulate("evaluate", lrn("classif.featureless"), when = function(cond, ...) TRUE)
  expect_false(l$hash == base$hash)
  expect_false(l$hash == l_when$hash)
  expect_false(l$phash == l_when$phash)

  # identical configuration hashes equal
  l1 = lrn("classif.debug")
  l2 = lrn("classif.debug")
  l1$encapsulate("evaluate", lrn("classif.featureless"), when = function(cond, ...) TRUE)
  l2$encapsulate("evaluate", lrn("classif.featureless"), when = function(cond, ...) TRUE)
  expect_equal(l1$hash, l2$hash)
})

test_that("marshaling and encapsulation", {
  task = tsk("iris")
  learner = lrn("classif.debug", count_marshaling = TRUE)

  # callr encapsulation causes marshaling
  learner$encapsulate("callr", lrn("classif.featureless"))
  learner$train(task)
  expect_equal(learner$model$marshal_count, 1)
  expect_false(learner$marshaled)
  expect_prediction(learner$predict(task))

  # no marshaling with no other encapsulation
  learner$encapsulate("none")
  learner$train(task)
  expect_equal(learner$model$marshal_count, 0)
})

test_that("marshal state", {
  state = lrn("classif.debug")$train(tsk("iris"))$state
  sm = marshal_model(state)
  expect_true(is_marshaled_model(sm))
  expect_equal(state, unmarshal_model(marshal_model(state)))
})


test_that("internal_valid_task is created correctly", {
  LearnerClassifTest = R6Class(
    "LearnerClassifTest",
    inherit = LearnerClassifDebug,
    public = list(
      task = NULL
    ),
    private = list(
      .train = function(task, ...) {
        self$task = task$clone(deep = TRUE)
        super$.train(task, ...)
      }
    )
  )
  # validate = NULL (but task has one)
  learner = LearnerClassifTest$new()
  task = tsk("iris")
  task$internal_valid_task = partition(task)$test
  learner$train(task)
  learner$validate = NULL
  expect_null(learner$internal_valid_scores)
  expect_null(learner$task$internal_valid_task)

  # validate = NULL (but task has none)
  learner1 = LearnerClassifTest$new()
  task1 = tsk("iris")
  learner1$train(task1)
  expect_null(learner1$internal_valid_scores)
  expect_null(learner1$task$internal_valid_task)

  # validate = "test"
  LearnerClassifTest2 = R6Class(
    "LearnerClassifTest2",
    inherit = LearnerClassifDebug,
    public = list(
      expected_valid_ids = NULL,
      expected_train_ids = NULL
    ),
    private = list(
      .train = function(task, ...) {
        if (!test_permutation(task$internal_valid_task$row_ids, self$expected_valid_ids)) {
          stopf("something went wrong")
        }
        if (!test_permutation(task$row_ids, self$expected_train_ids)) {
          stopf("something went wrong")
        }
        super$.train(task, ...)
      }
    )
  )
  task2 = tsk("iris")
  learner2 = LearnerClassifTest2$new()
  learner2$validate = "test"
  resampling = rsmp("holdout")$instantiate(task2)
  learner2$expected_valid_ids = resampling$test_set(1)
  learner2$expected_train_ids = resampling$train_set(1)
  expect_no_error(resample(task2, learner2, resampling))

  # ratio works
  LearnerClassifTest3 = R6Class(
    "LearnerClassifTest3",
    inherit = LearnerClassifDebug,
    private = list(
      .train = function(task, ...) {
        if (length(task$internal_valid_task$row_ids) != 20) {
          stopf("something went wrong")
        }
        super$.train(task, ...)
      }
    )
  )
  task = tsk("iris")$filter(1:100)
  learner3 = LearnerClassifTest3$new()
  learner3$validate = 0.2
  learner3$train(task)

  # check that validation task is reset discarded at the end
  learner4 = lrn("classif.debug", validate = 0.2)
  task = tsk("iris")
  learner4$train(task)
  expect_null(task$internal_valid_task)
})

test_that("validate is not checked during predict", {
  learner = lrn("classif.debug", validate = 0.3)
  learner$train(tsk("iris"))
  task = tsk("iris")
  task$internal_valid_task = 1:10
  expect_prediction(learner$predict(task))
  expect_prediction(learner$predict_newdata(iris[1:5, ], task = task))
  expect_error(learner$train(task), "cannot be set to 'test'", class = "Mlr3ErrorConfig")
})

test_that("compatibility check on validation task", {
  learner = lrn("classif.debug", validate = "predefined")
  task = tsk("german_credit")
  task$internal_valid_task = 1:10
  task$col_roles$feature = "age"
  expect_error(learner$train(task), "has different features")
  task$internal_valid_task$col_roles$feature = "age"
  task$internal_valid_task$col_roles$target = "credit_history"
  expect_error(learner$train(task), "has different target")
})

test_that("model is marshaled during parallel predict", {
  # by setting check_pid = TRUE, we ensure that unmarshal_model() sets the process id to the current
  # id. LearnerClassifDebug then checks during `.predict()`,
  # whether the marshal_id of the model is equal to the current process id and errs if this is not the case.
  task = tsk("iris")
  learner = lrn("classif.debug", check_pid = TRUE)
  learner$train(task)
  learner$parallel_predict = TRUE
  pred = with_future(future::multisession, {
    learner$predict(task)
  })
  expect_class(pred, "Prediction")
})

test_that("parallel predict keeps the log and the predict time", {
  skip_if_not_installed("future")
  task = tsk("iris")
  learner = lrn("classif.debug", warning_predict = 1)
  learner$encapsulate("evaluate", lrn("classif.featureless"))
  learner$train(task)
  learner$parallel_predict = TRUE

  with_future(
    future::multisession,
    {
      pred = learner$predict(task)
      expect_prediction(pred)
      expect_equal(pred$row_ids, task$row_ids)
      expect_length(learner$warnings, 2L)
      expect_gt(learner$timings["predict"], 0)

      pred = learner$predict(task, integer(0))
      expect_prediction(pred)
      expect_length(pred$row_ids, 0L)
    },
    workers = 2L
  )
})

test_that("model is marshaled during callr prediction", {
  # by setting check_pid = TRUE, we ensure that unmarshal_model() sets the process id to the current
  # id. LearnerClassifDebug then checks during `.predict()`,
  # whether the marshal_id of the model is equal to the current process id and errs if this is not the case.
  task = tsk("iris")
  learner = lrn("classif.debug", check_pid = TRUE)
  learner$encapsulate("callr", lrn("classif.featureless"))
  learner$train(task)
  pred = learner$predict(task)
  expect_class(pred, "Prediction")
})

test_that("predict leaves marshaling status as-is", {
  task = tsk("iris")
  learner = lrn("classif.debug", check_pid = TRUE)
  learner$encapsulate("callr", lrn("classif.featureless"))
  learner$train(task)
  learner$marshal()
  expect_class(learner$predict(task), "Prediction")
  expect_true(learner$marshaled)
  learner$unmarshal()
  expect_class(learner$predict(task), "Prediction")
  expect_false(learner$marshaled)
})

test_that("learner state contains validate field", {
  learner = lrn("classif.debug", validate = 0.2)
  learner$train(tsk("iris"))
  expect_equal(learner$state$validate, 0.2)
})

test_that("learner state contains internal valid task information", {
  task = tsk("iris")
  # 1. resample
  learner = lrn("classif.debug", validate = 0.2)
  rr = resample(task, learner, rsmp("holdout"))
  expect_string(rr$learners[[1L]]$state$internal_valid_task_hash)

  # 1. manual
  learner$train(task)
  expect_string(learner$state$internal_valid_task_hash)
})

test_that("validation task with 0 observations", {
  learner = lrn("classif.debug", validate = "predefined")
  task = tsk("iris")
  expect_warning({
    task$internal_valid_task = integer(0)
  })
})

test_that("column info is compared during predict", {
  x = c("a", "b")
  d = data.table(
    x = factor(x, levels = c("a", "b")),
    y = 1:2
  )

  dflip = data.table(
    x = factor(x, labels = c("b", "a"), levels = c("b", "a")),
    y = 1:2
  )

  dother = data.table(
    x1 = factor(c("a", "b")),
    y = 1:2
  )

  task = as_task_classif(d, target = "y")
  task_flip = as_task_classif(dflip, target = "y")
  task_other = as_task_classif(dother, target = "y")
  l = lrn("classif.rpart")
  l$train(task)
  expect_error(l$predict(task_flip), "task with different column info")
  expect_error(l$predict(task_other), "with different columns")
})

test_that("quantiles in LearnerRegr", {
  task = tsk("mtcars")
  learner = lrn("regr.debug", predict_type = "quantiles")
  expect_learner(learner)
  quantiles = c(0.05, 0.5, 0.95)
  learner$quantiles = quantiles

  expect_numeric(learner$quantiles, any.missing = FALSE, len = 3)

  learner$quantiles = NULL
  expect_null(learner$quantiles)
  expect_null(learner$quantile_response)

  learner$quantiles = quantiles
  learner$quantile_response = 0.6
  expect_equal(learner$quantile_response, 0.6)
  expect_equal(learner$quantiles, c(0.05, 0.5, 0.6, 0.95))

  expect_error(
    {
      learner$quantiles = c(0.5, 0.1)
    },
    "sorted"
  )

  expect_error(
    {
      learner$quantiles = integer()
    },
    "length"
  )

  learner$train(task)

  expect_numeric(learner$model$quantiles, len = 4L)

  pred = learner$predict(task)
  expect_prediction(pred)
  expect_subset("quantiles", pred$predict_types)
  expect_matrix(pred$quantiles, ncols = 4L, nrows = task$nrow, any.missing = FALSE)
  expect_true(!any(apply(pred$quantiles, 1L, is.unsorted)))
  expect_equal(pred$response, pred$quantiles[, 3L])

  tab = as.data.table(pred)
  expect_data_table(tab, nrows = task$nrow)
  expect_subset("q0.5", names(tab))
})

test_that("quantiles setter resets a quantile_response that is no longer contained", {
  learner = lrn("regr.debug", predict_type = "quantiles")
  learner$quantiles = c(0.1, 0.5, 0.9)
  learner$quantile_response = 0.5

  learner$quantiles = c(0.25, 0.5, 0.75)
  expect_equal(learner$quantile_response, 0.5)

  learner$quantiles = c(0.2, 0.8)
  expect_null(learner$quantile_response)
  expect_error(learner$train(tsk("mtcars")), "Quantile response must be set")

  learner$quantiles = 0.3
  expect_equal(learner$quantile_response, 0.3)

  expect_error(
    {
      learner$quantiles = c(0.5, 0.5)
    },
    "duplicated"
  )
})

test_that("predict time is cumulative", {
  # no runtime test on CRAN
  skip_on_cran()

  learner = lrn("classif.debug", sleep_predict = function() 0.05)
  task = tsk("iris")
  learner$train(task)$predict(task)
  t1 = learner$timings["predict"]
  learner$param_set$values$sleep_predict = function() 0.01
  learner$predict(task)
  t2 = learner$timings["predict"]
  expect_true(t1 > t2)
})

test_that("weights properties and defaults", {
  ll = lrn("classif.rpart")
  expect_true("weights" %in% ll$properties)
  expect_equal(ll$use_weights, "use")

  ll = LearnerClassif$new(
    id = "dummy",
    param_set = ps(),
    feature_types = "numeric",
    predict_types = "response",
    properties = "twoclass"
  )
  expect_true("weights" %nin% ll$properties)
  expect_equal(ll$use_weights, "error")
})

test_that("configure method works", {
  learner = lrn("classif.rpart")

  expect_learner(learner$configure())
  expect_learner(learner$configure(.values = list()))

  # set new hyperparameter value
  learner$configure(cp = 0.1)
  expect_equal(learner$param_set$values$cp, 0.1)

  # overwrite existing hyperparameter value
  learner$configure(xval = 10)
  expect_equal(learner$param_set$values$xval, 10)

  # set field
  learner$configure(predict_sets = "train")
  expect_equal(learner$predict_sets, "train")

  # hyperparameter and field
  learner$configure(minbucket = 2, parallel_predict = TRUE)
  expect_equal(learner$param_set$values$minbucket, 2)
  expect_true(learner$parallel_predict)

  # unknown hyperparameter and field
  expect_error(learner$configure(xvald = 1), "Cannot set argument")

  # use .values
  learner = lrn("classif.rpart")
  learner$configure(.values = list(cp = 0.1, xval = 10, predict_sets = "train"))
  expect_equal(learner$param_set$values$cp, 0.1)
  expect_equal(learner$param_set$values$xval, 10)
  expect_equal(learner$predict_sets, "train")
})

test_that("predict_raw flag works", {
  learner = lrn("classif.rpart")
  expect_false(learner$predict_raw)

  learner$predict_raw = TRUE
  expect_true(learner$predict_raw)

  learner$configure(predict_raw = FALSE)
  expect_false(learner$predict_raw)

  h1 = lrn("classif.rpart")$hash
  h2 = lrn("classif.rpart", predict_raw = TRUE)$hash
  expect_true(h1 != h2)
})

test_that("selected_features works", {
  task = tsk("spam")
  # alter rpart class to not support feature selection
  fun = LearnerClassifRpart$public_methods$selected_features
  on.exit({
    LearnerClassifRpart$public_methods$selected_features = fun
  })
  LearnerClassifRpart$public_methods$selected_features = NULL

  learner = lrn("classif.rpart")
  expect_error(learner$selected_features(), "No model stored")
  learner$train(task)
  expect_error(learner$selected_features(), "Learner does not support feature selection")

  learner$selected_features_impute = "all"
  expect_equal(learner$selected_features(), task$feature_names)
})

test_that("predict_newdata with offset column in the training task", {
  dt = as.data.table(iris)
  dt$off = seq_len(nrow(dt)) / nrow(dt)
  task = as_task_classif(dt, target = "Species")
  task$set_col_roles("off", "offset")

  # learners without the offset property ignore the offset during training and prediction
  learner = lrn("classif.featureless")
  expect_warning(learner$train(task), "has offset")
  expect_prediction(learner$predict_newdata(iris[1:3, ]))
  expect_prediction(suppressWarnings(learner$predict_newdata(dt[1:3])))

  # learners with the offset property need the offset column
  learner = lrn("classif.debug")
  learner$properties = c(learner$properties, "offset")
  learner$train(task)
  expect_error(learner$predict_newdata(iris[1:3, ]), "offset column\\(s\\) 'off'")
  expect_prediction(learner$predict_newdata(dt[1:3]))
})

test_that("predict_newdata auto conversion (#685)", {
  l = lrn("classif.debug", save_tasks = TRUE)$train(tsk("iris")$select(c("Sepal.Length", "Sepal.Width")))
  expect_error(
    l$predict_newdata(data.table(Sepal.Length = 1, Sepal.Width = "abc")),
    "Incompatible types during auto-converting column 'Sepal.Width'",
    fixed = TRUE
  )
  expect_error(l$predict_newdata(data.table(Sepal.Length = 1L)), "but is missing elements")

  # New test for integerish value conversion to double
  p1 = l$predict_newdata(data.table(Sepal.Length = 1, Sepal.Width = 2))
  p2 = l$predict_newdata(data.table(Sepal.Length = 1L, Sepal.Width = 2))
  expect_equal(l$model$task_predict$col_info[list("Sepal.Length")]$type, "numeric")
  expect_double(l$model$task_predict$data(cols = "Sepal.Length")[[1]])

  expect_equal(p1, p2)
})

test_that("predict_newdata creates column info correctly", {
  learner = lrn("classif.debug", save_tasks = TRUE)
  task = tsk("iris")
  task$col_info$label = letters[1:6]
  task$col_info$fix_factor_levels = c(TRUE, TRUE, FALSE, TRUE, FALSE, TRUE)
  learner$train(task)

  ## data.frame is passed without task
  p1 = learner$predict_newdata(iris[10:11, ])
  expect_equal(learner$model$task_predict$col_info, task$col_info)
  expect_equal(p1$row_ids, 1:2)

  ## backend is passed without task
  d = iris[10:11, ]
  d$..row_id = 10:11
  b = as_data_backend(d, primary_key = "..row_id")
  p2 = learner$predict_newdata(b)
  expect_equal(p2$row_ids, 10:11)
  expect_equal(learner$model$task_predict$col_info, task$col_info)

  ## data.frame is passed with task
  task2 = tsk("iris")
  learner$predict_newdata(iris[10:11, ], task2)
  expect_equal(learner$model$task_predict$col_info, task2$col_info)

  ## backend is passed with task
  learner$predict_newdata(b, task2)
  expect_equal(learner$model$task_predict$col_info, task2$col_info)

  ## backend with different name for primary key
  d2 = iris[10:11, ]
  d2$row_id = 10:11
  b2 = as_data_backend(d2, primary_key = "row_id")
  p3 = learner$predict_newdata(b2, task2)
  expect_equal(p3$row_ids, 10:11)
  expect_true("row_id" %in% learner$model$task_predict$col_info$id)
})

test_that("predict_newdata preserves target level ordering (#1459)", {
  data = data.table(
    x = c(rnorm(50, 0), rnorm(50, 5)),
    y = factor(rep(c("0", "1"), each = 50), levels = c("0", "1"))
  )
  task = as_task_classif(data, target = "y", positive = "1")
  learner = lrn("classif.featureless", predict_type = "prob")
  learner$train(task)

  p1 = learner$predict(task)
  p2 = learner$predict_newdata(data)
  expect_equal(p1$prob, p2$prob)
})

test_that("marshaling and internal tuning", {
  l = lrn("classif.debug", validate = 0.3, early_stopping = TRUE, iter = 100)
  l$encapsulate("evaluate", lrn("classif.featureless"))
  task = tsk("iris")
  l$train(task)
  expect_list(l$internal_tuned_values, types = "integer")
  expect_list(l$internal_valid_scores, types = "numeric")
})

test_that("prob_as_default works", {
  on.exit(options(old_opts))
  old_opts = options(mlr3.prob_as_default = TRUE)
  l = lrn("classif.debug")
  expect_equal(l$predict_type, "prob")
  options(mlr3.prob_as_default = NULL)
  l = lrn("classif.debug")
  expect_equal(l$predict_type, "response")
  options(mlr3.prob_as_default = FALSE)
  expect_equal(l$predict_type, "response")
})

test_that("weights are used when appropriate", {
  learner = lrn("classif.featureless", predict_type = "prob")
  predict_task = tsk("iris")$filter(1)
  expect_equal(
    unname(learner$train(tsk("iris"))$predict(predict_task)$prob),
    matrix(c(1, 1, 1) / 3, nrow = 1, ncol = 3)
  )

  # weights_measure has no effect
  expect_equal(
    unname(learner$train(iris_weights_measure)$predict(predict_task)$prob),
    matrix(c(1, 1, 1) / 3, nrow = 1, ncol = 3)
  )

  expect_equal(
    unname(learner$train(iris_weights_learner)$predict(predict_task)$prob),
    matrix(c(1, 10, 100) / 111, nrow = 1, ncol = 3)
  )

  learner$use_weights = "ignore"

  # weights are ignored
  expect_equal(
    unname(learner$train(iris_weights_learner)$predict(predict_task)$prob),
    matrix(c(1, 1, 1) / 3, nrow = 1, ncol = 3)
  )

  learner$use_weights = "error"
  expect_error(learner$train(iris_weights_learner), "'use_weights' was set to\n  'error'")

  # behavior of learner that does not support weights
  llclass = R6Class(
    "dummy",
    inherit = LearnerClassif,
    public = list(
      initialize = function() {
        super$initialize(
          id = "dummy",
          param_set = ps(),
          feature_types = "numeric",
          predict_types = "response",
          properties = c("twoclass", "multiclass")
        )
      }
    ),
    private = list(
      .train = function(task) {
        list(response = as.character(sample(task$truth(), 1L)))
      }
    )
  )
  ll = llclass$new()

  # different error message
  expect_error(ll$train(iris_weights_learner), "Learner does not support\n  weights")
  ll$train(iris_weights_measure)

  ll$use_weights = "ignore"
  ll$train(iris_weights_learner)
})

test_that("Learner printer for use_weights", {
  expect_output(print(lrn("classif.featureless", use_weights = "ignore")), "use_weights = 'ignore'")
  expect_output(print(lrn("classif.featureless", use_weights = "use")), "use_weights = 'use'")
  expect_output(print(lrn("classif.featureless", use_weights = "error")), "use_weights = 'error'")
})

test_that("Learner printer for encapsulation", {
  expect_output(
    print(lrn("classif.featureless")$encapsulate("callr", lrn("classif.rpart"))),
    "Encapsulation: callr \\(fallback: LearnerClassifRpart\\)"
  )
  expect_output(
    print(lrn("classif.rpart")$encapsulate("evaluate", lrn("classif.featureless"))),
    "Encapsulation: evaluate \\(fallback: LearnerClassifFeatureless\\)"
  )
  expect_output(print(lrn("classif.rpart")$encapsulate("none")), "Encapsulation: none \\(fallback: -\\)")
})

test_that("Learner printer for warnings and errors", {
  learner = lrn("classif.debug", warning_train = 1, error_predict = 1)
  learner$encapsulate("evaluate", lrn("classif.featureless"))
  learner$train(tsk("iris"))$predict(tsk("iris"))

  out = paste(capture.output(print(learner)), collapse = "\n")
  expect_match(out, "Warnings: .*Warning from classif.debug->train\\(\\)")
  expect_match(out, "Errors: .*Error from classif.debug->predict\\(\\)")
  expect_no_match(out, "list(", fixed = TRUE)
})

test_that("error conditions are working: callr", {
  # no runtime test on CRAN
  skip_on_cran()

  l = lrn(
    "classif.debug",
    timeout = c(train = 0.01),
    # Sys.sleep does not get interrupted reliably
    sleep_train = function() {
      while (TRUE) {
        NULL
      }
    }
  )

  l$encapsulate(
    "callr",
    lrn("classif.featureless"),
    when = function(cond, ...) {
      !inherits(cond, "Mlr3ErrorTimeout")
    }
  )

  expect_error(l$train(tsk("iris")), regexp = "reached elapsed time limit")
  l$configure(error_train = 1, sleep_train = NULL, timeout = c(train = Inf, predict = Inf))
  expect_learner(l$train(tsk("iris")))
})

test_that("error conditions are working: evaluate", {
  # no runtime test on CRAN
  skip_on_cran()

  l = lrn(
    "classif.debug",
    timeout = c(train = 0.2),
    # Sys.sleep does not get interrupted reliably
    sleep_train = function() {
      while (TRUE) {
        NULL
      }
    }
  )

  l$encapsulate(
    "evaluate",
    lrn("classif.featureless"),
    function(cond, ...) {
      !inherits(cond, "Mlr3ErrorTimeout")
    }
  )

  expect_error(l$train(tsk("iris")), regexp = "reached elapsed time limit")
  l$configure(error_train = 1, sleep_train = NULL, timeout = c(train = Inf, predict = Inf))
  expect_learner(l$train(tsk("iris")))
})

test_that("error conditions are working: try", {
  # no runtime test on CRAN
  skip_on_cran()

  # try encapsulation prints to console
  null_con = file(nullfile(), open = "wt")
  sink(null_con, type = "message")
  sink(null_con, type = "output")

  on.exit({
    sink(type = "message")
    sink(type = "output")
    close(null_con)
  })

  l = lrn(
    "classif.debug",
    timeout = c(train = 0.01),
    # Sys.sleep does not get interrupted reliably
    sleep_train = function() {
      while (TRUE) {
        NULL
      }
    }
  )

  l$encapsulate(
    "try",
    lrn("classif.featureless"),
    function(cond, ...) {
      !inherits(cond, "Mlr3ErrorTimeout")
    }
  )

  expect_error(l$train(tsk("iris")), class = "Mlr3ErrorTimeout")
  l$configure(error_train = 1, sleep_train = NULL, timeout = c(train = Inf, predict = Inf))
  expect_learner(l$train(tsk("iris")))
})

test_that("error conditions are working: mirai", {
  # no runtime test on CRAN
  skip_on_cran()

  l = lrn(
    "classif.debug",
    timeout = c(train = 0.01),
    # Sys.sleep does not get interrupted reliably
    sleep_train = function() {
      while (TRUE) {
        NULL
      }
    }
  )

  l$encapsulate(
    "mirai",
    lrn("classif.featureless"),
    function(cond, ...) {
      !inherits(cond, "Mlr3ErrorTimeout")
    }
  )

  expect_error(l$train(tsk("iris")), regexp = "reached elapsed time limit")
  l$configure(error_train = 1, sleep_train = NULL, timeout = c(train = Inf, predict = Inf))
  expect_learner(l$train(tsk("iris")))
})

test_that("error conditions are working for predict", {
  # config errors are not caught
  task = tsk("iris")
  l = lrn("classif.debug", error_predict = 1, sleep_predict = function() {
    error_config("all working!")
  })
  l$encapsulate("evaluate", lrn("classif.featureless"))
  l$train(task)
  expect_error(l$predict(task), regexp = "all working!", fixed = TRUE)
})

test_that("when handler overrides the default handling of config errors", {
  task = tsk("iris")
  l = lrn("classif.debug", config_error = TRUE)
  l$encapsulate("evaluate", lrn("classif.featureless"), function(cond, stage) TRUE)
  expect_error(l$train(task), regexp = NA)
  expect_null(l$model)
  expect_prediction(l$predict(task))

  l$encapsulate("evaluate", lrn("classif.featureless"), function(cond, stage) !inherits(cond, "Mlr3ErrorConfig"))
  expect_error(l$train(task), class = "Mlr3ErrorConfig")
})

test_that("when: stage parameter is working", {
  task = tsk("iris")
  l = lrn("classif.debug")

  # input checks on argument 'when':
  expect_error(
    l$encapsulate("evaluate", lrn("classif.featureless"), function(x, y) NULL),
    regexp = "subset of"
  )
  expect_error(
    l$encapsulate("evaluate", lrn("classif.featureless"), "a"),
    regexp = "function"
  )
  expect_error(
    l$encapsulate("evaluate", lrn("classif.featureless"), function(...) NULL),
    regexp = NA
  )

  # we catch error during train, but not during predict
  l$encapsulate("evaluate", lrn("classif.featureless"), function(cond, stage) {
    if (inherits(cond, "Mlr3TestError")) {
      return(stage == "train")
    }
    if (stage == "predict" && grepl("No model stored", cond$message)) {
      return(FALSE)
    }
    stop("test went wrong")
  })
  l$configure(
    sleep_train = function() error_mlr3("a", class = "Mlr3TestError"),
    sleep_predict = function() error_mlr3("a", class = "Mlr3TestError")
  )
  expect_error(l$train(task), regexp = NA)
  expect_null(l$model)
  expect_error(l$predict(task), regexp = "No model stored", class = "Mlr3ErrorLearnerNoModel")
  l$encapsulate("evaluate", lrn("classif.featureless"), function(cond, stage) {
    if (inherits(cond, "Mlr3TestError")) {
      return(stage == "train")
    }
    if (stage == "predict" && grepl("No model stored", cond$message)) {
      return(TRUE)
    }
    stop("test went wrong")
  })
  expect_class(l$predict(task), "PredictionClassif")

  l = lrn("classif.debug", error_train = 1)
  l$encapsulate("evaluate", lrn("classif.featureless"))
  l$train(task)
})

test_that("oob_error is available without storing models via $.extract_oob_error()", {
  LearnerDummyOOB = R6::R6Class(
    "LearnerDummyOOB",
    inherit = LearnerClassif,
    public = list(
      initialize = function() {
        super$initialize(
          id = "classif.dummy_oob",
          param_set = paradox::ps(),
          feature_types = c("logical", "integer", "numeric", "character", "factor", "ordered"),
          predict_types = c("response"),
          properties = c("twoclass", "multiclass", "oob_error"),
          man = NA_character_
        )
      }
    ),
    private = list(
      .train = function(task) {
        list(response = as.character(sample(task$truth(), 1L)))
      },
      .predict = function(task) {
        list(response = rep.int(self$model$response, task$nrow))
      },
      .extract_oob_error = function() {
        0.123
      }
    )
  )

  task = tsk("iris")
  learner = LearnerDummyOOB$new()
  rr = resample(task, learner, rsmp("holdout"), store_models = FALSE)

  expect_equal(rr$aggregate(msr("oob_error")), c(oob_error = 0.123))
})

test_that("oob_error is NA if the training failed", {
  LearnerDummyOOB = R6Class(
    "LearnerDummyOOB",
    inherit = LearnerClassifDebug,
    public = list(
      initialize = function() {
        super$initialize()
        self$properties = c(self$properties, "oob_error")
      },
      oob_error = function() {
        if (is.null(self$model)) {
          stop("No model stored")
        }
        0.123
      }
    ),
    private = list(
      .extract_oob_error = function() {
        0.123
      }
    )
  )

  task = tsk("iris")
  learner = LearnerDummyOOB$new()
  expect_equal(msr("oob_error")$score(NULL, learner = learner), NA_real_)

  learner$param_set$set_values(error_train = 1)
  learner$encapsulate("evaluate", fallback = lrn("classif.featureless"))
  rr = suppressWarnings(resample(task, learner, rsmp("holdout")))
  expect_equal(rr$score(msr("oob_error"))$oob_error, NA_real_)

  learner$param_set$set_values(error_train = 0)
  learner$train(task)
  learner$state$oob_error = NULL
  expect_equal(msr("oob_error")$score(NULL, learner = learner), 0.123)
})

test_that("config error is not caught by encapsulation by default", {
  l = lrn("classif.debug", config_error = TRUE)
  l$encapsulate("evaluate", lrn("classif.featureless"))
  expect_error(l$train(tsk("iris")), regexp = "You misconfigured the learner", class = "Mlr3ErrorConfig")
  expect_null(l$model)
})

test_that("new_levels property is working", {
  learner = lrn("classif.featureless")
  task = tsk("penguins")
  learner$train(task)
  data = task$data()
  set(data, i = 1L, j = "island", value = "NewIsland")

  expect_error(learner$predict_newdata(data), "received task with different column info")

  learner$properties = c(learner$properties, "new_levels")
  expect_prediction(learner$predict_newdata(data))
})

test_that("native_model returns model by default", {
  task = tsk("iris")
  learner = lrn("classif.rpart")
  learner$train(task)
  expect_identical(learner$native_model, learner$model)
  expect_class(learner$native_model, "rpart")
})

test_that("native_model can be overwritten by learner", {
  LearnerWithExtraInfo = R6Class(
    "LearnerWithExtraInfo",
    inherit = LearnerClassif,
    public = list(
      initialize = function() {
        super$initialize(
          id = "classif.extra_info",
          param_set = paradox::ps(),
          feature_types = c("logical", "integer", "numeric", "factor", "ordered"),
          predict_types = c("response"),
          properties = c("twoclass", "multiclass"),
          man = NA_character_
        )
      }
    ),
    active = list(
      native_model = function(rhs) {
        assert_ro_binding(rhs)
        self$model$model
      }
    ),
    private = list(
      .train = function(task) {
        list(
          model = list(response = as.character(sample(task$truth(), 1L))),
          extra_info = "some additional information"
        )
      },
      .predict = function(task) {
        list(response = rep.int(self$model$model$response, task$nrow))
      }
    )
  )

  task = tsk("iris")
  learner = LearnerWithExtraInfo$new()
  learner$train(task)
  expect_list(learner$model)
  expect_true("extra_info" %in% names(learner$model))
  expect_equal(learner$model$extra_info, "some additional information")
  expect_list(learner$native_model)
  expect_false("extra_info" %in% names(learner$native_model))
  expect_true("response" %in% names(learner$native_model))
})

test_that("deadline setter merges, validates, and keeps POSIXct(2)", {
  l = lrn("classif.debug")

  # partial assignment merges instead of overwriting
  l$deadline = c(train = Sys.time() + 60)
  expect_posixct(l$deadline, len = 2L)
  expect_set_equal(names(l$deadline), c("train", "predict"))
  expect_true(is.infinite(as.numeric(l$deadline[["predict"]])))

  # numeric input is converted to POSIXct
  l$deadline = c(predict = 0)
  expect_posixct(l$deadline, len = 2L)

  # non-numeric, non-POSIXct input is rejected
  expect_error(
    {
      l$deadline = c(train = "tomorrow")
    },
    "deadline"
  )
  expect_error(
    {
      l$deadline = c(foo = Sys.time())
    },
    "names of deadline"
  )
})

test_that("deadline works as intended: callr", {
  # no runtime test on CRAN
  skip_on_cran()
  eternal_sleep = function() {
    while (TRUE) {
      Sys.sleep(0.01)
    }
  }

  l = lrn("classif.debug")
  l$encapsulate(
    "callr",
    lrn("classif.featureless"),
    function(cond, ...) {
      !inherits(cond, "Mlr3ErrorTimeout")
    }
  )

  # Train: Test that it interrupts, but not immediately
  allowed = 0.5
  l$configure(sleep_train = eternal_sleep, deadline = c(train = Sys.time() + allowed, predict = as.POSIXct(Inf)))
  expect_error(l$train(tsk("iris")), regexp = "reached elapsed time limit")
  expect_true(Sys.time() >= l$deadline[["train"]])

  # Train: Test that learner can finish before deadline
  allowed = 10
  l$configure(sleep_train = NULL, deadline = c(train = Sys.time() + allowed, predict = as.POSIXct(Inf)))
  expect_no_error(l$train(tsk("iris")))
  expect_true((l$timings["train"] < allowed))

  # Predict: Test that it interrupts, but not immediately
  allowed = 0.5
  l$configure(
    sleep_train = NULL,
    sleep_predict = eternal_sleep,
    deadline = c(train = as.POSIXct(Inf), predict = Sys.time() + allowed)
  )
  l$train(tsk("iris"))
  expect_error(l$predict(tsk("iris")), regexp = "reached elapsed time limit")
  expect_true(Sys.time() >= l$deadline[["predict"]])

  # Predict: Test that learner can finish before deadline
  allowed = 10
  l$configure(
    sleep_train = NULL,
    sleep_predict = NULL,
    deadline = c(train = as.POSIXct(Inf), predict = Sys.time() + allowed)
  )
  l$train(tsk("iris"))
  expect_no_error(l$predict(tsk("iris")))
  expect_true((l$timings["predict"] < allowed))
})

test_that("deadline works as intended: evaluate", {
  # no runtime test on CRAN
  skip_on_cran()
  eternal_sleep = function() {
    while (TRUE) {
      Sys.sleep(0.01)
    }
  }

  l = lrn("classif.debug")
  l$encapsulate(
    "evaluate",
    lrn("classif.featureless"),
    function(cond, ...) {
      !inherits(cond, "Mlr3ErrorTimeout")
    }
  )

  # Train: Test that it interrupts, but not immediately
  allowed = 0.5
  l$configure(sleep_train = eternal_sleep, deadline = c(train = Sys.time() + allowed, predict = as.POSIXct(Inf)))
  expect_error(l$train(tsk("iris")), regexp = "reached elapsed time limit")
  expect_true(Sys.time() >= l$deadline[["train"]])

  # Train: Test that learner can finish before deadline
  allowed = 10
  l$configure(sleep_train = NULL, deadline = c(train = Sys.time() + allowed, predict = as.POSIXct(Inf)))
  expect_no_error(l$train(tsk("iris")))
  expect_true((l$timings["train"] < allowed))

  # Predict: Test that it interrupts, but not immediately
  allowed = 0.5
  l$configure(
    sleep_train = NULL,
    sleep_predict = eternal_sleep,
    deadline = c(train = as.POSIXct(Inf), predict = Sys.time() + allowed)
  )
  l$train(tsk("iris"))
  expect_error(l$predict(tsk("iris")), regexp = "reached elapsed time limit")
  expect_true(Sys.time() >= l$deadline[["predict"]])

  # Predict: Test that learner can finish before deadline
  allowed = 10
  l$configure(
    sleep_train = NULL,
    sleep_predict = NULL,
    deadline = c(train = as.POSIXct(Inf), predict = Sys.time() + allowed)
  )
  l$train(tsk("iris"))
  expect_no_error(l$predict(tsk("iris")))
  expect_true((l$timings["predict"] < allowed))
})

test_that("deadline works as intended: mirai", {
  # no runtime test on CRAN
  skip_on_cran()
  eternal_sleep = function() {
    while (TRUE) {
      Sys.sleep(0.01)
    }
  }

  l = lrn("classif.debug")
  l$encapsulate(
    "mirai",
    lrn("classif.featureless"),
    function(cond, ...) {
      !inherits(cond, "Mlr3ErrorTimeout")
    }
  )

  # Train: Test that it interrupts, but not immediately
  allowed = 0.5
  l$configure(sleep_train = eternal_sleep, deadline = c(train = Sys.time() + allowed, predict = as.POSIXct(Inf)))
  expect_error(l$train(tsk("iris")), regexp = "reached elapsed time limit")
  expect_true(Sys.time() >= l$deadline[["train"]])

  # Train: Test that learner can finish before deadline
  allowed = 10
  l$configure(sleep_train = NULL, deadline = c(train = Sys.time() + allowed, predict = as.POSIXct(Inf)))
  expect_no_error(l$train(tsk("iris")))
  expect_true((l$timings["train"] < allowed))

  # Predict: Test that it interrupts, but not immediately
  allowed = 0.5
  l$configure(
    sleep_train = NULL,
    sleep_predict = eternal_sleep,
    deadline = c(train = as.POSIXct(Inf), predict = Sys.time() + allowed)
  )
  l$train(tsk("iris"))
  expect_error(l$predict(tsk("iris")), regexp = "reached elapsed time limit")
  expect_true(Sys.time() >= l$deadline[["predict"]])

  # Predict: Test that learner can finish before deadline
  allowed = 10
  l$configure(
    sleep_train = NULL,
    sleep_predict = NULL,
    deadline = c(train = as.POSIXct(Inf), predict = Sys.time() + allowed)
  )
  l$train(tsk("iris"))
  expect_no_error(l$predict(tsk("iris")))
  expect_true((l$timings["predict"] < allowed))
})

test_that("fallback state is deep cloned", {
  learner = lrn("classif.rpart")
  learner$encapsulate("evaluate", lrn("classif.featureless"))
  learner$train(tsk("iris"))
  clone = learner$clone(deep = TRUE)

  expect_different_address(learner$state$fallback_state$train_task, clone$state$fallback_state$train_task)
  expect_different_address(learner$state$fallback_state$log, clone$state$fallback_state$log)
  expect_equal(learner$state$fallback_state$model, clone$state$fallback_state$model)
})
  
test_that("predicting with a fallback does not change the learner hash", {
  task = tsk("iris")
  learner = lrn("classif.debug", predict_type = "prob", predict_missing = 0.5)
  suppressWarnings(learner$encapsulate("evaluate", lrn("classif.featureless")))
  learner$train(task)
  hash = learner$hash

  learner$predict(task)
  expect_identical(learner$hash, hash)
  expect_identical(learner$fallback$predict_type, "response")

  learner$predict_newdata_fast(task$data())
  expect_identical(learner$hash, hash)
  expect_identical(learner$fallback$predict_type, "response")

  learner = lrn("classif.debug", predict_type = "prob", error_train = 1)
  suppressWarnings(learner$encapsulate("evaluate", lrn("classif.featureless")))
  learner$train(task)
  hash = learner$hash
  learner$predict(task)
  learner$predict_newdata_fast(task$data())
  expect_identical(learner$hash, hash)
  expect_identical(learner$fallback$predict_type, "response")
})
