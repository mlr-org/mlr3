test_that("assert_learners checks the task type", {
  learners = lrns(c("classif.rpart", "regr.rpart"))
  expect_list(assert_learners(learners), len = 2L)
  expect_error(assert_learners(learners, task_type = "classif"), "regr.rpart.*task type 'classif'", class = "Mlr3ErrorInput")
  expect_error(assert_learners(learners, task = tsk("mtcars")), "classif.rpart.*task type 'regr'", class = "Mlr3ErrorInput")
  expect_list(assert_learners(learners[1L], task_type = "classif"), len = 1L)
})

test_that("plural assertions use the variable name in the error message", {
  my_objects = list(1)
  expect_error(assert_tasks(my_objects), "'my_objects'")
  expect_error(assert_learners(my_objects), "'my_objects'")
  expect_error(assert_measures(my_objects), "'my_objects'")
  expect_error(assert_resamplings(my_objects), "'my_objects'")
  my_ids = "a"
  expect_error(assert_row_ids(my_ids), "'my_ids'")
})

test_that("assert_empty_ellipsis works", {
  expect_error(assert_empty_ellipsis(1), "Received 1 unnamed argument")
  expect_error(assert_empty_ellipsis(1, 2), "Received 2 unnamed argument")
  expect_error(assert_empty_ellipsis(a = 1), "that were unused: a")
  expect_error(assert_empty_ellipsis(a = 1, b = 2), "that were unused: a, b")
  expect_error(assert_empty_ellipsis(a = 1, b = 1, 2), "1 unnamed, as well as named arguments a, b")
  expect_null(assert_empty_ellipsis())
})

test_that("assert_task checks type, feature types, and properties", {
  task = tsk("iris")
  expect_class(
    assert_task(task, task_type = "classif", feature_types = "numeric", task_properties = "multiclass"),
    "Task"
  )
  expect_error(assert_task(task, task_type = "regr"), "must have type 'regr'", class = "Mlr3ErrorInput")
  expect_error(assert_task(task, feature_types = "factor"), "unsupported feature types", class = "Mlr3ErrorInput")
  expect_error(assert_task(task, task_properties = "twoclass"), "missing the following properties: twoclass")
  expect_error(assert_task(1), "Task")
  expect_error(assert_tasks(list(task), task_type = "regr"), "must have type 'regr'", class = "Mlr3ErrorInput")
})

test_that("assert_learner checks type and properties", {
  learner = lrn("classif.rpart")
  expect_class(assert_learner(learner, task = tsk("iris"), properties = "missings"), "Learner")
  expect_error(assert_learner(learner, task = tsk("mtcars")), "must have task type 'regr'", class = "Mlr3ErrorInput")
  expect_error(assert_learner(learner, properties = "foo"), "must have the properties: foo", class = "Mlr3ErrorInput")
  expect_error(assert_learners(list(learner, learner), unique_ids = TRUE), "unique IDs", class = "Mlr3ErrorInput")
})

test_that("assert_learnable", {
  learner = lrn("classif.rpart")
  expect_null(assert_learnable(tsk("iris"), learner))
  expect_error(assert_learnable(tsk("mtcars"), learner), "does not match type", class = "Mlr3ErrorInput")

  task = convert_task(tsk("iris"), new_type = "unsupervised", target = NULL)
  expect_error(assert_learnable(task, learner), "cannot be trained with", class = "Mlr3ErrorInput")

  learner = lrn("classif.featureless")
  learner$properties = setdiff(learner$properties, c("missings", "multiclass"))
  expect_error(assert_learnable(tsk("penguins"), learner), "missing values in column", class = "Mlr3ErrorInput")
  expect_error(assert_learnable(tsk("iris"), learner), "property 'multiclass'", class = "Mlr3ErrorInput")

  learner = lrn("classif.rpart", cp = paradox::to_tune(0.01, 0.1))
  expect_error(assert_learnable(tsk("iris"), learner), "TuneToken", class = "Mlr3ErrorConfig")
  expect_null(assert_learnable(tsk("iris"), learner, param_values = list(cp = 0.1)))

  task = tsk("iris")
  task$cbind(data.table(w = rep(1, 150)))
  task$set_col_roles("w", "weights_learner")
  learner = lrn("classif.rpart", use_weights = "error")
  expect_error(assert_learnable(task, learner), "cannot be trained with weights", class = "Mlr3ErrorConfig")
})

test_that("assert_predictable", {
  task = tsk("penguins")
  learner = lrn("classif.rpart")$train(task)
  expect_null(assert_predictable(task, learner))

  task_cols = task$clone()$select(c("bill_depth", "island"))
  expect_error(assert_predictable(task_cols, learner), "different columns", class = "Mlr3ErrorInput")

  task_levels = task$clone()
  task_levels$set_levels(list(island = c("Torgersen", "Dream", "Biscoe")))
  expect_error(assert_predictable(task_levels, learner), "different column info", class = "Mlr3ErrorInput")

  learner$properties = c(learner$properties, "new_levels")
  expect_null(assert_predictable(task_levels, learner))
})

test_that("assert_measures and assert_resampling", {
  expect_error(assert_measures(msrs(c("classif.ce", "classif.ce"))), "unique IDs", class = "Mlr3ErrorInput")
  expect_error(assert_measure(msr("classif.ce"), task = tsk("mtcars")), "not compatible", class = "Mlr3ErrorInput")
  learner = lrn("classif.rpart")
  expect_error(assert_measure(msr("regr.mse"), learner = learner), "not compatible", class = "Mlr3ErrorInput")

  resampling = rsmp("holdout")
  expect_class(assert_resampling(resampling, instantiated = FALSE), "Resampling")
  expect_error(assert_resampling(resampling, instantiated = TRUE), "must be instantiated", class = "Mlr3ErrorConfig")
  resampling$instantiate(tsk("iris"))
  expect_class(assert_resampling(resampling, instantiated = TRUE), "Resampling")
  expect_error(assert_resampling(resampling, instantiated = FALSE), "may not be instantiated", class = "Mlr3ErrorInput")
  expect_error(assert_resamplings(list(resampling, 1)), "Resampling")
})

test_that("assert_row_ids", {
  task = tsk("iris")
  expect_identical(assert_row_ids(c(1, 2), task = task), 1:2)
  expect_identical(assert_row_ids(integer(), task = task), integer())
  expect_null(assert_row_ids(NULL, null.ok = TRUE))
  expect_error(assert_row_ids(NULL))
  expect_error(assert_row_ids(1.5))
  expect_error(assert_row_ids(c(1, 151), task = task), "do not exist in task 'iris'", class = "Mlr3ErrorInput")
})

test_that("assert_row_sums", {
  expect_null(assert_row_sums(matrix(c(0.2, 0.5, 0.8, 0.5), nrow = 2L)))
  expect_null(assert_row_sums(matrix(numeric(), nrow = 0L, ncol = 2L)))
  expect_null(assert_row_sums(matrix(c(0.2, NA, 0.8, NA), nrow = 2L)))
  expect_error(assert_row_sums(matrix(c(0.2, 0.5, NA, 0.5), nrow = 2L)), "observation 1 are partly missing")
  expect_error(assert_row_sums(matrix(c(0.2, 0.5, 0.8, 0.6), nrow = 2L)), "observation 2 do sum up to")
})

test_that("assert_range, assert_id, and assert_prediction_count", {
  expect_identical(assert_range(c(0, 1)), c(0, 1))
  expect_identical(assert_range(c(-Inf, Inf)), c(-Inf, Inf))
  expect_identical(assert_range(c(1, 1)), c(1, 1))
  expect_error(assert_range(c(1, 0)), "Invalid range", class = "Mlr3ErrorInput")
  expect_error(assert_range(c(0, NA)))
  expect_error(assert_range(1))

  expect_identical(assert_id("a.b"), "a.b")
  expect_error(assert_id(""))
  expect_error(assert_id("a%b"), "special character", class = "Mlr3ErrorConfig")

  expect_null(assert_prediction_count(3L, 3L, "response"))
  expect_error(assert_prediction_count(2L, 3L, "response"), "1 observations is missing", class = "Mlr3ErrorLearner")
  expect_error(assert_prediction_count(5L, 3L, "response"), "2 additional predictions", class = "Mlr3ErrorLearner")
})

test_that("assert_param_values", {
  expect_list(assert_param_values(list(list(list(cp = 0.1)), list(list())), n_learners = 2L))
  expect_list(assert_param_values(list(list(NULL))))
  expect_error(assert_param_values(list(list(list(cp = 0.1))), n_learners = 2L))
  expect_error(assert_param_values(list(list(1))), "three-time nested list", class = "Mlr3ErrorInput")
  expect_error(assert_param_values(list(list(list(0.1)))), "three-time nested list", class = "Mlr3ErrorInput")
})
  
test_that("assertions handle task types that are not registered", {
  learner = lrn("classif.rpart")
  expect_error(assert_learner(learner, task_type = "foo"), "must have task type 'foo'", class = "Mlr3ErrorInput")
  expect_false(test_matching_task_type("classif", list(task_type = "foo"), "learner"))
  expect_true(test_matching_task_type("foo", list(task_type = "foo"), "learner"))
  expect_false(test_matching_task_type("unsupervised", msr("regr.mse"), "measure"))
  expect_true(test_matching_task_type("regr", lrn("regr.rpart"), "learner"))

  task = convert_task(tsk("iris"), new_type = "unsupervised", target = NULL)
  expect_error(assert_measure(msr("regr.mse"), task = task), "not compatible", class = "Mlr3ErrorInput")
})
