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
