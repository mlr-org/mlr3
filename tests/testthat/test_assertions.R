test_that("assert_empty_ellipsis works", {
  expect_error(assert_empty_ellipsis(1), "Received 1 unnamed argument")
  expect_error(assert_empty_ellipsis(1, 2), "Received 2 unnamed argument")
  expect_error(assert_empty_ellipsis(a = 1), "that were unused: a")
  expect_error(assert_empty_ellipsis(a = 1, b = 2), "that were unused: a, b")
  expect_error(assert_empty_ellipsis(a = 1, b = 1, 2), "1 unnamed, as well as named arguments a, b")
  expect_null(assert_empty_ellipsis())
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
