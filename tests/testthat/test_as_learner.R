test_that("as_learner conversion", {
  learner = lrn("classif.rpart")
  converted = as_learner(learner)
  cloned = as_learner(learner, clone = TRUE)

  expect_class(converted, "Learner")
  expect_same_address(learner, converted)
  expect_different_address(learner, cloned)

  expect_list(as_learners(learner), types = "Learner")
  expect_list(as_learners(list(learner)), types = "Learner")
})

test_that("discard_state", {
  learner = lrn("classif.rpart")$train(tsk("iris"))
  learner2 = as_learner(learner, clone = TRUE, discard_state = TRUE)
  expect_null(learner2$state)
  expect_false(is.null(learner$state))

  learner3 = lrn("classif.rpart")
  as_learner(learner3, clone = FALSE, discard_state = TRUE)
  expect_null(learner3$state)
})

test_that("error when arguments are misspelled", {
  expect_error(as_learner(lrn("classif.rpart"), clone2 = TRUE), "Received the following")
})

test_that("discard_state keeps the state of the input learner if cloning fails", {
  LearnerFailingClone = R6Class(
    "LearnerFailingClone",
    inherit = LearnerClassifFeatureless,
    private = list(
      deep_clone = function(name, value) {
        stop("clone failed")
      }
    )
  )
  learner = LearnerFailingClone$new()
  learner$train(tsk("iris"))
  expect_error(as_learner(learner, clone = TRUE, discard_state = TRUE), "clone failed")
  expect_class(learner$model, "classif.featureless_model")
})

test_that("printing a result table restores the class if printing fails", {
  tab = resample(tsk("iris"), lrn("classif.featureless"), rsmp("holdout"))$score()
  expect_class(tab, "rr_score")
  expect_output(print(tab), "Hidden columns")
  expect_class(tab, "rr_score")

  local_mocked_bindings(catf = function(...) stop("print failed"))
  expect_error(capture.output(print(tab)), "print failed")
  expect_class(tab, "rr_score")
})
