test_that("selected_features", {
  task = tsk("sonar")
  lrn = lrn("classif.rpart")
  measures = list(msr("classif.ce"), msr("selected_features"))

  rr = resample(task, lrn, rsmp("holdout"), store_models = TRUE)
  perf = rr$aggregate(measures)
  expect_count(perf[["selected_features"]])
})

test_that("selected_features does not require a unique base learner", {
  LearnerSelectedFeatures = R6Class(
    "LearnerSelectedFeatures",
    inherit = LearnerClassifFeatureless,
    public = list(
      base_learner = function(recursive = Inf) stop("No unique base learner"),
      selected_features = function() self$state$feature_names[1:2]
    )
  )
  task = tsk("iris")
  learner = LearnerSelectedFeatures$new()$train(task)
  prediction = learner$predict(task)

  expect_equal(prediction$score(msr("selected_features"), task = task, learner = learner), c(selected_features = 2))
  expect_equal(msr("selected_features", normalize = TRUE)$score(NULL, task = task, learner = learner), 0.5)
})

test_that("selected_features respects wrapper capabilities and imputation", {
  task = tsk("iris")
  base = lrn("classif.debug")$train(task)
  LearnerSelectedFeatures = R6Class(
    "LearnerSelectedFeatures",
    inherit = LearnerClassifFeatureless,
    public = list(
      base_learner = function(recursive = Inf) base,
      selected_features = Learner$public_methods$selected_features
    )
  )
  learner = LearnerSelectedFeatures$new()$train(task)
  measure = msr("selected_features")

  expect_error(measure$score(NULL, task = task, learner = learner), "Learner does not support feature selection")
  learner$selected_features_impute = "all"
  expect_equal(measure$score(NULL, task = task, learner = learner), length(task$feature_names))
  measure$param_set$set_values(normalize = TRUE)
  expect_equal(measure$score(NULL, task = task, learner = learner), 1)

  learner$properties = setdiff(learner$properties, "selected_features")
  expect_equal(measure$score(NULL, task = task, learner = learner), NA_real_)
})

test_that("selected_features preserves ordinary learner scores", {
  task = tsk("iris")
  tree = lrn("classif.rpart")$train(task)
  unsupported = lrn("classif.debug")$train(task)
  featureless = lrn("classif.featureless")$train(task)

  for (normalize in c(FALSE, TRUE)) {
    measure = msr("selected_features", normalize = normalize)
    n = length(tree$selected_features())
    expected = if (normalize) n / length(task$feature_names) else n
    expect_equal(measure$score(NULL, task = task, learner = tree), expected)
    expect_equal(measure$score(NULL, task = task, learner = unsupported), NA_real_)
    expect_equal(measure$score(NULL, task = task, learner = featureless), 0)
  }
})
