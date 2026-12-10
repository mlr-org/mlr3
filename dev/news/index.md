# Changelog

## mlr3 (development version)

- BREAKING CHANGE:
  [`as_task_classif()`](https://mlr3.mlr-org.com/dev/reference/as_task_classif.md)
  and
  [`as_task_regr()`](https://mlr3.mlr-org.com/dev/reference/as_task_regr.md)
  now raise an error if the target column contains missing values
  instead of showing a message
  ([\#1442](https://github.com/mlr-org/mlr3/issues/1442)).
- feat:
  [`default_fallback()`](https://mlr3.mlr-org.com/dev/reference/default_fallback.md)
  now supports learners that inherit directly from `Learner`, e.g.,
  [`mlr3pipelines::GraphLearner`](https://mlr3pipelines.mlr-org.com/reference/mlr_learners_graph.html),
  by dispatching on their `task_type`. If no fallback learner is
  available,
  [`default_fallback()`](https://mlr3.mlr-org.com/dev/reference/default_fallback.md)
  now raises an error instead of returning `NULL`
  ([\#1545](https://github.com/mlr-org/mlr3/issues/1545)).
- fix: Mutating a shallow clone of a task via `$rename()`,
  `$set_levels()`, `$droplevels()`, `$cbind()`, `$labels`, or
  `$positive` no longer modifies the column information of the original
  task.
- fix: Errors caused by prior misconfiguration (e.g., predicting with an
  untrained learner, uninstantiated resamplings, missing stored models
  or backends, and unsupported predict types) now signal
  `Mlr3ErrorConfig` instead of `Mlr3ErrorInput`, so they are no longer
  masked by fallback learners under encapsulation
  ([\#1500](https://github.com/mlr-org/mlr3/issues/1500)).
- fix: `tgen("moons")` now raises an error that names the missing
  parameter if `sigma` is not set. Previously, `$generate()` failed with
  “invalid arguments”.
- fix: `Resampling$instantiate()` on a task without groups now drops the
  groups of a task the resampling was instantiated on before.
  Previously, `$train_set()` and `$test_set()` translated the row ids
  with the groups of the earlier task and returned wrong row ids.
- fix: `lrn("regr.featureless")` and `lrn("regr.debug")` now ignore
  observations with weight 0 when they compute weighted quantiles.
  Previously, such an observation still shifted the quantiles, and the
  largest observation was always the 100% quantile, whatever its weight.
- fix: `lrn("classif.debug")` and `lrn("regr.debug")` with
  `predict_missing_type = "omit"` now omit the share of predictions
  given by `predict_missing`. Previously, this share was returned and
  the rest was omitted.
- fix: Task generators based on mlbench now always assign the same label
  to the same class and return a task with all classes as levels.
  Previously, the labels were assigned in the order of the classes that
  were drawn, so that for a small `n` the label `"B"` of
  `tgen("2dnormals", cl = 5)` could refer to class 5, and `$generate(1)`
  failed.
- fix: `BenchmarkResult$combine()` and
  [`c()`](https://rdrr.io/r/base/c.html) no longer fail if the benchmark
  result to add is empty.
- fix: `TaskClassif$properties` now derives `"twoclass"` and
  `"multiclass"` from the current target column. Previously, the
  property was not updated after changing the target via `$col_roles` or
  `$set_col_roles()` or the levels via `$set_levels()` or `$rbind()`, so
  that learners without multiclass support accepted multiclass tasks.
  The `$hash` of the task now also uses the current class property, so
  that tasks with the same target have the same hash, regardless of how
  the target was set.
- BREAKING CHANGE: `ContextResample$learner` can no longer be replaced
  by another learner in a callback. Previously, a learner assigned in
  the stage `on_resample_begin` was trained and its model and
  predictions were stored under the original learner, and a learner
  assigned in a later stage was silently ignored. Callbacks can still
  modify the learner in place, e.g. write to `context$learner$state`.
- fix: `tgen("simplex")` now raises an informative error if `n` is too
  small for the dimension `d` to draw at least one observation per
  class. Previously, `$generate()` failed with an assertion on the
  levels of the target. The id of the generated task now contains the
  number of rows of the task instead of `n`.
- fix: `lrn("regr.featureless")` with `robust = TRUE` and observation
  weights now returns the same weighted median and MAD if all weights
  are multiplied by a constant. Previously, the result depended on
  rounding errors in the cumulated weights.
- fix: `$plot()` of task generators now checks the number of samples
  `n`. Previously, values like `n = 0` resulted in errors like
  “subscript out of bounds”.
- fix:
  [`convert_task()`](https://mlr3.mlr-org.com/dev/reference/convert_task.md)
  now keeps the factor levels, column labels, `$man`, and
  `$characteristics` of the task. Previously, levels set with
  `$set_levels()` were reset to the levels of the backend, so that
  values removed from the task reappeared. `drop_levels = TRUE` now only
  drops unused levels of the target, as documented, and no longer the
  unused levels of features.
- fix:
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md)
  with callbacks that write to `$data_extra` now stores the extra data
  with the experiment that produced it, instead of assigning it to
  another task, learner, or resampling.
- fix: `TaskClassif$droplevels()` now leaves the task unchanged if it
  fails because fewer than two levels of the target would remain.
  Previously, the task kept a single class level and could no longer be
  printed or trained on.
- fix:
  [`assert_learners()`](https://mlr3.mlr-org.com/dev/reference/mlr_assertions.md)
  now checks the argument `task_type`. Previously, the argument was
  ignored.
- fix: `tgen("2dnormals")`, `tgen("simplex")`, and `tgen("spirals")` now
  accept all values that mlbench accepts for the radius `r` (lower bound
  0 instead of 1), the side length `sides`, and the number of `cycles`
  (numeric instead of integer). The defaults of `cl`, `sd`, `sd1`, and
  `sd2` of `tgen("2dnormals")` and `tgen("smiley")` are now documented.
- fix: `BenchmarkResult$filter()`, `$resample_result()`, and
  `$set_threshold()` now raise an error if `i` contains missing values.
  Previously, `$filter(i = NA)` silently removed all resample results.
- fix: `tgen("xor")` now documents the default `d = 2` and rejects
  `d = 1`. Previously, the default was documented as `d = 1`, and
  `d = 1` was accepted but failed in `$generate()`.
- fix: `lrn("regr.debug")` with `predict_missing` and predict type
  `"se"` now returns missing values for the same observations in the
  response and the standard error.
- fix:
  [`as_task_classif()`](https://mlr3.mlr-org.com/dev/reference/as_task_classif.md)
  and
  [`as_task_regr()`](https://mlr3.mlr-org.com/dev/reference/as_task_regr.md)
  now raise an error for unknown arguments if called with a task that
  already has the requested type. Previously, arguments like `target`
  were silently ignored and the task was returned with its old target.
  Use
  [`convert_task()`](https://mlr3.mlr-org.com/dev/reference/convert_task.md)
  to change the target.
- fix:
  [`assert_learner()`](https://mlr3.mlr-org.com/dev/reference/mlr_assertions.md),
  [`assert_measure()`](https://mlr3.mlr-org.com/dev/reference/mlr_assertions.md),
  [`assert_learnable()`](https://mlr3.mlr-org.com/dev/reference/mlr_assertions.md),
  and
  [`assert_predictable()`](https://mlr3.mlr-org.com/dev/reference/mlr_assertions.md)
  now raise an informative error for a task type that is not registered
  in `mlr_reflections$task_types`. Previously, they failed with
  “argument is of length zero”.
- fix: `tgen("2dnormals")`, `tgen("xor")`, and `tgen("simplex")` now
  reject parameter values that result in more than 26 classes
  (`cl > 26`, `d > 5`, and `d > 25`, respectively). Previously, the
  target of the generated task silently contained missing values,
  because the classes are labeled with letters.
- fix: [`print()`](https://rdrr.io/r/base/print.html) for the result of
  [`score_roc_measures()`](https://mlr3.mlr-org.com/dev/reference/score_roc_measures.md)
  now shows the confusion matrix with the truth in rows and the
  prediction in columns, as labeled. Previously, the counts of false
  positives and false negatives were shown in each other’s place.
  [`score_roc_measures()`](https://mlr3.mlr-org.com/dev/reference/score_roc_measures.md)
  now returns unnamed scores, ignores observation weights so that the
  measures match the returned confusion matrix, and raises an error for
  predictions that are not binary classification predictions.
- fix: `LearnerRegr`’s `$hash` and `$phash` now include `$quantiles` and
  `$quantile_response`, so learners predicting different quantiles are
  no longer treated as identical, e.g., when combining resample results
  ([\#1518](https://github.com/mlr-org/mlr3/issues/1518)). Subclasses of
  `Learner` can now add fields to the hash via the private field
  `$.extra_hash`.
- fix: `Prediction$score()` and `Measure$score()` no longer warn that a
  measure is “missing predict type ‘NA’” if the measure does not use a
  predict type.
- fix:
  [`default_fallback()`](https://mlr3.mlr-org.com/dev/reference/default_fallback.md)
  no longer raises an error for learners with predict type `"quantiles"`
  whose `$quantiles` are not set
  ([\#1646](https://github.com/mlr-org/mlr3/issues/1646)). The fallback
  learner now uses the `$quantiles` and `$quantile_response` of the
  learner when it is trained and when it predicts, so quantiles set or
  changed after `$encapsulate()` are respected.
- fix: `lrn("classif.debug")` now continues from the stored model when
  hotstarting and only updates `iter`. Previously, the model was rebuilt
  without the fields written by `check_pid`, `count_marshaling`, and
  `save_tasks`, and the response was drawn again without the weights.
- fix: `Learner$predict()` and `Learner$predict_newdata()` no longer
  raise an error about the `validate` field of the learner if the task
  to predict on has an internal validation task. The setting only
  concerns training.
- fix:
  [`as_task_unsupervised()`](https://mlr3.mlr-org.com/dev/reference/as_task_unsupervised.md)
  now converts supervised tasks to a `TaskUnsupervised` instead of
  returning them unchanged.
  [`convert_task()`](https://mlr3.mlr-org.com/dev/reference/convert_task.md)
  now supports `new_type = "unsupervised"` and no longer warns when
  converting an unsupervised task.
  [`as_task_classif()`](https://mlr3.mlr-org.com/dev/reference/as_task_classif.md)
  and
  [`as_task_regr()`](https://mlr3.mlr-org.com/dev/reference/as_task_regr.md)
  gained methods for `TaskUnsupervised`.
- fix: `BenchmarkResult$aggregate()` with `conditions = TRUE` now
  returns the number of resampling iterations with at least one warning
  or error, as documented, instead of the total number of warnings or
  errors.
- fix: `lrn("classif.featureless")` with `method = "sample"` now
  predicts uniformly over all classes of the task, as documented,
  instead of only the classes observed in the training set. Training on
  a task whose weights are all 0 now raises an error instead of
  predicting `NaN` probabilities.
- fix:
  [`as_task_classif()`](https://mlr3.mlr-org.com/dev/reference/as_task_classif.md)
  and
  [`as_task_regr()`](https://mlr3.mlr-org.com/dev/reference/as_task_regr.md)
  now raise an error for unknown arguments if called with a
  `data.frame`, `matrix`, or `formula`. Previously, misspelled arguments
  like `positve` were silently ignored.
- fix:
  [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md) and
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md)
  with `allow_hotstart = TRUE` now find the hotstart learners if the
  task has an internal validation task and the learner does not
  validate. Previously, the hash of the task used for the lookup
  included the internal validation task, which is removed before
  training, so no learner was found and all models were trained from
  scratch.
- fix:
  [`as_prediction_classif()`](https://mlr3.mlr-org.com/dev/reference/as_prediction_classif.md)
  and
  [`as_prediction_regr()`](https://mlr3.mlr-org.com/dev/reference/as_prediction_regr.md)
  now store all columns that are not reserved prediction columns as
  extra data, so predictions with extra data survive the round trip
  through
  [`as.data.table()`](https://rdrr.io/pkg/data.table/man/as.data.table.html).
  [`as_prediction_regr()`](https://mlr3.mlr-org.com/dev/reference/as_prediction_regr.md)
  now also reconstructs quantile predictions from columns named
  `q<prob>` and raises an error for tables with a `distr` column.
  `PredictionClassif` and `PredictionRegr` now reject extra data whose
  names collide with reserved prediction columns
  ([\#1517](https://github.com/mlr-org/mlr3/issues/1517)).
- fix:
  [`convert_task()`](https://mlr3.mlr-org.com/dev/reference/convert_task.md),
  [`as_task_classif()`](https://mlr3.mlr-org.com/dev/reference/as_task_classif.md),
  and
  [`as_task_regr()`](https://mlr3.mlr-org.com/dev/reference/as_task_regr.md)
  no longer fail if the task has a positive class and the new target is
  a different column. The positive class is now only kept if it is a
  class of the new binary target.
- fix:
  [`convert_task()`](https://mlr3.mlr-org.com/dev/reference/convert_task.md)
  now finds the task class of an extension package if the package is
  loaded but not attached.
- fix:
  [`assert_validate()`](https://mlr3.mlr-org.com/dev/reference/mlr_assertions.md)
  now rejects the validation ratios 0 and 1, so that setting `$validate`
  of a learner to one of them raises an error. Previously, the error was
  raised during training and did not mention `validate`.
- fix: `lrn("regr.featureless")` now declares `FALSE` as the default of
  `robust`, as documented.
- fix: `lrn("regr.featureless")` now declares `FALSE` as the default of
  `robust`, as documented, and no longer initializes it in
  `$param_set$values`. Previously, the declared default was `TRUE`, and
  a learner with `robust` unset predicted the median. The behavior of a
  newly initialized featureless learner did not change.
- BREAKING CHANGE:
  [`install_pkgs()`](https://mlr3.mlr-org.com/dev/reference/install_pkgs.md)
  now installs packages with
  [`pak::pkg_install()`](https://pak.r-lib.org/reference/pkg_install.html)
  instead of the remotes package. Arguments in `...` are passed to
  [`pak::pkg_install()`](https://pak.r-lib.org/reference/pkg_install.html),
  so `force` is no longer available. Repositories with a branch, tag,
  commit, or pull request, e.g. `"mlr-org/mlr3learners@main"`, are now
  recognized as the same package as `"mlr3learners"` and replace it.
- fix:
  [`install_pkgs()`](https://mlr3.mlr-org.com/dev/reference/install_pkgs.md)
  and
  [`extract_pkgs()`](https://mlr3.mlr-org.com/dev/reference/install_pkgs.md)
  now work on an empty list, and
  [`extract_pkgs()`](https://mlr3.mlr-org.com/dev/reference/install_pkgs.md)
  raises an informative error for objects it cannot handle.
- fix: `ResampleResult$filter()` now keeps the iterations sorted, so
  that combining a filtered result with
  [`c()`](https://rdrr.io/r/base/c.html) no longer errors and
  `$predictions()` and `$learners` stay ordered by iteration. Tasks,
  learners, resamplings, and extra data that are no longer referenced
  are now removed from the filtered result.
- fix: `lrn("classif.rpart")` and `lrn("regr.rpart")` now raise an
  informative error if the task has no features.
- fix: `lrn("classif.debug")` now checks that `sleep_train` and
  `sleep_predict` are functions, and computes the internal validation
  scores if `predict_missing` is set. `lrn("classif.debug")` and
  `lrn("regr.debug")` no longer fail if `predict_missing_type` is set
  without `predict_missing`.
- fix:
  [`as_learner()`](https://mlr3.mlr-org.com/dev/reference/as_learner.md)
  with `clone = TRUE` and `discard_state = TRUE` no longer removes the
  state of the input learner if cloning fails or is interrupted.
- fix: `rsmp("cv")` and `rsmp("repeated_cv")` on a stratified task now
  create folds whose sizes differ by at most one observation.
  Previously, each stratum assigned its remainder to the first folds, so
  that e.g. 10 strata with 11 observations each and 10 folds resulted in
  one fold with 20 and nine folds with 10 observations. Stratified
  instances created with the same seed differ from those of earlier
  versions.
- fix: `lrn("regr.featureless")` and `lrn("regr.debug")` now raise an
  error if `$quantiles` or `$quantile_response` are changed after
  training, or if the predict type is set to `"quantiles"` after
  training. Previously, `lrn("regr.featureless")` returned the quantiles
  of the trained model labeled with the new probabilities.
- fix: `BenchmarkResult$obs_loss()` now works for benchmark results with
  learners of different predict types, instead of failing with an error
  about inconsistent columns.
- fix: `Measure$aggregate()` with `average = "macro_weighted"` now takes
  the weights and the number of samples from the predict sets of the
  measure instead of always using the test set. Previously, measures on
  other predict sets were aggregated to `NaN` or weighted by the size of
  the test sets. An `aggregator` that does not accept the scores and the
  weights as first and second argument, e.g. `max`, now raises an error
  instead of silently aggregating the weights together with the scores.
- fix: `PredictionClassif` now raises an error if the predicted response
  contains labels that are not class labels of the task, instead of
  silently converting them to missing values.
- fix:
  [`as.data.table()`](https://rdrr.io/pkg/data.table/man/as.data.table.html)
  for a `BenchmarkResult` now respects the documented arguments
  `reassemble_learners` and `convert_predictions`, which were silently
  ignored. The argument `hashes`, which had no effect, now adds the
  columns `task_hash`, `learner_hash`, and `resampling_hash`.
- fix: `rsmp("cv")` and `rsmp("repeated_cv")` now raise an error on
  instantiation if the task has fewer observations or groups than folds.
  Previously, `$test_set()` of `rsmp("cv")` returned `NA` for the empty
  folds and
  [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md)
  failed with a misleading error about a different task. On stratified
  tasks, where single folds may stay empty, `$test_set()` now returns an
  empty set.
- fix: `Learner$predict()` on a `TaskUnsupervised` now returns the
  predicted classes of a classification learner instead of only missing
  values, and no longer errors with predict type `"prob"`.
- fix:
  [`as.data.table()`](https://rdrr.io/pkg/data.table/man/as.data.table.html)
  for a `ResampleResult` now respects the documented arguments
  `reassemble_learners` and `convert_predictions`, which were silently
  ignored.
- fix: `Measure$aggregate()` with `average = "micro"` now returns `NaN`
  with a warning if no predictions are stored for the predict sets of
  the measure, like `average = "macro"`, instead of failing with an
  assertion on the prediction. Measures that require the model or the
  train set of each iteration now raise an informative error when
  micro-averaged, and the result is named with the id of the measure.
- fix: `Learner$phash` now includes `$predict_sets`, so the partial
  hashes of all learners change. Previously, combining benchmark results
  of learners that differed only in their predict sets kept only the
  first learner, so `BenchmarkResult$score()` returned a learner with
  the wrong predict sets and omitted the prediction columns of the other
  predict sets.
- fix: `rsmp("subsampling")` now returns all observations as test set if
  the training set is empty, e.g. for `ratio = 0` or if `ratio` times
  the number of observations rounds to zero. Previously, the test set
  was empty, too.
- fix: `PredictionRegr$filter()` and
  [`c()`](https://rdrr.io/r/base/c.html) with `keep_duplicates = FALSE`
  now also subset the distributions of predictions with predict type
  `"distr"`, which previously kept the distributions of all rows
  ([\#1400](https://github.com/mlr-org/mlr3/issues/1400)).
- fix:
  [`as_result_data()`](https://mlr3.mlr-org.com/dev/reference/as_result_data.md)
  now raises an error if the predictions of an iteration are not named
  with the predict sets, e.g. `list(test = prediction)`, instead of
  creating a result whose scores are all `NaN`. The argument
  `iterations` now also accepts integer-valued doubles.
- fix: [`c()`](https://rdrr.io/r/base/c.html) now aligns the probability
  columns of `PredictionClassif` objects by class label, so combining
  predictions with a different order of the class levels, e.g., from
  tasks with a different positive class, no longer swaps the
  probabilities. Combining classification predictions with different
  class labels or regression predictions with different quantiles now
  raises an error.
- fix: `ResampleResult$warnings`, `$errors`, and `$obs_loss()` now
  report the resampling iteration instead of the position of the
  iteration in the result, which differed after `$filter()`.
  `$obs_loss()` now raises an informative error if no predictions are
  stored for the requested predict sets.
- fix: `rsmp("bootstrap")` no longer fails with “incorrect number of
  dimensions” on tasks with a single observation or a single group.
- fix: `PredictionClassif` now raises an error for probability matrices
  without column names or with duplicated column names, instead of
  silently replacing all probabilities with zero and drawing a random
  response.
- fix: `ResampleResult$discard()`, `$marshal()`, and `$unmarshal()` on a
  resample result extracted with `BenchmarkResult$resample_result()` now
  only change the models of this resample result instead of the models
  of the complete benchmark result. These methods and their
  `BenchmarkResult` counterparts now return the object itself invisibly,
  as documented, instead of the internal `ResultData`.
- fix: `Resampling$hash` now includes the groups of the task the
  resampling was instantiated on. Previously, resamplings instantiated
  on two tasks with the same group ids but a different assignment of
  observations to groups could have the same hash although their
  training and test sets differed. The hashes of all instantiated
  resamplings change.
- fix: `msr("classif.fbeta")` now accepts non-integer values for `beta`,
  e.g. `beta = 0.5`.
- fix: Predicting zero rows with a `LearnerRegr` with predict type
  `"quantiles"` now returns a prediction with an empty quantiles matrix,
  so it can be combined with other quantile predictions, e.g., in
  [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md)
  with an empty test set.
- fix: `ResampleResult$new()` and
  [`as_resample_result()`](https://mlr3.mlr-org.com/dev/reference/as_resample_result.md)
  now raise an error if the `ResultData` contains more than one resample
  result and no `view` is given, or if `view` is not a `uhash` of the
  `ResultData`. Previously, the results of all resample results were
  silently pooled.
- fix: `Resampling$instantiate()` on a task with duplicated row ids now
  keeps all copies of an observation together in the training set or in
  the test set. Previously, the copies were sampled independently, so
  the same observation could be used for training and testing in one
  iteration. The sampling is now performed on the unique row ids, which
  changes set sizes and iteration counts (e.g. for `rsmp("loo")`) on
  such tasks.
- fix: `PredictionClassif$set_threshold()` with a vector of thresholds
  now keeps the response of observations with missing probabilities
  missing, instead of assigning a random class label.
- fix: `msr("best_valid_score")` with `select` now uses the id
  `"best_<select>"`, e.g. `"best_acc"`, instead of `"<select>"`, so that
  it can be scored together with `msr("internal_valid_score")` for the
  same score, which previously failed because both measures had the same
  id. Both measures gain the read-only field `$select`, which is now
  part of the hash.
- fix: The similarity measures `msr("sim.jaccard")` and `msr("sim.phi")`
  now pass `$na_value` to the similarity function, and a cloned measure
  no longer calls the function of the measure it was cloned from. The
  hyperparameter `p` of `msr("sim.phi")`, which was silently ignored,
  now overrides the number of features of the task.
- fix: `ResampleResult$set_threshold()` and
  `BenchmarkResult$set_threshold()` no longer corrupt the stored
  predictions of resample results with more than one iteration, which
  made all scores `NaN`. Both methods now return the object itself
  invisibly.
- fix: `rsmp("custom")` now requires `test_sets`, requires at least one
  iteration, and stores the row ids as integers. Previously,
  `test_sets = NULL` was accepted and `$test_set()` returned `NULL`.
  `rsmp("custom_cv")` now accepts a character vector for `f`, as
  documented.
- fix: `PredictionRegr` now checks that `truth` is numeric and has one
  element per observation. A missing `truth` is now replaced by one
  missing value per observation instead of a single missing value.
- fix:
  [`as_result_data()`](https://mlr3.mlr-org.com/dev/reference/as_result_data.md)
  and
  [`as_resample_result()`](https://mlr3.mlr-org.com/dev/reference/as_resample_result.md)
  no longer remove the state of the first learner passed to them.
- fix: `msr("internal_valid_score")` and `msr("best_valid_score")` now
  return `NA`, as documented, if the learner reports no validation
  scores or reports them as a named vector that does not contain the
  selected score, instead of failing with “subscript out of bounds”. A
  validation score that is not a single number now raises an informative
  error.
- fix: `PredictionRegr` now checks that the quantiles matrix is numeric,
  that its `probs` attribute matches the number of columns and is
  unique, and that the quantile response is one of the predicted
  quantiles.
- fix: `ResampleResult$learners` is now ordered by resampling iteration
  also when the hyperparameter values of the learners differ between
  iterations, e.g., for results created with
  [`as_result_data()`](https://mlr3.mlr-org.com/dev/reference/as_result_data.md).
  Previously, the learners were ordered by their hash and no longer
  matched the predictions.
- fix: `msr("regr.pinball")` and `msr("regr.rqr")` now match `alpha` to
  the predicted quantiles with a numerical tolerance, so that quantiles
  created with [`seq()`](https://rdrr.io/r/base/seq.html),
  e.g. `seq(0.1, 0.9, by = 0.1)`, can be scored. Both measures now raise
  an informative error that lists the predicted quantiles if `alpha` is
  not among them.
- fix: `msr("selected_features")` now uses the supplied learner’s
  feature extraction, supporting ensembles and respecting wrapper
  feature imputation
  ([\#1604](https://github.com/mlr-org/mlr3/issues/1604)). Wrappers that
  report support for selected features but cannot extract them now raise
  their extraction error instead of returning `NA`.
- fix:
  [`as_measure()`](https://mlr3.mlr-org.com/dev/reference/as_measure.md)
  and
  [`as_measures()`](https://mlr3.mlr-org.com/dev/reference/as_measure.md)
  with `clone = TRUE` now return a deep clone, so that the parameter set
  is no longer shared with the original measure. `as_measure(NULL)`
  without a task type and
  [`default_measures()`](https://mlr3.mlr-org.com/dev/reference/default_measures.md)
  for a task type without a default measure now raise an informative
  error.
- fix:
  [`as_resampling()`](https://mlr3.mlr-org.com/dev/reference/as_resampling.md)
  and
  [`as_resamplings()`](https://mlr3.mlr-org.com/dev/reference/as_resampling.md)
  with `clone = TRUE` now return a deep clone, so that changing the
  parameter values of the clone no longer changes the original
  resampling.
- fix: `Learner$encapsulate()`: a `when` handler now also decides for
  errors of class `Mlr3ErrorConfig`, which previously always errored
  even when a handler was registered
  ([\#1500](https://github.com/mlr-org/mlr3/issues/1500)).
- fix: `HotstartStack$start_cost()` and training a learner with a
  `$hotstart_stack` no longer fail with “argument is of length zero” if
  the hotstart parameter of the learner or of a learner in the stack is
  not set. Such learners are not used for hotstarting.
- fix:
  [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md) and
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md)
  with `store_models = FALSE` now also discard the model, the training
  task copy, and the data prototype of the fallback learner, which were
  kept for every iteration
  ([\#1510](https://github.com/mlr-org/mlr3/issues/1510)).
- fix: `ResampleResult$prediction()` now checks the argument
  `predict_sets` and returns an empty list for an empty
  `ResampleResult`, as documented. `ResampleResult$iters` is now
  read-only.
- fix: `msr("time_train")`, `msr("time_predict")`, and
  `msr("time_both")` now return `NA` instead of `0` if the learner was
  not trained or did not predict yet. The field `$stages` of
  `MeasureElapsedTime` is now checked on assignment.
- fix: `HotstartStack$start_cost()` no longer leaves a `cost` column in
  `$stack` if it fails, which made the next `$add()` fail with an error
  about inconsistent columns.
- fix: `Task$rbind()` now invalidates `$row_hash` and `$col_hashes`, so
  [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md) and
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md)
  detect resamplings instantiated before the rows were added.
  `$materialize_view()`, `$labels`, `$col_info`, `$backend`,
  `$extra_args`, and `TaskClassif$positive` now invalidate the cached
  task hash, and `$extra_args` is now part of the task hash.
- fix: `ResampleResult$discard()` and `BenchmarkResult$discard()` with
  `backends = TRUE` no longer remove the backend from tasks that are
  shared with another result, e.g., after `$clone(deep = TRUE)`,
  [`as_benchmark_result()`](https://mlr3.mlr-org.com/dev/reference/as_benchmark_result.md),
  or [`c()`](https://rdrr.io/r/base/c.html).
- fix: `HotstartStack` with a `hotstart_threshold` no longer fails when
  adding learners without a hotstart parameter of that name or learners
  whose hotstart parameter is not set. The former are always added, the
  latter are not added. Missing values in `hotstart_threshold` now raise
  an error on construction.
- fix:
  [`partition()`](https://mlr3.mlr-org.com/dev/reference/partition.md)
  now raises an informative error if `ratio` contains missing or
  negative values.
- fix: `rsmp("repeated_cv")` now raises an informative error on
  instantiation if the parameter `repeats` is not set.
- fix: `Measure$aggregate()` with `average = "custom"` now raises an
  informative error if the measure has no `aggregator`, instead of
  failing with “attempt to apply non-function”.
- fix: `HotstartStack$add()` now stores clones of the learners.
  Previously, a learner that was trained again or changed after it was
  added could hotstart a learner with a model of another task or
  configuration.
- fix:
  [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md) and
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md)
  with `allow_hotstart = TRUE` no longer carry over the prediction time,
  validation scores, fallback state, and task copies of the start
  learner into the hotstarted learner, which inflated
  `msr("time_predict")`
  ([\#1504](https://github.com/mlr-org/mlr3/issues/1504)).
- fix: `Task$set_row_roles()` now stores row ids as integers, so the
  same set of rows no longer results in different task hashes depending
  on the type of the passed row ids. Assigning to `$row_roles` now
  raises an error for row ids that do not exist in the backend.
- fix:
  [`as_task_classif()`](https://mlr3.mlr-org.com/dev/reference/as_task_classif.md),
  [`as_task_regr()`](https://mlr3.mlr-org.com/dev/reference/as_task_regr.md),
  [`as_task_unsupervised()`](https://mlr3.mlr-org.com/dev/reference/as_task_unsupervised.md),
  and
  [`as_tasks_unsupervised()`](https://mlr3.mlr-org.com/dev/reference/as_task_unsupervised.md)
  with `clone = TRUE` now return a deep clone like
  [`as_task()`](https://mlr3.mlr-org.com/dev/reference/as_task.md), so
  that the internal validation task is no longer shared with the
  original task.
- fix: `clbk("mlr3.holdout_task")` no longer adds the time of the
  holdout prediction to the predict time of the resampling iteration,
  which inflated `msr("time_predict")`.
- fix: Callbacks now receive the model in unmarshaled form in the
  `on_resample_end` stage of
  [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md) and
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md),
  regardless of `unmarshal`, `store_models`, and the execution mode
  ([\#1509](https://github.com/mlr-org/mlr3/issues/1509)).
- fix: `clbk("mlr3.holdout_task")` now raises an informative error
  before training if no `task` is set, and
  `clbk("mlr3.model_extractor")` now raises an informative error if
  `fun` does not return a named list, as documented.
- fix: `Measure$obs_loss()` now returns missing values with a warning if
  the prediction does not contain the predict type required by the
  measure, like `$score()`, instead of failing inside the loss function.
  The argument `prediction` is now checked.
- fix: `learner_predict()` now invalidates the cached task hash when
  subsetting to the predict rows, so `task$hash` is correct inside
  `.predict()` and
  [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md) no
  longer stores a wrong task hash when a learner reads the hash during
  prediction ([\#1503](https://github.com/mlr-org/mlr3/issues/1503)).
- fix:
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md)
  now accepts a plain `data.frame` as `design`, as documented, instead
  of failing with “replacement has 0 rows”
  ([\#1505](https://github.com/mlr-org/mlr3/issues/1505)).
- fix: `msr("oob_error")` now returns `NA` if the training failed and
  the fallback learner was used, instead of failing with the error of
  the learner about the missing model.
- fix: `Task$cbind()` now raises an error if `data` does not contain all
  rows of the task, instead of silently filling the new columns with
  missing values. Columns that already have a role other than
  `"feature"` keep their roles instead of additionally becoming
  features. `$cbind()` and `$rbind()` now check the column roles when
  they modify columns with a role, e.g., rejecting negative weights, and
  leave the task unchanged if the check fails.
- fix: `msr("aic")` and `msr("bic")` no longer hide errors raised while
  computing the log-likelihood behind the warning that the learner does
  not support the calculation. The warning and the `NA` score are now
  only returned if the model has no
  [`logLik()`](https://rdrr.io/r/stats/logLik.html) method.
- fix: `Measure$score()` now accepts `prediction = NULL` only for
  measures with the property `"requires_no_prediction"`. Previously, the
  check was inverted: measures that need a prediction returned `NaN` for
  `NULL`, and measures that need no prediction rejected it.
- fix: The option `mlr3.exec_random` now actually randomizes the
  execution order of
  [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md) and
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md)
  iterations when parallelizing with `future`. The random ordering was
  silently ignored because it was attached to `future.scheduling` while
  `future.chunk.size` was always set
  ([\#1508](https://github.com/mlr-org/mlr3/issues/1508)).
- fix: `Task$set_levels()` now raises an error for columns that are not
  factors and for duplicated or missing levels, instead of silently
  converting the column to a factor in `$data()`. `Task$set_col_roles()`
  now rejects the primary key, like `$col_roles`. `Task$task_type` can
  only be set to a task type whose task class the task inherits from.
  Invalid offset column names of multiclass tasks now raise an
  `Mlr3ErrorInput` instead of a testthat expectation failure.
- perf: `Learner$predict()` now calls
  [`as_prediction()`](https://mlr3.mlr-org.com/dev/reference/as_prediction.md)
  with `check = FALSE`, so prediction data is no longer checked twice
  for task types whose
  [`as_prediction()`](https://mlr3.mlr-org.com/dev/reference/as_prediction.md)
  method defaults to `check = TRUE`.
- fix:
  [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md) and
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md)
  with `encapsulate` now keep a fallback learner that is already
  configured instead of replacing it with the default fallback.
  `encapsulate = "none"` no longer fails with “Could not find default
  fallback learner”
  ([\#1521](https://github.com/mlr-org/mlr3/issues/1521)).
- fix:
  [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md) and
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md)
  now accept `encapsulate = "mirai"`
  ([\#1506](https://github.com/mlr-org/mlr3/issues/1506)).
- fix:
  [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md) and
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md)
  now re-raise errors from the workers when parallelizing with `mirai`
  instead of failing with “subscript out of bounds”
  ([\#1502](https://github.com/mlr-org/mlr3/issues/1502)).
- fix: `PredictionRegr$new()` now returns the correct response for
  quantile predictions when the `response` attribute of `quantiles` is
  given as a probability
  ([\#1517](https://github.com/mlr-org/mlr3/issues/1517)).
- fix: Assigning row ids to `Task$internal_valid_task` now raises an
  error for row ids that are not in `$row_ids` and no longer removes
  duplicated training rows. Assigning an object that is not a task now
  raises an informative error, and `$internal_valid_task` is returned
  visibly.
- fix: `LearnerClassif$predict_newdata_fast()` now passes the positive
  and negative class to the learner, so binary learners such as
  `classif.log_reg` no longer return unnamed and possibly swapped
  probability columns
  ([\#1520](https://github.com/mlr-org/mlr3/issues/1520)). It also
  passes the task type properties, so `classif.gbm` and `classif.fnn` no
  longer fail and `classif.lightgbm` no longer returns a wrongly shaped
  probability matrix for multiclass tasks.
- fix:
  [`predict.Learner()`](https://mlr3.mlr-org.com/dev/reference/predict.Learner.md)
  no longer modifies the hyperparameters of the passed learner when
  additional parameters are supplied via `...`
  ([\#1501](https://github.com/mlr-org/mlr3/issues/1501)).
- fix: `PredictionRegr$filter()` and
  [`c()`](https://rdrr.io/r/base/c.html) with `keep_duplicates = FALSE`
  now keep the `probs` and `response` attributes of the quantile matrix,
  so quantile measures such as `msr("regr.pinball")` no longer fail on
  filtered predictions.
- fix: `PredictionRegr$new()` now takes the quantile response from the
  checked prediction data, so a numeric `response` attribute on
  `quantiles` no longer results in an empty `$response` and failing
  scores.
- fix: `PredictionRegr$new()` and
  [`as_prediction()`](https://mlr3.mlr-org.com/dev/reference/as_prediction.md)
  with `check = TRUE` no longer fail with “invalid format ‘%g’” on
  quantile prediction data that has already been checked, e.g., the
  `$data` of an existing prediction.
- fix: `Learner$hash` and `Learner$phash` now include the timeout, the
  deadline, the encapsulation method, and the `when` handler, so all
  learner hashes change. Previously,
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md)
  merged learners that differed only in these settings and ran them with
  the settings of the first one
  ([\#1511](https://github.com/mlr-org/mlr3/issues/1511)).
- fix: `Learner$predict_newdata()` no longer fails with an assertion
  error when the training task has an offset column that is missing in
  `newdata`. The offset is now dropped for learners without the
  `"offset"` property, which ignore it during training anyway, and an
  informative error is raised for learners with the property.
- fix: `Learner$clone(deep = TRUE)` now also deep clones the stored
  state of the fallback learner, so the fallback’s training task and log
  are no longer shared between clones.
- fix: `Learner$predict()` and `Learner$predict_newdata_fast()` no
  longer change the predict type of the stored fallback learner when the
  fallback is used, so `$hash` stays constant after predicting and
  `HotstartStack` and `BenchmarkResult` keep finding the learner by its
  hash.
- fix: `LearnerClassif$predict_newdata_fast()` now imputes missing
  responses by class label, so a fallback learner returning a factor no
  longer inserts integer codes into a character response.
- fix: `Learner$new()` now checks that `param_set` is a `ParamSet`
  instead of failing later with “attempt to apply non-function”.
- fix: `Learner$print()` now shows the messages of logged warnings and
  errors instead of the deparsed condition objects.
- fix: `LearnerRegr$quantiles` now resets `$quantile_response` when the
  new quantiles do not contain it, so predicting no longer fails with
  “subscript out of bounds” when accessing `$response`, and rejects
  duplicated quantiles.
- fix: `Learner$predict()` with `parallel_predict = TRUE` now keeps the
  log entries and the predict time recorded by the workers, so
  `$warnings`, `$errors`, and `$timings` are no longer empty after a
  parallel prediction, and returns an empty prediction instead of `NULL`
  for zero row ids.
- fix: `Learner$encapsulate()` now validates all arguments before
  changing the learner, so a failed call no longer changes `$hash`,
  raises an error if the fallback learner does not support the
  `$predict_type` of the learner instead of failing later during
  prediction, and rejects a `when` handler together with
  `method = "none"`.
- feat: `Task$data()` gains the argument `all_cols` to return all
  columns of the backend, including the primary key and columns without
  a column role ([\#1470](https://github.com/mlr-org/mlr3/issues/1470)).
- fix: `$missings()` and `$distinct()` of tasks extended with `$rbind()`
  or `$cbind()` now count the missing values that fill columns or rows
  which are only present in one of the combined backends. Previously,
  `task$missings()` reported no missing values for these columns, so
  learners without the `"missings"` property were trained on missing
  values. `expect_backend()` now checks that `$missings()` agrees with
  `$data()`.
- fix:
  [`auto_convert()`](https://mlr3.mlr-org.com/dev/reference/auto_convert.md)
  no longer converts character or factor values that cannot be parsed to
  missing values when converting to `Date` or `POSIXct`. Previously,
  only a first value that could not be parsed raised an error, so
  `Task$rbind()` silently stored `NA` for all later values with a
  different format.
- fix:
  [`auto_convert()`](https://mlr3.mlr-org.com/dev/reference/auto_convert.md)
  now converts ordered factors to the levels of the target ordered
  factor and raises an error if the values contain levels that the
  target does not have. Previously, the levels were ignored, so
  `Task$rbind()` with an ordered factor with different levels made
  `task$data()` emit a warning and return an unordered factor.
- fix:
  [`auto_convert()`](https://mlr3.mlr-org.com/dev/reference/auto_convert.md)
  now converts `POSIXct` values to the `Date` in the time zone of the
  value instead of the date in UTC. Previously,
  e.g. `2020-01-01 00:30:00` in the time zone `Europe/Berlin` was
  converted to `2019-12-31`.
- fix:
  [`auto_convert()`](https://mlr3.mlr-org.com/dev/reference/auto_convert.md)
  now returns a `POSIXct` vector stored as double when converting
  logical or integer missing values to `POSIXct`, instead of a `POSIXct`
  vector with logical or integer storage.
- fix:
  [`as_data_backend()`](https://mlr3.mlr-org.com/dev/reference/as_data_backend.md)
  now raises an error if it has to add the primary key column `..row_id`
  and the data already has a column with this name. Previously, the
  column was silently overwritten with the generated row ids.
- fix: `DataBackendDataTable$new()` now raises an error if the primary
  key column contains duplicated, missing, or non-integer row ids.
  Previously, such a backend was created and `$data()` returned more
  rows than requested or failed later.

## mlr3 1.8.0

CRAN release: 2026-08-21

- feat: Added `msr("best_valid_score")`
  (`mlr_measures_best_valid_score`), which reports the *best* internal
  validation score observed during training/
- feat: Added the `diabetes` task (`mlr_tasks_diabetes`) for the
  synthetic
  [`mlbench::SynthDiabetes2`](https://rdrr.io/pkg/mlbench/man/SynthDiabetes.html)
  data set, which has the same structure as the former `pima` task
  including missing values, for use in examples and tests.
- BREAKING CHANGE: Removed the `pima` task (`mlr_tasks_pima`) because
  the `PimaIndiansDiabetes2` data set was removed from the `mlbench`
  package, use `tsk("diabetes")` instead.
- perf: `TaskClassif$print()` now caches the class distribution of the
  target column and only recomputes it when the task hash changes.
  Querying the target column can be slow for tasks with many rows.

## mlr3 1.7.1

CRAN release: 2026-06-11

- fix: `Learner$new()` and the `$deadline` setter now pass `origin` to
  [`as.POSIXct()`](https://rdrr.io/r/base/as.POSIXlt.html), fixing
  learner construction and numeric deadline assignment on R versions
  below 4.3.
- fix: The `Learner$deadline` setter now merges partial assignments
  instead of overwriting the whole field and validates the input as a
  named `POSIXct`, so setting only `train` or `predict` no longer drops
  the other entry or crashes at predict time.
- fix: `Learner$predict_newdata_fast()` now restores the fallback
  learner’s state and predict type from the main learner before
  delegating, so it works after
  [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md) and
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md)
  where the fallback object itself carries no trained state or a
  mismatched predict type. It also aligns the fallback’s probability
  columns by class name so imputed predictions are no longer silently
  misassigned.
- fix: `Learner$predict_newdata_fast()` now raises a clear error when
  the learner has not been trained yet instead of failing with a cryptic
  error from the underlying predict method.

## mlr3 1.7.0

CRAN release: 2026-06-10

- BREAKING CHANGE: Removed the deprecated `Task$divide()` method, use
  the `$internal_valid_task` field instead.
- feat: Encapsulated Learners now support a `deadline` (date-time) in
  addition to the existing `timeout` (seconds).
- perf: Vectorized the row-wise `NA` check in the prediction fallback
  path.
- refactor: Removed unused `task_prototype` from the learner state.
- fix:
  [`as_measures()`](https://mlr3.mlr-org.com/dev/reference/as_measure.md)
  now forwards `task_type` when converting a list.
- fix:
  [`as_task_classif()`](https://mlr3.mlr-org.com/dev/reference/as_task_classif.md)
  and
  [`as_task_regr()`](https://mlr3.mlr-org.com/dev/reference/as_task_regr.md)
  now respect the `drop_original_target` and `drop_levels` arguments
  when converting a task instead of ignoring them.
- fix:
  [`as_tasks_unsupervised()`](https://mlr3.mlr-org.com/dev/reference/as_task_unsupervised.md)
  now correctly converts lists to `TaskUnsupervised`s.
- fix: [`c()`](https://rdrr.io/r/base/c.html) on regression
  `Prediction`s no longer drops the `probs` attribute of the combined
  `quantiles` matrix.
- fix: `importance()` and `selected_features()` now raise a learner
  error instead of an input error when the model is not trained yet.
- fix: `Measure$obs_loss()` now forwards the `learner` argument to the
  private `.obs_loss()` method instead of dropping it.
- fix: `Measure$score()` no longer errors during the `task_type` check
  when `prediction` is `NULL`.
- fix: Reset range of `MeasureClassifCost`.
- fix: `MeasureClassifSimple` and `MeasureRegrSimple` now forward their
  hyperparameter values to the underlying scoring function instead of
  ignoring them.
- fix: `mlr_measures_regr.aic` now accepts non-integer values for `k` by
  changing the parameter from an integer to a double.
- fix: `MeasureRegrPinball` now declares the `"weights"` property and
  forwards sample weights to the underlying scoring function.
- fix: `MeasureSimilarity$new()` no longer accepts the silently ignored
  `average` argument.
- fix: `ResamplingCustom` and `ResamplingCustomCV` now invalidate the
  cached `$hash` on re-instantiation.
- fix: `Task$hash` is now read-only.
- fix: `TaskClassif$droplevels()` now forwards the `cols` argument to
  the parent method instead of dropping levels on all columns.
- fix: The predict path now raises a learner-predict error instead of a
  learner-train error.
- fix: Validation of the weights columns now uses the backend row names
  instead of a row sequence, fixing checks on tasks with non-contiguous
  row ids.

## mlr3 1.6.0

CRAN release: 2026-04-02

- feat: `Learner` gains a `predict_raw` flag and `Prediction` gains a
  `raw` field to store the raw prediction object from the upstream model
  alongside standardized predictions.
- fix: IDs containing `%` (e.g., from `deparse1(substitute(x))` with
  pipe expressions) now produce a clear error instead of causing cryptic
  `sprintf` failures downstream
  ([\#1461](https://github.com/mlr-org/mlr3/issues/1461)).
- fix: `Learner$predict_newdata()` now preserves the target’s factor
  level ordering from training, fixing inverted probabilities for binary
  classification when the positive class was not the first alphabetical
  level ([\#1459](https://github.com/mlr-org/mlr3/issues/1459)).

## mlr3 1.5.0

CRAN release: 2026-02-27

- feat: Replace messages with conditions in logs.

## mlr3 1.4.0

CRAN release: 2026-02-19

- feat: Add `$native_model` active binding to `Learner` to access the
  model from the upstream package.
- feat: Learner store the condition of warnings and errors in the `log`
  field.
- feat: No supervised tasks with missing target values are allowed
  anymore.
- refactor: Validate the input of fields.
- fix: Assert list input in `assert_learners`, `assert_tasks`,
  `assert_measures` and `assert_resamplings`.
- fix: `convert_task` converts the internal validation task now.
- fix: disable printing of class ratios for large tasks.
- fix: Make quantiles resettable.

## mlr3 1.3.0

CRAN release: 2025-12-03

- feat: `Learner$predict()` can now add additional data to
  `PredictionClassif` and `PredictionRegr` objects via the `extra`
  field.
- feat: `Mlr3Error` and `Mlr3Warning` classes for errors and warnings.
- refactor: `$obs_loss` methods in `Measure`, `Prediction`,
  `ResampleResult`, and `BenchmarkResult`.
- perf: Use more [`lengths()`](https://rdrr.io/r/base/lengths.html) and
  [`data.table::setattr()`](https://rdrr.io/pkg/data.table/man/setattr.html)
  in tests.
- perf: Use [`attr()`](https://rdrr.io/r/base/attr.html) instead of
  [`attributes()`](https://rdrr.io/r/base/attributes.html) for
  extracting single attributes.
- test: Use more specialized test functions.
- fix: `weights_measure` now work with `stratum`.
- fix: Encapsulation loads loaded packages on the workers.
- fix: Learners can handle new factor levels.
- refactor: Use more implicit returns.
- feat: Learner can pass extra data to predictions.

## mlr3 1.2.0

CRAN release: 2025-09-13

- feat: Add `mirai` support for parallelization and encapsulation.
- feat: Fallback can now be configured to only be used in case of
  certain errors via the `when` argument.
- feat: Custom error and warning classes.
- fix: `$selected_features` returns error when model is not trained yet.
- docs: Missing values during scoring.
- BREAKING CHANGE: Removed `data_format` argument of `$data()` method of
  `DataBackend`.
- BREAKING CHANGE: Remove `data_formats` field from `Learner`.
- BREAKING CHANGE: Remove `DataBackendMatrix` class.
- feat: Add `materialize_view()` method to `Task` to replace the
  internal `DataBackend` with a new one after operations like
  `$select()` and `$filter()`.
- docs: Information about quantile prediction.
- perf: Use `fget` in `assert_predictable`.
- feat: Store oob error in state without requiring storing the model.
- fix: `$levels()` of `Task` returns in the correct order.
- chore: Only print up to 10 classes in the `Task` printer.
- fix: Check if `quantiles` and `quantile_response` are set.

## mlr3 1.1.0

CRAN release: 2025-07-30

- feat: Add new measure `MeasureRegrRQR` for quantile regression.
- feat: Add `$predict_newdata_fast()` method to `Learner` to speed up
  prediction.
- fix: `configure_learner` is passed on `run_experiment()` for autotest
  learners.

## mlr3 1.0.1

CRAN release: 2025-07-03

- fix: The printer of `Learner` failed when the `validate` field was
  set.
- fix: Avoid printing empty line for feature less tasks.
- perf: Use
  [`data.table::setattr()`](https://rdrr.io/pkg/data.table/man/setattr.html)
  for less copying.

## mlr3 1.0.0

CRAN release: 2025-06-18

- BREAKING CHANGE: The mlr3 ecosystem has a base logger now which is
  named `mlr3`. The `mlr3/core` logger is a child of the `mlr3` logger
  and is used for logging messages from the `mlr3` package. Some
  extension packages have their own loggers which are children of the
  mlr3 logger e.g. mlr3/mlr3pipelines and mlr3/bbotk for tuning.

- BREAKING CHANGE: `weights` property and functionality is split into
  `weights_learner` and `weights_measure`:

  - `weights_learner`: Weights used during training by the Learner.
  - `weights_measure`: Weights used during scoring predictions via
    measures.

  Each of these can be disabled via the new field `use_weights` in
  `Learner` and `Measure` objects.

- feat: Add `$confusion_weighted` field to `PredictionClassif`.

- feat: Add `$weights` field to `Prediction`. It contains the
  `weights_measure` weights from the `Task` that was used for
  prediction.

- feat: Add `"macro_weighted"` option to `Measure$average` field.

- feat: `MeasureRegrRSQ` and `MeasureClassifCost` gain `"weights"`
  property.

- feat: `LearnerClassifFeatureless`, `LearnerRegrFeatureless`,
  `LearnerClassifDebug`, `LearnerRegrDebug` gain `"weights"` property.

- feat: `Learner` printer now prints information about encapsulation and
  weights use.

- feat: Add
  [`score_roc_measures()`](https://mlr3.mlr-org.com/dev/reference/score_roc_measures.md)
  to score a prediction on various roc measures.

- feat: A better error message is thrown, which often happens when
  incorrectly configuring the `validate` field of a `GraphLearner`

- feat: Added method `$set_threshold()` to `BenchmarkResult` and
  `ResamplingResult`, which allows to set the threshold for the response
  prediction of classification learners, given they have output a
  probability prediction
  ([\#1270](https://github.com/mlr-org/mlr3/issues/1270)).

- feat: Added field `$uhash_table` to `BenchmarkResult` and functions
  [`uhash()`](https://mlr3.mlr-org.com/dev/reference/uhash.md) and
  [`uhashes()`](https://mlr3.mlr-org.com/dev/reference/uhash.md) to
  easily compute uhashes for given learner, task, or resampling ids
  ([\#1270](https://github.com/mlr-org/mlr3/issues/1270)).

- feat: You can now change the default predict type of classification
  learners to `"prob"` by setting the option `mlr3.prob_as_default` to
  `TRUE` ([\#1273](https://github.com/mlr-org/mlr3/issues/1273)).

- feat:
  [`benchmark_grid()`](https://mlr3.mlr-org.com/dev/reference/benchmark_grid.md)
  will now throw a warning if you mix different predict types in the
  design ([\#1273](https://github.com/mlr-org/mlr3/issues/1273)).

- feat: Converting a `BenchmarkResult` to a `data.table` now includes
  the `task_id`, `learner_id`, and `resampling_id` columns
  ([\#1275](https://github.com/mlr-org/mlr3/issues/1275)).

- fix: Add missing parameters for `"regr.pinball"` and `"sim.phi"`
  measures.

- feat: Add new measure `"regr.rqr"` for quantile regression.

## mlr3 0.23.0

CRAN release: 2025-03-12

- feat: Add new `col_role` offset in `Task` and offset `Learner`
  property. A warning is produced if a learner that doesn’t support
  offsets is trained with a task that has an offset column.
- fix: The `$predict_newdata()` method of `Learner` now automatically
  conducts type conversions
  ([\#685](https://github.com/mlr-org/mlr3/issues/685)).
- BREAKING_CHANGE: Predicting on a `Task` with the wrong column
  information is now an error and not a warning.
- Column names with UTF-8 characters are now allowed by default. The
  option `mlr3.allow_utf8_names` is removed.
- BREAKING CHANGE: `Learner$predict_types` is read-only now.
- docs: Clear up behavior of `Learner$predict_type` after training.
- feat: Add callbacks to
  [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md) and
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md).
- fix: Internal tuning and validation now works when the model requires
  marshaling ([\#1256](https://github.com/mlr-org/mlr3/issues/1256))

## mlr3 0.22.1

CRAN release: 2024-11-27

- fix: Extend
  [`assert_measure()`](https://mlr3.mlr-org.com/dev/reference/mlr_assertions.md)
  with checks for trained models in
  [`assert_scorable()`](https://mlr3.mlr-org.com/dev/reference/mlr_assertions.md).

## mlr3 0.22.0

CRAN release: 2024-11-24

- fix: Quantiles must not ascend with probabilities.
- refactor: Replace `tsk("boston_housing")` with
  `tsk("california_housing")`.
- feat: Require unique learner ids in
  [`benchmark_grid()`](https://mlr3.mlr-org.com/dev/reference/benchmark_grid.md).
- BREAKING CHANGE: Remove `$loglik()` method from all learners.
- fix: Ignore `future.globals.maxSize` when `future::plan("sequential")`
  is used.
- feat: Add `$characteristics` field to `Task` to store additional
  information.

## mlr3 0.21.1

CRAN release: 2024-10-18

- feat: Throw warning when prediction and measure type do not match.
- fix: The `mlr_reflections` were broken when an extension package was
  not loaded on the workers. Extension packages must now register
  themselves in the `mlr_reflections$loaded_packages` field.

## mlr3 0.21.0

CRAN release: 2024-09-24

- BREAKING CHANGE: Deprecated `data_format` and `data_formats` for
  `Learner`, `Task`, and `DataBackend` classes.
- feat: The
  [`partition()`](https://mlr3.mlr-org.com/dev/reference/partition.md)
  function creates training, test and validation sets now.
- perf: Optimize the runtime of fixing factor levels.
- perf: Optimize the runtime of setting row roles.
- perf: Optimize the runtime of marshalling.
- perf: Optimize the runtime of `Task$col_info`.
- fix: column info is now checked for compatibility during
  `Learner$predict`
  ([\#943](https://github.com/mlr-org/mlr3/issues/943)).
- BREAKING CHANGE: The predict time of the learner now stores the
  cumulative duration for all predict sets
  ([\#992](https://github.com/mlr-org/mlr3/issues/992)).
- feat: `$internal_valid_task` can now be set to an `integer` vector.
- feat: Measures can now have an empty `$predict_sets`
  ([\#1094](https://github.com/mlr-org/mlr3/issues/1094)). This is
  relevant for measures that only extract information from the model of
  a learner (such as internal validation scores or AIC / BIC)
- BREAKING CHANGE: Deprecated the `$divide()` method
- fix: `Task$cbind()` now works with non-standard primary keys for
  `data.frames` ([\#961](https://github.com/mlr-org/mlr3/issues/961)).
- fix: Triggering of fallback learner now has log-level `"info"` instead
  of `"debug"` ([\#972](https://github.com/mlr-org/mlr3/issues/972)).
- feat: Added new measure `regr.pinball` here and in mlr3measures.
- feat: Added new measure `mu_auc` here and in mlr3measures.
- feat: Add option to calculate the mean of the true values on the train
  set in `msr("regr.rsq")`.
- feat: Default fallback learner is set when encapsulation is activated.
- feat: Learners `classif.debug` and `regr.debug` have new methods
  `$importance()` and `$selected_features()` for testing, also in
  downstream packages.
- feat: Create default fallback learner with
  [`default_fallback()`](https://mlr3.mlr-org.com/dev/reference/default_fallback.md).
- feat: Check column roles when using `$set_col_roles()` and
  `$col_roles`.
- fix: Add predict set to learner hash.
- BREAKING CHANGE: Encapsulation and the fallback learner are now set
  with the `$encapsulate(method, fallback)` method. The `$fallback`
  field is read-only now and the encapsulate status can be retrieved
  from the `$encapsulation` field.

## mlr3 0.20.2

CRAN release: 2024-07-29

- refactor: Move RhpcBLASctl to suggest.
- feat: Added resampling property `"primary_iters"`
- feat: Added possibility to access observation-wise losses via function
  `$obs_loss`. This is possible for `Prediction`, `ResampleResult` and
  `BenchmarkResult`.
- feat: `Measure`s now also return a vector of numerics.

## mlr3 0.20.1

CRAN release: 2024-07-22

- feat: Add multiclass Matthews correlation coefficient
  `msr("classif.mcc")`.

## mlr3 0.20.0

CRAN release: 2024-06-28

- Added support for learner-internal validation and tuning.

## mlr3 0.19.0

CRAN release: 2024-04-24

- Added support for `"marshal"` property, which allows learners to
  process models so they can be serialized. This happens automatically
  during
  [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md) and
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md).
- Encapsulation methods use the same RNG state now.
- Fix missing values in `default_values.Learner()` function.
- Encapsulated error messages are now printed with the `lgr` package.

## mlr3 0.18.0

CRAN release: 2024-03-05

- Prepare compatibility with new paradox version.
- Dictionary conversion of `mlr_learners` respects prototype arguments
  recently added in mlr3misc.
- Skip unnecessary clone of learner’s state in
  [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md).

## mlr3 0.17.2

CRAN release: 2024-01-09

- Skip new `data.table` tests on mac.

## mlr3 0.17.1

CRAN release: 2023-12-21

- Remove `data_prototype` when resampling from `learner$state` to reduce
  memory consumption.
- Reduce number of threads used by `data.table` and BLAS to 1 when
  running
  [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md) or
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md)
  in parallel.
- Optimize runtime of
  [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md) and
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md)
  by reducing the number of hashing operations.

## mlr3 0.17.0

CRAN release: 2023-11-17

- Learners cannot be added to the `HotstartStack` anymore when the model
  is missing.
- Learners below the `hotstart_threshold` are not added to the
  `HotstartStack` anymore.
- The `learner$state$train_time` in hotstarted learners is now only the
  time of the last training.
- Added debug messages to the hotstart stack.
- Fixed bug where the `HotstartStack` did not work with column roles set
  in the task.
- The `design` of
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md)
  can now include parameter settings.
- Speed up resampling by removing unnecessary calls to
  [`packageVersion()`](https://rdrr.io/r/utils/packageDescription.html).
- Fix boston housing data set.
- Export generic function `col_info` to allow adding new methods for
  backends.
- Task printer includes row roles now.
- Add `"mlr3.exec_chunk_bins"` option to split the resampling iterations
  into a number of bins.

## mlr3 0.16.1

CRAN release: 2023-06-17

- Function
  [`data.table()`](https://rdrr.io/pkg/data.table/man/data.table.html)
  is now re-exported.
- Fixed a test which randomly failed.
- Improved documentation.
- Add encapsulation mode `"try"`, which works similar to `"none"` but
  captures errors

## mlr3 0.16.0

CRAN release: 2023-05-05

- Added argument `paired` to
  [`benchmark_grid()`](https://mlr3.mlr-org.com/dev/reference/benchmark_grid.md)
  function, which can be used to create a benchmark design, where
  resamplings have been instantiated on tasks.
- Added S3 method for `ResultData` for
  [`as_resample_result()`](https://mlr3.mlr-org.com/dev/reference/as_resample_result.md)
  converter.
- Added S3 method for `list` for
  [`as_resample_result()`](https://mlr3.mlr-org.com/dev/reference/as_resample_result.md)
  converter.
- The featureless classification learner now returns proper
  probabilities ([\#918](https://github.com/mlr-org/mlr3/issues/918)).

## mlr3 0.15.0

CRAN release: 2023-03-17

- Many returned tables are now assigned a class for a `print` method to
  make the output more readable.
- Fixed some typos

## mlr3 0.14.1

CRAN release: 2022-11-02

- Removed dependency on package `distr6`.
- Fixed reassembling of `GraphLearner`.
- Fixed bug where the measured elapsed time was 0:
  <https://stackoverflow.com/questions/73797845/mlr3-benchmarking-with-elapsed-time-measure>
- Fixed
  [`as_prediction_classif()`](https://mlr3.mlr-org.com/dev/reference/as_prediction_classif.md)
  for [`data.frame()`](https://rdrr.io/r/base/data.frame.html) input
  ([\#872](https://github.com/mlr-org/mlr3/issues/872)).
- Improved the error message when predict type of fallback learner does
  not match the predict type of the learner
  (mlr-org/mlr3extralearners#241).
- The test set is now available to the `Learner` during train for early
  stopping.

## mlr3 0.14.0

CRAN release: 2022-08-11

- Added multiclass measures: `mauc_aunu`, `mauc_aunp`, `mauc_au1u`,
  `mauc_au1p`.
- Measure `classif.costs` does not require a `Task` anymore.
- New converter:
  [`as_task_unsupervised()`](https://mlr3.mlr-org.com/dev/reference/as_task_unsupervised.md)
- Refactored the task types in `mlr_reflections`.

## mlr3 0.13.4

CRAN release: 2022-07-21

- Added new options for parallelization (`"mlr3.exec_random"` and
  `"mlr3.exec_chunk_size"`). These options are passed down to the
  respective map functions in package `future.apply`.
- Fixed runtime measures depending on specific predict types
  ([\#832](https://github.com/mlr-org/mlr3/issues/832)).
- Added [`head()`](https://rdrr.io/r/utils/head.html) and
  [`tail()`](https://rdrr.io/r/utils/head.html) methods for `Task`.
- Improved printing of multiple objects.

## mlr3 0.13.3

CRAN release: 2022-03-01

- Most objects now have a new (optional) field `label`, i.e. `Task`,
  `TaskGenerator`, `Learner`, `Resampling`, and `Measure`.
- [`as.data.table()`](https://rdrr.io/pkg/data.table/man/as.data.table.html)
  methods for objects of class `Dictionary` have been extended with
  additional columns.
- [`as_task_classif.formula()`](https://mlr3.mlr-org.com/dev/reference/as_task_classif.md)
  and
  [`as_task_regr.formula()`](https://mlr3.mlr-org.com/dev/reference/as_task_regr.md)
  now remove additional attributes attached to the data which caused
  some learners to break.
- Packages are now loaded prior to calling the `$train()` and
  `$predict()` methods of a `Learner`. This ensures that package loading
  errors are properly propagated and not affected by encapsulation
  ([\#771](https://github.com/mlr-org/mlr3/issues/771)).

## mlr3 0.13.2

CRAN release: 2022-02-14

- Setting a fallback learner for a learner with encapsulation in its
  default settings now automatically sets encapsulation to `"evaluate"`
  ([\#763](https://github.com/mlr-org/mlr3/issues/763)).
- [`as_task_classif()`](https://mlr3.mlr-org.com/dev/reference/as_task_classif.md)
  and
  [`as_task_regr()`](https://mlr3.mlr-org.com/dev/reference/as_task_regr.md)
  now support the construction of tasks using the formula interface,
  e.g. `as_task_regr(mpg ~ ., data = mtcars)`
  ([\#761](https://github.com/mlr-org/mlr3/issues/761)).
- Added `default_values()` function to extract parameter default values
  from `Learner` objects.
- The row role `"validation"` has been renamed to `"holdout"`. In the
  next release, `mlr3` will start switching to the now more common terms
  `"train"`/`"validation"` instead of `"train"`/`"test"` for the sets
  created during resampling.

## mlr3 0.13.1

CRAN release: 2022-01-19

- Improved performance for many operations on `ResampleResult` and
  `BenchmarkResult`.
- [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md) and
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md)
  got a new argument `clone` to control which objects to clone before
  performing computations.
- Tasks are checked for infinite values during the conversion from
  `data.frame` to `Task` in
  [`as_task_classif()`](https://mlr3.mlr-org.com/dev/reference/as_task_classif.md)
  and
  [`as_task_regr()`](https://mlr3.mlr-org.com/dev/reference/as_task_regr.md).
  A warning is signaled if any column contains infinite values.

## mlr3 0.13.0

CRAN release: 2021-11-16

- Learners which are capable of resuming/continuing (e.g., learner
  `(classif|regr|surv).xgboost` with hyperparameter `nrounds` updated)
  can now optionally store a stack of trained learners to be used to
  hotstart their training. Note that this feature is still somewhat
  experimental. See `HotstartStack` and
  [\#719](https://github.com/mlr-org/mlr3/issues/719).
- New measures to score similarity of selected feature sets:
  `sim.jaccard` (Jaccard Index) and `sim.phi` (Phi coefficient)
  ([\#690](https://github.com/mlr-org/mlr3/issues/690)).
- `predict_newdata()` now also supports `DataBackend` as input.
- New function
  [`install_pkgs()`](https://mlr3.mlr-org.com/dev/reference/install_pkgs.md)
  to install required packages. This generic works for all objects with
  a `packages` field as well as `ResampleResult` and `BenchmarkResult`
  ([\#728](https://github.com/mlr-org/mlr3/issues/728)).
- New learner `regr.debug` for debugging.
- New `Task` method `$set_levels()` to control how data with factor
  columns is returned, independent of the used `DataBackend`.
- Measures now return `NA` if prerequisite are not met
  ([\#699](https://github.com/mlr-org/mlr3/issues/699)). This allows to
  conveniently score your experiments with multiple measures having
  different requirements.
- Feature names may no longer contain the special character `%`.

## mlr3 0.12.0

CRAN release: 2021-08-05

- New method to assign labels to columns in tasks: `Task$label()`. These
  will be used in visualizations in the future.
- New method to add stratification variables: `Task$add_strata()`.
- New helper function
  [`partition()`](https://mlr3.mlr-org.com/dev/reference/partition.md)
  to split a task into a training and test set.
- New standardized getter `loglik()` for class `Learner`.
- New measures `"aic"` and `"bic"` to compute the Akaike Information
  Criterion or the Bayesian Information Criterion, respectively.
- New Resampling method: `ResamplingCustomCV`. Creates a custom
  resampling split based on the levels of a user-provided factor
  variable.
- New argument `encapsulate` for
  [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md) and
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md)
  to conveniently enable encapsulation and also set the fallback learner
  to the featureless learner. This is simply for convenience,
  configuring each learner individually is still possible and allows a
  more fine-grained control
  ([\#634](https://github.com/mlr-org/mlr3/issues/634),
  [\#642](https://github.com/mlr-org/mlr3/issues/642)).
- New field `parallel_predict` for `Learner` to enable parallel
  predictions via the future backend. This currently is only enabled
  while calling the `$predict()` or `$predict_newdata` methods and is
  disabled during
  [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md) and
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md)
  where you have other means to parallelize.
- Deprecated public (and already documented as internal) field `$data`
  in `ResampleResult` and `BenchmarkResult` to simplify the API and
  avoid confusion. The converter
  [`as.data.table()`](https://rdrr.io/pkg/data.table/man/as.data.table.html)
  can be used instead to access the internal data.
- Measures now have formal hyperparameters. A popular example where this
  is required is the F1 score, now implemented with customizable `beta`.
- Changed default of argument `ordered` in `Task$data()` from `TRUE` to
  `FALSE`.
- Fixed getter `ResamplingRepeatedCV$folds()`
  ([\#643](https://github.com/mlr-org/mlr3/issues/643)).
- Fixed hashing of some measures.
- Removed experimental column role `uri`. This role be split up into
  multiple roles by the `mlr3keras` package.
- Update paramtest to error on extra parameters

## mlr3 0.11.0

CRAN release: 2021-03-05

- Added a `as.data.table.Resampling` method.
- Renamed column `"row_id"` to `"row_ids"` in the
  [`as.data.table()`](https://rdrr.io/pkg/data.table/man/as.data.table.html)
  methods for `PredictionClassif` and `PredictionRegr`
  ([\#547](https://github.com/mlr-org/mlr3/issues/547)).
- Added converters
  [`as_prediction_classif()`](https://mlr3.mlr-org.com/dev/reference/as_prediction_classif.md)
  and
  [`as_prediction_regr()`](https://mlr3.mlr-org.com/dev/reference/as_prediction_regr.md)
  to reverse the operation of `as.data.table.PredictionClassif()` and
  `as.data.table.PredictionRegr()`.
- Specifying a weight column during `learner$predict_newdata()` is not
  mandatory anymore
  ([\#563](https://github.com/mlr-org/mlr3/issues/563)).
- `Task$data()` defaults to return only active rows and columns, instead
  of asserting to only return rows and columns. As a result, the
  `$data()` method can now also be used to query inactive rows and cols
  from the `DataBackend`.
- New (experimental) column role `uri` which is intended to point to
  external resources, e.g. images on the file system.
- New helper
  [`set_threads()`](https://mlr3.mlr-org.com/dev/reference/set_threads.md)
  to control the number of threads during calls to external packages.
  All objects will be migrated to have threading disabled in their
  defaults to avoid conflicting parallelization techniques
  ([\#605](https://github.com/mlr-org/mlr3/issues/605)).
- New option `mlr3.debug`: avoid calls to `future` in
  [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md) and
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md)
  to improve the readability of tracebacks.
- New experimental option `mlr3.allow_utf8_names`: allow non-ascii
  characters in column names in tasks.

## mlr3 0.10.0

CRAN release: 2021-01-21

- Result containers `ResampleResult` and `BenchmarkResult` now
  optionally remove the DataBackend of the Tasks in order to reduce file
  size and memory footprint after serialization. To remove the backends
  from the containers, set `store_backends` to `FALSE` in
  [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md) or
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md),
  respectively. Note that this behavior will eventually will be the
  default for future releases.
- Prediction objects generated by `Learner$predict_newdata()` now have
  row ids starting from 1 instead auto incremented row ids of the
  training task.
- `as.data.table.DictionaryTasks` now returns an additional column
  `properties`.
- Added flag `conditions` to `ResampleResult$score()` and
  `BenchmarkResult$score()` to allow to work with failing learners more
  conveniently.

## mlr3 0.9.0

CRAN release: 2020-12-06

- New methods for `Task`: `$set_col_roles` and `$set_row_roles` as a
  replacement for the deprecated and less flexible `$set_col_role` and
  `$set_row_role`.
- Learners can now have a timeout
  ([\#556](https://github.com/mlr-org/mlr3/issues/556)).
- Removed S3 method `friedman.test.BenchmarkResult()` in favor of the
  new `mlr3benchmark` package.

## mlr3 0.8.0

CRAN release: 2020-10-21

- `MeasureOOBError` now has set property `minimize` to `TRUE`.
- New learner property `"featureless"` to tag learners which can operate
  on featureless tasks.
- Fixed \[ResampleResult\] ignoring argument `predict_sets` for returned
  \[Prediction\] objects.
- Compatibility with new version of `lgr`.

## mlr3 0.7.0

CRAN release: 2020-10-07

- Updated properties of featureless learners to apply it on all feature
  types (did not work on POSIXct columns).
- Fixed measures being calculated as `NaN` for `BenchmarkResult` for
  resamplings with a single iteration
  ([\#551](https://github.com/mlr-org/mlr3/issues/551)).
- Fixed a bug where a broken heuristic disabled nested parallelization
  via package `future` (mlr3tuning#270).
- `ResampleResult` and `BenchmarkResult` now share a common interface to
  store the experiment results. Manual construction is still possible
  with helper function
  [`as_result_data()`](https://mlr3.mlr-org.com/dev/reference/as_result_data.md)
- Fixed deep cloning of `ResamplingCV` and `ResamplingRepeatedCV`.
- New measure `classif.prauc` (area under precision-recall curve).
- Removed dependency on orphaned package `bibtex`.

## mlr3 0.6.0

CRAN release: 2020-09-13

- Compact in-memory representation of R6 objects to save space when
  saving objects via [`saveRDS()`](https://rdrr.io/r/base/readRDS.html)
  or [`serialize()`](https://rdrr.io/r/base/serialize.html).
- Objects in containers like `ResampleResult` or `BenchmarkResult` are
  now de-duplicated for an optimized serialization.
- Fixed data set `breast_cancer`: all factor features are now correctly
  stored as ordered factors.
- Added a new utility function
  [`convert_task()`](https://mlr3.mlr-org.com/dev/reference/convert_task.md).

## mlr3 0.5.0

CRAN release: 2020-08-07

- Added classification task `breast_cancer`
- Added `ResamplingLOO` for leave-one-out resampling.
- Regression now supports predict type `"distr"` using the `distr6`
  package.
- Fixed `ResamplingBootstrap` in combination with grouping
  ([\#514](https://github.com/mlr-org/mlr3/issues/514)).
- Fixed plot method of `TaskGeneratorMoons`.
- Added hyperparameter `keep_model` to learners `"classif.rpart"` and
  `"regr.rpart"`.

## mlr3 0.4.0

CRAN release: 2020-07-22

- Added new task generators (`"cassini"`, `"circle"`, `"simplex"`,
  `"spirals"`, and `"moons"`).
- Columns in tasks generated by task generators have been renamed to be
  more consistent.
- Added a [`plot()`](https://rdrr.io/r/graphics/plot.default.html)
  method for most task generators.
- Corrected data in task `german_credit`
  ([\#514](https://github.com/mlr-org/mlr3/issues/514)).

## mlr3 0.3.0

CRAN release: 2020-06-02

- Package `future.apply` is now imported (instead of suggested). This is
  necessary to ensure reproducibility: This way exactly the same result
  is calculated, independent of the parallel backend.
- Fixed a bug where prediction on new data for a task with blocking
  information raised an exception
  ([\#496](https://github.com/mlr-org/mlr3/issues/496)).
- New binding: `Task$order`.

## mlr3 0.2.0

CRAN release: 2020-04-17

- Some handy cheat sheets can now be downloaded from the project
  homepage.
- Added new measures `classif.bbrier` (binary Brier score) and
  `classif.mbrier` (multi-class Brier score).
- Added new Resampling: `ResamplingInsample`.
- Added base class for unsupervised tasks: `TaskUnsupervised`.

## mlr3 0.1.8

CRAN release: 2020-03-09

- Added S3 methods to combine `ResampleResult`s and `BenchmarkResult`s
  with [`c()`](https://rdrr.io/r/base/c.html).
- Fixed a bug where automatic generation of row ids could lead to
  duplicated ids via `Task$predict_newdata()`/`Task$rbind()`
  ([\#423](https://github.com/mlr-org/mlr3/issues/423)).

## mlr3 0.1.7

CRAN release: 2020-02-23

- Switched to new `roxygen2` documentation format for R6 classes.

- [`resample()`](https://mlr3.mlr-org.com/dev/reference/resample.md) and
  [`benchmark()`](https://mlr3.mlr-org.com/dev/reference/benchmark.md)
  now support progress bars via the package `progressr`.

- Row ids now must be numeric. It was previously allowed to have
  character row ids, but this lead to confusion and unnecessary code
  bloat. Row identifiers (e.g., to be used in plots) can still be part
  of the task, with row role `"name"`.

- Row names can now be queried with `Task$row_names`.

- `DataBackendMatrix` now supports to store an optional (numeric) dense
  part.

- Added new method `$filter()` to filter `ResampleResult`s to a subset
  of iterations.

- Removed deprecated
  [`character()`](https://rdrr.io/r/base/character.html) -\> object
  converters.

- Empty test sets are now handled separately by learners
  ([\#421](https://github.com/mlr-org/mlr3/issues/421)). An empty
  prediction object is returned for all learners.

- The internal train and predict function of `Learner` now should be
  implemented as private method: instead of public methods
  `train_internal` and `predict_internal`, private methods `.train` and
  `.predict` are now encouraged.

- It is now encouraged to move some internal methods from public to
  private:

  - `Learner$train_internal` should now be private method `$.train`.
  - `Learner$predict_internal` should now be private method `$.predict`.
  - `Measure$score_internal` should now be private method `$.score`. The
    public methods will be deprecated in a future release.

- Removed arguments from the constructor of measures `classif.debug` and
  `classif.costs`. These can be set directly by
  [`msr()`](https://mlr3.mlr-org.com/dev/reference/mlr_sugar.md).

## mlr3 0.1.6

CRAN release: 2019-12-19

- We have published an article about mlr3 in the Journal of Open Source
  Software: <https://joss.theoj.org/papers/10.21105/joss.01903>. See
  `citation("mlr3")` for the citation info.

- New method `Learner$reset()`.

- New method `BenchmarkResult$filter()`.

- Learners returned by `BenchmarkResult$learners` are reset to encourage
  the safer alternative `BenchmarkResult$score()` to access trained
  models.

- Fix ordering of levels in `PredictionClassif$set_threshold()`
  (triggered an assertion).

## mlr3 0.1.5

CRAN release: 2019-12-10

- Switched from package `Metrics` to package `mlr3measures`.

- Measures can now calculate all scores using micro or macro averaging
  ([\#400](https://github.com/mlr-org/mlr3/issues/400)).

- Measures can now be configured to return a customizable performance
  score (instead of `NA`) in case the score cannot be calculated.

- Character columns are now treated differently from factor columns. In
  the long term, [`character()`](https://rdrr.io/r/base/character.html)
  columns are supposed to store text.

- Fixed a bug triggered by integer grouping variables in `Task`
  ([\#396](https://github.com/mlr-org/mlr3/issues/396)).

- [`benchmark_grid()`](https://mlr3.mlr-org.com/dev/reference/benchmark_grid.md)
  now accepts instantiated resamplings under certain conditions.

## mlr3 0.1.4

CRAN release: 2019-10-28

- `Task$set_col_roles()` and `Task$set_row_roles()` are now deprecated.
  Instead it is recommended for now to work with the lists
  `Task$col_roles` and `Task$row_roles` directly.

- `Learner$predict_newdata()` now works without argument `task` if the
  learner has been fitted with `Learner$train()`
  ([\#375](https://github.com/mlr-org/mlr3/issues/375)).

- Names of column roles have been unified (`"weights"`, `"label"`,
  `"stratify"` and `"groups"` have been renamed).

- Replaced `MeasureClassifF1` with `MeasureClassifFScore` and fixed a
  bug in the F1 performance calculation
  ([\#353](https://github.com/mlr-org/mlr3/issues/353)). Thanks to
  [@001ben](https://github.com/001ben) for reporting.

- Stratification is now controlled via a task column role (was a
  parameter of class `Resampling` before).

- Added a S3 [`predict()`](https://rdrr.io/r/stats/predict.html) method
  for class `Learner` to increase interoperability with other packages.

- Many objects now come with a `$help()` which opens the respective
  manual page.

## mlr3 0.1.3

CRAN release: 2019-09-18

- It is now possible to predict and score results on the training set or
  on both training and test set. Learners can be instructed to predict
  on multiple sets by setting `predict_sets` (default: `"test"`).
  Measures operate on all sets specified in their field `predict_sets`
  (default: `"test"`).

- `ResampleResult$prediction` and `ResampleResult$predictions()` are now
  methods instead of fields, and allow to extract predictions for
  different predict sets.

- `ResampleResult$performance()` has been renamed to
  `ResampleResult$score()` for consistency.

- `BenchmarkResult$performance()` has been renamed to
  `BenchmarkResult$score()` for consistency.

- Changed API for (internal) constructors accepting
  [`paradox::ParamSet()`](https://paradox.mlr-org.com/reference/ParamSet.html).
  Instead of passing the initial values separately, the initial values
  must now be set directly in the `ParamSet`.

## mlr3 0.1.2

CRAN release: 2019-08-25

- Deprecated support of automatically creating objects from strings.
  Instead, `mlr3` provides the following helper functions intended to
  ease the creation of objects stored in dictionaries:
  [`tsk()`](https://mlr3.mlr-org.com/dev/reference/mlr_sugar.md),
  [`tgen()`](https://mlr3.mlr-org.com/dev/reference/mlr_sugar.md),
  [`lrn()`](https://mlr3.mlr-org.com/dev/reference/mlr_sugar.md),
  [`rsmp()`](https://mlr3.mlr-org.com/dev/reference/mlr_sugar.md),
  [`msr()`](https://mlr3.mlr-org.com/dev/reference/mlr_sugar.md).

- `BenchmarkResult` now ensures that the stored `ResampleResult`s are in
  a persistent order. Thus, `ResampleResult`s can now be addressed by
  their position instead of their hash.

- New field `BenchmarkResult$n_resample_results`.

- New field `BenchmarkResult$hashes`.

- New method `Task$rename()`.

- New S3 generic
  [`as_benchmark_result()`](https://mlr3.mlr-org.com/dev/reference/as_benchmark_result.md).

- Renamed `Generator` to `TaskGenerator`.

- Removed the control object `mlr_control()`.

- Removed `ResampleResult$combine()`.

- Removed `BenchmarkResult$best()`.

## mlr3 0.1.1

CRAN release: 2019-07-25

- Initial upload to CRAN.
