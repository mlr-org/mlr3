test_that("results are ordered", {
  grid = data.table(
    task = tsks(c("iris", "sonar")),
    learner = lrns(c("classif.featureless", "classif.debug")),
    resampling = rsmps("cv", folds = 3)
  )
  grid$resampling = pmap(grid, function(task, resampling, ...) resampling$clone(deep = TRUE)$instantiate(task))

  bmr = benchmark(grid, store_models = TRUE)
  rdata = get_private(bmr)$.data

  tab = rdata$as_data_table()
  expect_equal(rdata$uhashes(), rdata$data$uhashes$uhash)
  expect_equal(unique(hashes(tab$task)), hashes(grid$task))
  expect_equal(unique(hashes(tab$learner)), hashes(grid$learner))
  expect_equal(unique(hashes(tab$resampling)), hashes(grid$resampling))

  rdata$data$uhashes$uhash = rev(rdata$data$uhashes$uhash)
  tab = rdata$as_data_table()
  expect_equal(rdata$uhashes(), rdata$data$uhashes$uhash)
  expect_equal(unique(hashes(tab$task)), rev(hashes(grid$task)))
  expect_equal(unique(hashes(tab$learner)), rev(hashes(grid$learner)))
  expect_equal(unique(hashes(tab$resampling)), rev(hashes(grid$resampling)))

  rr = resample(tsk("sonar"), lrn("classif.rpart"), rsmp("holdout"))
  rdata$combine(get_private(rr)$.data)
  expect_resultdata(rdata)
  expect_equal(rdata$uhashes()[3], rr$uhash)

  # remove rr in the middle
  uhashes = rdata$uhashes()
  rdata$data$fact = rdata$data$fact[!list(uhashes[2])]
  rdata$sweep()
  expect_resultdata(rdata, TRUE)

  expect_equal(rdata$uhashes(), uhashes[c(1, 3)])

  # test discard
  expect_true(!every(map(rdata$data$fact$learner_state, "model"), is.null))
  expect_true(!some(map(rdata$data$tasks$task, "backend"), is.null))

  rdata$discard(models = TRUE)
  expect_true(every(map(rdata$data$fact$learner_state, "model"), is.null))

  rdata$discard(backends = TRUE)
  expect_true(every(map(rdata$data$tasks$task, "backend"), is.null))
})

test_that("deep copies of results isolate tasks, learners, and resamplings", {
  rr = resample(tsk("iris"), lrn("classif.rpart", cp = 0.1), rsmp("holdout", ratio = 0.5))
  features = rr$task$feature_names
  train_set = rr$resampling$train_set(1L)

  stored_learner = function(result) {
    get_private(result)$.data$learners(states = FALSE, reassemble = FALSE)$learner[[1L]]
  }
  params = stored_learner(rr)$param_set$values

  copies = list(rr$clone(deep = TRUE), as_benchmark_result(rr)$resample_result(1L))
  for (result in copies) {
    expect_identical(result$task$backend, rr$task$backend)
    expect_identical(result$resampling$train_set(1L), train_set)

    result$task$select("Sepal.Length")
    stored_learner(result)$param_set$set_values(cp = 0.2)
    result$resampling$param_set$set_values(ratio = 0.75)

    expect_identical(rr$task$feature_names, features)
    expect_identical(stored_learner(rr)$param_set$values, params)
    expect_identical(rr$resampling$param_set$values$ratio, 0.5)
  }
})

test_that("learners are ordered by iteration", {
  task = tsk("iris")
  resampling = rsmp("cv", folds = 3)$instantiate(task)
  cp = c(0.3, 0.2, 0.1)
  learners = map(1:3, function(i) lrn("classif.rpart", cp = cp[i])$train(task, resampling$train_set(i)))
  predictions = map(1:3, function(i) list(test = learners[[i]]$predict(task, resampling$test_set(i))))
  models = map(learners, "model")
  rdata = as_result_data(task, learners, resampling, 1:3, predictions)
  rr = ResampleResult$new(rdata)

  expect_equal(map_dbl(rr$learners, function(l) l$param_set$values$cp), cp)
  expect_equal(map(rr$learners, "model"), models)
  expect_equal(map(rdata$learner_states(), "model"), models)
  expect_equal(map(rr$learners, "model"), map(as.data.table(rr)$learner, "model"))
})

test_that("mlr3tuning use case", {
  task = tsk("iris")
  learners = replicate(3, lrn("classif.rpart"), simplify = FALSE)
  learners[[1]]$param_set$values = list(xval = 0, cp = 0.1)
  learners[[2]]$param_set$values = list(xval = 0, cp = 0.2)
  learners[[3]]$param_set$values = list(xval = 0, cp = 0.3)
  resampling = rsmp("holdout")
  resampling$instantiate(task)

  bmr = benchmark(data.table(task = list(task), learner = learners, resampling = list(resampling)))

  rdata = get_private(bmr)$.data

  expect_resultdata(rdata)
  expect_data_table(rdata$data$fact, nrows = 3L)
  expect_data_table(rdata$data$tasks, nrows = 1L)
  expect_data_table(rdata$data$learners, nrows = 1L)
  expect_data_table(rdata$data$learner_components, nrows = 3L)
  expect_data_table(rdata$data$resamplings, nrows = 1L)

  expect_set_equal(map_dbl(bmr$learners$learner, function(l) l$param_set$values$cp), 1:3 / 10)

  get_params = function(l) l$param_set$values$cp
  has_state = function(l) length(l$state) > 0L
  expect_set_equal(map_dbl(bmr$learners$learner, get_params), 1:3 / 10)
  expect_true(all(!map_lgl(bmr$learners$learner, has_state)))

  aggr = bmr$aggregate()
  expect_set_equal(map_dbl(map(aggr$resample_result, "learner"), get_params), 1:3 / 10)
  expect_true(all(!map_lgl(map(aggr$resample_result, "learner"), has_state)))

  scores = bmr$score()
  expect_set_equal(map_dbl(scores$learner, get_params), 1:3 / 10)
  expect_true(every(scores$learner, has_state))

  learner_states = rdata$learner_states()
  expect_list(learner_states, any.missing = FALSE, len = 3)
  expect_set_equal(map_dbl(learner_states, function(l) l$param_vals$cp), 1:3 / 10)
})

test_that("predict set selection", {
  task = tsk("mtcars")
  learner = lrn("regr.rpart", predict_sets = c("train", "test"))
  resampling = rsmp("holdout")
  rr = resample(task, learner, resampling)

  p1 = rr$predictions("train")[[1]]
  p2 = rr$predictions("test")[[1]]
  expect_prediction(p1)
  expect_prediction(p2)
  expect_disjunct(p1$row_ids, p2$row_ids)

  p1 = rr$prediction("train")
  p2 = rr$prediction("test")
  expect_prediction(p1)
  expect_prediction(p2)
  expect_disjunct(p1$row_ids, p2$row_ids)
})

# data_extra -------------------------------------------------------------------

test_that("data_extra works", {
  # empty result data
  rdata = ResultData$new()

  expect_data_table(rdata$data$data_extras, nrows = 0L)
  expect_names(names(rdata$data$data_extras), identical.to = c("uhash", "iteration", "data_extra"))
  expect_data_table(rdata$data_extra(), nrows = 0L)

  # result data without data_extra
  task = tsk("penguins")
  learner = lrn("classif.rpart")
  resampling = rsmp("cv", folds = 2)$instantiate(task)
  iterations = seq_len(resampling$iters)
  learners = list()
  predictions = list()
  for (i in iterations) {
    l = learner$clone(deep = TRUE)
    learners[[i]] = l$train(task, row_ids = resampling$train_set(i))
    predictions[[i]] = list(test = l$predict(task, row_ids = resampling$test_set(i)))
  }

  rdata = as_result_data(task, learners, resampling, iterations, predictions)
  expect_data_table(rdata$data$data_extras, nrows = 0L)
  expect_names(names(rdata$data$data_extras), identical.to = c("uhash", "iteration", "data_extra"))
  expect_data_table(rdata$data_extra(), nrows = 2L)
  walk(rdata$data_extra()$data_extra, expect_null)
  tab = rdata$as_data_table()
  expect_names(names(tab), disjunct.from = "data_extra")

  # result data with data_extra
  learners = list()
  predictions = list()
  for (i in iterations) {
    l = learner$clone(deep = TRUE)
    learners[[i]] = l$train(task, row_ids = resampling$train_set(i))
    predictions[[i]] = list(test = l$predict(task, row_ids = resampling$test_set(i)))
  }
  data_extra = list(list(a = 1), list(b = 2))
  rdata = as_result_data(task, learners, resampling, iterations, predictions, data_extra = data_extra)

  expect_data_table(rdata$data$data_extras, nrows = 2L)
  expect_data_table(rdata$data_extra(), nrows = 2L)
  expect_equal(rdata$data_extra()$data_extra, data_extra)
  tab = rdata$as_data_table()
  expect_names(names(tab), must.include = "data_extra")

  # data_extra is partially missing
  learners = list()
  predictions = list()
  for (i in iterations) {
    l = learner$clone(deep = TRUE)
    learners[[i]] = l$train(task, row_ids = resampling$train_set(i))
    predictions[[i]] = list(test = l$predict(task, row_ids = resampling$test_set(i)))
  }
  data_extra = list(list(a = 1), NULL)

  rdata = as_result_data(task, learners, resampling, iterations, predictions, data_extra = data_extra)
  expect_data_table(rdata$data$data_extras, nrows = 1L)
  expect_data_table(rdata$data_extra(), nrows = 2L)
  expect_equal(rdata$data_extra()$data_extra, data_extra)
  tab = rdata$as_data_table()
  expect_names(names(tab), must.include = "data_extra")
})

test_that("data_extra is stored with the correct experiment in benchmark", {
  callback = callback_resample("test", on_resample_end = function(callback, context) {
    context$data_extra = list(
      task_id = context$task$id,
      learner_id = context$learner$id,
      iteration = context$iteration
    )
  })
  design = benchmark_grid(
    tsks(c("iris", "sonar", "penguins")),
    lrns(c("classif.featureless", "classif.rpart")),
    rsmp("cv", folds = 3)
  )
  bmr = benchmark(design, callbacks = callback)
  tab = as.data.table(bmr)

  expect_equal(map_chr(tab$data_extra, "task_id"), ids(tab$task))
  expect_equal(map_chr(tab$data_extra, "learner_id"), ids(tab$learner))
  expect_equal(map_int(tab$data_extra, "iteration"), tab$iteration)
})

test_that("data_extra is stored with the correct iteration in as_result_data", {
  task = tsk("iris")
  resampling = rsmp("cv", folds = 3)$instantiate(task)
  iterations = c(3L, 1L, 2L)
  learners = map(iterations, function(i) lrn("classif.featureless")$train(task, resampling$train_set(i)))
  predictions = map(seq_along(iterations), function(k) {
    list(test = learners[[k]]$predict(task, resampling$test_set(iterations[k])))
  })
  rdata = as_result_data(task, learners, resampling, iterations, predictions, data_extra = list(3L, 1L, 2L))
  tab = ResampleResult$new(rdata)$data_extra

  expect_equal(unlist(tab$data_extra), tab$iteration)
})

test_that("filter removes data_extra of removed iterations", {
  callback = callback_resample("test", on_resample_end = function(callback, context) {
    context$data_extra = list(iteration = context$iteration)
  })
  rr = resample(tsk("iris"), lrn("classif.featureless"), rsmp("cv", folds = 3), callbacks = callback)
  rr$filter(c(3, 2))

  expect_equal(get_private(rr)$.data$data$data_extras$iteration, 2:3)
  expect_equal(map_int(rr$data_extra$data_extra, "iteration"), 2:3)
})

test_that("combine with data_extra works", {
  # empty result data + result_data with data_extra
  rdata_1 = ResultData$new()

  task = tsk("penguins")
  learner = lrn("classif.rpart")
  resampling = rsmp("cv", folds = 2)$instantiate(task)
  iterations = seq_len(resampling$iters)
  learners = list()
  predictions = list()
  for (i in iterations) {
    l = learner$clone(deep = TRUE)
    learners[[i]] = l$train(task, row_ids = resampling$train_set(i))
    predictions[[i]] = list(test = l$predict(task, row_ids = resampling$test_set(i)))
  }
  data_extra = list(list(a = 1), list(b = 2))
  rdata_2 = as_result_data(task, learners, resampling, iterations, predictions, data_extra = data_extra)

  rdata_1$combine(rdata_2)
  expect_data_table(rdata_1$data$data_extras, nrows = 2L)
  expect_data_table(rdata_1$data_extra(), nrows = 2L)

  # result data without data_extra + result_data with data_extra
  learners = list()
  predictions = list()
  for (i in iterations) {
    l = learner$clone(deep = TRUE)
    learners[[i]] = l$train(task, row_ids = resampling$train_set(i))
    predictions[[i]] = list(test = l$predict(task, row_ids = resampling$test_set(i)))
  }
  rdata_1 = as_result_data(task, learners, resampling, iterations, predictions)

  learners = list()
  predictions = list()
  for (i in iterations) {
    l = learner$clone(deep = TRUE)
    learners[[i]] = l$train(task, row_ids = resampling$train_set(i))
    predictions[[i]] = list(test = l$predict(task, row_ids = resampling$test_set(i)))
  }
  data_extra = list(list(a = 1), list(b = 2))
  rdata_2 = as_result_data(task, learners, resampling, iterations, predictions, data_extra = data_extra)
  rdata_2_uhash = rdata_2$data$uhashes$uhash

  rdata_1$combine(rdata_2)

  expect_data_table(rdata_1$data$data_extras, nrows = 2L)
  expect_data_table(rdata_1$data_extra(), nrows = 4L)
  expect_set_equal(rdata_1$data$data_extras$uhash, rdata_2_uhash)
  expect_equal(rdata_1$data$data_extras$iteration, seq(2))
  expect_equal(rdata_1$data$data_extras$data_extra, list(list(a = 1), list(b = 2)))

  # result data without data_extra
  learners = list()
  predictions = list()
  for (i in iterations) {
    l = learner$clone(deep = TRUE)
    learners[[i]] = l$train(task, row_ids = resampling$train_set(i))
    predictions[[i]] = list(test = l$predict(task, row_ids = resampling$test_set(i)))
  }
  rdata_1 = as_result_data(task, learners, resampling, iterations, predictions)

  learners = list()
  predictions = list()
  for (i in iterations) {
    l = learner$clone(deep = TRUE)
    learners[[i]] = l$train(task, row_ids = resampling$train_set(i))
    predictions[[i]] = list(test = l$predict(task, row_ids = resampling$test_set(i)))
  }
  rdata_2 = as_result_data(task, learners, resampling, iterations, predictions)

  rdata_1$combine(rdata_2)
  expect_data_table(rdata_1$data$data_extras, nrows = 0L)
  expect_data_table(rdata_1$data_extra(), nrows = 4L)
  expect_names(names(rdata_1$data$data_extras), identical.to = c("uhash", "iteration", "data_extra"))

  # result data with data_extra
  learners = list()
  predictions = list()
  for (i in iterations) {
    l = learner$clone(deep = TRUE)
    learners[[i]] = l$train(task, row_ids = resampling$train_set(i))
    predictions[[i]] = list(test = l$predict(task, row_ids = resampling$test_set(i)))
  }
  data_extra = list(list(a = 1), list(b = 2))

  rdata_1 = as_result_data(task, learners, resampling, iterations, predictions, data_extra = data_extra)
  rdata_1_uhash = rdata_1$data$uhashes$uhash

  learners = list()
  predictions = list()
  for (i in iterations) {
    l = learner$clone(deep = TRUE)
    learners[[i]] = l$train(task, row_ids = resampling$train_set(i))
    predictions[[i]] = list(test = l$predict(task, row_ids = resampling$test_set(i)))
  }
  data_extra = list(list(c = 3), list(d = 4))

  rdata_2 = as_result_data(task, learners, resampling, iterations, predictions, data_extra = data_extra)
  rdata_2_uhash = rdata_2$data$uhashes$uhash

  rdata_1$combine(rdata_2)

  expect_data_table(rdata_1$data$data_extras, nrows = 4L)
  expect_data_table(rdata_1$data_extra(), nrows = 4L)
  expect_set_equal(rdata_1$data$data_extras$uhash, c(rdata_1_uhash, rdata_2_uhash))
  expect_equal(rdata_1$data$data_extras$iteration, rep(seq(2), 2))
  expect_set_equal(unlist(rdata_1$data_extra(c(rdata_1_uhash, rdata_2_uhash))$data_extra), seq(4))
})
