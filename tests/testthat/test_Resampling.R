test_that("re-instantiating", {
  t1 = tsk("iris")
  t2 = tsk("california_housing")
  r = rsmp("cv", folds = 2)

  expect_resampling(r$instantiate(t1), task = t1)
  expect_resampling(r$instantiate(t2), task = t2)

  r = rsmp("custom")
  expect_error(r$instantiate(t1), "missing")

  expect_resampling(r$instantiate(t1, train_sets = list(1), test_sets = list(1)), task = t1)
  expect_resampling(r$instantiate(t2, train_sets = list(1), test_sets = list(2)), task = t2)
})

test_that("re-instantiating on a task without groups drops the groups", {
  data = data.table(y = rnorm(40), x = rnorm(40), g = rep(1:20, each = 2))
  task_grouped = as_task_regr(data, target = "y")
  task_grouped$col_roles$group = "g"
  task = as_task_regr(data[, c("y", "x")], target = "y")$filter(1:20)

  keys = setdiff(mlr_resamplings$keys(), c("custom", "custom_cv", "ordered_holdout"))
  for (key in keys) {
    r = rsmp(key)
    r$instantiate(task_grouped)
    r$instantiate(task)
    for (i in seq_len(min(r$iters, 3L))) {
      expect_subset(r$train_set(i), task$row_ids)
      expect_subset(r$test_set(i), task$row_ids)
    }

    r = rsmp(key)$instantiate(task_grouped)$clone(deep = TRUE)$instantiate(task)
    expect_subset(r$test_set(1L), task$row_ids)
  }
})

test_that("param_vals", {
  task = tsk("iris")
  r = rsmp("bootstrap", repeats = 100L, ratio = 1)

  expect_identical(r$param_set$values$ratio, 1)
  expect_identical(r$param_set$values$repeats, 100L)

  r$instantiate(task)
  expect_true(r$is_instantiated)
  expect_identical(r$iters, 100L)
  expect_integerish(r$train_set(100), len = task$nrow)

  expect_resampling(r)

  expect_error(
    {
      r$param_set$values = list(repeats = 10L)
      r$param_set$get_values()
    },
    "ratio"
  )

  expect_error(
    {
      r$param_set$values = list(ratio = 0.5, repeats = 10L, foobar = 12)
    },
    "foobar"
  )
})

test_that("hashing", {
  task = tsk("iris")
  keys = setdiff(mlr_resamplings$keys(), c("custom", "custom_cv", "ordered_holdout"))

  for (key in keys) {
    r = rsmp(key)

    # nolint next
    with_seed(123L, r$instantiate(task))
    hash = r$hash
    expect_string(hash, pattern = "^[a-z0-9]+$")

    # nolint next
    with_seed(123L, r$instantiate(task))
    expect_identical(r$hash, hash)

    if (key != "insample") {
      # nolint next
      with_seed(124L, r$instantiate(task))
      expect_false(identical(r$hash, hash))
    }
  }
})

test_that("duplicated row ids are kept together", {
  task = tsk("iris")
  task$row_roles$use = c(rep(1L, 5L), 2:100, 100L)
  task_strata = task$clone()
  task_strata$col_roles$stratum = "Species"

  keys = setdiff(mlr_resamplings$keys(), c("custom", "custom_cv", "insample", "ordered_holdout"))
  for (key in keys) {
    for (t in list(task, task_strata)) {
      r = rsmp(key)$instantiate(t)
      iters = seq_len(min(r$iters, 5L))
      for (i in iters) {
        expect_length(intersect(r$train_set(i), r$test_set(i)), 0L)
        expect_subset(c(r$train_set(i), r$test_set(i)), t$row_ids)
      }
      sets = unlist(lapply(iters, function(i) c(r$train_set(i), r$test_set(i))))
      expect_true(sum(sets == 1L) %% 5L == 0L)
    }
  }

  r = rsmp("cv", folds = 3L)$instantiate(task)
  expect_identical(sort(unlist(lapply(1:3, r$test_set))), sort(task$row_ids))
  rr = resample(task, lrn("classif.featureless"), r)
  expect_identical(sort(rr$prediction()$row_ids), sort(task$row_ids))

  r = rsmp("insample")$instantiate(task)
  expect_identical(sort(r$train_set(1L)), sort(task$row_ids))
})

test_that("hash includes the groups of the task", {
  data = data.table(y = rnorm(40), x = rnorm(40), g = rep(1:20, each = 2L))
  task_1 = as_task_regr(data, target = "y")
  task_1$col_roles$group = "g"
  task_2 = as_task_regr(copy(data)[, g := rep(1:20, 2L)], target = "y")
  task_2$col_roles$group = "g"

  for (key in c("cv", "insample", "holdout")) {
    # nolint start
    r_1 = with_seed(1L, rsmp(key)$instantiate(task_1))
    r_2 = with_seed(1L, rsmp(key)$instantiate(task_2))
    r_3 = with_seed(1L, rsmp(key)$instantiate(task_1))
    # nolint end
    expect_identical(r_1$instance, r_2$instance)
    expect_false(identical(r_1$hash, r_2$hash))
    expect_identical(r_1$hash, r_3$hash)
  }
})

test_that("cloning", {
  task = tsk("iris")
  keys = setdiff(mlr_resamplings$keys(), c("custom", "custom_cv", "ordered_holdout"))

  for (key in keys) {
    r = rsmp(key)$instantiate(task)

    clone = r$clone(deep = TRUE)
    expect_different_address(r$param_set, clone$param_set)
    if (is.data.table(r$instance)) {
      expect_different_address(r$instance, clone$instance)
    }
  }
})

test_that("integer grouping col (#396)", {
  df = data.frame(
    id = rep(1L:10L, each = 2),
    x = rnorm(20)
  )

  tsk = TaskRegr$new(id = "task", backend = df, target = "x")
  tsk$set_col_roles("id", "group")

  bs = rsmp("bootstrap", repeats = 10L, ratio = 1)
  bs$instantiate(tsk)

  set = bs$train_set(1)
  expect_integer(set)
  expect_true(every(split(seq_row(df), f = df$id), function(x) all(x %in% set) || all(x %nin% set)))

  set = bs$test_set(1)
  expect_integer(set)
  expect_true(every(split(seq_row(df), f = df$id), function(x) all(x %in% set) || all(x %nin% set)))
})

test_that("as.data.table.Resampling", {
  r = rsmp("bootstrap")
  r$instantiate(tsk("mtcars"))

  tab = as.data.table(r)
  expect_data_table(tab, ncols = 3)
  expect_names(names(tab), permutation.of = c("set", "iteration", "row_id"))
  expect_integer(tab$iteration, any.missing = FALSE)
  expect_factor(tab$set, levels = c("train", "test"), any.missing = FALSE)
  expect_integer(tab$row_id, any.missing = FALSE)
})

test_that("custom_cv", {
  task = tsk("penguins")
  ccv = rsmp("custom_cv")

  f = task$data(cols = "island")[[1L]]
  ccv$instantiate(task, f = f)
  expect_resampling(ccv, task = task)
  expect_equal(ccv$iters, 3L)
  expect_list(ccv$instance, "integer", len = 3)
  expect_names(names(ccv$instance), permutation.of = levels(f))

  ccv$instantiate(task, col = "island")
  expect_resampling(ccv, task = task)
  expect_equal(ccv$iters, 3L)
  expect_list(ccv$instance, "integer", len = 3)
  names(ccv$instance)
  expect_names(names(ccv$instance), permutation.of = levels(f))

  task = task$clone(TRUE)$filter(1:10)
  f = factor(rep(letters[1:3], each = 3))
  expect_error(ccv$instantiate(task, f), "length")
  f[10] = NA
  ccv$instantiate(task, f)
  expect_data_table(as.data.table(ccv), nrows = 3L * 9L)

  f[] = NA
  expect_error(ccv$instantiate(task, f), "only missing")
})

test_that("loo with groups", {
  task = tsk("penguins")
  task$set_col_roles("island", add_to = "group")
  loo = rsmp("loo")
  loo$instantiate(task)
  expect_equal(loo$iters, 3L)

  islands = cbind(row_id = task$row_ids, task$data(cols = "island"))
  tab = merge(as.data.table(loo), islands, by = "row_id")
  expect_true(all(tab[, .(n_islands = uniqueN(island)), by = row_id]$n_islands == 1L))
})

test_that("task_row_hash in Resampling works correctly", {
  task = tsk("penguins")
  resampling = rsmp("cv", folds = 2)

  # task_row_hash should be NA before instantiation
  expect_identical(resampling$task_row_hash, NA_character_)

  # task_row_hash should be set after instantiation
  resampling$instantiate(task)
  expect_identical(resampling$task_row_hash, task$row_hash)
})
