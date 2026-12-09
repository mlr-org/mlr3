test_that("convert_task - Regr -> Regr", {
  task = tsk("california_housing")
  result = convert_task(task, target = "households", drop_original_target = TRUE)

  expect_class(result, "TaskRegr")
  expect_task(result)
  expect_true(result$col_roles$target == "households")
  expect_true(all(result$feature_names != "households"))
  expect_true(all(result$feature_names != "median_house_value"))
  expect_true(all(unlist(imap(result$row_roles, .f = function(z, x) {
    all(result$row_roles[[x]] == task$row_roles[[x]])
  }))))
  expect_true(
    every(c("weights_learner", "groups", "strata", "nrow"), function(x) {
      all(result[[x]] == task[[x]])
    })
  )
})

test_that("convert_task - Regr -> Classif", {
  task = tsk("california_housing")
  result = convert_task(task, target = "ocean_proximity", new_type = "classif", drop_original_target = TRUE)

  expect_class(result, "TaskClassif")
  expect_task(result)
  expect_true(result$col_roles$target == "ocean_proximity")
  expect_true(all(result$feature_names != "ocean_proximity"))
  expect_true(all(result$feature_names != "median_house_value"))
  expect_true(all(unlist(imap(result$row_roles, .f = function(z, x) {
    all(result$row_roles[[x]] == task$row_roles[[x]])
  }))))
  expect_true(
    every(c("weights_learner", "groups", "strata", "nrow"), function(x) {
      all(result[[x]] == task[[x]])
    })
  )
})

test_that("convert_task - Classif -> Regr", {
  task = tsk("iris")
  result = convert_task(task, target = "Sepal.Width", new_type = "regr", drop_original_target = TRUE)

  expect_class(result, "TaskRegr")
  expect_task(result)
  expect_true(result$col_roles$target == "Sepal.Width")
  expect_true(all(result$feature_names != "Sepal.Width"))
  expect_true(all(result$feature_names != "Species"))
  expect_true(all(unlist(imap(result$row_roles, .f = function(z, x) {
    all(result$row_roles[[x]] == task$row_roles[[x]])
  }))))
  expect_true(
    every(c("weights_learner", "groups", "strata", "nrow"), function(x) {
      all(result[[x]] == task[[x]])
    })
  )
})

test_that("convert_task - same target", {
  task = tsk("california_housing")
  task$col_roles$feature = setdiff(task$col_roles$feature, "latitue")

  results = list(
    convert_task(task, target = "median_house_value", new_type = "regr", drop_original_target = TRUE),
    convert_task(task, target = "median_house_value", new_type = "regr", drop_original_target = FALSE)
  )

  for (result in results) {
    expect_class(result, "TaskRegr")
    expect_task(result)
    expect_true(result$col_roles$target == "median_house_value")
    expect_true(all(unlist(imap(result$row_roles, .f = function(z, x) {
      all(result$row_roles[[x]] == task$row_roles[[x]])
    }))))
    expect_true(
      every(
        c("weights_learner", "groups", "strata", "nrow", "ncol", "feature_names", "target_names", "task_type"),
        function(x) {
          all(result[[x]] == task[[x]])
        }
      )
    )
  }
})

test_that("convert task - general checks", {
  btask = tsk("california_housing")
  itask = tsk("iris")

  # target does not exist
  expect_error(convert_task(btask, target = "median_house_value2"))

  # target class does not match
  expect_error(convert_task(btask, target = "latitude", new_type = "classif"))
  expect_error(convert_task(itask, target = "Sepal.Width", new_type = "classif"))
})

test_that("convert_task reconstructs task", {
  task = tsk("iris")
  tsk = convert_task(task)
  tsk$man = "mlr3::mlr_tasks_iris"
  # TODO: re-enable after task$weights has been removed
  # expect_equal(task, tsk, ignore_attr = TRUE)

  task2 = task$filter(1:100)
  tsk2 = convert_task(task2)
  # TODO: re-enable after task$weights has been removed
  # expect_equal(task2$nrow, tsk2$nrow)
  # expect_equal(task2$ncol, tsk2$ncol)
  expect_true("twoclass" %chin% tsk2$properties)

  task3 = task2
  task3$row_roles$use = 1:150
  tsk3 = convert_task(task3)
  tsk3$man = "mlr3::mlr_tasks_iris"
  # TODO: re-enable after task$weights has been removed
  # expect_equal(task3$nrow, tsk3$nrow)
  # expect_equal(task3$ncol, tsk3$ncol)
  expect_true("multiclass" %chin% tsk3$properties)
  # TODO: re-enable after task$weights has been removed
  # expect_equal(task, tsk3, ignore_attr = TRUE)
})

test_that("extra args survive the roundtrip", {
  mytask = tsk("sonar")
  expect_equal(mytask$extra_args, list(positive = "M"))

  mytask = convert_task(mytask, target = "V1", new_type = "regr")
  expect_equal(mytask$extra_args, list(positive = "M"))

  mytask = convert_task(mytask, target = "Class", new_type = "classif")
  expect_equal(mytask$extra_args, list(positive = "M"))
  expect_equal(mytask$positive, "M")

  mytask$positive = mytask$negative
  expect_equal(mytask$extra_args, list(positive = "R"))

  mytask = convert_task(mytask, target = "V1", new_type = "regr")
  expect_equal(mytask$extra_args, list(positive = "R"))

  mytask = convert_task(mytask, target = "Class", new_type = "classif")
  expect_equal(mytask$extra_args, list(positive = "R"))
  expect_equal(mytask$positive, "R")
})

test_that("convert_task looks up the task class in the namespace of its package", {
  task_types = copy(mlr_reflections$task_types)
  on.exit({
    mlr_reflections$task_types = task_types
  })
  mlr_reflections$task_types = setkeyv(
    rbind(task_types, data.table(type = "compiler", package = "compiler", task = "cmpfun"), fill = TRUE),
    "type"
  )
  # compiler is neither attached nor imported, so the lookup must use the package column;
  # cmpfun is found and then fails as it is no R6 class
  expect_false("package:compiler" %in% search())
  expect_error(convert_task(tsk("iris"), new_type = "compiler"), "closure")
})

test_that("convert_task drops the positive class of another target", {
  data = data.table(
    y = factor(rep(c("a", "b"), 10)),
    y_binary = factor(rep(c("p", "q"), each = 10)),
    y_multi = factor(rep(c("u", "v", "w", "x"), 5)),
    x = 1:20
  )
  task = as_task_classif(data, target = "y", positive = "b")

  converted = convert_task(task, target = "y_binary")
  expect_identical(converted$positive, "p")
  expect_null(converted$extra_args$positive)

  converted = convert_task(task, target = "y_multi")
  expect_subset("multiclass", converted$properties)
  expect_null(converted$extra_args$positive)

  task_regr = as_task_regr(task, target = "x")
  expect_identical(task_regr$extra_args$positive, "b")
  expect_identical(as_task_classif(task_regr, target = "y")$positive, "b")
  expect_identical(as_task_classif(task_regr, target = "y_binary")$positive, "p")
})

test_that("convert_task handles unsupervised tasks", {
  task = tsk("iris")
  unsupervised = convert_task(task, new_type = "unsupervised")
  expect_class(unsupervised, "TaskUnsupervised")
  expect_length(unsupervised$target_names, 0L)
  expect_set_equal(unsupervised$feature_names, c(task$feature_names, "Species"))
  expect_set_equal(
    convert_task(task, new_type = "unsupervised", drop_original_target = TRUE)$feature_names,
    task$feature_names
  )

  task = tsk("mtcars")$filter(1:10)
  unsupervised = convert_task(task, new_type = "unsupervised")
  expect_identical(unsupervised$col_roles$name, "model")
  expect_identical(unsupervised$nrow, 10L)

  expect_no_warning({
    supervised = convert_task(unsupervised, target = "mpg", new_type = "regr")
  })
  expect_class(supervised, "TaskRegr")
  expect_identical(supervised$target_names, "mpg")
  expect_set_equal(supervised$feature_names, task$feature_names)
  expect_identical(supervised$col_roles$name, "model")

  expect_identical(as_task_regr(unsupervised, target = "mpg")$target_names, "mpg")
  expect_class(as_task_classif(as_task_unsupervised(iris), target = "Species"), "TaskClassif")
})

test_that("as_task_unsupervised converts supervised tasks", {
  task = tsk("iris")
  unsupervised = as_task_unsupervised(task)
  expect_class(unsupervised, "TaskUnsupervised")
  expect_true("Species" %chin% unsupervised$feature_names)
  expect_class(task, "TaskClassif")
  expect_true("Species" %nin% as_task_unsupervised(task, drop_original_target = TRUE)$feature_names)
  expect_class(as_tasks_unsupervised(task)[[1L]], "TaskUnsupervised")
  expect_class(as_tasks_unsupervised(list(task, unsupervised))[[1L]], "TaskUnsupervised")
})
  
test_that("convert_task keeps levels, labels, and man of the task", {
  data = data.table(
    y = factor(rep(c("a", "b"), 10)),
    f = factor(rep(c("u", "v", "w", "x"), 5)),
    x = as.numeric(1:20)
  )
  task = as_task_regr(data, target = "x")
  task$set_levels(list(f = c("u", "v")))
  task$labels = c(f = "a factor")
  task$man = "mlr3::mlr_tasks_test"

  converted = convert_task(task)
  expect_identical(converted$levels("f"), list(f = c("u", "v")))
  expect_identical(sum(is.na(converted$data()$f)), 10L)
  expect_identical(converted$labels[["f"]], "a factor")
  expect_identical(converted$man, "mlr3::mlr_tasks_test")
  expect_identical(convert_task(task, drop_levels = FALSE)$levels("f"), list(f = c("u", "v")))

  # only unused levels of the target are dropped
  task = as_task_regr(data, target = "x")$filter(which(data$f %in% c("u", "v")))
  converted = convert_task(task, target = "f", new_type = "classif")
  expect_identical(converted$class_names, c("u", "v"))
  expect_identical(converted$levels("y")[[1L]], c("a", "b"))
  task$filter(which(data$y == "a"))
  expect_identical(convert_task(task, target = "f", new_type = "classif")$levels("y")[[1L]], c("a", "b"))

  # level order of the positive class survives
  task = as_task_classif(data, target = "y", positive = "b")
  expect_identical(convert_task(task)$class_names, c("b", "a"))
  expect_identical(as_task_classif(as_task_regr(task, target = "x"), target = "y")$class_names, c("b", "a"))
})

test_that("convert_task preserves internal_valid_task", {
  task = tsk("california_housing")
  task$internal_valid_task = sample(task$nrow, 10)
  expect_true(!is.null(task$internal_valid_task))

  result = convert_task(task, target = "households")
  expect_equal(result$internal_valid_task$target_names, "households")

  # also works with type conversion
  result2 = convert_task(task, target = "ocean_proximity", new_type = "classif")
  expect_equal(result2$internal_valid_task$target_names, "ocean_proximity")
  expect_class(result2$internal_valid_task, "TaskClassif")
})

test_that("as_task_classif.TaskRegr forwards drop_original_target and drop_levels", {
  task = tsk("california_housing")

  keep = as_task_classif(task, target = "ocean_proximity", drop_original_target = FALSE)
  expect_class(keep, "TaskClassif")
  expect_true("median_house_value" %chin% keep$feature_names)

  drop = as_task_classif(task, target = "ocean_proximity", drop_original_target = TRUE)
  expect_true("median_house_value" %nin% drop$feature_names)
})

test_that("as_task_regr.TaskClassif forwards drop_original_target and drop_levels", {
  task = tsk("iris")

  keep = as_task_regr(task, target = "Sepal.Width", drop_original_target = FALSE)
  expect_class(keep, "TaskRegr")
  expect_true("Species" %chin% keep$feature_names)

  drop = as_task_regr(task, target = "Sepal.Width", drop_original_target = TRUE)
  expect_true("Species" %nin% drop$feature_names)
})

test_that("as_task_xx returns a task of the same type as-is", {
  task = tsk("mtcars")
  expect_identical(as_task_regr(task), task)
  expect_error(as_task_regr(task, target = "hp"), "Received the following")
  expect_error(as_task_regr(task, clone = NA), "clone")

  task = tsk("iris")
  expect_identical(as_task_classif(task), task)
  expect_error(as_task_classif(task, target = "Species"), "Received the following")
  expect_error(as_task_classif(task, clone = NA), "clone")
})
test_that("data.frame converters", {
  data("mtcars", package = "datasets")
  task = as_task_regr(mtcars, "mpg")
  expect_task_regr(task)
  expect_equal(task$id, "mtcars")

  data("iris", package = "datasets")
  task = as_task_classif(iris, "Species")
  expect_task_classif(task)
  expect_equal(task$id, "iris")

  task = as_task_unsupervised(mtcars)
  expect_task_unsupervised(task)
})

test_that("formula converters", {
  data("mtcars", package = "datasets")
  task = as_task_regr(mpg ~ am + carb, mtcars)
  expect_task_regr(task)
  expect_equal(task$id, "mtcars")
  expect_set_equal(task$feature_names, c("am", "carb"))
  expect_equal(task$target_names, "mpg")

  my_mtcars = mtcars
  my_mtcars$hp[5] = NA
  task = as_task_regr(mpg ~ ., my_mtcars)
  expect_task_regr(task)
  expect_equal(task$id, "my_mtcars")
  expect_set_equal(task$feature_names, setdiff(names(my_mtcars), "mpg"))
  expect_equal(task$target_names, "mpg")
  expect_equal(task$nrow, nrow(my_mtcars))

  expect_error(as_task_regr(mpg ~ am + x, mtcars), "Assertion on 'formula' failed")
  expect_error(as_task_regr(~ am + carb, mtcars), "is missing a response")

  data("iris", package = "datasets")
  task = as_task_classif(Species ~ Sepal.Length + Sepal.Width, iris)
  expect_task_classif(task)
  expect_equal(task$id, "iris")
  expect_set_equal(task$feature_names, c("Sepal.Length", "Sepal.Width"))
  expect_equal(task$target_names, "Species")

  data("penguins", package = "palmerpenguins")
  task = as_task_classif(species ~ ., penguins)
  expect_task_classif(task)
  expect_equal(task$id, "penguins")
  expect_set_equal(task$feature_names, setdiff(names(penguins), "species"))
  expect_equal(task$target_names, "species")
  expect_equal(task$nrow, nrow(penguins))

  expect_error(as_task_classif(Species ~ Sepal.Length + x, iris), "Assertion on 'formula' failed")
  expect_error(as_task_classif(~ Sepal.Length + Sepal.Width, iris), "is missing a response")
})

test_that("matrix converters", {
  X = matrix(1:9, nrow = 3)
  colnames(X) = letters[1:3]
  expect_task(as_task_regr(X, target = "a"))
  expect_task(as_task_classif(X, target = "a"))
})

test_that("convert_task - Regr -> Regr with weights", {
  task = cars_weights_learner
  result = convert_task(task, target = "speed", drop_original_target = FALSE)

  expect_equal(result$weights_learner, task$weights_learner)

  task = cars_weights_measure
  result = convert_task(task, target = "speed", drop_original_target = FALSE)

  expect_equal(result$weights_measure, task$weights_measure)
})
