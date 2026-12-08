test_that("mlr_task_generators", {
  expect_dictionary(mlr_task_generators, min_items = 1L, contains = "TaskGenerator")
  keys = mlr_task_generators$keys()
  n = 30L

  for (key in keys) {
    gen = mlr_task_generators$get(key)
    expect_task_generator(gen)

    task = gen$generate(n)
    expect_task(task)
    expect_equal(gen$task_type, task$task_type)
    if (!inherits(gen, "TaskGeneratorSimplex")) {
      expect_equal(task$nrow, n)
    }
  }
})

test_that("number of classes is limited to the number of labels", {
  skip_if_not_installed("mlbench")
  expect_error(tgen("2dnormals", cl = 27), "cl")
  expect_error(tgen("xor", d = 6), "d")
  expect_error(tgen("simplex", d = 26), "d")

  task = tgen("2dnormals", cl = 26)$generate(2000)
  expect_false(anyNA(task$truth()))
  task = tgen("xor", d = 5)$generate(2000)
  expect_false(anyNA(task$truth()))
  expect_equal(task$class_names, LETTERS[1:16])
})

test_that("as.data.table(mlr_task_generators)", {
  tab = as.data.table(mlr_task_generators)
  expect_data_table(tab, min.cols = 2L)
  expect_character(tab$key, unique = TRUE, any.missing = FALSE)
})

test_that("sugar functions", {
  expect_task_generator(tgen("xor"))
  expect_list(tgens(c("xor", "smiley")), "TaskGenerator")
})

test_that("as.data.table(..., objects = TRUE)", {
  tab = as.data.table(mlr_task_generators, objects = TRUE)
  expect_data_table(tab)
  expect_list(tab$object, "TaskGenerator", any.missing = FALSE)
})
