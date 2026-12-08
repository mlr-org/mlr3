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

test_that("as.data.table(mlr_task_generators)", {
  tab = as.data.table(mlr_task_generators)
  expect_data_table(tab, min.cols = 2L)
  expect_character(tab$key, unique = TRUE, any.missing = FALSE)
})

test_that("parameter ranges match mlbench", {
  skip_if_not_installed("mlbench")
  expect_equal(tgen("2dnormals", r = 0.5)$generate(10)$nrow, 10L)
  expect_equal(tgen("spirals", cycles = 1.5)$generate(10)$nrow, 10L)
  expect_equal(tgen("simplex", sides = 0.5)$generate(32)$nrow, 16L)

  expect_equal(tgen("2dnormals")$param_set$default[c("cl", "sd")], list(cl = 2L, sd = 1))
  expect_equal(tgen("smiley")$param_set$default, list(sd1 = 0.1, sd2 = 0.05))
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
