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
    expect_equal(with_seed(1, gen$generate(n))$data(), with_seed(1, gen$generate(n))$data())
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

test_that("task generators with parameters", {
  skip_if_not_installed("mlbench")
  params = list(
    "2dnormals" = list(cl = 3L, r = 2, sd = 0.5),
    cassini = list(relsize1 = 1L, relsize2 = 3L, relsize3 = 2L),
    circle = list(d = 3L),
    friedman1 = list(sd = 0),
    moons = list(sigma = 0),
    peak = list(d = 3L),
    simplex = list(center = FALSE, d = 2L, sd = 0.2, sides = 2L),
    smiley = list(sd1 = 0.2, sd2 = 0.1),
    spirals = list(cycles = 2L, sd = 0.1),
    xor = list(d = 3L)
  )
  expect_set_equal(names(params), mlr_task_generators$keys())

  tasks = imap(params, function(values, key) {
    gen = tgen(key)
    expect_set_equal(names(values), gen$param_set$ids())
    gen$param_set$set_values(.values = values)
    task = gen$generate(600)
    expect_task(task)
    task
  })

  expect_equal(tasks[["2dnormals"]]$class_names, c("A", "B", "C"))
  expect_equal(as.vector(table(tasks$cassini$truth())), c(100L, 300L, 200L))
  expect_equal(tasks$circle$feature_names, c("x1", "x2", "x3"))
  expect_equal(tasks$peak$feature_names, c("x1", "x2", "x3"))
  expect_equal(tasks$simplex$class_names, c("A", "B", "C"))
  expect_equal(tasks$simplex$nrow, 450L)
  expect_equal(tasks$xor$feature_names, c("x1", "x2", "x3"))
  expect_equal(tasks$xor$class_names, c("A", "B", "C", "D"))

  data = tasks$friedman1$data()
  expect_equal(data$y, data[, 10 * sin(pi * important1 * important2) + 20 * (important3 - 0.5)^2 + 10 * important4 +
    5 * important5])
})

test_that("generate() checks the number of rows", {
  skip_if_not_installed("mlbench")
  gen = tgen("friedman1")
  expect_error(gen$generate(0), "'n'")
  expect_error(gen$generate(2.5), "'n'")
  expect_error(gen$generate(NA), "'n'")
  expect_error(gen$generate(c(1, 2)), "'n'")
  expect_equal(gen$generate(10.0)$id, "friedman1_10")

  expect_equal(gen$generate(1)$nrow, 1L)
  expect_equal(tgen("peak")$generate(1)$nrow, 1L)
  task = tgen("moons")$generate(1)
  expect_equal(task$nrow, 1L)
  expect_equal(task$class_names, c("A", "B"))
})

test_that("as.data.table(..., objects = TRUE)", {
  tab = as.data.table(mlr_task_generators, objects = TRUE)
  expect_data_table(tab)
  expect_list(tab$object, "TaskGenerator", any.missing = FALSE)
})

test_that("plot() checks the number of samples", {
  skip_if_not_installed("mlbench")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  for (gen in tgens(mlr_task_generators$keys())) {
    if (!exists("plot", envir = gen, inherits = FALSE)) {
      next
    }
    expect_no_error(gen$plot(n = 20))
    expect_error(gen$plot(n = 0), "'n'", info = gen$id)
    expect_error(gen$plot(n = -1), "'n'", info = gen$id)
    expect_error(gen$plot(n = "a"), "'n'", info = gen$id)
  }
})
