test_that("hashes and phashes", {
  learners = list(a = lrn("classif.rpart"), b = lrn("classif.featureless"))
  expect_identical(hashes(learners), c(learners$a$hash, learners$b$hash))
  expect_identical(phashes(learners), c(learners$a$phash, learners$b$phash))
  expect_identical(hashes(list()), character())
})

test_that("task_hash equals the hash of the task", {
  task = tsk("iris")
  expect_identical(task_hash(task, task$row_ids), task$hash)

  task$internal_valid_task = 1:10
  expect_identical(task_hash(task, task$row_ids), task$hash)
  expect_false(identical(task_hash(task, task$row_ids, ignore_internal_valid_task = TRUE), task$hash))
})

test_that("task_hash with row ids equals the hash of the filtered task", {
  task = tsk("iris")
  expect_identical(task_hash(task, 1:10), task$clone()$filter(1:10)$hash)
  expect_false(identical(task_hash(task, 1:10), task_hash(task, 2:11)))

  task_valid = tsk("iris")
  task_valid$internal_valid_task = 11:20
  task_valid$filter(1:10)
  expect_identical(task_hash(tsk("iris"), 1:10, test_ids = 11:20), task_valid$hash)
})

test_that("task_hash changes with the state of the task", {
  task = tsk("iris")
  hash = task_hash(task, task$row_ids)

  task_id = tsk("iris")
  task_id$id = "iris2"
  expect_false(identical(task_hash(task_id, task_id$row_ids), hash))

  task_roles = tsk("iris")
  task_roles$select("Sepal.Length")
  expect_false(identical(task_hash(task_roles, task_roles$row_ids), hash))

  task_levels = tsk("iris")
  task_levels$set_levels(list(Species = c("virginica", "setosa", "versicolor")))
  expect_false(identical(task_hash(task_levels, task_levels$row_ids), hash))

  expect_false(identical(task_hash(tsk("sonar"), 1:150), hash))
})
