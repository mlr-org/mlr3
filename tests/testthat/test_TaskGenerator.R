test_that("class labels do not depend on the drawn classes", {
  skip_if_not_installed("mlbench")
  gen = tgen("2dnormals", cl = 5)
  obj = with_seed(2, mlbench::mlbench.2dnormals(4, cl = 5))
  task = with_seed(2, gen$generate(4))
  expect_equal(task$class_names, LETTERS[1:5])
  expect_equal(as.character(task$truth()), LETTERS[as.integer(as.character(obj$classes))])

  expect_equal(tgen("xor", d = 3)$generate(3)$class_names, LETTERS[1:4])
  expect_equal(tgen("cassini")$generate(1)$class_names, LETTERS[1:3])
  expect_equal(tgen("smiley")$generate(1)$class_names, LETTERS[1:4])
  expect_equal(tgen("simplex", d = 2)$generate(20)$class_names, LETTERS[1:3])
})
