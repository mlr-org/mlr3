#' @title Convert to a Regression Task
#'
#' @description
#' Convert object to a [TaskRegr].
#' This is a S3 generic. mlr3 ships with methods for the following objects:
#'
#' 1. [TaskRegr]: returns the object as-is, possibly cloned.
#'    Use [convert_task()] to change the target.
#' 2. [`formula`], [data.frame()], [matrix()], and [DataBackend]: provides an alternative to the
#'    constructor of [TaskRegr].
#' 3. [TaskClassif]: Calls [convert_task()].
#'
#' The methods for [`formula`], [data.frame()], and [matrix()] raise an error if the target column contains missing values.
#' The method for [DataBackend] does not check the target column for missing values.
#' Some backends load their data only on access, e.g. by downloading it in \CRANpkg{mlr3torch},
#' and constructing a task should not trigger this.
#'
#' @inheritParams as_task
#'
#' @return [TaskRegr].
#' @export
#' @examples
#' as_task_regr(datasets::mtcars, target = "mpg")
as_task_regr = function(x, ...) {
  UseMethod("as_task_regr")
}


#' @rdname as_task_regr
#' @export
# nolint next
as_task_regr.TaskRegr = function(x, clone = FALSE, ...) {
  assert_flag(clone)
  assert_empty_ellipsis(...)
  if (clone) x$clone(deep = TRUE) else x
}


#' @rdname as_task_regr
#' @template param_target
#' @param id (`character(1)`)\cr
#'   Id for the new task.
#'   Defaults to the (deparsed and substituted) name of the data argument.
#' @template param_label
#' @export
# nolint next
as_task_regr.data.frame = function(x, target, id = deparse1(substitute(x)), label = NA_character_, ...) {
  force(id)
  assert_empty_ellipsis(...)

  assert_data_frame(x, min.rows = 1L, min.cols = 1L, col.names = "unique")
  assert_choice(target, names(x))

  ii = which(map_lgl(keep(x, is.double), anyInfinite))
  if (length(ii)) {
    warning_input("Detected columns with unsupported Inf values in data: %s", str_collapse(names(ii)))
  }

  if (anyMissing(x[[target]])) {
    error_input("Target column '%s' must not contain missing values", target)
  }

  TaskRegr$new(id = id, backend = x, target = target, label = label)
}

#' @rdname as_task_regr
#' @export
# nolint next
as_task_regr.matrix = function(x, target, id = deparse1(substitute(x)), label = NA_character_, ...) {
  force(id)

  assert_matrix(x, mode = "numeric")
  assert_choice(target, colnames(x))

  as_task_regr(as.data.table(x), target = target, id = id, label = label, ...)
}

#' @rdname as_task_regr
#' @export
# nolint next
as_task_regr.DataBackend = function(x, target, id = deparse1(substitute(x)), label = NA_character_, ...) {
  force(id)

  assert_choice(target, x$colnames)

  TaskRegr$new(id = id, backend = x, target = target, label = label, ...)
}

#' @rdname as_task_regr
#' @inheritParams convert_task
#' @export
# nolint next
as_task_regr.TaskClassif = function(x, target, drop_original_target = FALSE, drop_levels = TRUE, ...) {
  convert_task(intask = x, target = target, new_type = "regr", drop_original_target = drop_original_target, drop_levels = drop_levels)
}

#' @rdname as_task_regr
#' @export
# nolint next
as_task_regr.TaskUnsupervised = function(x, target, drop_levels = TRUE, ...) {
  convert_task(intask = x, target = target, new_type = "regr", drop_levels = drop_levels)
}

#' @rdname as_task_regr
#' @param data (`data.frame()`)\cr
#'   Data frame containing all columns referenced in formula `x`.
#' @export
# nolint next
as_task_regr.formula = function(x, data, id = deparse1(substitute(data)), label = NA_character_, ...) {
  force(id)

  assert_data_frame(data)
  assert_subset(all.vars(x), c(names(data), "."), .var.name = "formula")

  if (!attr(terms(x, data = data), "response")) {
    error_input("Formula %s is missing a response", format(x))
  }
  tab = model.frame(x, data, na.action = "na.pass")
  setattr(tab, "terms", NULL)
  setattr(tab, "na.action", NULL)
  target = all.vars(x)[1L]

  as_task_regr(tab, target = target, id = id, label = label, ...)
}
