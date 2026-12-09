#' Convert a Task from One Type to Another
#'
#' @description
#' The task's target is replaced by a different column from the data.
#'
#' @param intask ([Task])\cr
#'   A [Task] to be converted.
#' @param target (`character(1)`)\cr
#'   New target to be set, must be a column in the `intask` data.
#'   If `NULL`, no new target is set, and task is converted as-is.
#'   Ignored if the new task type has no target, e.g. `"unsupervised"`.
#' @param new_type (`character(1)`)\cr
#'   The new task type. Must be in [`mlr_reflections$task_types`][mlr_reflections]].
#'   If `NULL` (default), a new task with the same task_type is created.
#' @param drop_original_target (`logical(1)`)\cr
#'   If `FALSE` (default), the original target is added as a feature.
#'   Otherwise the original target is dropped.
#' @param drop_levels (`logical(1)`)\cr
#'   If `TRUE` (default), unused levels of the new target variable are dropped.
#'   The levels of all other columns are taken from `intask`.
#'
#' @return [Task] of requested type.
#' @export
convert_task = function(intask, target = NULL, new_type = NULL, drop_original_target = FALSE, drop_levels = TRUE) {
  assert_task(intask)
  target = assert_subset(target, choices = intask$col_info$id) %??% intask$target_names
  new_type = assert_choice(new_type, choices = mlr_reflections$task_types$type, null.ok = TRUE) %??% intask$task_type
  assert_flag(drop_original_target)
  assert_flag(drop_levels)

  # get task_type from mlr_reflections and call constructor
  type_info = mlr_reflections$task_types[list(new_type), on = "type", mult = "first"]
  constructor = get(type_info$task, envir = asNamespace(type_info$package))
  constructor_args = names(formals(constructor$public_methods$initialize))
  extra_args = intask$extra_args
  common_args = intersect(names(extra_args), constructor_args)
  has_target = "target" %chin% mlr_reflections$task_col_roles[[new_type]]
  if (!has_target) {
    target = character()
  }

  # the positive class belongs to the target it was set for
  if ("positive" %chin% common_args && length(target) == 1L) {
    lvls = fget_key(intask$col_info, target, "levels", key = "id")[[1L]]
    if (length(lvls) != 2L || extra_args$positive %nin% lvls) {
      extra_args$positive = NULL
      common_args = setdiff(common_args, "positive")
    }
  }

  newtask = invoke(
    constructor$new,
    id = intask$id,
    backend = intask$backend,
    label = intask$label,
    .args = c(if ("target" %chin% constructor_args) list(target = target), extra_args[common_args])
  )
  newtask$extra_args = extra_args
  newtask$man = intask$man
  newtask$characteristics = intask$characteristics

  # keep levels and labels of the columns, but the level order the constructor set for the target (positive class)
  col_info = copy(intask$col_info)
  for (col in target) {
    lvls = fget_key(newtask$col_info, col, "levels", key = "id")[[1L]]
    ii = col_info[list(col), on = "id", which = TRUE]
    if (!identical(lvls, col_info$levels[[ii]]) && setequal(lvls, col_info$levels[[ii]])) {
      set(col_info, i = ii, j = "levels", value = list(lvls))
      set(col_info, i = ii, j = "fix_factor_levels", value = TRUE)
    }
  }
  newtask$col_info = col_info

  # copy row_roles / col_roles / properties
  newtask$row_roles = intask$row_roles
  props = intersect(mlr_reflections$task_col_roles[[intask$task_type]], mlr_reflections$task_col_roles[[new_type]])
  col_roles = intask$col_roles[props]
  # add the original target(s) as features, only keeping 'new_target'
  col_roles$feature = c(col_roles$feature, setdiff(intask$col_roles$target, target))
  if (has_target) {
    col_roles$target = target
  }
  # remove new target from features
  col_roles$feature = setdiff(col_roles$feature, target)
  newtask$col_roles[names(col_roles)] = col_roles

  # during prediction, when target is NA, we do not call droplevels
  if (drop_levels) {
    newtask$droplevels(target)
  }

  # if drop_original_target, remove the original target from the features
  if (drop_original_target) {
    newtask$col_roles$feature = setdiff(newtask$col_roles$feature, intask$col_roles$target)
  }

  # preserve internal_valid_task
  if (!is.null(intask$internal_valid_task)) {
    newtask$internal_valid_task = convert_task(
      intask$internal_valid_task,
      target = target,
      new_type = new_type,
      drop_original_target = drop_original_target,
      drop_levels = drop_levels
    )
  }

  newtask
}
