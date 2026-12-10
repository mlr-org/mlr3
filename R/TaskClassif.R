#' @title Classification Task
#'
#' @include TaskSupervised.R
#'
#' @description
#' This task specializes [Task] and [TaskSupervised] for classification problems.
#' The target column is assumed to be a factor or ordered factor.
#' The `task_type` is set to `"classif"`.
#'
#' Additional task properties include:
#' * `"twoclass"`: The task is a binary classification problem.
#' * `"multiclass"`: The task is a multiclass classification problem.
#'
#' It is recommended to use [as_task_classif()] for construction.
#' Predefined tasks are stored in the [dictionary][mlr3misc::Dictionary] [mlr_tasks].
#'
#' @template param_id
#' @template param_backend
#' @template param_rows
#' @template param_cols
#'
#' @template seealso_task
#' @export
#' @examples
#' data("Sonar", package = "mlbench")
#' task = as_task_classif(Sonar, target = "Class", positive = "M")
#'
#' task$task_type
#' task$formula()
#' task$truth()
#' task$class_names
#' task$positive
#' task$data(rows = 1:3, cols = task$feature_names[1:2])
TaskClassif = R6Class(
  "TaskClassif",
  inherit = TaskSupervised,
  public = list(
    #' @description
    #' Creates a new instance of this [R6][R6::R6Class] class.
    #' The function [as_task_classif()] provides an alternative way to construct classification tasks.
    #'
    #' @template param_target
    #'
    #' @param positive (`character(1)`)\cr
    #'   Only for binary classification: Name of the positive class.
    #'   The levels of the target columns are reordered accordingly, so that the first element of `$class_names` is the
    #'   positive class, and the second element is the negative class.
    #' @template param_label
    #' @template param_extra_args
    initialize = function(id, backend, target, positive = NULL, label = NA_character_, extra_args = list()) {
      assert_string(target)
      super$initialize(
        id = id,
        task_type = "classif",
        backend = backend,
        target = target,
        label = label,
        extra_args = extra_args
      )

      update_classif_property(self, private)

      if (!is.null(positive)) {
        # NB: this also sets `extra_args$positive`
        self$positive = positive
      }
    },

    #' @description
    #' Printer.
    #' @param ... (ignored).
    print = function(...) {
      super$print(...)

      if (!is.null(private$.backend) && self$nrow <= getOption("mlr3.print_class_ratio_threshold", 1000000L)) {
        class_freqs = private$get_class_freqs()
        classes = if ("twoclass" %in% self$properties) {
          sprintf(
            "%s (positive class, %.0f%%), %s (%.0f%%)",
            self$positive,
            class_freqs[[self$positive]],
            self$negative,
            class_freqs[[self$negative]]
          )
        } else {
          if (length(class_freqs) > 10L) {
            paste0(
              toString(sprintf("%s (%.0f%%)", names(class_freqs)[1:10], class_freqs[1:10])),
              " + ",
              length(class_freqs) - 10,
              " more"
            )
          } else {
            toString(sprintf("%s (%.0f%%)", names(class_freqs), class_freqs))
          }
        }
      } else {
        classes = toString(self$class_names)
      }
      cat_cli(cli_li("Target classes: {classes}"))
    },

    #' @description
    #' True response for specified `row_ids`. Format depends on the task type.
    #' Defaults to all rows with role `"use"`.
    #' @return `factor()`.
    truth = function(rows = NULL) {
      super$truth(rows)[[1L]]
    },

    #' @description
    #' Updates the cache of stored factor levels, removing all levels not present in the current set of active rows.
    #' `cols` defaults to all columns with storage type "factor" or "ordered".
    #' Also updates the task property `"twoclass"`/`"multiclass"`.
    #' Raises an error and leaves the task unchanged if fewer than two levels of the target would remain.
    #'
    #' @return Modified `self`.
    droplevels = function(cols = NULL) {
      col_info = copy(private$.col_info)
      hash = private$.hash
      super$droplevels(cols)
      tryCatch(update_classif_property(self, private), error = function(e) {
        private$.col_info = col_info
        private$.hash = hash
        stop(e)
      })
      invisible(self)
    }
  ),

  active = list(
    #' @field class_names (`character()`)\cr
    #' Returns all class labels of the target column.
    class_names = function(rhs) {
      assert_ro_binding(rhs)
      fget_key(self$col_info, i = self$target_names, j = "levels", key = "id")[[1L]]
    },

    #' @field properties (`character()`)\cr
    #' Set of task properties, see [Task].
    #' The properties `"twoclass"` and `"multiclass"` are calculated from the number of levels of the target column.
    properties = function(rhs) {
      assert_ro_binding(rhs)
      c(classif_property(self), setdiff(super$properties, c("twoclass", "multiclass")))
    },

    #' @field positive (`character(1)`)\cr
    #' Stores the positive class for binary classification tasks, and `NA` for multiclass tasks.
    #' To switch the positive class, assign a level to this field.
    positive = function(rhs) {
      lvls = self$class_names
      if (missing(rhs)) {
        if (length(lvls) != 2L) {
          return(NA_character_)
        }
        return(lvls[1L])
      }

      if (length(lvls) != 2L) {
        error_input("Setting the positive class is only feasible for binary classification")
      }
      positive = assert_choice(rhs, lvls)
      negative = setdiff(lvls, rhs)
      self$extra_args$positive = positive
      lvls = c(positive, negative)
      private$.hash = NULL
      ci = copy(private$.col_info)
      ii = ci[list(self$target_names), on = "id", which = TRUE]
      set(ci, i = ii, j = "levels", value = list(lvls))
      set(ci, i = ii, j = "fix_factor_levels", value = TRUE)
      private$.col_info = ci

      lvls
    },

    #' @field negative (`character(1)`)\cr
    #' Stores the negative class for binary classification tasks, and `NA` for multiclass tasks.
    negative = function(rhs) {
      assert_ro_binding(rhs)
      lvls = self$class_names
      if (length(lvls) != 2L) {
        return(NA_character_)
      }
      lvls[2L]
    }
  ),

  private = list(
    .class_freqs = NULL,
    .class_freqs_hash = NULL,

    # Relative class frequencies (in percent), sorted decreasingly.
    # Querying the target column can be slow for tasks with many rows, so the result is cached
    # and only recomputed when the task hash changed.
    get_class_freqs = function() {
      hash = self$hash
      if (!identical(private$.class_freqs_hash, hash)) {
        class_freqs = table(self$truth()) / self$nrow * 100
        private$.class_freqs = class_freqs[order(-class_freqs, names(class_freqs))]
        private$.class_freqs_hash = hash
      }
      private$.class_freqs
    }
  )
)

update_classif_property = function(self, private) {
  tn = self$target_names
  if (fget_key(self$col_info, tn, "type", key = "id") %nin% c("factor", "ordered")) {
    error_input("Target column '%s' must be a factor or ordered factor", tn)
  }

  nlvls = length(self$class_names)
  if (nlvls < 2L) {
    error_input("Target column '%s' must have at least two levels", tn)
  }

  private$.properties = c(setdiff(private$.properties, c("twoclass", "multiclass")), classif_property(self))
}

# "twoclass" or "multiclass", derived from the current levels of the target.
# The value stored in `private$.properties` is only updated by the constructor and `$droplevels()`.
classif_property = function(task) {
  if (length(task$class_names) == 2L) "twoclass" else "multiclass"
}
