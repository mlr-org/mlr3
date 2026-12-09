#' @title Resampling Class
#'
#' @description
#' This is the abstract base class for resampling objects like [ResamplingCV] and [ResamplingBootstrap].
#'
#' The objects of this class define how a task is partitioned for resampling (e.g., in [resample()] or [benchmark()]),
#' using a set of hyperparameters such as the number of folds in cross-validation.
#'
#' Resampling objects can be instantiated on a [Task], which applies the strategy on the task and manifests in a
#' fixed partition of `row_ids` of the [Task].
#'
#' Predefined resamplings are stored in the [dictionary][mlr3misc::Dictionary] [mlr_resamplings],
#' e.g. [`cv`][mlr_resamplings_cv] or [`bootstrap`][mlr_resamplings_bootstrap].
#'
#'
#' @template param_id
#' @template param_param_set
#' @template param_label
#' @template param_man
#'
#' @section Stochasticity & Reproducibility:
#' The [`Resampling`] class only defines an abstract resampling strategy.
#' Concrete data splits are obtained by calling `$instantiate()` on a [`Task`].
#' To ensure reproducibility of results, you need to call `set.seed` before doing so.
#' Note that [`benchmark_grid`] internally does instantiate resamplings, so you need to set
#' the seed before calling it.
#'
#' @section Stratification:
#' All derived classes support stratified sampling.
#' The stratification variables are assumed to be discrete and must be stored in the [Task]
#' with column role `"stratum"`.
#' In case of multiple stratification variables,
#' each combination of the values of the stratification variables forms a strata.
#'
#' First, the observations are divided into subpopulations based one or multiple stratification
#' variables (assumed to be discrete), c.f. `task$strata`.
#'
#' Second, the sampling is performed in each of the `k` subpopulations separately.
#' Each subgroup is divided into `iter` training sets and `iter` test sets by the derived `Resampling`.
#' These sets are merged based on their iteration number:
#' all training sets from all subpopulations with iteration 1 are combined,
#' then all training sets with iteration 2, and so on.
#' Same is done for all test sets.
#' The merged sets can be accessed via `$train_set(i)` and `$test_set(i)`, respectively.
#' Note that this procedure can lead to set sizes that are slightly different from those
#' without stratification.
#'
#'
#' @section Grouping / Blocking:
#' All derived classes support grouping of observations.
#' The grouping variable is assumed to be discrete and must be stored in the [Task] with column role `"group"`.
#'
#' Observations in the same group are treated like a "block" of observations which must be kept together.
#' These observations either all go together into the training set or together into the test set.
#'
#' The sampling is performed by the derived [Resampling] on the grouping variable.
#' Next, the grouping information is replaced with the respective row ids to generate training and test sets.
#' The sets can be accessed via `$train_set(i)` and `$test_set(i)`, respectively.
#'
#' Note that the groups are sampled irrespective of their size.
#' Parameters like `folds` or `ratio` therefore refer to the number of groups and not to the number of observations.
#' If the groups differ in size, the training and test sets can differ considerably in their number of observations,
#' e.g., the test sets of a cross-validation are balanced in the number of groups but not in the number of
#' observations.
#' Keep this in mind when aggregating the performance with a macro average,
#' as each iteration gets the same weight regardless of the size of its test set.
#'
#' @section Duplicated row ids:
#' A [Task] may contain the same observation more than once (duplicates in `task$row_ids`).
#' All copies of an observation are kept together, like the observations of a group.
#' The sampling is performed on the unique row ids,
#' and all copies either go into the training set or into the test set.
#'
#' @section Inheriting:
#' It is possible to overwrite both `private$.get_instance()` to have full control,
#' or only `private$.sample()` when one wants to use the pre-defined mechanism for stratification and grouping.
#'
#' @template seealso_resampling
#' @export
#' @examples
#' r = rsmp("subsampling")
#'
#' # Default parametrization
#' r$param_set$values
#'
#' # Do only 3 repeats on 10% of the data
#' r$param_set$set_values(ratio = 0.1, repeats = 3)
#' r$param_set$values
#'
#' # Instantiate on penguins task
#' task = tsk("penguins")
#' r$instantiate(task)
#'
#' # Extract train/test sets
#' train_set = r$train_set(1)
#' print(train_set)
#' intersect(train_set, r$test_set(1))
#'
#' # Another example: 10-fold CV
#' r = rsmp("cv")$instantiate(task)
#' r$train_set(1)
#'
#' # Stratification
#' task = tsk("sonar")
#' prop.table(table(task$truth())) # moderately unbalanced
#' task$col_roles$stratum = task$target_names
#'
#' r = rsmp("subsampling")
#' r$instantiate(task)
#' prop.table(table(task$truth(r$train_set(1)))) # roughly same proportion
Resampling = R6Class(
  "Resampling",
  public = list(
    #' @field instance (any)\cr
    #'   During `instantiate()`, the instance is stored in this slot in an arbitrary format.
    #'   Note that if a grouping variable is present in the [Task], a [Resampling] may operate on the
    #'   group ids internally instead of the row ids (which may lead to confusion).
    #'
    #'   It is advised to not work directly with the `instance`, but instead only use the getters
    #'   `$train_set()` and `$test_set()`.
    instance = NULL,

    #' @description
    #' Creates a new instance of this [R6][R6::R6Class] class.
    #'
    #' @param duplicated_ids (`logical(1)`)\cr
    #'   Set to `TRUE` if this resampling strategy may have duplicated row ids in a single training set or test set.
    #'
    #' Note that this object is typically constructed via a derived classes, e.g. [ResamplingCV] or [ResamplingHoldout].
    initialize = function(id, param_set = ps(), duplicated_ids = FALSE, label = NA_character_, man = NA_character_) {
      private$.id = assert_id(id)
      private$.label = assert_string(label, na.ok = TRUE)
      private$.param_set = assert_param_set(param_set)
      private$.duplicated_ids = assert_flag(duplicated_ids)
      private$.man = assert_string(man, na.ok = TRUE)
      private$.task_hash = NA_character_
      private$.task_row_hash = NA_character_
      private$.task_nrow = NA_integer_
    },

    #' @description
    #' Helper for print outputs.
    #' @param ... (ignored).
    format = function(...) {
      sprintf("<%s>", class(self)[1L])
    },

    #' @description
    #' Printer.
    #' @param ... (ignored).
    print = function(...) {
      msg_h = if (is.null(self$label) || is.na(self$label)) "" else paste0(": ", self$label)
      cat_cli({
        cli_h1("{.cls {class(self)[1L]}} {msg_h}")
        cli_li("Iterations: {.val {self$iters}}")
        cli_li("Instantiated: {.val {self$is_instantiated}}")
        cli_li("Parameters: {as_short_string(self$param_set$values, 1000L)}")
      })
    },

    #' @description
    #' Opens the corresponding help page referenced by field `$man`.
    help = function() {
      open_help(self$man)
    },

    #' @description
    #' Materializes fixed training and test splits for a given task and stores them in `r$instance`
    #' in an arbitrary format.
    #'
    #' The instance is not updated if the parameter values are changed afterwards.
    #' `$iters` is usually derived from the current parameter values,
    #' while `$train_set()`, `$test_set()`, and `$hash` still refer to the old instance.
    #' Call `$instantiate()` again after changing the parameter values of an instantiated resampling.
    #'
    #' @param task ([Task])\cr
    #'   Task used for instantiation.
    #'
    #' @return
    #' Returns the object itself, but modified **by reference**.
    #' You need to explicitly `$clone()` the object beforehand if you want to keep
    #' the object in its previous state.
    #' @examples
    #' task = tsk("penguins")
    #' resampling = rsmp("holdout")
    #' resampling$instantiate(task)
    instantiate = function(task) {
      task = assert_task(as_task(task))
      private$.hash = NULL
      self$instance = private$.get_instance(task)
      private$.task_hash = task$hash
      private$.task_row_hash = task$row_hash
      private$.task_nrow = task$nrow
      invisible(self)
    },

    #' @description
    #' Returns the row ids of the i-th training set.
    #'
    #' @param i (`integer(1)`)\cr
    #'   Iteration.
    #' @return (`integer()`) of row ids.
    #' @examples
    #' task = tsk("penguins")
    #' resampling = rsmp("holdout")$instantiate(task)
    #' resampling$train_set(1)
    train_set = function(i) {
      private$.get_set(private$.get_train, i)
    },

    #' @description
    #' Returns the row ids of the i-th test set.
    #'
    #' @param i (`integer(1)`)\cr
    #'   Iteration.
    #' @return (`integer()`) of row ids.
    #' @examples
    #' task = tsk("penguins")
    #' resampling = rsmp("holdout")$instantiate(task)
    #' resampling$test_set(1)
    test_set = function(i) {
      private$.get_set(private$.get_test, i)
    }
  ),

  active = list(
    #' @template field_id
    id = function(rhs) {
      if (missing(rhs)) {
        return(private$.id)
      }

      private$.hash = NULL
      private$.id = assert_id(rhs)
    },

    #' @field is_instantiated (`logical(1)`)\cr
    #'   Is `TRUE` if the resampling has been instantiated.
    is_instantiated = function(rhs) {
      assert_ro_binding(rhs)
      !is.null(self$instance)
    },

    #' @field hash (`character(1)`)\cr
    #' Hash (unique identifier) for this object.
    #' If the object has not been instantiated yet, `NA_character_` is returned.
    #' The hash is calculated based on the class name, the id, the parameter set, the instance,
    #' and the groups of the task, if any.
    hash = function(rhs) {
      assert_ro_binding(rhs)
      if (!self$is_instantiated) {
        return(NA_character_)
      }

      if (is.null(private$.hash)) {
        private$.hash = calculate_hash(list(
          class(self),
          self$id,
          self$param_set$values,
          self$instance,
          private$.groups
        ))
      }

      private$.hash
    },

    #' @template field_label
    label = function(rhs) {
      if (missing(rhs)) {
        return(private$.label)
      }
      private$.label = assert_string(rhs, na.ok = TRUE)
    },

    #' @template field_param_set
    param_set = function(rhs) {
      if (!missing(rhs) && !identical(rhs, private$.param_set)) {
        error_input("param_set is read-only.")
      }
      private$.param_set
    },

    #' @field task_hash (`character(1)`)\cr
    #'   The hash of the [Task] which was passed to `r$instantiate()`.
    task_hash = function(rhs) {
      if (missing(rhs)) {
        return(private$.task_hash)
      }
      private$.task_hash = assert_string(rhs, na.ok = TRUE)
    },

    #' @field task_row_hash (`character(1)`)\cr
    #'   The hash of the row ids of the [Task] which was passed to `r$instantiate()`.
    task_row_hash = function(rhs) {
      if (missing(rhs)) {
        return(private$.task_row_hash)
      }
      private$.task_row_hash = assert_string(rhs, na.ok = TRUE)
    },

    #' @field task_nrow (`integer(1)`)\cr
    #'   The number of observations of the [Task] which was passed to `r$instantiate()`.
    task_nrow = function(rhs) {
      if (missing(rhs)) {
        return(private$.task_nrow)
      }
      private$.task_nrow = assert_int(rhs, na.ok = TRUE, coerce = TRUE)
    },

    #' @field duplicated_ids (`logical(1)`)\cr
    #'   If `TRUE`, duplicated rows can occur within a single training set or within a single test set.
    #'   E.g., this is `TRUE` for Bootstrap, and `FALSE` for cross-validation.
    #'   Only used internally.
    duplicated_ids = function(rhs) {
      if (missing(rhs)) {
        return(private$.duplicated_ids)
      }
      private$.duplicated_ids = assert_flag(rhs)
    },

    #' @template field_man
    man = function(rhs) {
      if (missing(rhs)) {
        return(private$.man)
      }
      private$.man = assert_string(rhs, na.ok = TRUE)
    }
  ),

  private = list(
    .primary_iters = NULL,
    .id = NULL,
    .label = NULL,
    .param_set = NULL,
    .task_hash = NULL,
    .task_row_hash = NULL,
    .task_nrow = NULL,
    .duplicated_ids = NULL,
    .man = NULL,
    .hash = NULL,
    .groups = NULL,

    .get_instance = function(task) {
      strata = task$strata
      groups = task$groups
      if (!is.null(strata) && !is.null(groups)) {
        error_input("Cannot combine stratification with grouping")
      }

      row_ids = task$row_ids
      if (is.null(groups) && anyDuplicated(row_ids)) {
        # all copies of an observation must end up in the same set,
        # so sample the unique row ids and expand them like groups in `.get_set()`
        groups = data.table(row_id = row_ids, group = row_ids)
      }

      # reset the groups of a task the resampling was instantiated on before
      private$.groups = groups
      if (!is.null(strata)) {
        private$.combine(lapply(strata$row_id, function(ids) private$.sample(unique(ids), task = task)))
      } else if (is.null(groups)) {
        private$.sample(row_ids, task = task)
      } else {
        private$.sample(unique(groups$group), task = task)
      }
    },

    .get_set = function(getter, i) {
      if (!self$is_instantiated) {
        error_config("Resampling '%s' has not been instantiated yet", self$id)
      }
      i = assert_int(i, lower = 1L, upper = self$iters, coerce = TRUE)
      ids = getter(i)

      if (is.null(private$.groups)) {
        return(ids)
      }

      private$.groups[list(ids), on = "group", allow.cartesian = TRUE][[1L]]
    },

    deep_clone = function(name, value) {
      if (name == ".param_set") value$clone(deep = TRUE) else value
    }
  )
)


#' @export
# nolint next
as.data.table.Resampling = function(x, ...) {
  assert_resampling(x, instantiated = TRUE)
  iterations = seq_len(x$iters)

  tab = rbindlist(
    list(
      map_dtr(iterations, function(i) list(row_id = x$train_set(i)), .idcol = "iteration"),
      map_dtr(iterations, function(i) list(row_id = x$test_set(i)), .idcol = "iteration")
    ),
    idcol = "set"
  )
  set(tab, j = "set", value = factor(c("train", "test")[tab$set], levels = c("train", "test")))
  setkeyv(tab, c("set", "iteration"))[]
}
