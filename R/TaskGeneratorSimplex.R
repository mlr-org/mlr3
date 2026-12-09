#' @title Simplex Classification Task Generator
#'
#' @name mlr_task_generators_simplex
#' @include TaskGenerator.R
#'
#' @description
#' A [TaskGenerator] for the simplex task in [mlbench::mlbench.simplex()].
#'
#' Note that the generator implemented in \CRANpkg{mlbench} draws `round(n / 2^d)` observations for each of the
#' `d + 1` classes, so the number of rows of the task usually differs from `n`.
#' An error is raised if this results in a task without rows.
#'
#' The task has `d + 1` classes, which are labeled with letters, so `d` is limited to 25.
#'
#' @templateVar id simplex
#' @template task_generator
#'
#' @template seealso_task_generator
#' @export
#' @examples
#' generator = tgen("simplex")
#' plot(generator, n = 200)
#'
#' task = generator$generate(200)
#' str(task$data())
TaskGeneratorSimplex = R6Class(
  "TaskGeneratorSimplex",
  inherit = TaskGenerator,
  public = list(
    #' @description
    #' Creates a new instance of this [R6][R6::R6Class] class.
    initialize = function() {
      ps = ps(
        center = p_lgl(default = TRUE),
        d = p_int(1L, 25L, default = 3L),
        sd = p_dbl(0, default = 0.1),
        sides = p_dbl(0, default = 1)
      )

      super$initialize(
        id = "simplex",
        "classif",
        "mlbench",
        ps,
        label = "Simplex Classification",
        man = "mlr3::mlr_task_generators_simplex"
      )
    },

    #' @description
    #' Creates a simple plot of generated data.
    #' @param n (`integer(1)`)\cr
    #'   Number of samples to draw for the plot. Default is 200.
    #' @param pch (`integer(1)`)\cr
    #'   Point char. Passed to [plot()].
    #' @param ... (any)\cr
    #'   Additional arguments passed to [plot()].
    plot = function(n = 200L, pch = 19L, ...) {
      n = assert_count(n, positive = TRUE, coerce = TRUE)
      require_namespaces(self$packages)
      plot(private$.generate_obj(n), pch = pch, ...)
    }
  ),

  private = list(
    .generate_obj = function(n) {
      d = self$param_set$values$d %??% 3L
      if (round(n / 2^d) == 0) {
        error_input("TaskGenerator '%s' draws round(n / 2^d) observations per class, which is 0 for n = %i and d = %i",
          self$id, n, d)
      }
      invoke(mlbench::mlbench.simplex, n = n, .args = self$param_set$values, .opts = allow_partial_matching)
    },

    .generate = function(n) {
      obj = private$.generate_obj(n)
      n_classes = (self$param_set$values$d %??% 3L) + 1L
      TaskClassif$new(sprintf("%s_%i", self$id, nrow(obj$x)), convert_mlbench(obj, n_classes), target = "y")
    }
  )
)

#' @include mlr_task_generators.R
mlr_task_generators$add("simplex", function() TaskGeneratorSimplex$new())
