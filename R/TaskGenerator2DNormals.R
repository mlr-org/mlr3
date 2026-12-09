#' @title 2D Normals Classification Task Generator
#'
#' @name mlr_task_generators_2dnormals
#' @include TaskGenerator.R
#'
#' @description
#' A [TaskGenerator] for the 2d normals task in [mlbench::mlbench.2dnormals()].
#'
#' The classes are labeled with letters, so the number of classes `cl` is limited to 26.
#' The default of the radius `r` is `sqrt(cl)`.
#'
#' @templateVar id 2dnormals
#' @template task_generator
#'
#' @template seealso_task_generator
#' @export
#' @examples
#' generator = tgen("2dnormals")
#' plot(generator, n = 200)
#'
#' task = generator$generate(200)
#' str(task$data())
TaskGenerator2DNormals = R6Class(
  "TaskGenerator2DNormals",
  inherit = TaskGenerator,
  public = list(
    #' @description
    #' Creates a new instance of this [R6][R6::R6Class] class.
    initialize = function() {
      ps = ps(
        cl = p_int(2L, 26L, default = 2L),
        r = p_dbl(0),
        sd = p_dbl(0, default = 1)
      )

      super$initialize(
        id = "2dnormals",
        "classif",
        "mlbench",
        ps,
        label = "2D Normals Classification",
        man = "mlr3::mlr_task_generators_2dnormals"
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
      invoke(mlbench::mlbench.2dnormals, n = n, .args = self$param_set$values)
    },

    .generate = function(n) {
      obj = private$.generate_obj(n)
      n_classes = self$param_set$values$cl %??% 2L
      TaskClassif$new(sprintf("%s_%i", self$id, n), convert_mlbench(obj, n_classes), target = "y")
    }
  )
)

#' @include mlr_task_generators.R
mlr_task_generators$add("2dnormals", function() TaskGenerator2DNormals$new())
