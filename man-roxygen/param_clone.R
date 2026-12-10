#' @param clone (`character()`)\cr
#'  Select the input objects to be cloned before proceeding by
#'  providing a set with possible values `"task"`, `"learner"` and
#'  `"resampling"` for [Task], [Learner] and [Resampling], respectively.
#'  Per default, all input objects are cloned.
#'  Objects that are not cloned are used by reference and may be modified.
#'  For example, [resample()] may remove the state and the hotstart stack of the learner,
#'  and [benchmark()] writes the `param_values` of the design into the parameter set of the learner.
