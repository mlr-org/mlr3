hashes = function(x) {
  map_chr(unname(x), "hash")
}

phashes = function(x) {
  map_chr(unname(x), "phash")
}

#' @description
#' Calculate task hashes of resampling iterations.
#'
#' @param task ([Task]).
#' @param resampling ([Resampling]).
#' @param learner ([Learner])\cr
#' The worker sets the internal validation task depending on the `$validate` field of the learner.
#' If the learner validates, the test ids are included in the hash.
#' If it does not, the worker removes the internal validation task of the task before training,
#' so it is not included in the hash either.
#'
#' @return (`character()`).
#' @noRd
resampling_task_hashes = function(task, resampling, learner) {
  # validation task is set on the worker
  learner_does_validation = !is.null(get0("validate", learner))
  map_chr(seq_len(resampling$iters), function(i) {
    train_set = resampling$train_set(i)
    test_set = if (learner_does_validation) resampling$test_set(i)
    task_hash(task, train_set, test_set, ignore_internal_valid_task = !learner_does_validation)
  })
}

task_hash = function(task, use_ids, test_ids = NULL, ignore_internal_valid_task = FALSE) {
  # order matters: we first check for test_ids and then for the internal_valid_task
  internal_valid_task_hash = if (!is.null(test_ids)) {
    # this does the same as
    # task$internal_valid_task = test_ids
    # $internal_valid_task$hash
    # but avoids the deep clone
    task_hash(task, use_ids = test_ids, test_ids = NULL, ignore_internal_valid_task = TRUE)
  } else if (!ignore_internal_valid_task) {
    task$internal_valid_task$hash
  }

  # the stored class property can be outdated after the target or its levels changed
  properties = get_private(task)$.properties
  if (inherits(task, "TaskClassif")) {
    properties = c(setdiff(properties, c("twoclass", "multiclass")), classif_property(task))
  }

  calculate_hash(
    class(task),
    task$id,
    task$backend$hash,
    task$col_info,
    use_ids,
    task$col_roles,
    properties,
    task$extra_args,
    internal_valid_task_hash,
    task$characteristics
  )
}
