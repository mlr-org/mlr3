hashes = function(x) {
  map_chr(unname(x), "hash")
}

phashes = function(x) {
  map_chr(unname(x), "phash")
}

#' @description
#' Calculate task hashes of resampling iterations.
#' The hashes equal the hash of the task the learner is trained on in the worker.
#'
#' @param task ([Task]).
#' @param resampling ([Resampling]).
#' @param learner ([Learner])\cr
#' The worker sets the internal validation task depending on the `$validate` field of the learner.
#' With `"test"`, the test set is used, with `"predefined"`, the internal validation task of the task is kept,
#' and without validation, the internal validation task is removed.
#' With a ratio, the validation set is drawn in the worker, so the hashes cannot match.
#'
#' @return (`character()`).
#' @noRd
resampling_task_hashes = function(task, resampling, learner) {
  validate = get0("validate", learner)
  map_chr(seq_len(resampling$iters), function(i) {
    train_set = resampling$train_set(i)
    test_set = if (identical(validate, "test")) resampling$test_set(i)
    task_hash(task, train_set, test_set, ignore_internal_valid_task = is.null(validate))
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

  calculate_hash(
    class(task),
    task$id,
    task$backend$hash,
    task$col_info,
    use_ids,
    task$col_roles,
    get_private(task)$.properties,
    task$extra_args,
    internal_valid_task_hash,
    task$characteristics
  )
}
