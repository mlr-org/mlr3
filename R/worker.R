learner_train = function(learner, task, train_row_ids = NULL, test_row_ids = NULL, mode = "train") {
  # This wrapper calls learner$.train, and additionally performs some basic
  # checks that the training was successful.
  # Exceptions here are possibly encapsulated, so that they get captured
  # and turned into log messages.
  train_wrapper = function(learner, task) {
    if (task$nrow == 0L) {
      error_input("Cannot %s Learner '%s' on task '%s': No observations", mode, learner$id, task$id)
    }

    model = if (mode == "train") {
      get_private(learner)$.train(task)
    } else if (mode == "hotstart") {
      get_private(learner)$.hotstart(task)
    }

    if (is.null(model)) {
      error_learner_train("Learner '%s' on task '%s' returned NULL during internal %s()", learner$id, task$id, mode)
    }

    # In order to avoid unnecessary (un-)marshaling steps,
    # we already extract the internal tuned values and validation scores here.
    # They should only operate on the model and the param_vals so the
    # information above should be enough.
    # In the future, we might want to refactor this, so the extractors get directly
    # called with the model and param_vals
    learner$state$model = model
    learner$state$param_vals = learner$param_set$values

    # Extract internal valid scores and tuned values if applicable.
    does_validation = !is.null(get0("validate", learner))

    internal_valid_scores = if (
      does_validation && exists(".extract_internal_valid_scores", get_private(learner))
    ) {
      get_private(learner)$.extract_internal_valid_scores()
    }

    best_valid_scores = if (
      does_validation && exists(".extract_best_valid_scores", get_private(learner))
    ) {
      get_private(learner)$.extract_best_valid_scores()
    }

    internal_tuned_values = if (exists(".extract_internal_tuned_values", get_private(learner))) {
      get_private(learner)$.extract_internal_tuned_values()
    }

    # extract out-of-bag error if supported
    oob_error = if (exists(".extract_oob_error", envir = get_private(learner))) {
      get_private(learner)$.extract_oob_error()
    }

    if (learner$encapsulation[["train"]] %in% c("callr", "mirai")) {
      model = marshal_model(model, inplace = TRUE)
    }

    list(
      model = model,
      internal_valid_scores = internal_valid_scores,
      best_valid_scores = best_valid_scores,
      internal_tuned_values = internal_tuned_values,
      oob_error = oob_error
    )
  }

  assert_choice(mode, c("train", "hotstart"))
  assert_task(task)
  assert_learner(learner)

  # ensure that required packages are installed
  require_namespaces(learner$packages)

  # subset to train set w/o cloning
  if (!is.null(train_row_ids)) {
    lg$debug(
      "Subsetting task '%s' to %i rows",
      task$id,
      length(train_row_ids),
      task = task$clone(),
      row_ids = train_row_ids
    )

    task_private = get_private(task)
    prev_use = task_private$.row_roles$use
    on.exit(
      {
        task_private$.row_roles$use = prev_use
        task_private$.row_hash = NULL
        task_private$.hash = NULL
      },
      add = TRUE
    )
    task_private$.row_roles$use = train_row_ids
    task_private$.row_hash = NULL
    task_private$.hash = NULL
  } else {
    lg$debug("Skip subsetting of task '%s'", task$id)
  }

  # handle the internal validation task
  validate = get0("validate", learner)
  prev_valid = task$internal_valid_task
  on.exit(
    {
      task$internal_valid_task = prev_valid
    },
    add = TRUE
  )

  # depending on the validate parameter, create the internal validation task (if needed)
  # modifies the task in place
  create_internal_valid_task(validate, task, test_row_ids, prev_valid, learner)
  if (!is.null(task$internal_valid_task) && !task$internal_valid_task$nrow) {
    error_config("Internal validation task for task '%s' has 0 observations", task$id)
  }

  if (mode == "train") {
    learner$state = list()
  } else {
    # only the model of the start learner is continued, everything derived from its own training and prediction
    # (timings, validation scores, fallback state, task copies) must not leak into the new state
    learner$state = remove_named(
      learner$state,
      c(
        "predict_time",
        "internal_valid_scores",
        "best_valid_scores",
        "internal_valid_task_hash",
        "fallback_state",
        "train_task",
        "data_prototype"
      )
    )
  }

  lg$debug(
    "Calling %s method of Learner '%s' on task '%s' with %i observations",
    mode,
    learner$id,
    task$id,
    task$nrow,
    learner = learner$clone()
  )

  deadline_time_left = max(as.numeric(difftime(learner$deadline[["train"]], Sys.time(), units = "secs")), 0)

  # call train_wrapper with encapsulation
  result = encapsulate(
    learner$encapsulation["train"],
    .f = train_wrapper,
    .args = list(learner = learner, task = task),
    .pkgs = c(learner$packages, mlr_reflections$loaded_packages),
    .seed = NA_integer_,
    .timeout = min(learner$timeout["train"], deadline_time_left),
    .compute = getOption("mlr3.mirai_encapsulation", "mlr3_encapsulation")
  )
  cond = cond_from_log(result$log)

  # We still log the warnings and messages in the case of an error,
  # so we don't throw immediately
  err = learner_will_err(cond, learner, stage = "train")

  # we don't log an existing (uncaught) error, because it's signalled
  log = append_log(NULL, stage = "train", class = result$log$class, condition = result$log$condition, log_error = !err)

  if (err) {
    stop(cond)
  }

  train_time = result$elapsed

  learner$state = set_class(
    insert_named(
      learner$state,
      list(
        model = result$result$model,
        log = log,
        train_time = train_time,
        param_vals = learner$param_set$values,
        task_hash = task$hash,
        feature_names = task$feature_names,
        validate = get0("validate", learner),
        mlr3_version = mlr_reflections$package_version
      )
    ),
    c("learner_state", "list")
  )

  # store the results of the internal tuning / internal validation in the learner's state
  # otherwise this information is only available with store_models = TRUE
  if (!is.null(result$result$internal_valid_scores)) {
    learner$state$internal_valid_scores = result$result$internal_valid_scores
    learner$state$internal_valid_task_hash = task$internal_valid_task$hash
  }

  if (!is.null(result$result$best_valid_scores)) {
    learner$state$best_valid_scores = result$result$best_valid_scores
    learner$state$internal_valid_task_hash = task$internal_valid_task$hash
  }

  learner$state$internal_tuned_values = result$result$internal_tuned_values
  learner$state$oob_error = result$result$oob_error

  if (is.null(result$result$model)) {
    lg$info(
      "Learner '%s' on task '%s' failed to %s a model",
      learner$id,
      task$id,
      mode,
      learner = learner$clone(),
      messages = result$log$msg
    )
  } else {
    lg$debug(
      "Learner '%s' on task '%s' succeeded to %s a model",
      learner$id,
      task$id,
      mode,
      learner = learner$clone(),
      result = result$result$model,
      messages = result$log$msg
    )
  }

  # fit fallback learner
  fb = learner$fallback
  if (!is.null(fb)) {
    lg$info(
      "Calling train method of fallback '%s' on task '%s' with %i observations",
      fb$id,
      task$id,
      task$nrow,
      learner = fb$clone()
    )

    fb = assert_learner(as_learner(fb))
    require_namespaces(fb$packages)
    fit_fallback = function(fb) {
      fb$train(task)
      fb$state
    }
    # a fallback that does not support the predict type of the learner is trained as configured,
    # so that it only errs if it is needed for predictions
    learner$state$fallback_state = if (learner$predict_type %in% fb$predict_types) {
      with_fallback_config(learner, fit_fallback)
    } else {
      fit_fallback(fb)
    }

    lg$debug("Fitted fallback learner '%s'", fb$id, learner = fb$clone())
  }

  list(
    learner = learner,
    internal_valid_task_ids = if (!is.null(validate)) task$internal_valid_task$row_ids
  )
}

# Calls `fun` with the fallback configured like the learner, i.e. with the same predict type and,
# for quantile predictions, the same quantiles.
# The configuration of the fallback is restored afterwards, because the fallback hash is part of the learner hash.
# The fallback is not cloned, as cloning is too expensive for `$predict_newdata_fast()`.
with_fallback_config = function(learner, fun) {
  fb = learner$fallback
  predict_type = fb$predict_type
  if (!identical(predict_type, learner$predict_type)) {
    on.exit({
      fb$predict_type = predict_type
    }, add = TRUE)
    fb$predict_type = learner$predict_type
  }

  # wrappers that do not expose the quantiles of the learner they wrap leave the quantiles of the fallback as they are
  if (learner$predict_type == "quantiles" && !is.null(learner$quantiles) && inherits(fb, "LearnerRegr")) {
    # the private fields are set directly, because the active bindings change the quantiles and the response jointly
    fb_private = get_private(fb)
    quantiles = fb_private$.quantiles
    quantile_response = fb_private$.quantile_response
    on.exit({
      fb_private$.quantiles = quantiles
      fb_private$.quantile_response = quantile_response
    }, add = TRUE)
    fb_private$.quantiles = learner$quantiles
    fb_private$.quantile_response = learner$quantile_response
  }

  fun(fb)
}

# The trained fallback model lives in the state of the main learner, not on the fallback object itself
# (e.g. after resample() / benchmark()), so the state is restored before calling `fun` with the fallback.
with_fallback = function(learner, fun) {
  with_fallback_config(learner, function(fb) {
    fb$state = learner$state$fallback_state
    fun(fb)
  })
}

learner_predict = function(learner, task, row_ids = NULL) {
  # This wrapper calls learner$predict, and additionally performs some basic
  # checks that the prediction was successful.
  # Exceptions here are possibly encapsulated, so that they get captured and turned into log messages.

  predict_wrapper = function(task, learner) {
    # default method does nothing
    learner$model = unmarshal_model(learner$model, inplace = TRUE)
    if (is.null(learner$state$model)) {
      error_learner_predict("No trained model available for learner '%s' on task '%s'", learner$id, task$id)
    }

    result = get_private(learner)$.predict(task)
    as_prediction_data(result, task = task, check = TRUE, train_task = learner$state$train_task)
  }

  assert_task(task)
  assert_learner(learner)

  # ensure that required packages are installed
  require_namespaces(learner$packages)

  if (getOption("mlr3.warn_version_mismatch", TRUE)) {
    v_train = learner$state$mlr3_version
    v_predict = mlr_reflections$package_version

    if (!is.null(v_train) && v_train != v_predict) {
      warning_mlr3(
        # nolint next
        "Detected version mismatch: Learner '%s' has been trained with mlr3 version '%s', not matching currently installed version '%s'",
        learner$id,
        v_train,
        v_predict
      )
    }
  }

  # subset to test set w/o cloning
  if (!is.null(row_ids)) {
    lg$debug("Subsetting task '%s' to %i rows", task$id, length(row_ids), task = task$clone(), row_ids = row_ids)

    task_private = get_private(task)
    prev_use = task_private$.row_roles$use
    on.exit(
      {
        task_private$.row_roles$use = prev_use
        task_private$.row_hash = NULL
        task_private$.hash = NULL
      },
      add = TRUE
    )
    task_private$.row_roles$use = row_ids
    task_private$.row_hash = NULL
    task_private$.hash = NULL
  } else {
    lg$debug("Skip subsetting of task '%s'", task$id)
  }

  if (task$nrow == 0L) {
    # return an empty prediction object, #421
    lg$debug("No observations in task, returning empty prediction data", task = task)
    learner$state$log = append_log(
      learner$state$log,
      stage = "predict",
      class = "output",
      condition = list(simpleMessage("No data to predict on, create empty prediction"))
    )
    return(create_empty_prediction_data(task, learner))
  }

  if (is.null(learner$state$model)) {
    lg$debug("Learner '%s' has no model stored", learner$id, learner = learner$clone())

    pdata = NULL
    learner$state$predict_time = NA_real_
    cond = error_learner_predict("No model stored", signal = FALSE, class = "Mlr3ErrorLearnerNoModel")
    if (learner_will_err(cond, learner, stage = "predict")) {
      stop(cond)
    }
  } else {
    # call predict with encapsulation
    lg$debug(
      "Calling predict method of Learner '%s' on task '%s' with %i observations",
      learner$id,
      task$id,
      task$nrow,
      learner = learner$clone()
    )

    if (learner$encapsulation[["predict"]] %in% c("callr", "mirai")) {
      learner$model = marshal_model(learner$model, inplace = TRUE)
    }

    deadline_time_left = max(as.numeric(difftime(learner$deadline[["predict"]], Sys.time(), units = "secs")), 0)

    result = encapsulate(
      learner$encapsulation["predict"],
      .f = predict_wrapper,
      .args = list(task = task, learner = learner),
      .pkgs = learner$packages,
      .seed = NA_integer_,
      .timeout = min(learner$timeout["predict"], deadline_time_left),
      .compute = getOption("mlr3.mirai_encapsulation", "mlr3_encapsulation")
    )

    cond = cond_from_log(result$log)
    # Still log messages and warnings in the case of an error
    err = learner_will_err(cond, learner, stage = "predict")

    pdata = result$result
    # don't log an existing (uncaught) error, because it's signalled
    learner$state$log = append_log(
      learner$state$log,
      stage = "predict",
      class = result$log$class,
      condition = result$log$condition,
      log_error = !err
    )

    if (err) {
      stop(cond)
    }
    learner$state$predict_time = sum(learner$state$predict_time, result$elapsed)

    lg$debug(
      "Learner '%s' returned an object of class '%s'",
      learner$id,
      class(pdata)[1L],
      learner = learner$clone(),
      prediction_data = pdata,
      messages = result$log$msg
    )
  }

  fb = learner$fallback
  if (!is.null(fb)) {
    predict_fb = function(row_ids) {
      with_fallback(learner, function(fb) {
        as_prediction_data(fb$predict(task, row_ids), task, row_ids, check = TRUE, train_task = learner$state$train_task)
      })
    }

    if (is.null(pdata)) {
      lg$debug("Creating new Prediction using fallback '%s'", fb$id, learner = fb$clone())

      learner$state$log = append_log(
        learner$state$log,
        stage = "predict",
        class = "output",
        condition = list(simpleMessage("Using fallback learner for predictions"))
      )
      pdata = predict_fb(task$row_ids)
    } else {
      miss_ids = is_missing_prediction_data(pdata)

      lg$debug(
        "Imputing %i/%i predictions using fallback '%s'",
        length(miss_ids),
        length(pdata$row_ids),
        fb$id,
        learner = fb$clone()
      )

      if (length(miss_ids)) {
        learner$state$log = append_log(
          learner$state$log,
          stage = "predict",
          class = "output",
          condition = list(simpleMessage("Using fallback learner to impute predictions"))
        )

        pdata = c(pdata, predict_fb(miss_ids), keep_duplicates = FALSE)
      }
    }
  }

  return(pdata)
}


# predicts one chunk of row ids in a parallel prediction and returns the prediction data together with
# the log entries and the predict time recorded on the worker's copy of the learner
learner_predict_chunk = function(row_ids, learner, task) {
  n_log = nrow(learner$state$log) %??% 0L
  pdata = learner_predict(learner, task, row_ids)
  log = learner$state$log
  list(
    pdata = pdata,
    log = log[seq_len(nrow(log) - n_log) + n_log],
    predict_time = learner$state$predict_time
  )
}

workhorse = function(
  iteration,
  task,
  learner,
  resampling,
  param_values = NULL,
  lgr_index,
  store_models = FALSE,
  pb = NULL,
  mode = "train",
  is_sequential = TRUE,
  unmarshal = TRUE,
  callbacks = NULL
) {
  ctx = ContextResample$new(task, learner, resampling, iteration)

  call_back("on_resample_begin", callbacks, ctx)

  if (!is.null(pb)) {
    pb(sprintf("%s|%s|i:%i", task$id, learner$id, iteration))
  }
  # fmt: skip
  if (
    "internal_valid" %chin% learner$predict_sets &&
      is.null(task$internal_valid_task) &&
      is.null(get0("validate", learner))
  ) {
    error_config(
      # nolint next
      "Cannot set the predict_type field of learner '%s' to 'internal_valid' if there is no internal validation task configured",
      learner$id
    )
  }

  # restore settings on the workers
  if (!is_sequential) {
    # reduce data.table threads to 1
    setDTthreads(1, restore_after_fork = TRUE)

    # reduce blas threads to 1
    # RhpcBLASctl is licensed under AGPL and therefore should be in suggest #1023
    if (require_namespaces("RhpcBLASctl", quietly = TRUE)) {
      old_blas_threads = RhpcBLASctl::blas_get_num_procs()
      on.exit(RhpcBLASctl::blas_set_num_threads(old_blas_threads), add = TRUE)
      RhpcBLASctl::blas_set_num_threads(1)
    } else {
      # try the bare minimum to disable threading of the most popular blas implementations
      old_blas = Sys.getenv("OPENBLAS_NUM_THREADS")
      old_mkl = Sys.getenv("MKL_NUM_THREADS")
      Sys.setenv(OPENBLAS_NUM_THREADS = 1)
      Sys.setenv(MKL_NUM_THREADS = 1)

      on.exit(
        {
          Sys.setenv(OPENBLAS_NUM_THREADS = old_blas)
          Sys.setenv(MKL_NUM_THREADS = old_mkl)
        },
        add = TRUE
      )
    }

    # restore logger thresholds
    # skip inherited thresholds
    lgr_index = lgr_index[!lgr_index$threshold_inherited, ]
    mapply(
      function(name, threshold) {
        logger = lgr::get_logger(name)
        logger$set_threshold(threshold)
      },
      lgr_index$name,
      lgr_index$threshold
    )
  }

  lg$info(
    "%s learner '%s' on task '%s' (iter %i/%i)",
    if (mode == "train") "Applying" else "Hotstarting",
    learner$id,
    task$id,
    iteration,
    resampling$iters
  )

  sets = list(
    train = resampling$train_set(iteration),
    test = resampling$test_set(iteration)
  )

  # train model
  # use `learner` reference instead of `ctx$learner` to avoid going through the active binding
  # the binding is read-only for callbacks, so the learner is written to the private field
  ctx_private = get_private(ctx)
  ctx_private$.learner = learner = ctx$learner$clone()
  if (length(param_values)) {
    learner$param_set$values = list()
    learner$param_set$set_values(.values = param_values)
  }
  learner_hash = learner$hash

  validate = get0("validate", learner)

  test_set = if (identical(validate, "test")) sets$test

  call_back("on_resample_before_train", callbacks, ctx)

  train_result = learner_train(learner, task, sets[["train"]], test_set, mode = mode)
  ctx_private$.learner = learner = train_result$learner

  # process the model so it can be used for prediction (e.g. marshal for callr prediction), but also
  # keep a copy of the model in current form in case this is the format that we want to send back to the main process
  # and not the format that we need for prediction
  model_copy_or_null = process_model_before_predict(
    learner = learner,
    store_models = store_models,
    is_sequential = is_sequential,
    unmarshal = unmarshal
  )

  # predict for each set
  predict_sets = learner$predict_sets

  # creates the tasks and row_ids for all selected predict sets
  pred_data = prediction_tasks_and_sets(task, train_result, validate, sets, predict_sets)
  call_back("on_resample_before_predict", callbacks, ctx)

  pdatas = Map(
    function(set, row_ids, task) {
      lg$debug("Creating Prediction for predict set '%s'", set)

      learner_predict(learner, task, row_ids)
    },
    set = predict_sets,
    row_ids = pred_data$sets,
    task = pred_data$tasks
  )

  if (!length(predict_sets)) {
    learner$state$predict_time = 0L
  }
  ctx$pdatas = discard(pdatas, is.null)

  # callbacks must see the model in its usable (unmarshaled) form,
  # independent of the form required for prediction or for sending it back to the main process
  if (any(map_lgl(callbacks, function(callback) !is.null(callback$on_resample_end)))) {
    learner$model = unmarshal_model(learner$model, inplace = TRUE)
  }
  call_back("on_resample_end", callbacks, ctx)

  # set the model slot after prediction so it can be sent back to the main process
  process_model_after_predict(
    learner = learner,
    store_models = store_models,
    is_sequential = is_sequential,
    model_copy = model_copy_or_null,
    unmarshal = unmarshal
  )

  if (!store_models) {
    lg$debug("Erasing stored model for learner '%s'", learner$id)
    learner$state$model = NULL
    # the fallback model is of no use without the model, and its state holds a copy of the training task
    if (!is.null(learner$state$fallback_state)) {
      learner$state$fallback_state = set_class(
        remove_named(learner$state$fallback_state, c("model", "train_task", "data_prototype")),
        c("learner_state", "list")
      )
    }
  }

  learner_state = set_class(learner$state, c("learner_state", "list"))

  list(
    learner_state = learner_state,
    prediction = ctx$pdatas,
    param_values = learner$param_set$values,
    learner_hash = learner_hash,
    data_extra = ctx$data_extra
  )
}

# creates the tasks and row ids for the selected predict sets
prediction_tasks_and_sets = function(task, train_result, validate, sets, predict_sets) {
  predict_sets = predict_sets[predict_sets %in% mlr_reflections$predict_sets]
  tasks = list(train = task, test = task)
  if ("internal_valid" %nin% predict_sets) {
    return(list(tasks = tasks[predict_sets], sets = sets[predict_sets]))
  }

  if ("internal_valid" %chin% predict_sets) {
    if (is.numeric(validate) || identical(validate, "test")) {
      # in this scenario, the internal_valid_task was created during learner_train, which means that it used the
      # primary task. The selected ids are returned via the train result
      tasks$internal_valid = task
      sets$internal_valid = train_result$internal_valid_task_ids
    } else {
      # the predefined internal_valid_task was used
      tasks$internal_valid = task$internal_valid_task
      sets$internal_valid = task$internal_valid_task$row_ids
    }
  }

  list(tasks = tasks[predict_sets], sets = sets[predict_sets])
}

process_model_before_predict = function(learner, store_models, is_sequential, unmarshal) {
  # there are three states of the model that have to be considered to minimize how often we marshal a model:
  # 1. the current form: is it marshaled or not?
  # 2. the form for prediction: do we need to marshal it?
  # 3. the final form that is returned: does it have to be marshaled?
  #
  # and also, do we even need to send it back at all?

  currently_marshaled = is_marshaled_model(learner$model)
  predict_needs_marshaling = learner$encapsulation[["predict"]] %in% c("callr", "mirai")
  final_needs_marshaling = !is_sequential || !unmarshal

  # the only scenario in which we keep a copy is when we now have the model in the correct form but need to transform
  # it for prediction
  keep_copy = store_models &
    (currently_marshaled == final_needs_marshaling) &&
    (currently_marshaled != predict_needs_marshaling)

  if (!keep_copy) {
    # here we either
    # * don't return the model at all --> no copy
    # * the predict form is equal to the final form --> no copy
    # * we do store models but the current form is not the final form --> no copy
    if (predict_needs_marshaling) {
      learner$model = marshal_model(learner$model, inplace = TRUE)
    } else {
      learner$model = unmarshal_model(learner$model, inplace = TRUE)
    }
    return(NULL)
  }

  # here, we do store models, the current form is the final form and the current form is not the predict form
  # in order to avoid a marshaling cycle, we therefore keep a copy of the current model and then continue to
  # process the model for prediction

  # note that even though learner_predict takes care of the marshaling itself, it does do it in-place
  # Because we here have a copy of the model, we transform it NOT in-place. This is important because otherwise
  # we will mess up our copy

  model_copy = learner$model
  if (predict_needs_marshaling) {
    learner$model = marshal_model(learner$model, inplace = FALSE)
  } else {
    learner$model = unmarshal_model(learner$model, inplace = FALSE)
  }
  model_copy
}

process_model_after_predict = function(learner, store_models, is_sequential, unmarshal, model_copy) {
  if (store_models && !is.null(model_copy)) {
    # we created a copy of the model to avoid additional marshaling cycles
    learner$model = model_copy
  } else if (store_models && !is_sequential || !unmarshal) {
    # no copy was created, here we make sure that we return the model the way the user wants it
    learner$model = marshal_model(learner$model, inplace = TRUE)
  }
}

append_log = function(log = NULL, stage = NA_character_, class = NA_character_, condition = NULL, log_error = TRUE) {
  if (is.null(log)) {
    log = data.table(
      stage = factor(levels = c("train", "predict")),
      class = factor(levels = c("output", "warning", "error"), ordered = TRUE),
      condition = list()
    )
  }

  if (length(condition)) {
    log = rbindlist(list(log, data.table(stage = stage, class = class, condition = condition)), use.names = TRUE)

    # log messages with lgr / print to console
    pwalk(list(stage, class, condition), function(s, cls, cond) {
      m = conditionMessage(cond)
      if (cls == "error" && log_error) {
        lg$error("%s: %s", s, m)
      }
      if (cls == "warning") lg$warn("%s: %s", s, m)
    })
  }

  log
}

create_internal_valid_task = function(validate, task, test_row_ids, prev_valid, learner) {
  if (is.null(validate)) {
    task$internal_valid_task = NULL
    return(task)
  }

  # Otherwise, predict_set = "internal_valid" is ambiguous
  if (!is.null(prev_valid) && (is.numeric(validate) || identical(validate, "test"))) {
    error_config(
      "Parameter 'validate' of Learner '%s' cannot be set to 'test' or a ratio when internal_valid_task is present",
      learner$id
    )
  }

  if (is.character(validate)) {
    if (validate == "predefined") {
      if (is.null(task$internal_valid_task)) {
        error_config(paste0(
          "Parameter 'validate' is set to 'predefined' but no internal validation task is present. ",
          "This commonly happens in GraphLearners and can be avoided by configuring the validation data for the ",
          "GraphLearner via `set_validate(glrn, validate = values)`. ",
          "See https://mlr3book.mlr-org.com/chapters/chapter15/predsets_valid_inttune.html for more information."
        ))
      }
      if (!identical(task$target_names, task$internal_valid_task$target_names)) {
        error_config(
          # nolint next
          "Internal validation task '%s' has different target names than primary task '%s', did you modify the task after creating the internal validation task?",
          task$internal_valid_task$id,
          task$id
        )
      }
      if (!test_permutation(task$feature_names, task$internal_valid_task$feature_names)) {
        error_config(
          # nolint next
          "Internal validation task '%s' has different features than primary task '%s', did you modify the task after creating the internal validation task?",
          task$internal_valid_task$id,
          task$id
        )
      }
      return(task)
    } else {
      # validate is "test"
      if (is.null(test_row_ids)) {
        error_config("Parameter 'validate' cannot be set to 'test' when calling train manually.")
      }
      # at this point, the train rows are already set to the train set, i.e. we don't have to remove the test ids
      # from the primary task (this would cause bugs for resamplings with overlapping train and test set)
      valid_task = task$clone(deep = TRUE)
      valid_task$row_roles$use = test_row_ids
      task$internal_valid_task = valid_task
      return(task)
    }
  }

  # validate is numeric
  task$internal_valid_task = partition(task, ratio = 1 - validate)$test
  task
}

learner_will_err = function(cond, learner, stage) {
  when = get_private(learner)$.when
  if (is.null(cond)) {
    return(FALSE)
  }
  if (is.null(when)) {
    return(inherits(cond, "Mlr3ErrorConfig"))
  }
  !when(cond = cond, stage = stage)
}

cond_from_log = function(log) {
  x = log[class == "error", "condition"][[1L]]
  if (length(x)) {
    x[[1L]]
  } else {
    NULL
  }
}
