# Convert to an Unsupervised Task

Convert object to a
[TaskUnsupervised](https://mlr3.mlr-org.com/dev/reference/TaskUnsupervised.md)
or a list of
[TaskUnsupervised](https://mlr3.mlr-org.com/dev/reference/TaskUnsupervised.md).
A
[TaskUnsupervised](https://mlr3.mlr-org.com/dev/reference/TaskUnsupervised.md)
is returned as-is, possibly cloned. Other tasks are converted with
[`convert_task()`](https://mlr3.mlr-org.com/dev/reference/convert_task.md),
by default the target becomes a feature.

## Usage

``` r
as_task_unsupervised(x, ...)

# S3 method for class 'TaskUnsupervised'
as_task_unsupervised(x, clone = FALSE, ...)

# S3 method for class 'Task'
as_task_unsupervised(x, drop_original_target = FALSE, drop_levels = TRUE, ...)

# S3 method for class 'data.frame'
as_task_unsupervised(
  x,
  id = deparse1(substitute(x)),
  label = NA_character_,
  ...
)

# S3 method for class 'DataBackend'
as_task_unsupervised(
  x,
  id = deparse1(substitute(x)),
  label = NA_character_,
  ...
)

as_tasks_unsupervised(x, ...)

# S3 method for class 'list'
as_tasks_unsupervised(x, clone = FALSE, ...)

# S3 method for class 'Task'
as_tasks_unsupervised(x, ...)
```

## Arguments

- x:

  (any)  
  Object to convert.

- ...:

  (any)  
  Additional arguments.

- clone:

  (`logical(1)`)  
  If `TRUE`, ensures that the returned object is not the same as the
  input `x`.

- drop_original_target:

  (`logical(1)`)  
  If `FALSE` (default), the original target is added as a feature.
  Otherwise the original target is dropped.

- drop_levels:

  (`logical(1)`)  
  If `TRUE` (default), unused levels of the new target variable are
  dropped. The levels of all other columns are taken from `intask`.

- id:

  (`character(1)`)  
  Id for the new task. Defaults to the (deparsed and substituted) name
  of the data argument.

- label:

  (`character(1)`)  
  Label for the new instance.
