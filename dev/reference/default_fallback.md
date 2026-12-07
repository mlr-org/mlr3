# Create a Fallback Learner

Create a fallback learner for a given learner. The function searches for
a suitable fallback learner based on the task type. Additional checks
are performed to ensure that the fallback learner supports the predict
type.

Learners that inherit directly from
[Learner](https://mlr3.mlr-org.com/dev/reference/Learner.md), e.g.,
`GraphLearner` of
[mlr3pipelines](https://CRAN.R-project.org/package=mlr3pipelines) or
`AutoTuner` of
[mlr3tuning](https://CRAN.R-project.org/package=mlr3tuning), use the
method of the learner class that is registered for their task type in
[`mlr_reflections$task_types`](https://mlr3.mlr-org.com/dev/reference/mlr_reflections.md).
An error is raised if no fallback learner is available for the task type
of the learner.

## Usage

``` r
default_fallback(learner, ...)

# S3 method for class 'Learner'
default_fallback(learner, ...)

# S3 method for class 'LearnerClassif'
default_fallback(learner, ...)

# S3 method for class 'LearnerRegr'
default_fallback(learner, ...)
```

## Arguments

- learner:

  [Learner](https://mlr3.mlr-org.com/dev/reference/Learner.md)  
  The learner for which a fallback learner should be created.

- ...:

  `any`  
  Passed on to the method of the learner class registered for the task
  type of the learner. Ignored by the methods of mlr3.

## Value

[Learner](https://mlr3.mlr-org.com/dev/reference/Learner.md)
