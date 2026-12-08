# Resizing a Trial

change the maximum sample size of a trial. This function is used to
update the sample size adaptively, e.g., after sample size reassessment,
or to stop enrollment while enrolled patients are still followed. Note
that this function should be called within action functions.

The sample size can be increased, or decreased to no less than the
number of patients enrolled by the current milestone. Setting it to that
number, e.g., `nrow(trial$get_locked_data(milestone_name))`, stops
enrollment.

Added patients are enrolled after the current milestone, at the accrual
rate planned for that time. To use another rate, call
[`update_accrual_rate()`](https://zhangh12.github.io/TrialSimulator/reference/update_accrual_rate.md)
in the same action function; the order of the two calls does not affect
enrollment times.

This is a user-friendly wrapper of the member function of trial, i.e.,
`Trials$resize()`, which is used in vignettes. Users who are not
familiar with the concept of classes may consider using this wrapper
directly.

## Usage

``` r
resize(trial, n_patients)
```

## Arguments

- trial:

  a trial object returned by
  [`trial()`](https://zhangh12.github.io/TrialSimulator/reference/trial.md).

- n_patients:

  integer. Number of maximum sample size of a trial.

## Value

no return value, called for its side effect of updating `trial`.
