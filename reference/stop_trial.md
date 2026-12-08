# Stopping a Trial

stop a trial at the current milestone, e.g., for futility or efficacy
under a binding rule, or for safety. Milestones that are not yet
triggered will not be triggered in the current simulation replicate.

The rest of the action function calling `stop_trial()` is still
executed. Use [`return()`](https://rdrr.io/r/base/function.html) to
leave it right away if needed.

Simulation output of a stopped replicate is affected as follows.

- Time of every milestone that is not triggered is saved as `Inf` in
  column `milestone_time_<...>`.

- Columns saved by `trial$save()` in action functions that are not
  executed are `NA`. Take this into account when summarizing the output,
  e.g., a rejection rate computed with `na.rm = TRUE` is conditional on
  the trial not being stopped. Saving the decision in the action
  function that stops the trial makes the summary straightforward.

- A column is absent from the output if none of the replicates executes
  the action function that saves it.

Do not call `stop_trial()` for a non-binding rule, under which later
analyses are still carried out. Save the decision with `trial$save()`
instead and let the trial continue, so that operating characteristics
with and without the rule can be computed from the same simulation.

When trials are run together by
[`sync()`](https://zhangh12.github.io/TrialSimulator/reference/sync.md),
only `trial` is stopped. A milestone of another trial that waits for it
through
[`at()`](https://zhangh12.github.io/TrialSimulator/reference/at.md) can
then never be triggered, which is an error unless that trial responds to
it. See
[`?at`](https://zhangh12.github.io/TrialSimulator/reference/at.md).

To stop enrollment only, while enrolled patients are still followed and
later milestones are triggered, use
[`resize()`](https://zhangh12.github.io/TrialSimulator/reference/resize.md).

Note that this function should only be called within action functions of
milestones. Calling it before any milestone has been triggered is an
error.

This is a user-friendly wrapper of the member function of trial, i.e.,
`Trials$stop_trial()`. Users who are not familiar with the concept of
classes may consider using this wrapper directly.

## Usage

``` r
stop_trial(trial)
```

## Arguments

- trial:

  a trial object returned by
  [`trial()`](https://zhangh12.github.io/TrialSimulator/reference/trial.md).

## Value

no return value, called for its side effect of stopping `trial`.

## Examples

``` r
## stop for futility at the interim, otherwise test at the final
interim_action <- function(trial){
  locked_data <- trial$get_locked_data('interim')
  fit <- fitLogrank(Surv(os, os_event) ~ arm, placebo = 'pbo',
                    data = locked_data, alternative = 'less')
  futile <- fit$z > 0
  trial$save(value = futile, name = 'futile')
  if(futile){
    stop_trial(trial)
  }
}

## leave the action function right after stopping the trial: return()
## skips the rest of it, e.g., the sample size reassessment below
interim_action <- function(trial){
  locked_data <- trial$get_locked_data('interim')
  fit <- fitLogrank(Surv(os, os_event) ~ arm, placebo = 'pbo',
                    data = locked_data, alternative = 'less')

  if(fit$z > 0){
    trial$save(value = 'futility', name = 'decision')
    stop_trial(trial)
    return()
  }

  ## not executed if the trial is stopped
  trial$save(value = 'continue', name = 'decision')
  resize(trial, n_patients = 400)
}
```
