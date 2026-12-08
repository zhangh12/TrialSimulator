# Cancelling Not-Yet-Triggered Milestones of a Trial

cancel milestone(s) that are not triggered yet, e.g., an analysis that
is no longer needed after a decision made at an earlier milestone. A
cancelled milestone is not triggered in the current simulation
replicate: its action function is not executed. Other milestones are not
affected. To cancel all milestones that are not triggered yet, use
[`stop_trial()`](https://zhangh12.github.io/TrialSimulator/reference/stop_trial.md)
instead.

The cancellation is not applied immediately: it is queued and takes
effect right after the current action function returns, before the next
milestone is evaluated. A cancelled milestone cannot be updated by
[`update_milestone()`](https://zhangh12.github.io/TrialSimulator/reference/update_milestone.md)
afterwards. Between simulation replicates the milestone is restored, so
every replicate starts from the original design.

Simulation output of a replicate is affected in the same way as by
[`stop_trial()`](https://zhangh12.github.io/TrialSimulator/reference/stop_trial.md).

- Time of a cancelled milestone is saved as `Inf` in column
  `milestone_time_<...>`.

- Columns saved by `trial$save()` in its action function are `NA`, or
  absent from the output if none of the replicates executes the action
  function.

When trials are run together by
[`sync()`](https://zhangh12.github.io/TrialSimulator/reference/sync.md),
a milestone of another trial that waits for a cancelled milestone
through
[`at()`](https://zhangh12.github.io/TrialSimulator/reference/at.md) can
never be triggered, which is an error unless that trial responds to it.
`cancel_milestone()` is also one of the ways to respond. See
[`?at`](https://zhangh12.github.io/TrialSimulator/reference/at.md).

Note that this function should only be called within action functions of
milestones. Calling it before any milestone has been triggered is an
error.

This is a user-friendly wrapper of the member function of trial, i.e.,
`Trials$cancel_milestone()`. Users who are not familiar with the concept
of classes may consider using this wrapper directly.

## Usage

``` r
cancel_milestone(trial, name)
```

## Arguments

- trial:

  a trial object returned by
  [`trial()`](https://zhangh12.github.io/TrialSimulator/reference/trial.md).

- name:

  character. Name(s) of milestone(s) to be cancelled. They must be
  registered with the listener and not yet triggered. A name given more
  than once is an error.

## Value

no return value, called for its side effect of updating `trial`.

## Examples

``` r
## skip the second interim analysis if the first one is promising
interim1_action <- function(trial){
  locked_data <- trial$get_locked_data(milestone_name = 'interim1')
  fit <- fitLogrank(Surv(os, os_event) ~ arm, placebo = 'pbo',
                    data = locked_data, alternative = 'less')
  if(fit$z < -2){
    cancel_milestone(trial, name = 'interim2')
  }
}
```
