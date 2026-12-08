# Triggering Condition Based on Another Trial

Define a condition to trigger a milestone of a trial based on another
trial, when trials are run together by
[`sync()`](https://zhangh12.github.io/TrialSimulator/reference/sync.md),
i.e.,
`sync(controller(trial1, listener1), controller(trial2, listener2))`. It
lets a trial react to another one, e.g., a trial that starts when the
interim analysis of another trial is done, or a trial whose accrual
slows down once a competing trial starts enrolling.

Trials run by
[`sync()`](https://zhangh12.github.io/TrialSimulator/reference/sync.md)
share the same calendar time, so the milestone is triggered at the time
when the condition is met in the other trial.

The milestone and a milestone of the other trial can be due at the same
time. If `when` is the name of that milestone, that milestone is always
triggered first. If `when` is a condition, it does not tell which
milestone of the other trial the milestone depends on, even when the
condition is the same as the triggering condition of that milestone; the
trial given first to
[`sync()`](https://zhangh12.github.io/TrialSimulator/reference/sync.md)
then goes first. Therefore, use the name of a milestone if the milestone
needs results of the other trial at that time.

Like other conditions, it can be combined using `&` and `|`, with
[`calendarTime()`](https://zhangh12.github.io/TrialSimulator/reference/calendarTime.md),
[`enrollment()`](https://zhangh12.github.io/TrialSimulator/reference/enrollment.md),
[`eventNumber()`](https://zhangh12.github.io/TrialSimulator/reference/eventNumber.md),
or `at()` of the same or another trial, and be used in
[`update_milestone()`](https://zhangh12.github.io/TrialSimulator/reference/update_milestone.md).
A condition given to `when` is evaluated on the other trial, while a
condition combined with `at()` is evaluated on the trial that the
milestone belongs to. See examples below.

If the other trial is stopped by
[`stop_trial()`](https://zhangh12.github.io/TrialSimulator/reference/stop_trial.md),
nothing happens in it afterwards: a condition that is not met by then
will never be met, and a milestone waiting for it can never be
triggered. The same holds for a milestone waiting for a milestone that
is cancelled by
[`cancel_milestone()`](https://zhangh12.github.io/TrialSimulator/reference/cancel_milestone.md).
The trial should respond when that happens, otherwise the simulation
stops with an error. To respond, add a milestone triggered by `at()` at
the milestone where the other trial is stopped, and in its action
function, give the waiting milestone a new condition by
[`update_milestone()`](https://zhangh12.github.io/TrialSimulator/reference/update_milestone.md),
cancel it by
[`cancel_milestone()`](https://zhangh12.github.io/TrialSimulator/reference/cancel_milestone.md),
or stop the trial by
[`stop_trial()`](https://zhangh12.github.io/TrialSimulator/reference/stop_trial.md).
See the last example below. No response is needed for a milestone that
can still be triggered, e.g., one with a condition
`at(trial = 'T1', when = 'final') | calendarTime(time = 36)`.

In the action function of such a milestone, results of the other trial
are read by `trial$get_custom_data(name, from = )`, if the other trial
saved them by `trial$save_custom_data()`. Give `when` as the name of the
milestone of the other trial that saves them, so that its action
function is executed first. With a condition, they may not be saved yet,
which raises an error, or, if they are saved under the same name at more
than one milestone, a value saved at an earlier milestone may be read
without error.

## Usage

``` r
at(trial, when)
```

## Arguments

- trial:

  character. Name of another trial in
  [`sync()`](https://zhangh12.github.io/TrialSimulator/reference/sync.md),
  i.e., `name` in
  [`trial()`](https://zhangh12.github.io/TrialSimulator/reference/trial.md).

- when:

  either of

  - a condition returned by
    [`calendarTime()`](https://zhangh12.github.io/TrialSimulator/reference/calendarTime.md),
    [`enrollment()`](https://zhangh12.github.io/TrialSimulator/reference/enrollment.md),
    [`eventNumber()`](https://zhangh12.github.io/TrialSimulator/reference/eventNumber.md)
    or their combination. It is evaluated on data of `trial`, e.g.,
    names of endpoints and arms are those of `trial`.

  - character. Name of a milestone of `trial`. The condition is met when
    that milestone is triggered. The action function of that milestone
    is executed first, so its results are available.

## Value

an object of class `Condition`

## Examples

``` r
## when the milestone <interim> of trial <T1> is triggered
at(trial = 'T1', when = 'interim')
#> Milestone <interim> of trial <T1> is triggered

## when 300 patients are enrolled in trial <T1>
at(trial = 'T1', when = enrollment(n = 300))
#> In trial <T1>: Number of randomized patients >=  300

## whichever comes first: 100 events in trial <T1>, or month 24
at(trial = 'T1', when = eventNumber(endpoint = 'os', n = 100)) |
  calendarTime(time = 24)
#> Combined Condition (or):
#> In trial <T1>: Number of events (os) >= 100 in all arms in a trial. 
#> Calendar time >=  24 

## A condition combined with at() is evaluated on the trial that the
## milestone belongs to: when the milestone <interim> of trial <T1> is
## triggered and 100 patients are enrolled in this trial
at(trial = 'T1', when = 'interim') & enrollment(n = 100)
#> Combined Condition (and):
#> Milestone <interim> of trial <T1> is triggered
#> Number of randomized patients >=  100

## A condition inside at() is evaluated on trial <T1>: when 300 patients
## are enrolled and 100 events are observed, both in trial <T1>
at(trial = 'T1',
   when = enrollment(n = 300) & eventNumber(endpoint = 'os', n = 100))
#> In trial <T1>: Combined Condition (and):
#> Number of randomized patients >=  300
#> Number of events (os) >= 100 in all arms in a trial. 

## at() of more than one trial. Use parentheses when & and | are mixed:
## when the milestone <final> of trial <T1> or of trial <T3> is
## triggered, but not before month 12
(at(trial = 'T1', when = 'final') | at(trial = 'T3', when = 'final')) &
  calendarTime(time = 12)
#> Combined Condition (and):
#> Combined Condition (or):
#>     Milestone <final> of trial <T1> is triggered
#>     Milestone <final> of trial <T3> is triggered
#> Calendar time >=  12 

## at() in update_milestone(): an action function that changes the
## condition of the milestone <final> of this trial, so that it is
## triggered when the milestone <final> of trial <T1> is triggered, or at
## month 36, whichever comes first
wait_for_t1 <- function(trial){
  update_milestone(
    trial, name = 'final',
    when = at(trial = 'T1', when = 'final') | calendarTime(time = 36)
  )
}

## Trial <T1> can be stopped at its milestone <interim>, after which its
## milestone <final> is not triggered. A trial with a milestone waiting
## for <final> responds to it at <interim>, based on the decision that
## <T1> saved by trial$save_custom_data() at <interim>
respond <- function(trial){
  decision <- trial$get_custom_data(name = 'decision', from = 'T1')

  ## T1 is stopped for futility: stop this trial as well
  if(decision == 'futility'){
    stop_trial(trial)
  }

  ## T1 is stopped for efficacy: go on without the adaptation
  if(decision == 'efficacy'){
    cancel_milestone(trial, name = 'adapt')
  }
}

milestone(name = 'respond',
          when = at(trial = 'T1', when = 'interim'),
          action = respond)
#> <Milestones>
#>   Public:
#>     clone: function (deep = FALSE) 
#>     initialize: function (name, type = name, trigger_condition, action = doNothing, 
#>   Private:
#>     action: function (trial) 
#>     action_args: list
#>     cancel: function (at) 
#>     cancelled_at: NULL
#>     execute_action: function (trial) 
#>     get_action: function () 
#>     get_cancelled_at: function () 
#>     get_condition: function () 
#>     get_name: function () 
#>     get_trigger_condition: function () 
#>     get_trigger_status: function () 
#>     get_type: function () 
#>     get_vain_waits: function (trial) 
#>     is_cancelled: function () 
#>     is_pending: function () 
#>     is_waiting: function (trial) 
#>     mute: function (silent) 
#>     name: respond
#>     original_action: function (trial) 
#>     original_action_args: list
#>     original_trigger_condition: AtCondition, Condition, R6
#>     probe_trigger_time: function (trial) 
#>     probing: FALSE
#>     reset: function () 
#>     set_action_function: function (action, action_args = list()) 
#>     set_trigger_condition: function (trigger_condition) 
#>     silent: FALSE
#>     trigger_condition: AtCondition, Condition, R6
#>     trigger_milestone: function (trial, data_lock_time = NULL) 
#>     triggered: FALSE
#>     type: respond
#>     validate_action: function (action, dots, name) 
milestone(name = 'adapt',
          when = at(trial = 'T1', when = 'final'))
#> <Milestones>
#>   Public:
#>     clone: function (deep = FALSE) 
#>     initialize: function (name, type = name, trigger_condition, action = doNothing, 
#>   Private:
#>     action: function (trial, ...) 
#>     action_args: list
#>     cancel: function (at) 
#>     cancelled_at: NULL
#>     execute_action: function (trial) 
#>     get_action: function () 
#>     get_cancelled_at: function () 
#>     get_condition: function () 
#>     get_name: function () 
#>     get_trigger_condition: function () 
#>     get_trigger_status: function () 
#>     get_type: function () 
#>     get_vain_waits: function (trial) 
#>     is_cancelled: function () 
#>     is_pending: function () 
#>     is_waiting: function (trial) 
#>     mute: function (silent) 
#>     name: adapt
#>     original_action: function (trial, ...) 
#>     original_action_args: list
#>     original_trigger_condition: AtCondition, Condition, R6
#>     probe_trigger_time: function (trial) 
#>     probing: FALSE
#>     reset: function () 
#>     set_action_function: function (action, action_args = list()) 
#>     set_trigger_condition: function (trigger_condition) 
#>     silent: FALSE
#>     trigger_condition: AtCondition, Condition, R6
#>     trigger_milestone: function (trial, data_lock_time = NULL) 
#>     triggered: FALSE
#>     type: adapt
#>     validate_action: function (action, dots, name) 
```
