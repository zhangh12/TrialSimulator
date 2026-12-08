# Triggering Condition by Calendar Time

Define a condition to trigger trial milestone by calendar time. The
milestone will be triggered when a trial has been running for at least
the specified duration since the first patient is enrolled. It can be
used combined with conditions specified by
[enrollment](https://zhangh12.github.io/TrialSimulator/reference/enrollment.md)
and
[eventNumber](https://zhangh12.github.io/TrialSimulator/reference/eventNumber.md).

Refer to the
[vignette](https://zhangh12.github.io/TrialSimulator/articles/conditionSystem.html)
to learn how to define milestones when performing simulation using
`TrialSimulator`.

## Usage

``` r
calendarTime(time)
```

## Arguments

- time:

  numeric. Calendar time to trigger a milestone of a trial.

## Value

an object of class \`Condition\`

## Examples

``` r
milestone(name = 'end of trial', when = calendarTime(time = 12))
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
#>     name: end of trial
#>     original_action: function (trial, ...) 
#>     original_action_args: list
#>     original_trigger_condition: CalendarTimeCondition, Condition, R6
#>     probe_trigger_time: function (trial) 
#>     probing: FALSE
#>     reset: function () 
#>     set_action_function: function (action, action_args = list()) 
#>     set_trigger_condition: function (trigger_condition) 
#>     silent: FALSE
#>     trigger_condition: CalendarTimeCondition, Condition, R6
#>     trigger_milestone: function (trial, data_lock_time = NULL) 
#>     triggered: FALSE
#>     type: end of trial
#>     validate_action: function (action, dots, name) 
```
