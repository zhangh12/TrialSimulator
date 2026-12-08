# Condition System for Triggering Milestones in a Trial

In clinical trial simulations, it is often necessary to specify when
certain actions should be taken. For example, a trial may require
interim data reviews when a predefined number of surrogate endpoint
events occur to support dose selection. More complex triggers can be
defined based on event numbers of one or multiple endpoints, calendar
time, the number of enrolled patients, or a combination of multiple
conditions. These triggers may govern critical analyses such as futility
assessments, sample size re-assessment, interim analyses, and final
evaluations, at various trial milestones.

To facilitate this process, `TrialSimulator` provides an intuitive
condition-based system for defining milestone triggers. It supports
logical operations (`&` for AND and `|` for OR), allowing users to
specify complex conditions seamlessly. The simulator is then
automatically determines the appropriate time points and executes
user-defined actions accordingly.

Currently, `TrialSimulator` provides three key functions to define the
earliest possible time for triggering a milestone:

- `calendarTime(time)`: Specifies a minimum trial duration before a
  milestone can occur.

- `enrollment(n, ..., arms, min_treatment_duration)`: Specifies a
  minimum number of patients that must be enrolled before a milestone
  can occur.

- `eventNumber(endpoint, n, ..., arms)`: Specifies a minimum number of
  observed events for a given endpoint before triggering a milestone
  This condition can apply to specific arms or the entire trial.

A fourth function, `at(trial, when)`, triggers a milestone of a trial
based on another trial when more than one trial is simulated together.
See the vignette [Simulating More Than One
Trial](https://zhangh12.github.io/TrialSimulator/articles/multipleTrials.html).

The following sections illustrate various ways to define milestone
triggers using these functions, which could be passed to the argument
`when` of
[`milestone()`](https://zhangh12.github.io/TrialSimulator/reference/milestone.md).

#### A trial has been running for 6 months

``` r

## Note: the unit of time depends on the context of a trial
##       It is users responsibility to align it with trial's parameters
calendarTime(time = 6)
#> Calendar time >=  6
```

#### At least 520 patients have been enrolled

``` r

enrollment(n = 520)
#> Number of randomized patients >=  520
```

#### At least 400 patients have been enrolled, and each has received a minimum of 3 weeks of treatment

``` r

enrollment(n = 400, min_treatment_duration = 3)
#> Number of randomized patients >=  400 and all enrolled patients have been treated for < 3 > (unit time)
```

#### At least 340 PFS events are observed

``` r

## condition is based on number of event in the placebo arm
## Note: 'pfs' is the name of the endpoint, i.e., endpoints(name = 'pfs', ...)
## Note: 'pbo' is the name of the placebo arm, i.e., arm(name = 'pbo', ...)
eventNumber(endpoint = 'pfs', n = 340, arms = 'pbo')
#> Number of events (pfs) >= 340 in arms <pbo>.

## condition can be based on number of event in specific arms
eventNumber(endpoint = 'pfs', n = 340, arms = c('pbo', 'trt'))
#> Number of events (pfs) >= 340 in arms <pbo, trt>.

## condition can be based on number of event in the trial
## Note: for example, a trial of more than two arms. 
##       Here the number of PFS events are counted on all arms in trial
eventNumber(endpoint = 'pfs', n = 340)
#> Number of events (pfs) >= 340 in all arms in a trial.
```

#### Other examples

``` r

## observe at least 200 OS events on at least 500 enrolled patients, or
## the trial has been running for at least 12 months
(enrollment(n = 500) & eventNumber(endpoint = 'os', n = 200)) | 
  calendarTime(time = 12)
#> Combined Condition (or):
#> Combined Condition (and):
#>     Number of randomized patients >=  500
#>     Number of events (os) >= 200 in all arms in a trial. 
#> Calendar time >=  12

## observe 320 OS or 480 PFS event when the trial has been running for 6 months
calendarTime(time = 6) & 
  (eventNumber('os', n = 320) | eventNumber('pfs', n = 480))
#> Combined Condition (and):
#> Calendar time >=  6 
#> Combined Condition (or):
#>     Number of events (os) >= 320 in all arms in a trial. 
#>     Number of events (pfs) >= 480 in all arms in a trial.
```

## Combining conditions

Conditions are combined with `&` and `|`. The result is a condition as
well, so it can be combined further.

- `A | B` is met when either of the two conditions is met, i.e., at the
  earlier of the two times.
- `A & B` is met when both conditions are met, i.e., at the later of the
  two times.
- If `&` and `|` are mixed without parentheses, `&` is applied first, as
  in R: `A | B & C` is the same as `A | (B & C)`. Parentheses make the
  order explicit, and are recommended.

For example, suppose that in a simulated trial, condition `A` is met at
month 10, `B` at month 18, and `C` at month 12.

| Condition | Met at month | Why |
|:---|:---|:---|
| `A | B` | 10 | the earlier of 10 and 18 |
| `A & B` | 18 | the later of 10 and 18 |
| `A | B & C` | 10 | `B & C` is met at month 18; the earlier of 10 and 18 |
| `(A | B) & C` | 12 | `A | B` is met at month 10; the later of 10 and 12 |

A combined condition can be used wherever a condition is expected: in
`when` of
[`milestone()`](https://zhangh12.github.io/TrialSimulator/reference/milestone.md),
and in `when` of
[`update_milestone()`](https://zhangh12.github.io/TrialSimulator/reference/update_milestone.md),
which changes the condition of a milestone that is not triggered yet
within an action function.

Conditions created by
[`at()`](https://zhangh12.github.io/TrialSimulator/reference/at.md) are
combined in the same way. See the vignette [Simulating More Than One
Trial](https://zhangh12.github.io/TrialSimulator/articles/multipleTrials.html)
for examples.

## Order of milestones

Milestones are triggered in the order of time, whatever the order in
which they are registered with `listener$add_milestones()`. The order is
determined as the trial goes, so it can differ between simulation
replicates, e.g., a milestone at a fixed calendar time can come before
or after an event-driven interim analysis. Milestones triggered at the
same time are executed in the order of registration.
