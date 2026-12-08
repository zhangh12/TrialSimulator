# Simulating More Than One Trial

Trials of a development program are often not independent of each other.
A later trial may start only if an earlier one looks promising, and
trials running at the same time may compete for the same patients, so
that accrual of one trial slows down when another one opens.
`TrialSimulator` can run more than one trial in the same simulation, and
lets a trial react to what happens in another one.

This vignette goes through the few rules to know, then gives an example.

## Rules

**Each trial has its own controller, and
[`sync()`](https://zhangh12.github.io/TrialSimulator/reference/sync.md)
runs them together.** Each trial is defined as usual, with a listener
and a controller of its own.

``` r

controller1 <- controller(trial1, listener1)
controller2 <- controller(trial2, listener2)
sync(controller1, controller2)$run(n = 1000)
```

Trials should have different names, i.e., `name` in
[`trial()`](https://zhangh12.github.io/TrialSimulator/reference/trial.md),
as they are referred to by name. A trial that does not depend on another
one can still be run alone by `controller$run()`.

**One calendar time.** Time 0 is the same for all trials. A trial that
starts later is a trial with an accrual rate of 0 at the beginning. If
its starting time is not known in advance, the rate is updated by
[`update_accrual_rate()`](https://zhangh12.github.io/TrialSimulator/reference/update_accrual_rate.md)
in the action function of a milestone, as in the example below.

**Milestones of all trials are triggered in the order of time.** The
order is determined as the trials go, and can differ between replicates.
If milestones of two trials are triggered at the same time, the trial
given first to
[`sync()`](https://zhangh12.github.io/TrialSimulator/reference/sync.md)
goes first.

**Outputs stay in the controllers.** `get_output()` of each controller
returns the output of its trial, as when it is run alone. Row `i` of
every controller’s output comes from the same replicate.

**A trial reacts to another one through
[`at()`](https://zhangh12.github.io/TrialSimulator/reference/at.md).**
[`at()`](https://zhangh12.github.io/TrialSimulator/reference/at.md) is a
triggering condition, like
[`calendarTime()`](https://zhangh12.github.io/TrialSimulator/reference/calendarTime.md),
[`enrollment()`](https://zhangh12.github.io/TrialSimulator/reference/enrollment.md)
and
[`eventNumber()`](https://zhangh12.github.io/TrialSimulator/reference/eventNumber.md),
and can be combined with them using `&` and `|`. It is given to `when`
in
[`milestone()`](https://zhangh12.github.io/TrialSimulator/reference/milestone.md)
of the trial that reacts, and names the trial it reacts to. The
conditions below are for milestones of a second trial `T2` that reacts
to trial `T1`. They come in two forms.

``` r

## for a milestone of trial <T2>:
## when milestone <interim> of trial <T1> is triggered
at(trial = 'T1', when = 'interim')

## for a milestone of trial <T2>:
## when a condition is met in trial <T1>,
## here the endpoint <os> is the one of trial <T1>
at(trial = 'T1', when = enrollment(n = 300))
at(trial = 'T1', when = eventNumber(endpoint = 'os', n = 100))
```

With the first form, the action function of the milestone of trial `T1`
is executed first, so that its results are available to trial `T2`.

**[`at()`](https://zhangh12.github.io/TrialSimulator/reference/at.md)
can be combined with other conditions.** Using `&` and `|`,
[`at()`](https://zhangh12.github.io/TrialSimulator/reference/at.md) is
combined with another
[`at()`](https://zhangh12.github.io/TrialSimulator/reference/at.md), of
the same trial or of another one, and with
[`calendarTime()`](https://zhangh12.github.io/TrialSimulator/reference/calendarTime.md),
[`enrollment()`](https://zhangh12.github.io/TrialSimulator/reference/enrollment.md)
and
[`eventNumber()`](https://zhangh12.github.io/TrialSimulator/reference/eventNumber.md).
A condition combined by `|` is met at the earlier of the two times, and
one combined by `&` at the later of the two; see the vignette [Condition
System for Triggering Milestones in a
Trial](https://zhangh12.github.io/TrialSimulator/articles/conditionSystem.html).
Where a condition is written matters:

- a condition inside
  [`at()`](https://zhangh12.github.io/TrialSimulator/reference/at.md),
  i.e., given to its `when`, is evaluated on trial `T1`;
- a condition combined with
  [`at()`](https://zhangh12.github.io/TrialSimulator/reference/at.md) is
  evaluated on trial `T2`, the trial that the milestone belongs to.

For example, suppose that in a replicate, milestone `interim` of `T1` is
triggered at month 10 and its milestone `final` at month 30, `T1` has
enrolled 150 patients at month 15, and `T2` has enrolled 180 patients at
month 18. The comments below give the time at which a milestone of `T2`
with each of the conditions is triggered.

``` r

## month 10: the earlier of 10 and 30
at(trial = 'T1', when = 'interim') | at(trial = 'T1', when = 'final')

## month 30: the later of 10 and 30
at(trial = 'T1', when = 'interim') & at(trial = 'T1', when = 'final')

## month 20: the earlier of 30 and 20
at(trial = 'T1', when = 'final') | calendarTime(time = 20)

## month 25: the later of 10 and 25
at(trial = 'T1', when = 'interim') & calendarTime(time = 25)

## month 18: enrollment() is outside at(), so it counts patients of <T2>;
## the later of 10 and 18
at(trial = 'T1', when = 'interim') & enrollment(n = 180)

## month 15: enrollment() is inside at(), so it counts patients of <T1>;
## the later of 10 and 15
at(trial = 'T1', when = 'interim') &
  at(trial = 'T1', when = enrollment(n = 150))

## month 15: the condition in parentheses is met at month 5, the earlier
## of 10 and 5; the later of 5 and 15
(at(trial = 'T1', when = 'interim') | calendarTime(time = 5)) &
  at(trial = 'T1', when = enrollment(n = 150))

## month 12: the condition in parentheses is met at month 12, the later
## of 12 and 10; the earlier of 30 and 12
at(trial = 'T1', when = 'final') |
  (calendarTime(time = 12) & at(trial = 'T1', when = 'interim'))
```

The same conditions can be given to `when` of
[`update_milestone()`](https://zhangh12.github.io/TrialSimulator/reference/update_milestone.md)
in an action function of `T2`, to change the condition of one of its
milestones that is not triggered yet.

**A trial reads results of another one through
`get_custom_data(from = )`.** An action function can only alter the
trial it belongs to. To pass a result to another trial, save it with
`trial$save_custom_data()`; the other trial reads it with
`trial$get_custom_data(name = , from = 'T1')`.

**A trial can be stopped without stopping the others.**
[`stop_trial()`](https://zhangh12.github.io/TrialSimulator/reference/stop_trial.md)
stops the trial it is called on. Its remaining milestones are not
triggered, and their time is saved as `Inf`. A milestone of another
trial that waits for something in the stopped trial that has not
happened by then can never be triggered. That trial should respond when
the other trial is stopped, otherwise the simulation stops with an
error. To respond, it has a milestone triggered by
[`at()`](https://zhangh12.github.io/TrialSimulator/reference/at.md) at
the milestone where the other trial is stopped. In its action function,
the waiting milestone is given a new condition with
[`update_milestone()`](https://zhangh12.github.io/TrialSimulator/reference/update_milestone.md)
or is cancelled with
[`cancel_milestone()`](https://zhangh12.github.io/TrialSimulator/reference/cancel_milestone.md),
or the trial is stopped with
[`stop_trial()`](https://zhangh12.github.io/TrialSimulator/reference/stop_trial.md).

## Example

Trial `T1` compares a treatment with placebo in 300 patients, 15 per
month. An interim analysis is carried out when 60 events are observed.

- If the interim result is not promising, `T1` is stopped for futility.
- Otherwise, `T1` continues, and a second trial `T2` of 160 patients
  starts at that time in the same population. From then on, the two
  trials compete for patients: `T1` enrolls 9 patients per month instead
  of 15, and `T2` enrolls 6.
- When enrollment of `T1` is completed, the competition is over. If `T2`
  is still enrolling patients at that time, it has all patients for
  itself, and its accrual rate goes up to 15 per month, the rate at
  which `T1` enrolls before `T2` starts.

When `T2` starts, and whether it starts, is unknown before the trials
are simulated.

### Trial `T1`

``` r

os_pbo <- endpoint(name = 'os', type = 'tte', generator = rexp, rate = log(2) / 12)
os_trt <- endpoint(name = 'os', type = 'tte', generator = rexp, rate = log(2) / 17)

pbo <- arm(name = 'pbo')
pbo$add_endpoints(os_pbo)
trt <- arm(name = 'trt')
trt$add_endpoints(os_trt)

trial1 <- trial(
  name = 'T1', n_patients = 300,
  enroller = StaggeredRecruiter,
  accrual_rate = data.frame(end_time = Inf, piecewise_rate = 15),
  silent = TRUE
)
trial1$add_arms(sample_ratio = c(1, 1), pbo, trt)
```

The interim analysis saves its decision twice: with
[`save()`](https://rdrr.io/r/base/save.html) for the simulation output,
and with `save_custom_data()` for trial `T2`.

``` r

t1_interim <- function(trial){

  fit <- fitLogrank(Surv(os, os_event) ~ arm, placebo = 'pbo',
                    data = trial$get_locked_data(milestone_name = 'interim'),
                    alternative = 'less')

  go <- fit$z < -0.5
  trial$save(value = go, name = 'go')
  trial$save_custom_data(value = go, name = 'go')

  if(!go){
    stop_trial(trial)
  }

}

t1_final <- function(trial){

  fit <- fitLogrank(Surv(os, os_event) ~ arm, placebo = 'pbo',
                    data = trial$get_locked_data(milestone_name = 'final'),
                    alternative = 'less')

  trial$save(value = fit$p < 0.025, name = 'reject')

}
```

`T1` slows down when `T2` starts. This is a milestone of `T1`, triggered
by a milestone of `T2`.

``` r

t1_slow_down <- function(trial){
  update_accrual_rate(
    trial,
    accrual_rate = data.frame(end_time = Inf, piecewise_rate = 9)
  )
}

listener1 <- listener(silent = TRUE)
listener1$add_milestones(
  milestone(name = 'interim',
            when = eventNumber(endpoint = 'os', n = 60),
            action = t1_interim),
  milestone(name = 'competition',
            when = at(trial = 'T2', when = 'start'),
            action = t1_slow_down),
  milestone(name = 'final',
            when = eventNumber(endpoint = 'os', n = 200),
            action = t1_final)
)
```

### Trial `T2`

`T2` does not enroll any patient until it is told to: its accrual rate
is 0 for a period that is long enough.

``` r

os_soc <- endpoint(name = 'os', type = 'tte', generator = rexp, rate = log(2) / 12)
os_new <- endpoint(name = 'os', type = 'tte', generator = rexp, rate = log(2) / 18)

soc <- arm(name = 'soc')
soc$add_endpoints(os_soc)
new <- arm(name = 'new')
new$add_endpoints(os_new)

trial2 <- trial(
  name = 'T2', n_patients = 160,
  enroller = StaggeredRecruiter,
  accrual_rate = data.frame(end_time = c(1000, Inf), piecewise_rate = c(0, 6)),
  silent = TRUE
)
trial2$add_arms(sample_ratio = c(1, 1), soc, new)
```

`T2` has three milestones.

- `start` is triggered right after the interim analysis of `T1`, and
  reads its decision. If `T1` continues, `T2` starts enrolling 6
  patients per month. If `T1` is stopped for futility, `T2` is stopped
  as well, and its later milestones are not triggered.
- `no competition` is triggered when the last patient of `T1` is
  enrolled. It raises the accrual rate of `T2` to 15 per month.
- `final` is the final analysis of `T2`, when 110 events are observed in
  `T2`.

``` r

t2_start <- function(trial){

  if(trial$get_custom_data(name = 'go', from = 'T1')){
    update_accrual_rate(
      trial,
      accrual_rate = data.frame(end_time = Inf, piecewise_rate = 6)
    )
  }else{
    stop_trial(trial)
  }

}

t2_speed_up <- function(trial){
  update_accrual_rate(
    trial,
    accrual_rate = data.frame(end_time = Inf, piecewise_rate = 15)
  )
}

t2_final <- function(trial){

  fit <- fitLogrank(Surv(os, os_event) ~ arm, placebo = 'soc',
                    data = trial$get_locked_data(milestone_name = 'final'),
                    alternative = 'less')

  trial$save(value = fit$p < 0.025, name = 'reject')

}

listener2 <- listener(silent = TRUE)
listener2$add_milestones(
  milestone(name = 'start',
            when = at(trial = 'T1', when = 'interim'),
            action = t2_start),
  milestone(name = 'no competition',
            when = at(trial = 'T1', when = enrollment(n = 300)) &
              at(trial = 'T1', when = 'interim'),
            action = t2_speed_up),
  milestone(name = 'final',
            when = eventNumber(endpoint = 'os', n = 110),
            action = t2_final)
)
```

Three details of these milestones are worth noting.

- **The order of milestones is not fixed.** Milestones can be registered
  in any order. They are triggered in the order of time, which can
  differ between replicates.
- **`T2` never speeds up before it starts.** The interim analysis of
  `T1` is triggered by a number of events, so it could come after the
  last patient of `T1` is enrolled, although this is unlikely here. For
  this reason, the condition of `no competition` requires two things:
  the last patient of `T1` is enrolled, and the interim analysis of `T1`
  is done. If both happen at the same time, `start` is triggered before
  `no competition`, as it is registered first.
- **`T2` responds when `T1` is stopped.** If `T1` is stopped at its
  interim analysis, its last patient is never enrolled, so
  `no competition` of `T2` can never be triggered. As described in the
  rules above, `T2` should respond at that time. It does so at `start`,
  where it is stopped as well. Without this response, the simulation
  would stop with an error.

### Simulation

``` r

controller1 <- controller(trial1, listener1)
controller2 <- controller(trial2, listener2)

simulation <- sync(controller1, controller2)
simulation$run(n = 200, plot_event = FALSE, silent = TRUE)
```

Each controller returns the output of its trial, one row per replicate.

``` r

output1 <- controller1$get_output()
output2 <- controller2$get_output()

output1 %>%
  select(seed, go, reject, starts_with('milestone_time')) %>%
  head(5) %>%
  kable(escape = FALSE) %>%
  kable_styling(bootstrap_options = "striped",
                full_width = FALSE,
                position = "left") %>%
  scroll_box(width = "100%")
```

| seed | go | reject | milestone_time\_\<interim\> | milestone_time\_\<competition\> | milestone_time\_\<final\> |
|---:|:---|:---|---:|---:|---:|
| 977993056 | TRUE | FALSE | 15.21760 | 15.21760 | 34.36359 |
| 1127432007 | TRUE | FALSE | 15.05533 | 15.05533 | 36.38005 |
| 674877243 | FALSE | NA | 13.72219 | Inf | Inf |
| 1339459159 | TRUE | TRUE | 16.15095 | 16.15095 | 35.13100 |
| 1584693158 | TRUE | TRUE | 13.99415 | 13.99415 | 36.50014 |

``` r


output2 %>%
  select(seed, reject, starts_with('milestone_time')) %>%
  head(5) %>%
  kable(escape = FALSE) %>%
  kable_styling(bootstrap_options = "striped",
                full_width = FALSE,
                position = "left") %>%
  scroll_box(width = "100%")
```

| seed | reject | milestone_time\_\<start\> | milestone_time\_\<no competition\> | milestone_time\_\<final\> |
|---:|:---|---:|---:|---:|
| 1995945018 | TRUE | 15.21760 | 23.21760 | 48.50193 |
| 798557968 | FALSE | 15.05533 | 23.38866 | 51.69849 |
| 1689481391 | NA | 13.72219 | Inf | Inf |
| 177122904 | TRUE | 16.15095 | 22.59539 | 54.84637 |
| 100385160 | FALSE | 13.99415 | 24.10526 | 47.06086 |

In a replicate where `T1` is stopped for futility, time of its later
milestones is `Inf`, and so is time of the milestones of `T2` after
`start`. Columns saved by action functions that are not executed are
`NA`.

[`summarizeMilestoneTime()`](https://zhangh12.github.io/TrialSimulator/reference/summarizeMilestoneTime.md)
reports how often a milestone is triggered, and summarizes its time in
those replicates.

``` r

summarizeMilestoneTime(output1)
#>     milestone     mean   median        sd   n triggered (%)
#> 1     interim 14.22922 14.23740 0.8292693 200         100.0
#> 2 competition 14.23672 14.24535 0.8250261 159          79.5
#> 3       final 34.38267 34.42619 1.6453024 159          79.5

summarizeMilestoneTime(output2)
#>        milestone     mean   median        sd   n triggered (%)
#> 1          start 14.22922 14.23740 0.8292693 200         100.0
#> 2 no competition 23.90059 23.89474 0.5492525 159          79.5
#> 3          final 49.27841 48.82506 2.4075571 159          79.5
```

Operating characteristics of the program are computed from the two
outputs, row by row. A missing `reject` means that the final analysis is
not carried out, thus the null hypothesis is not rejected.

``` r

program <- bind_cols(
  output1 %>% select(go, reject_t1 = reject),
  output2 %>% select(reject_t2 = reject)
) %>%
  mutate(across(starts_with('reject'), ~ ifelse(is.na(.x), FALSE, .x)))

program %>%
  summarise(
    `T2 starts` = mean(go),
    `T1 positive` = mean(reject_t1),
    `T2 positive` = mean(reject_t2),
    `both positive` = mean(reject_t1 & reject_t2)
  )
#>   T2 starts T1 positive T2 positive both positive
#> 1     0.795        0.61       0.435         0.345
```

## Reproducing a replicate

A replicate is determined by the seeds of all trials, saved in column
`seed` of each trial. To reproduce a replicate, set `seed` of every
trial in
[`trial()`](https://zhangh12.github.io/TrialSimulator/reference/trial.md),
and create the trials one after another in the order their controllers
are given to
[`sync()`](https://zhangh12.github.io/TrialSimulator/reference/sync.md):
[`trial()`](https://zhangh12.github.io/TrialSimulator/reference/trial.md)
followed by
[`add_arms()`](https://zhangh12.github.io/TrialSimulator/reference/add_arms.md)
for the first trial, then for the second one. Arms are defined before
[`trial()`](https://zhangh12.github.io/TrialSimulator/reference/trial.md)
is called, as in this vignette. If an action function fails, the error
message gives the seeds to be used.

Replicates can be run in parallel as usual, i.e.,
`simulation$run(n = , n_workers = )`.

To run the simulation again, e.g., with more replicates, call
`simulation$reset()` first. It resets all controllers together. Do not
reset or run one of the controllers alone in between: rows of their
outputs would no longer come from the same replicates.
