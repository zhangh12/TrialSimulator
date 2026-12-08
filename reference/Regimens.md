# Class of Regimens

Create a class of regimen. A regimen defines the rules to select
treatments for patients switch, to determine the time of switching, and
to update patients' endpoint data.

Public methods in this R6 class are used in developing this package.
Thus, we have to export the whole R6 class which exposures all public
methods. However, **none of the public methods on this page is useful to
end users**. Instead, use
[`regimen()`](https://zhangh12.github.io/TrialSimulator/reference/regimen.md)
to create a regimen and register it with a trial through
`trial$add_regimen()` or `trial$crossover()`.

## Value

an `R6Class` generator object; use
[`regimen()`](https://zhangh12.github.io/TrialSimulator/reference/regimen.md)
to create a regimen.

## Methods

### Public methods

- [`Regimens$new()`](#method-Regimens-new)

- [`Regimens$clone()`](#method-Regimens-clone)

------------------------------------------------------------------------

### Method `new()`

initialize regimen

#### Usage

    Regimens$new(what, when, how, ..., earliest_crossover_calendar_time = 0)

#### Arguments

- `what`:

  a function determining whether patients' data would be updated due to
  switching treatment. It takes `patient_data`, a data frame as
  argument, and returns a data frame of two columns `patient_id` and
  `new_treatment`, with one row per switching patient. The number of
  rows in the returned data frame may be smaller than the number of
  patients in the input data frame; patients that are left out are
  simply not switched. Values of `new_treatment` must not contain `'@'`
  or `';'`, which are reserved for encoding `regimen_trajectory`. Note
  that the returned object will be passed into function \`how()\`, which
  is also provide by users. This argument can also be a list of
  functions that will be executed sequentially. No default value.

- `when`:

  a function determining the time at which a patient switches to another
  treatment regimen, measured from the time of enrollment. It takes
  `patient_data`, a data frame as argument, and returns a data frame of
  two columns `patient_id` and `switch_time` (from `enroll_time`). The
  number of rows in the returned data frame must equal the number of
  rows in `patient_data`, i.e., a switching time must be specified for
  every patient (missing values are not allowed). Note that the returned
  object will be passed into function \`how()\`, which is also provided
  by users. This argument can also be a list of functions that will be
  executed sequentially. No default value.

- `how`:

  a function updating patients' data after treatment switching. Only
  modified columns and `patient_id` are returned. For a cell that should
  not change, return its original value. Only *post-switch* outcomes may
  be changed: returning a value that differs from the original for an
  endpoint whose readout/event is at or before `switch_time` raises an
  error. This argument can also be a list of functions that will be
  executed sequentially. No default value.

- `...`:

  (optional) named arguments routed to one or more of `what`, `when`,
  and `how`.

- `earliest_crossover_calendar_time`:

  numeric. The earliest calendar time at which the triplet(s) may take
  effect. `0` (default) is the classic enrollment-time regimen, applied
  from the first enrollment. A positive value marks the triplet(s) as a
  milestone-triggered crossover (eligibility filtering, switch-time
  validation and the post-switch data mask). This is set internally by
  `trial$crossover()`; it is not a user argument of
  [`regimen()`](https://zhangh12.github.io/TrialSimulator/reference/regimen.md).

------------------------------------------------------------------------

### Method `clone()`

The objects of this class are cloneable with this method.

#### Usage

    Regimens$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
