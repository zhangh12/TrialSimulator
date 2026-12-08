# Class of Milestones

Create a class of milestone. A milestone means the time point to take an
action, e.g., carrying out (futility, interim, final) analysis for
adding/removing arms, or stopping a trial early. It can also be any more
general time point where trial data is used in decision making or
adaptation. For example, one can define a milestone for changing
randomization scheme, sample size re-assessment, trial duration
extension etc.

Public methods in this R6 class are used in developing this package.
Thus, we have to export the whole R6 class which exposures all public
methods. However, **none of the public methods on this page is useful to
end users**. Instead, refer to the
[vignette](https://zhangh12.github.io/TrialSimulator/articles/conditionSystem.html)
to learn how to define milestones when performing simulation using
`TrialSimulator`.

## Value

an `R6Class` generator object; use
[`milestone()`](https://zhangh12.github.io/TrialSimulator/reference/milestone.md)
to create a milestone.

## Methods

### Public methods

- [`Milestones$new()`](#method-Milestones-new)

- [`Milestones$clone()`](#method-Milestones-clone)

------------------------------------------------------------------------

### Method `new()`

initialize milestone

#### Usage

    Milestones$new(name, type = name, trigger_condition, action = doNothing, ...)

#### Arguments

- `name`:

  character. Name of milestone.

- `type`:

  character vector. Milestone type(s) (futility, interim, final), a
  milestone can be of multiple types. This is for information purpose so
  can be any string.

- `trigger_condition`:

  function to check if this milestone should trigger. See vignette
  `Condition System for Triggering Milestones in a Trial`.

- `action`:

  function to execute when the milestone triggers.

- `...`:

  (optional) arguments of `action`.

------------------------------------------------------------------------

### Method `clone()`

The objects of this class are cloneable with this method.

#### Usage

    Milestones$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
