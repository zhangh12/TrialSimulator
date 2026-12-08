# Class of Listener

Create a class of listener. A listener monitors the trial while checking
condition of pre-defined milestones. Actions are triggered and executed
automatically.

Public methods in this R6 class are used in developing this package.
Thus, we have to export the whole R6 class which exposures all public
methods. However, only the public methods in the list below are useful
to end users.

- `$add_milestones()` register milestone(s) with the listener.

- `$get_milestone_names()` return names of registered milestones.

## Value

an `R6Class` generator object; use
[`listener()`](https://zhangh12.github.io/TrialSimulator/reference/listener.md)
to create a listener.

## Methods

### Public methods

- [`Listeners$new()`](#method-Listeners-new)

- [`Listeners$add_milestones()`](#method-Listeners-add_milestones)

- [`Listeners$get_milestone_names()`](#method-Listeners-get_milestone_names)

- [`Listeners$clone()`](#method-Listeners-clone)

------------------------------------------------------------------------

### Method `new()`

initialize a listener

#### Usage

    Listeners$new(silent = FALSE)

#### Arguments

- `silent`:

  logical. `TRUE` to mute messages.

------------------------------------------------------------------------

### Method `add_milestones()`

register milestones with listener. Milestones are triggered in the order
of time, which is determined as the trial goes, so they can be
registered in any order. Milestones triggered at the same time are
executed in the order of registration.

#### Usage

    Listeners$add_milestones(...)

#### Arguments

- `...`:

  one or more objects returned from
  [`milestone()`](https://zhangh12.github.io/TrialSimulator/reference/milestone.md).

#### Examples

    listener <- listener()
    interim <- milestone(name = 'interim',
                         when = eventNumber('endpoint', n = 100)
                        )
    final <- milestone(name = 'final',
                       when = calendarTime(time = 24)
                      )
    listener$add_milestones(interim, final)

------------------------------------------------------------------------

### Method `get_milestone_names()`

return names of registered milestones

#### Usage

    Listeners$get_milestone_names()

------------------------------------------------------------------------

### Method `clone()`

The objects of this class are cloneable with this method.

#### Usage

    Listeners$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.

## Examples

``` r
##

## ------------------------------------------------
## Method `Listeners$add_milestones`
## ------------------------------------------------

listener <- listener()
interim <- milestone(name = 'interim',
                     when = eventNumber('endpoint', n = 100)
                    )
final <- milestone(name = 'final',
                   when = calendarTime(time = 24)
                  )
listener$add_milestones(interim, final)
#> A milestone <interim> is registered. 
#> A milestone <final> is registered. 
```
