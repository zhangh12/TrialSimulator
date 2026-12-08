# Class of Synchronized Controllers

Create a class to run trials of several controllers together, on the
same calendar time. Use
[`sync()`](https://zhangh12.github.io/TrialSimulator/reference/sync.md)
to create an object of this class.

- `$run()` run simulation of all trials. It cannot be called twice
  unless `$reset()` is called in between.

- `$reset()` reset all controllers before starting a new simulation with
  `$run()`.

Outputs are kept in the controllers, and are returned by `$get_output()`
of each of them.

## Value

an `R6Class` generator object; use
[`sync()`](https://zhangh12.github.io/TrialSimulator/reference/sync.md)
to create an object.

## Methods

### Public methods

- [`Syncs$new()`](#method-Syncs-new)

- [`Syncs$reset()`](#method-Syncs-reset)

- [`Syncs$run()`](#method-Syncs-run)

- [`Syncs$clone()`](#method-Syncs-clone)

------------------------------------------------------------------------

### Method `new()`

initialize an object to run trials of several controllers together.

#### Usage

    Syncs$new(...)

#### Arguments

- `...`:

  two or more objects returned from
  [`controller()`](https://zhangh12.github.io/TrialSimulator/reference/controller.md).

------------------------------------------------------------------------

### Method `reset()`

reset all controllers so that a new simulation can be started with
`$run()`. Trials and milestones are restored to their as-designed
version.

#### Usage

    Syncs$reset()

------------------------------------------------------------------------

### Method `run()`

run simulation of all trials. Outputs are saved in the controllers, and
are returned by `$get_output()` of each of them. Row `i` of every
controller's output comes from the same replicate.

#### Usage

    Syncs$run(
      n = 1,
      n_workers = 1,
      plot_event = TRUE,
      silent = FALSE,
      tidy = FALSE
    )

#### Arguments

- `n`:

  integer. Number of replicates of simulation.

- `n_workers`:

  integer. Number of parallel workers.

- `plot_event`:

  logical. Create event plot of each trial. It is forced to `FALSE` when
  `n > 1` or `n_workers > 1`.

- `silent`:

  logical. `TRUE` to mute messages.

- `tidy`:

  logical. See `Controllers$run()`.

------------------------------------------------------------------------

### Method `clone()`

The objects of this class are cloneable with this method.

#### Usage

    Syncs$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
