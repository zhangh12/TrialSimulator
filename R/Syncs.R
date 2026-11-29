#' Class of Synchronized Controllers
#' @description
#' Create a class to run trials of several controllers together, on the same
#' calendar time. Use \code{sync()} to create an object of this class.
#'
#' \itemize{
#' \item \code{$run()} run simulation of all trials.
#' It cannot be called twice unless \code{$reset()} is called in between.
#' \item \code{$reset()} reset all controllers before starting a new
#' simulation with \code{$run()}.
#' }
#'
#' Outputs are kept in the controllers, and are returned by
#' \code{$get_output()} of each of them.
#'
#' @docType class
#' @return an \code{R6Class} generator object; use \code{sync()} to create
#' an object.
#'
#' @export
Syncs <- R6::R6Class(
  'Syncs',

  private = list(
    ## controllers, trials and listeners, in lists named by trial names, in
    ## the order given to sync()
    controllers = NULL,
    trials = NULL,
    listeners = NULL,

    ## @description
    ## run a replicate of all trials. All trials share the same calendar
    ## time. Milestones of all trials are triggered in the order of time,
    ## one at a time: the trial with the earliest next milestone moves
    ## first. Ties are broken by the order of controllers in sync(). Within
    ## a trial, see Listeners$trigger_next().
    run_ = function(plot_event, silent, tidy){

      for(i in seq_along(private$trials)){
        private$trials[[i]]$mute(silent)
        private$listeners[[i]]$mute(silent)
        ## re-applied at every replicate: trial$reset() restores the
        ## snapshot value of the underlying field between replicates.
        private$trials[[i]]$tidy_output(tidy)
      }

      ## Trials know each other during a replicate. This is set here
      ## rather than once in initialize() because trial$reset() restores
      ## the trial to its snapshot, and because a trial holding references
      ## to other trials cannot be deep-cloned or serialized on its own.
      for(trial in private$trials){
        trial_private <- private_of(trial)
        trial_private$peers <- private$trials
      }
      for(i in seq_along(private$trials)){
        private_of(private$listeners[[i]])$start_monitoring(private$trials[[i]])
      }
      on.exit(
        {
          for(listener in private$listeners){
            private_of(listener)$stop_monitoring()
          }
          for(trial in private$trials){
            trial_private <- private_of(trial)
            trial_private$peers <- NULL
          }
        },
        add = TRUE
      )

      repeat{

        ## NA: nothing left to trigger in that trial
        times <- vapply(
          seq_along(private$trials),
          function(i){
            private_of(private$listeners[[i]])$next_trigger_time(
              private$trials[[i]])
          },
          numeric(1)
        )

        if(all(is.na(times))){
          break
        }

        ## The earliest milestone is triggered; among trials due at the same
        ## time, the one given first to sync(). which.min() ignores NA and
        ## returns the first minimum. If no milestone can be reached (Inf),
        ## triggering the picked one raises the error with its own
        ## diagnostic.
        i <- which.min(times)
        private_of(private$listeners[[i]])$trigger_next(private$trials[[i]])
      }

      if(plot_event){
        for(trial in private$trials){
          trial$event_plot()
        }
      }

      invisible(NULL)
    },

    ## @description
    ## append outputs of replicates to the controllers. The controllers are
    ## marked as run by run(), not here.
    ## @param outputs a list of replicates, each a list of one-row data
    ## frames, one per trial, named by trial names.
    write_output = function(outputs){
      ## outputs are matched with the controllers by trial names, not by
      ## position
      trial_names <- names(private$controllers)
      for(output in outputs){
        if(!identical(names(output), trial_names)){
          stop('Outputs of trials <', paste0(names(output), collapse = ', '),
               '> do not match the controllers of trials <',
               paste0(trial_names, collapse = ', '), '> in sync(). ')
        }
      }

      for(name in trial_names){
        ctrl <- private_of(private$controllers[[name]])
        ctrl$output <- bind_rows(
          ctrl$output,
          bind_rows(lapply(outputs, function(output) output[[name]])))
      }
    },

    run_sequential_ = function(n, plot_event, silent, tidy){

      ## see Controllers$run_sequential_() for the progress bar
      eta_threshold <- 60 ## seconds
      bar_id <- NULL
      t0 <- Sys.time()
      t1 <- NULL ## completion time of replicate 1

      outputs <- vector('list', n)
      collect <- function(){
        lapply(private$trials, function(trial) trial$get_output())
      }

      for(idx in 1:n){
        tryCatch(
          expr = {
            private$run_(plot_event, silent, tidy)
          },

          error = function(e){
            ## every trial gets a row for the failed replicate, so that rows
            ## of the controllers still match
            for(trial in private$trials){
              trial$save(e$message, 'error_message', overwrite = TRUE)
            }
            outputs[[idx]] <<- collect()
            private$write_output(outputs[seq_len(idx)])
            stop(e$message)
          }
        )

        outputs[[idx]] <- collect()

        if(silent && is.null(bar_id) && idx < n){
          now <- Sys.time()
          seconds_per_replicate <-
            if(idx == 1){
              as.numeric(difftime(now, t0, units = 'secs'))
            }else{
              as.numeric(difftime(now, t1, units = 'secs')) / (idx - 1)
            }
          if(seconds_per_replicate * (n - idx) > eta_threshold){
            bar_id <- cli_progress_bar('Running simulation', total = n)
            cli_progress_update(set = idx, id = bar_id)
          }
          if(idx == 1){
            t1 <- now
          }
        }else if(!is.null(bar_id)){
          cli_progress_update(set = idx, id = bar_id)
        }

        if(idx < n){
          for(i in seq_along(private$trials)){
            private$trials[[i]]$reset()
            private$listeners[[i]]$reset()
          }
        }
      }

      private$write_output(outputs)

      if(!is.null(bar_id)){
        cli_progress_done(id = bar_id)
      }

    }
  ),

  public = list(

    #' @description
    #' initialize an object to run trials of several controllers together.
    #' @param ... two or more objects returned from \code{controller()}.
    initialize = function(...){

      controllers <- list(...)

      if(length(controllers) < 2){
        stop('sync() needs at least two controllers. ',
             'A single trial is run by controller(trial, listener)$run(). ')
      }

      for(ctrl in controllers){
        if(!inherits(ctrl, 'Controllers')){
          stop('Arguments of sync() should be controllers returned from ',
               'controller(), e.g., sync(controller(trial1, listener1), ',
               'controller(trial2, listener2)). ')
        }
      }

      trials <- lapply(controllers, function(ctrl) private_of(ctrl)$trial)
      listeners <- lapply(controllers,
                          function(ctrl) private_of(ctrl)$listener)
      trial_names <- vapply(trials,
                            function(trial) private_of(trial)$get_name(),
                            character(1))

      if(anyDuplicated(trial_names) > 0){
        stop('Trials in sync() should have different names. ',
             'Duplicated name(s): <',
             paste0(unique(trial_names[duplicated(trial_names)]),
                    collapse = ', '), '>. ')
      }

      for(i in seq_along(controllers)[-1]){
        for(j in seq_len(i - 1)){
          if(identical(listeners[[i]], listeners[[j]])){
            stop('Trials <', trial_names[j], '> and <', trial_names[i],
                 '> share the same listener. Every trial needs a ',
                 'listener of its own. ')
          }
        }
      }

      names(controllers) <- trial_names
      names(trials) <- trial_names
      names(listeners) <- trial_names
      private$controllers <- controllers
      private$trials <- trials
      private$listeners <- listeners
    },

    #' @description
    #' reset all controllers so that a new simulation can be started with
    #' \code{$run()}. Trials and milestones are restored to their
    #' as-designed version.
    reset = function(){
      ## a controller that has never been run is in its as-designed state
      ## already; resetting it would warn that there is nothing to reset
      for(name in names(private$controllers)){
        if(private_of(private$controllers[[name]])$has_run ||
           private$trials[[name]]$has_been_run()){
          private$controllers[[name]]$reset()
        }
      }
      invisible(self)
    },

    #' @description
    #' run simulation of all trials. Outputs are saved in the controllers,
    #' and are returned by \code{$get_output()} of each of them. Row
    #' \code{i} of every controller's output comes from the same replicate.
    #' @param n integer. Number of replicates of simulation.
    #' @param n_workers integer. Number of parallel workers.
    #' @param plot_event logical. Create event plot of each trial. It is
    #' forced to \code{FALSE} when \code{n > 1} or \code{n_workers > 1}.
    #' @param silent logical. \code{TRUE} to mute messages.
    #' @param tidy logical. See \code{Controllers$run()}.
    run = function(n = 1, n_workers = 1, plot_event = TRUE, silent = FALSE,
                   tidy = FALSE){

      for(name in names(private$controllers)){
        ctrl <- private_of(private$controllers[[name]])
        if(ctrl$has_run || private$trials[[name]]$has_been_run()){
          stop('Trial <', name, '> has already been run and is no longer ',
               'in its as-designed state. Call reset() of the object ',
               'returned by sync() before running a new simulation. ')
        }
      }

      stopifnot(is.logical(tidy) && length(tidy) == 1 && !is.na(tidy))

      if(n_workers > 1){
        stop('Parallel execution of trials in sync() is not supported yet. ')
      }

      ## a failed run also counts, see Controllers$run()
      on.exit(
        for(ctrl in private$controllers){
          ctrl_private <- private_of(ctrl)
          ctrl_private$has_run <- TRUE
        },
        add = TRUE
      )

      for(i in seq_along(private$trials)){
        ## see Controllers$run()
        private$listeners[[i]]$reset()
        private$trials[[i]]$make_arms_snapshot()
        ctrl_private <- private_of(private$controllers[[i]])
        ctrl_private$output <- NULL
      }

      if(plot_event && (n > 1 || n_workers > 1)){
        plot_event <- FALSE
        if(!silent){
          warning('plot_event is forced to FALSE for parallel execution or when n > 1.',
                  immediate. = TRUE)
        }
      }

      private$run_sequential_(n, plot_event, silent, tidy)

      invisible(self)
    }
  )
)

## Evaluate expr, labeling the warnings and messages it raises with the
## name of a trial. Trials run by sync() print their messages and warnings
## in turn, which cannot be told apart otherwise. Messages are preceded by
## a line "Trial <T1>:", printed before the first of them, because a message
## of the package can be made of several pieces, e.g., when data are locked.
## Warnings are prefixed one by one, e.g., "Trial <T1>: ...", because they
## can be printed after the simulation. Errors are not changed; the
## listener puts the name of the trial in them.
## @param expr expression to evaluate.
## @param trial_name character. Name of the trial.
with_trial_name <- function(expr, trial_name){
  label <- paste0('Trial <', trial_name, '>:')
  labeled <- FALSE
  withCallingHandlers(
    expr,
    warning = function(w){
      warning(label, ' ', conditionMessage(w), call. = FALSE)
      invokeRestart('muffleWarning')
    },
    message = function(m){
      ## the message itself is let through
      if(!labeled){
        labeled <<- TRUE
        message(label)
      }
    }
  )
}
