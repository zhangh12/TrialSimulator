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
    ## first. Ties are broken as described in the loop below. Within a
    ## trial, see Listeners$trigger_next().
    run_ = function(plot_event, silent, tidy){

      for(i in seq_along(private$trials)){
        private_of(private$trials[[i]])$mute(silent)
        private_of(private$listeners[[i]])$mute(silent)
        ## re-applied at every replicate: private_of(trial)$reset() restores the
        ## snapshot value of the underlying field between replicates.
        private_of(private$trials[[i]])$tidy_output(tidy)
      }

      ## Trials know each other during a replicate. This is set here
      ## rather than once in initialize() because private_of(trial)$reset() restores
      ## the trial to its snapshot, and because a trial holding references
      ## to other trials cannot be deep-cloned or serialized on its own.
      ## They forget each other when the replicate ends, also if it fails
      ## before it starts, e.g., when a triggering condition is not valid.
      on.exit(
        {
          for(listener in private$listeners){
            private_of(listener)$stop_monitoring()
          }
          for(trial in private$trials){
            trial_private <- private_of(trial)
            trial_private$peers <- NULL
            trial_private$peer_listeners <- NULL
          }
        },
        add = TRUE
      )
      for(trial in private$trials){
        trial_private <- private_of(trial)
        trial_private$peers <- private$trials
        trial_private$peer_listeners <- private$listeners
      }
      for(i in seq_along(private$trials)){
        private_of(private$listeners[[i]])$start_monitoring(private$trials[[i]])
      }

      ## time of the milestone triggered most recently
      clock <- -Inf

      repeat{

        next_ones <- lapply(
          seq_along(private$trials),
          function(i){
            private_of(private$listeners[[i]])$next_trigger_time(
              private$trials[[i]])
          }
        )
        ## NA: nothing left to trigger in that trial
        times <- vapply(next_ones, function(x) x$time, numeric(1))
        waiting <- vapply(next_ones, function(x) x$waiting, logical(1))

        if(all(is.na(times))){
          break
        }

        ## The earliest milestone is triggered. Among trials due at the
        ## same time, a milestone that waits for a milestone of another
        ## trial (see at()) goes after it; then the order of controllers in
        ## sync() decides. order() puts NA last.
        i <- order(times, waiting)[1]

        ## A milestone can wait for something in another trial that will
        ## never happen, e.g., a milestone of a trial that is stopped.
        ## Its trial should respond to it at the time it is known, i.e.,
        ## update or cancel the milestone, or stop. Every trial has had
        ## that chance once the clock is about to move on.
        if(times[i] > clock){
          private$check_vain_waits(next_ones)
        }

        ## No milestone can be reached. It is reported here if milestones
        ## wait for each other; otherwise triggering the picked one raises
        ## the error with its own diagnostic.
        if(is.infinite(times[i])){
          private$check_circular_waits()
        }

        private_of(private$listeners[[i]])$trigger_next(private$trials[[i]])
        clock <- times[i]
      }

      if(plot_event){
        for(trial in private$trials){
          private_of(trial)$event_plot()
        }
      }

      invisible(NULL)
    },

    ## @description
    ## stop with an error if a milestone of a trial waits for something in
    ## another trial that will never happen, see run_().
    ## @param next_ones a list of what
    ## \code{Listeners$next_trigger_time()} returns for the trials.
    check_vain_waits = function(next_ones){

      for(i in seq_along(next_ones)){

        in_vain <- next_ones[[i]]$in_vain
        if(length(in_vain) == 0){
          next
        }

        trial_name <- names(private$trials)[i]
        milestones <- paste0('<', paste0(names(in_vain), collapse = ', '), '>')

        waits <- vapply(
          names(in_vain),
          function(name){
            paste0('Milestone <', name, '> waits for ',
                   paste0(vapply(in_vain[[name]],
                                 function(wait){
                                   paste0(wait$what, ', ', wait$why)
                                 },
                                 character(1)),
                          collapse = ', and for '),
                   '. \n')
          },
          character(1))

        respond_at <- unique(unlist(lapply(
          in_vain,
          function(waits){
            vapply(waits,
                   function(wait){
                     paste0('at(trial = \'', wait$respond_at[['trial']],
                            '\', when = \'', wait$respond_at[['when']],
                            '\')')
                   },
                   character(1))
          })))

        pending <- names(
          private_of(private$listeners[[i]])$get_pending_milestones())

        stop('Milestone(s) ', milestones, ' of trial <', trial_name,
             '> can never be triggered. \n',
             waits,
             'Trial <', trial_name, '> should respond when that happens: ',
             'in the action function of a milestone triggered by ',
             paste0(respond_at, collapse = ' or '),
             ', call update_milestone() or cancel_milestone() for ',
             'milestone(s) ', milestones, ', or stop_trial(). \n',
             'Milestone(s) of trial <', trial_name,
             '> that are not triggered yet: <',
             paste0(pending, collapse = ', '), '>. \n\n',
             private$get_seed_hint(),
             call. = FALSE)
      }

      invisible(NULL)
    },

    ## @description
    ## stop with an error if milestones that are not triggered yet wait for
    ## each other through at(), e.g., milestone <a> of a trial waits for
    ## milestone <b> of another trial, which waits for milestone <a>. None
    ## of them can be triggered. It is called when no milestone can be
    ## reached, see run_().
    check_circular_waits = function(){

      label <- function(trial_name, milestone_name){
        paste0('milestone <', milestone_name, '> of trial <', trial_name, '>')
      }

      ## milestones that every pending milestone waits for
      awaited <- list()
      for(trial_name in names(private$trials)){
        ## no milestone is triggered in a trial that is stopped
        if(private_of(private$trials[[trial_name]])$is_stopped()){
          next
        }
        pending <-
          private_of(private$listeners[[trial_name]])$get_pending_milestones()
        for(milestone_name in names(pending)){
          waits <- private_of(pending[[milestone_name]])$get_condition()$
            get_awaited_milestones()
          awaited[[label(trial_name, milestone_name)]] <- unique(vapply(
            waits,
            function(wait) label(wait[['trial']], wait[['milestone']]),
            character(1)))
        }
      }

      ## follow what a milestone waits for until a milestone is met again
      cleared <- character(0)
      find_circle <- function(milestone, path){
        if(milestone %in% path){
          return(c(path[match(milestone, path):length(path)], milestone))
        }
        if(milestone %in% cleared){
          return(NULL)
        }
        for(awaited_one in intersect(awaited[[milestone]], names(awaited))){
          circle <- find_circle(awaited_one, c(path, milestone))
          if(!is.null(circle)){
            return(circle)
          }
        }
        cleared <<- c(cleared, milestone)
        NULL
      }

      for(milestone in names(awaited)){
        circle <- find_circle(milestone, character(0))
        if(is.null(circle)){
          next
        }

        n <- length(circle)
        stop('Milestone(s) can never be triggered as they wait for each ',
             'other through at(): \n',
             paste0(circle[-n], ' waits for ', circle[-1], collapse = ', \n'),
             '. \n\n',
             private$get_seed_hint(),
             call. = FALSE)
      }

      invisible(NULL)
    },

    ## @description
    ## return a sentence telling how to replicate the current replicate.
    get_seed_hint = function(){
      seeds <- vapply(private$trials,
                      function(trial) trial$get_output('seed'),
                      numeric(1))
      paste0('To fully replicate the issue in debugging, set ',
             paste0('seed = <', seeds, '> in trial <', names(seeds), '>',
                    collapse = ', '),
             ', and create the trials one after another in this order ',
             '(trial() followed by add_arms()). ')
    },

    ## @description
    ## restore all trials and listeners to their as-designed state, with new
    ## seeds drawn one trial after another, for the next replicate.
    reset_trials_ = function(){
      for(i in seq_along(private$trials)){
        private_of(private$trials[[i]])$reset()
        private_of(private$listeners[[i]])$reset()
      }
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
          private$reset_trials_()
        }
      }

      private$write_output(outputs)

      if(!is.null(bar_id)){
        cli_progress_done(id = bar_id)
      }

    },

    ## @description
    ## run replicates on parallel workers. Trials and listeners are
    ## serialized together, and every worker builds controllers and a sync
    ## object of its own from the copies, see run_sync_on_worker().
    ## Outputs of workers are appended to the controllers in the order of
    ## workers, so that rows of the controllers still match.
    run_parallel_ = function(n, n_workers, silent, tidy){

      if(!requireNamespace("mirai", quietly = TRUE)){
        stop('Package "mirai" is required for parallel execution (n_workers > 1). ',
             'Install it with install.packages("mirai").')
      }

      ## make_arms_snapshot() has already been called in run(), so the
      ## snapshots are baked into the serialized bytes.
      pairs_raw <- serialize(
        lapply(seq_along(private$trials),
               function(i){
                 list(private$trials[[i]]$clone(deep = TRUE),
                      private$listeners[[i]]$clone(deep = TRUE))
               }),
        NULL)

      reps_per_worker <- rep(floor(n / n_workers), n_workers)
      remainder <- n %% n_workers
      if(remainder > 0){
        reps_per_worker[1:remainder] <- reps_per_worker[1:remainder] + 1L
      }
      ## a worker without replicate is not launched
      reps_per_worker <- reps_per_worker[reps_per_worker > 0]
      n_workers <- length(reps_per_worker)

      with(
        mirai::daemons(n_workers),
        {
          tasks <- vector("list", n_workers)
          for(i in seq_len(n_workers)){
            tasks[[i]] <- mirai::mirai(
              {
                ## attached for action functions defined by users, which
                ## call functions of the package
                library(TrialSimulator)
                run_sync_on_worker(pairs_raw, reps, silent, tidy)
              },
              run_sync_on_worker = run_sync_on_worker,
              pairs_raw = pairs_raw,
              reps = reps_per_worker[i],
              silent = silent,
              tidy = tidy
            )
          }

          ## Collect results; fail-fast on first error
          for(i in seq_len(n_workers)){
            result <- mirai::call_mirai(tasks[[i]])$data

            ## Unexpected worker-level failure (e.g. package not found,
            ## serialization issue)
            if(mirai::is_error_value(result)){
              stop('Worker <', i, '> failed unexpectedly: ', result)
            }

            ## matched with the controllers by trial names
            private$write_output(list(result$outputs))

            ## Expected simulation error (from stop() in user action functions)
            if(!is.null(result$error)){
              stop(result$error)
            }
          }
        }
      )

      RNGkind('default')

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
           private_of(private$trials[[name]])$has_been_run()){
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
        if(ctrl$has_run || private_of(private$trials[[name]])$has_been_run()){
          stop('Trial <', name, '> has already been run and is no longer ',
               'in its as-designed state. Call reset() of the object ',
               'returned by sync() before running a new simulation. ')
        }
      }

      stopifnot(is.logical(tidy) && length(tidy) == 1 && !is.na(tidy))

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
        private_of(private$listeners[[i]])$reset()
        private_of(private$trials[[i]])$make_arms_snapshot()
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

      if(n_workers == 1){
        private$run_sequential_(n, plot_event, silent, tidy)
      }else{
        private$run_parallel_(n, n_workers, silent, tidy)
      }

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

## Run replicates of trials of a sync object on a parallel worker. It is
## defined in the package namespace, so that it is shipped to the worker
## with access to internal functions of the package.
## @param pairs_raw serialized list of trial and listener pairs.
## @param reps number of replicates to run on the worker.
## @return a list of outputs, one data frame per trial named by trial
## names, and the error message (NULL if no error).
run_sync_on_worker <- function(pairs_raw, reps, silent, tidy){

  ## see comments in run_controller_on_worker()
  RNGkind('default')

  pairs <- unserialize(pairs_raw)
  controllers <- lapply(pairs, function(pair) controller(pair[[1]], pair[[2]]))
  sim <- do.call(sync, controllers)

  ## trials come with the seeds of the main process; draw new ones so that
  ## workers do not repeat the same first replicate
  private_of(sim)$reset_trials_()

  error_msg <- tryCatch(
    {
      sim$run(n = reps, n_workers = 1, plot_event = FALSE,
              silent = silent, tidy = tidy)
      NULL
    },
    error = function(e) e$message
  )

  list(outputs = lapply(private_of(sim)$controllers,
                        function(ctrl) ctrl$get_output(simplify = FALSE)),
       error = error_msg)
}
