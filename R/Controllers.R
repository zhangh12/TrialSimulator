#' Class of Controller
#' @description
#' Create a class of controller to run a trial.
#'
#' Public methods in this R6 class are used in developing
#' this package. Thus, we have to export the whole R6 class which exposures all
#' public methods. However, only the public methods in the list below are
#' useful to end users.
#'
#' \itemize{
#' \item \code{$run()} run trial simulation, sequentially or in parallel.
#' It cannot be called twice on a controller unless \code{$reset()} is
#' called in between.
#' \item \code{$get_output()} return a data frame of all outputs saved
#' during simulation.
#' \item \code{$reset()} reset the trial and listener registered to the
#' controller before starting a new simulation with \code{$run()}.
#' }
#'
#' @docType class
#' @examples
#' ##
#' @return an \code{R6Class} generator object; use \code{controller()} to create a controller.
#'
#' @export
Controllers <- R6::R6Class(
  'Controllers',

  private = list(
    trial = NULL,
    listener = NULL,
    silent = FALSE,
    tidy = FALSE,
    output = NULL,

    ## TRUE once run() has been called (successfully or not); cleared by
    ## reset(). run() refuses to start when TRUE, because the trial is no
    ## longer in its as-designed state.
    has_run = FALSE,

    ## @description
    ## return listener in a controller.
    get_listener = function(){
      private$listener
    },

    ## @description
    ## return trial in a controller.
    get_trial = function(){
      private$trial
    },

    ## @description
    ## mute all messages (not including warnings).
    mute = function(){
      private_of(private$get_trial())$mute(private$silent)
      private_of(private$get_listener())$mute(private$silent)
    },

    run_ = function(plot_event = TRUE, silent = FALSE){

      private$silent <- silent
      private$mute()
      ## re-applied at every replicate, like mute(): private_of(trial)$reset() restores
      ## the snapshot value of the underlying field between replicates.
      private_of(private$get_trial())$tidy_output(private$tidy)

      private_of(private$get_listener())$monitor(private$get_trial())
      if(plot_event){
        private_of(private$get_trial())$event_plot()
      }

    },

    run_sequential_ = function(n, plot_event, silent){

      ## A progress bar is displayed only when silent = TRUE, otherwise
      ## milestone messages would break its display. It is activated on
      ## the fly only when projected remaining time exceeds 1 minute,
      ## so that a quick simulation never launches a bar. Replicate 1 is
      ## excluded from the projection once later replicates are available
      ## because it can be slowed down by lazy loading and byte-compilation.
      ## Once activated, the bar stays until the last replicate even if
      ## projected remaining time drops below the threshold later on.
      eta_threshold <- 60 ## seconds
      bar_id <- NULL
      t0 <- Sys.time()
      t1 <- NULL ## completion time of replicate 1

      ## Per-replicate outputs are collected in a list and row-bound once
      ## at the end (or on error). Calling bind_rows() after every
      ## replicate costs a fixed ~1 ms per call, which is a sizable share of
      ## a light replicate; binding once amortizes it.
      outputs <- vector('list', n)

      for(idx in 1:n){
        tryCatch(
          expr = {
            private$run_(plot_event, silent)
          },

          error = function(e){
            private$get_trial()$save(e$message, 'error_message', overwrite = TRUE)
            outputs[[idx]] <<- private$get_trial()$get_output()
            private$output <- bind_rows(private$output, bind_rows(outputs))
            stop(e$message)
          }
        )

        outputs[[idx]] <- private$get_trial()$get_output()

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
          self$reset()
        }
      }

      private$output <- bind_rows(private$output, bind_rows(outputs))

      if(!is.null(bar_id)){
        cli_progress_done(id = bar_id)
      }

    },

    run_parallel_ = function(n, n_workers, silent){

      if(!requireNamespace("mirai", quietly = TRUE)){
        stop('Package "mirai" is required for parallel execution (n_workers > 1). ',
             'Install it with install.packages("mirai").')
      }

      ## Serialize trial and listener once; workers will deserialize
      ## independent copies. make_arms_snapshot() has already been called
      ## in run(), so the snapshot is baked into the serialized bytes.
      trial_raw <- serialize(private$get_trial()$clone(deep = TRUE), NULL)
      listener_raw <- serialize(private$get_listener()$clone(deep = TRUE), NULL)

      ## Distribute replicates evenly across workers
      reps_per_worker <- rep(floor(n / n_workers), n_workers)
      remainder <- n %% n_workers
      if(remainder > 0){
        reps_per_worker[1:remainder] <- reps_per_worker[1:remainder] + 1L
      }

      with(
        mirai::daemons(n_workers),
        {
          ## Submit all tasks
          tasks <- vector("list", n_workers)
          for(i in seq_len(n_workers)){
            tasks[[i]] <- mirai::mirai(
              {
                ## attached for action functions defined by users, which
                ## call functions of the package
                library(TrialSimulator)
                run_controller_on_worker(trial_raw, listener_raw, reps,
                                         silent, tidy)
              },
              run_controller_on_worker = run_controller_on_worker,
              trial_raw = trial_raw,
              listener_raw = listener_raw,
              reps = reps_per_worker[i],
              silent = silent,
              tidy = private$tidy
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

            private$output <- bind_rows(private$output, result$output)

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
    #' initialize a controller of the trial
    #' @param trial a trial object returned from \code{trial()}.
    #' @param listener a listener object returned from \code{listener()}.
    initialize = function(trial, listener){
      stopifnot(inherits(trial, 'Trials'))
      stopifnot(inherits(listener, 'Listeners'))
      private$trial <- trial
      private$listener <- listener
      private$silent <- FALSE
    },

    #' @description
    #' reset the trial and listener registered to the controller so that a
    #' new simulation can be started with \code{controller$run()}. The trial
    #' and the milestones are restored to their as-designed version.
    #'
    reset = function(){
      private_of(private$get_trial())$reset()
      private_of(private$get_listener())$reset()
      private$has_run <- FALSE
    },

    #' @description
    #' return a data frame of all current outputs saved by calling \code{save()}.
    #' @param cols character vector. Columns to be returned from the data frame
    #' of simulation outputs. If \code{NULL}, all columns are returned.
    #' @param simplify logical. Return vector rather than a data frame of one
    #' column when \code{length(cols) == 1} and \code{simplify == TRUE}.
    #' @param tidy logical. \code{TrialSimulator} automatically records a set
    #' of standard outputs at milestones, even when \code{doNothing} is used
    #' as action functions. These includes time of triggering milestones,
    #' number of observed events for time-to-event endpoints, and number of
    #' non-missing readouts for non-TTE endpoints
    #' (see \code{vignette('actionFunctions')}). This usually mean a large
    #' number of columns in outputs. If users have no intent to summarize a
    #' trial on these columns, setting \code{tidy = TRUE} can eliminate these
    #' columns from \code{get_output()}. This is useful to reduced the size of
    #' output data frame when a large number of replicates are done for
    #' simulation. Note that currently we use regex
    #' \code{"^n_events_<.*?>_<.*?>$"} and
    #' \code{"^milestone_time_<.*?>$"} to match columns to be eliminated.
    #' If users plan to use \code{tidy = TRUE}, caution is needed when naming
    #' custom outputs in \code{save()}. Default \code{FALSE}.
    get_output = function(cols = NULL, simplify = TRUE, tidy = FALSE){
      if(is.null(cols)){
        cols <- colnames(private$output)
      }

      if(!all(cols %in% names(private$output))){
        stop('Columns <', paste0(setdiff(cols, names(private$output)), collapse = ', '),
             '> are not found in trial$output. Check if there is a typo. ')
      }

      ret <- private$output[, cols, drop = FALSE]

      if(tidy){
        ret <- ret %>%
          select(!matches("^n_events_<.*?>_<.*?>$")) %>%
          select(!matches("^milestone_time_<.*?>$"))
      }

      if(simplify && ncol(ret) == 1){
        return(ret[, 1])
      }else{
        return(ret)
      }
    },

    #' @description
    #' run trial simulation. It cannot be called again on the same
    #' controller unless \code{reset()} is called first.
    #' @param n integer. Number of replicates of simulation.
    #' \code{n = 1} by default. Simulation results can be accessed by
    #' \code{controller$get_output()}.
    #' @param n_workers integer. Number of parallel workers. When
    #' \code{n_workers = 1} (default), replicates are run sequentially.
    #' When \code{n_workers > 1}, replicates are distributed across
    #' parallel workers using the \code{mirai} package, which must be
    #' installed separately. Each worker receives a serialized copy of
    #' the trial and listener objects and runs its share of replicates
    #' independently. If any replicate encounters an error, execution
    #' stops and already-collected results are preserved in
    #' \code{$get_output()}. To debug, manually set \code{seed} in
    #' \code{trial()} and \code{n_workers = 1} in \code{run()} for reproduced
    #' results. Note that optimal \code{n_workers} may not be
    #' \code{parallel::detectCores()}. For example, Macbook with M1/M2/M3 chips
    #' may have performance cores and efficiency cores. To achieve the best
    #' parallel performance, one may want to use the performance cores only.
    #' For a M1 laptop with 4 performance cores, \code{n_workers = 3} may give
    #' the best performance.
    #' @param plot_event logical. Create event plot if \code{TRUE}. Forced to
    #' \code{FALSE} when \code{n > 1} or \code{n_workers > 1}.
    #' @param silent logical. \code{TRUE} if muting all messages during a
    #' trial. Note that warning messages are still displayed. When
    #' \code{silent = TRUE} and replicates are run sequentially
    #' (\code{n_workers = 1}), a progress bar is displayed automatically
    #' if the simulation is expected to take more than 1 minute.
    #' @param tidy logical. If \code{TRUE}, the per-arm event count table
    #' (output column \code{n_events_<milestone>_<arms>}) is not saved at
    #' milestones; the per-endpoint totals and milestone times are still
    #' saved. Saving that table is the most expensive part of the standard
    #' outputs, so \code{tidy = TRUE} is recommended for a large number of
    #' replicates unless the per-arm counts are needed in the summary. This
    #' differs from \code{tidy} in \code{$get_output()}, which removes all
    #' standard columns from the returned data frame after the fact.
    #' Default \code{FALSE}.
    run = function(n = 1, n_workers = 1, plot_event = TRUE, silent = FALSE,
                   tidy = FALSE){

      if(private$has_run){
        stop('run() has already been called on this controller. ',
             'Call reset() before running a new simulation. ')
      }

      ## the has_run flag lives on the controller, so an already-run trial
      ## wrapped in a NEW controller would get here with the dirty state of
      ## its last replicate; without this guard it fails later at the first
      ## milestone with a misleading message (or worse, snapshots the
      ## mutated arms).
      if(private_of(private$get_trial())$has_been_run()){
        stop('The trial registered to this controller has already been ',
             'run and is no longer in its as-designed state. ',
             'Call reset() on a controller of this trial before running ',
             'a new simulation. ')
      }

      stopifnot(is.logical(tidy) && length(tidy) == 1 && !is.na(tidy))
      private$tidy <- tidy

      ## stamp on exit so that a failed run also counts: the trial is no
      ## longer in its as-designed state and must be reset() before another
      ## run(). on.exit is required because reset() between replicates in
      ## run_sequential_() clears the flag while the run is still going.
      on.exit(private$has_run <- TRUE, add = TRUE)

      ## a listener may be reused from an earlier controller in the same
      ## session; restore its milestones to the as-designed state (triggered
      ## flag cleared, original condition/action) so stale state cannot
      ## silently suppress milestones. A no-op for a fresh listener.
      private_of(private$get_listener())$reset()

      private_of(private$get_trial())$make_arms_snapshot()
      private$output <- NULL

      if(plot_event){
        if(n > 1 || n_workers > 1){
          plot_event <- FALSE
          if(!silent){
            warning('plot_event is forced to FALSE for parallel execution or when n > 1.',
                    immediate. = TRUE)
          }
        }
      }

      if(n_workers == 1){
        private$run_sequential_(n, plot_event, silent)
      }else{
        private$run_parallel_(n, n_workers, silent)
      }
    }
  )

)

## Run replicates of a trial on a parallel worker. It is defined in the
## package namespace, so that it is shipped to the worker with access to
## internal functions of the package.
## @param trial_raw,listener_raw serialized trial and listener.
## @param reps number of replicates to run on the worker.
## @return a list of the output data frame and the error message (NULL if
## no error).
run_controller_on_worker <- function(trial_raw, listener_raw, reps, silent,
                                     tidy){

  trial <- unserialize(trial_raw)
  listener <- unserialize(listener_raw)

  outputs <- vector('list', reps)
  error_msg <- NULL

  ## R uses Mersenne-Twister streams by default to generate
  ## random numbers, which theoretically is not safe for parallel,
  ## but the chance of getting wrong is low given the extremely
  ## long period it has (2^19937 - 1).
  ## The packages parallel and mirai use L'Ecuyer-CMRG streams.
  ## The reason why I use Mersenne-Twister:
  ## 1.
  RNGkind('default')
  for(j in seq_len(reps)){
    private_of(trial)$reset()
    private_of(listener)$reset()

    private_of(trial)$mute(silent)
    private_of(listener)$mute(silent)
    private_of(trial)$tidy_output(tidy)

    run_ok <- tryCatch(
      {
        private_of(listener)$monitor(trial)
        TRUE
      },
      error = function(e){
        trial$save(e$message, 'error_message', overwrite = TRUE)
        error_msg <<- e$message
        FALSE
      }
    )

    outputs[[j]] <- trial$get_output()

    if(!run_ok) break
  }

  list(output = dplyr::bind_rows(outputs), error = error_msg)
}
