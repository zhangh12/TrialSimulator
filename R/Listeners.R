#' Class of Listener
#' @description
#' Create a class of listener. A listener monitors the trial while checking
#' condition of pre-defined milestones. Actions are triggered and executed
#' automatically.
#'
#' Public methods in this R6 class are used in developing
#' this package. Thus, we have to export the whole R6 class which exposures all
#' public methods. However, only the public methods in the list below are
#' useful to end users.
#'
#' \itemize{
#' \item \code{$add_milestones()} register milestone(s) with the listener.
#' \item \code{$get_milestone_names()} return names of registered milestones.
#' }
#'
#' \strong{Internal machinery.} The remaining public methods
#' (\code{$monitor()}, \code{$mute()} and \code{$reset()}) are public only
#' because they are invoked on a listener object by other components of the
#' package (controllers), which R6 cannot grant through private members.
#' Users should not call them directly.
#'
#' @docType class
#' @examples
#' ##
#' @return an \code{R6Class} generator object; use \code{listener()} to create a listener.
#'
#' @export
Listeners <- R6::R6Class(
  'Listeners',

  private = list(
    milestones = list(),
    silent = FALSE,

    ## trigger times of not-yet-triggered milestones that are already
    ## computed, and the state of the trial they were computed on. See
    ## next_milestone().
    probed = list(),
    probed_on = NULL,

    ## @description
    ## return the milestone to be triggered next, i.e., the one with the
    ## earliest trigger time among those neither triggered nor cancelled,
    ## in a list with its trigger time. \code{NULL} if none is left.
    ##
    ## Trigger times are computed once and reused as long as the trial is
    ## not altered by an action (see Trials$get_condition_state()) and the
    ## milestone is not updated, so that a trial without adaptation
    ## evaluates each condition only once.
    ##
    ## If no remaining milestone can be reached, the first of them is
    ## returned, so that triggering it raises the error with its own
    ## diagnostic. \code{time} is returned as \code{NULL} whenever the
    ## condition should be evaluated again when the milestone is triggered,
    ## so that its warnings or errors are raised; \code{probed_time} is
    ## always returned, \code{Inf} if the milestone cannot be reached.
    ## \code{in_vain} holds milestones that can never be triggered because
    ## of other trials, in a list named by them of what they wait for, see
    ## \code{Condition$get_vain_waits()}.
    ## @param trial a \code{Trial} object.
    next_milestone = function(trial){

      pending <- private$get_pending_milestones()

      if(length(pending) == 0){
        return(NULL)
      }

      state <- private_of(trial)$get_condition_state()
      if(!identical(state, private$probed_on)){
        private$probed <- list()
        private$probed_on <- state
      }

      for(name in setdiff(names(pending), names(private$probed))){
        private$probed[[name]] <-
          private_of(pending[[name]])$probe_trigger_time(trial)
      }

      times <- vapply(private$probed[names(pending)],
                      function(probe) probe$time, numeric(1))

      ## Among milestones that cannot be reached, find those that can
      ## never be triggered because what they wait for in another trial
      ## will not happen, e.g., a milestone of a trial that is stopped.
      ## It is an error unless the trial responds to it in time, see
      ## Syncs$run_().
      in_vain <- list()
      if(any(is.infinite(times)) && !is.null(private_of(trial)$peers)){
        for(name in names(pending)[is.infinite(times)]){
          if(is.null(private$probed[[name]]$vain_waits)){
            private$probed[[name]]$vain_waits <-
              private_of(pending[[name]])$get_vain_waits(trial)
          }
          if(length(private$probed[[name]]$vain_waits) > 0){
            in_vain[[name]] <- private$probed[[name]]$vain_waits
          }
        }
      }

      ## Among milestones due at the earliest time, one that waits for a
      ## milestone of another trial (see at()) goes after the others; then
      ## the order of registration decides.
      earliest <- names(pending)[times == min(times)]
      waiting <- FALSE
      if(length(earliest) > 1 || !is.null(private_of(trial)$peers)){
        waiting <- vapply(pending[earliest],
                          function(milestone){
                            private_of(milestone)$is_waiting(trial)
                          },
                          logical(1))
      }
      name <- earliest[order(waiting)][1]
      probe <- private$probed[[name]]

      list(milestone = pending[[name]],
           probed_time = probe$time,
           waiting = waiting[order(waiting)][1],
           time = if(probe$clean) probe$time else NULL,
           in_vain = in_vain)
    },

    ## @description
    ## prepare the listener for a replicate of a trial. monitor() is made of
    ## start_monitoring(), repeated calls of trigger_next(), and
    ## stop_monitoring(). sync() calls them directly, to trigger milestones
    ## of several trials in the order of time, one at a time.
    ## @param trial a \code{Trial} object.
    start_monitoring = function(trial){

      if(!trial$has_arm()){
        stop('No arm is found in trial <', private_of(trial)$get_name(), '>. ',
             'Make sure that Trial$add_arms() has been executed before running the trial. ')
      }

      for(milestone in private$milestones){
        tryCatch(
          private_of(milestone)$get_condition()$validate(trial),
          error = function(e){
            stop('Triggering condition of milestone <', private_of(milestone)$get_name(),
                 '> of trial <', private_of(trial)$get_name(), '>: ',
                 e$message, call. = FALSE)
          }
        )
      }

      ## probed trigger times hold a reference to trial data
      private$forget_probed()

      invisible(NULL)
    },

    ## @description
    ## release what the listener holds for the replicate just executed.
    stop_monitoring = function(){
      private$forget_probed()
      invisible(NULL)
    },

    ## @description
    ## return the time of the milestone to be triggered next, in a list of
    ## \code{time}, \code{waiting} and \code{in_vain}. \code{time} is
    ## \code{Inf} if no remaining milestone can be reached; \code{NA} if
    ## there is nothing to trigger, i.e., all milestones have been
    ## triggered or cancelled, or the trial is stopped. \code{waiting} is
    ## \code{TRUE} if that milestone waits for a milestone of another
    ## trial that is not triggered yet, see \code{at()}. \code{in_vain}
    ## holds milestones that can never be triggered because of other
    ## trials, see \code{next_milestone()}.
    ## @param trial a \code{Trial} object.
    next_trigger_time = function(trial){

      if(private_of(trial)$is_stopped()){
        return(list(time = NA_real_, waiting = FALSE))
      }

      next_one <- private$next_milestone(trial)
      if(is.null(next_one)){
        return(list(time = NA_real_, waiting = FALSE))
      }

      list(time = next_one$probed_time, waiting = next_one$waiting,
           in_vain = next_one$in_vain)
    },

    ## @description
    ## return the time of a milestone: the time it was triggered, or the
    ## time its condition would be met given the current state of the
    ## trial. It serves conditions created by \code{at()} in other trials.
    ## @param name character. Name of a milestone.
    ## @param trial a \code{Trial} object, the trial this listener monitors.
    ## @return a list of \code{time}, \code{triggered} and
    ## \code{cancelled_at}. \code{time} is \code{Inf} for a milestone that
    ## is cancelled or is not triggered when the trial is stopped.
    ## \code{cancelled_at} is the name of the milestone at which it is
    ## cancelled, \code{NULL} if it is not cancelled.
    probe_milestone = function(name, trial){

      milestone <- private$milestones[[name]]
      if(is.null(milestone)){
        stop('Milestone <', name, '> is not registered with trial <',
             private_of(trial)$get_name(), '>. Registered milestone(s): <',
             paste0(names(private$milestones), collapse = ', '), '>. ')
      }

      if(name %in% names(trial$get_milestone_time())){
        return(list(time = unname(trial$get_milestone_time(name)),
                    triggered = TRUE))
      }

      if(private_of(milestone)$is_cancelled()){
        return(list(time = Inf, triggered = FALSE,
                    cancelled_at = private_of(milestone)$get_cancelled_at()))
      }

      ## no milestone is triggered in a trial after it is stopped
      if(private_of(trial)$is_stopped()){
        return(list(time = Inf, triggered = FALSE))
      }

      list(time = private_of(milestone)$probe_trigger_time(trial)$time,
           triggered = FALSE)
    },

    ## @description
    ## return triggering conditions in effect of all milestones;
    ## \code{NULL} for a milestone that is cancelled.
    get_conditions = function(){
      lapply(private$milestones,
             function(milestone) private_of(milestone)$get_condition())
    },

    ## @description
    ## trigger the next milestone.
    ##
    ## Milestones are triggered in the order of time, which is determined
    ## as the trial goes: an action can change when the remaining
    ## milestones are triggered (arms removed, sample size or accrual rate
    ## changed, milestones updated, etc.). The trigger time of every
    ## remaining milestone is probed on the current trial, and the earliest
    ## one is triggered. Conditions are evaluated on data that are already
    ## generated, and an action cannot alter anything before the time it is
    ## executed, so no remaining milestone can turn out to be earlier than
    ## the one picked. Ties are broken by the order of registration.
    ## @param trial a \code{Trial} object.
    ## @return \code{TRUE} if a milestone is triggered, \code{FALSE} if
    ## there is nothing to trigger.
    trigger_next = function(trial){

      if(private_of(trial)$is_stopped()){
        return(FALSE)
      }

      ## trials run by sync() print their messages and warnings in turn, so
      ## each of them is labeled with the name of its trial
      if(length(private_of(trial)$peers) > 1){
        return(with_trial_name(private$trigger_next_(trial),
                               private_of(trial)$get_name()))
      }

      private$trigger_next_(trial)
    },

    ## @description
    ## the body of trigger_next().
    ## @param trial a \code{Trial} object.
    trigger_next_ = function(trial){

      next_one <- private$next_milestone(trial)
      if(is.null(next_one)){
        return(FALSE)
      }
      milestone <- next_one$milestone

      tryCatch(
        {
          private_of(milestone)$trigger_milestone(trial, next_one$time)

          ## apply milestone updates and cancellations requested by the
          ## action just executed through Trials$update_milestone() and
          ## Trials$cancel_milestone(). The trial object serves as
          ## the mailbox between the action function (which can only reach
          ## the trial) and this listener (which owns the milestones):
          ## requests are queued during the action and consumed here,
          ## right after the action returns and before the loop moves on,
          ## so an update to the very next milestone is already in effect
          ## when it is evaluated.
          for(request in trial$pop_milestone_updates()){
            cancel <- isTRUE(request$cancel)
            target <- private$milestones[[request$name]]
            if(is.null(target)){
              stop('Milestone <', request$name,
                   '> is not registered with the trial and thus cannot ',
                   'be ', if(cancel) 'cancelled' else 'modified',
                   ' in milestone <', request$requested_by,
                   '>. Registered milestone(s): <',
                   paste0(names(private$milestones), collapse = ', '),
                   '>. ')
            }
            if(private_of(target)$get_trigger_status()){
              stop(if(cancel) 'cancel_milestone' else 'update_milestone',
                   '() called in the action function of ',
                   'milestone <', request$requested_by, '>: milestone <',
                   request$name,
                   '> has already been triggered and cannot be ',
                   if(cancel) 'cancelled' else 'updated', '. ')
            }
            if(private_of(target)$is_cancelled()){
              ## cancelling a milestone again changes nothing
              if(cancel){
                next
              }
              stop('update_milestone() called in the action function of ',
                   'milestone <', request$requested_by, '>: milestone <',
                   request$name, '> is cancelled and cannot be updated. ')
            }
            if(cancel){
              private_of(target)$cancel(at = request$requested_by)
              private$probed[[request$name]] <- NULL
              private_of(trial)$save_untriggered_milestones(request$name)

              if(!private$silent){
                message('Milestone <', request$name, '> is cancelled at ',
                        'milestone <', request$requested_by,
                        '> and will not be triggered. ')
              }
              next
            }
            if(!is.null(request$when)){
              private_of(target)$set_trigger_condition(request$when)
              private$probed[[request$name]] <- NULL
            }
            if(!is.null(request$action)){
              private_of(target)$set_action_function(request$action,
                                         request$action_args)
            }
          }

          ## stop_trial() was called in the action just executed:
          ## remaining milestones are not triggered, and their time is
          ## recorded as Inf.
          if(private_of(trial)$is_stopped()){
            untriggered <- names(private$get_pending_milestones())
            private_of(trial)$save_untriggered_milestones(untriggered)

            if(!private$silent && length(untriggered) > 0){
              message('Milestone(s) <',
                      paste0(untriggered, collapse = ', '),
                      '> are not triggered as the trial is stopped. ')
            }
          }
        },
        error = function(e){
          trial$save(e$message, 'error_message', overwrite = TRUE)

          peers <- private_of(trial)$peers
          if(length(peers) > 1){
            ## trials run by sync(): the replicate is determined by seeds of
            ## all trials
            where <- paste0('> of trial <', private_of(trial)$get_name())
            seed_hint <- paste0(
              'To fully replicate the issue in debugging, set ',
              paste0('seed = <',
                     vapply(peers, function(peer) peer$get_output('seed'),
                            numeric(1)),
                     '> in trial <', names(peers), '>', collapse = ', '),
              ', and create the trials one after another in this order ',
              '(trial() followed by add_arms()). ')
          }else{
            where <- ''
            seed_hint <- paste0(
              'To fully replicate the issue in debugging, set seed = <',
              trial$get_output('seed'), '> in trial(...). ')
          }

          stop('Error in executing action function of milestone <',
               private_of(milestone)$get_name(), where, '>: \n',
               e$message, '\n\n',
               'Please set a breakpoint in its action function to debug it. \n',
               'The browser() function can be helpful for a step-by-step diagnosis. \n',
               seed_hint)
        }
      )

      TRUE
    },

    ## @description
    ## return milestones that are neither triggered nor cancelled
    get_pending_milestones = function(){
      Filter(function(milestone) private_of(milestone)$is_pending(),
             private$milestones)
    },

    ## @description
    ## discard trigger times computed by next_milestone()
    forget_probed = function(){
      private$probed <- list()
      private$probed_on <- NULL
    },

    ## @description
    ## return registered milestones
    ## @param milestone_name return \code{Milestone} object with given name(s).
    ## If \code{NULL}, all registered milestones are returned.
    get_milestones = function(milestone_name = NULL){
      if(is.null(milestone_name)){
        return(private$milestones)
      }

      if(!(milestone_name %in% names(private$milestones))){
        stop('Milestone <', milestone_name, '> is not registered. ')
      }

      return(private$milestones[[milestone_name]])
    }
  ),

  public = list(

    #' @description
    #' initialize a listener
    #' @param silent logical. \code{TRUE} to mute messages.
    initialize = function(silent = FALSE){
      stopifnot(is.logical(silent))
      private$silent <- silent
      private$milestones <- list()
    },

    #' @description
    #' register milestones with listener. Milestones are triggered in the
    #' order of time, which is determined as the trial goes, so they can be
    #' registered in any order. Milestones triggered at the same time are
    #' executed in the order of registration.
    #' @param ... one or more objects returned from \code{milestone()}.
    #'
    #' @examples
        #' listener <- listener()
        #' interim <- milestone(name = 'interim',
        #'                      when = eventNumber('endpoint', n = 100)
        #'                     )
        #' final <- milestone(name = 'final',
        #'                    when = calendarTime(time = 24)
        #'                   )
        #' listener$add_milestones(interim, final)
        #'
    add_milestones = function(...){
      milestone_list <- list(...)

      for(milestone in milestone_list){
        stopifnot(inherits(milestone, 'Milestones'))
        if(private_of(milestone)$get_name() %in% names(private$milestones)){
          stop('Listener has milestone <', private_of(milestone)$get_name(), '> already. ',
               'A registered milestone cannot be over-written. ',
               'Use a different name, create a new listener, or update a ',
               'not-yet-triggered milestone within an action function ',
               'through update_milestone(). ')
        }
        private$milestones[[private_of(milestone)$get_name()]] <- milestone

        if(!private$silent){
          message('A milestone <', private_of(milestone)$get_name(), '> is registered. ')
        }
      }
    },

    #' @description
    #' return names of registered milestones
    get_milestone_names = function(){

      names <- NULL
      for(milestone in private$milestones){
        names <- c(names, private_of(milestone)$get_name())
      }
      return(names)

    },

    ## ---- internal machinery (called by other components; not for users) -----

    #' @description
    #' \strong{INTERNAL MACHINERY: DO NOT CALL THIS METHOD DIRECTLY.}
    #'
    #' scan, check, and trigger registered milestones.
    #' Milestones are triggered in the order of time. Ties are broken by
    #' the order of registration.
    #' @param trial a \code{Trial} object.
    monitor = function(trial){

      private$start_monitoring(trial)
      on.exit(private$stop_monitoring(), add = TRUE)

      while(private$trigger_next(trial)){}

      invisible(NULL)
    },

    #' @description
    #' \strong{INTERNAL MACHINERY: DO NOT CALL THIS METHOD DIRECTLY.}
    #'
    #' mute all messages (not including warnings)
    #' @param silent logical.
    mute = function(silent){
      private$silent <- silent
      for(milestone in private$get_milestones()){
        private_of(milestone)$mute(private$silent)
      }
    },

    #' @description
    #' \strong{INTERNAL MACHINERY: DO NOT CALL THIS METHOD DIRECTLY.}
    #'
    #' reset all milestones registered to the listener. Usually, this is called
    #' before a controller can run additional replicates of simulation.
    reset = function(){
      milestones <- private$get_milestones()
      for(milestone in milestones){
        private_of(milestone)$reset()
      }
    }
  )

)
