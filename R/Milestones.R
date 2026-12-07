#' Class of Milestones
#' @description
#' Create a class of milestone. A milestone means the time point to take an action,
#' e.g., carrying out (futility, interim, final) analysis for
#' adding/removing arms, or stopping a trial early.
#' It can also be any more general time point where trial
#' data is used in decision making or adaptation. For example, one can define a
#' milestone for changing randomization scheme, sample size re-assessment, trial
#' duration extension etc.
#'
#' Public methods in this R6 class are used in developing
#' this package. Thus, we have to export the whole R6 class which exposures all
#' public methods. However, \strong{none of the public methods on this page is
#' useful to end users}. Instead, refer to the
#' \href{https://zhangh12.github.io/TrialSimulator/articles/conditionSystem.html}{vignette}
#' to learn how to define milestones when performing simulation using
#' \code{TrialSimulator}.
#'
#' @docType class
#'
#' @return an \code{R6Class} generator object; use \code{milestone()} to create a milestone.
#'
#' @export
Milestones <- R6::R6Class(
  'Milestones',

  private = list(
    ## @description
    ## return the time at which the trigger condition would be met given the
    ## current state of the trial, without locking data or executing the
    ## action. The listener uses it to find the milestone to be triggered
    ## next. Warnings and errors are muted here; they are raised when the
    ## milestone is triggered.
    ## @param trial a \code{Trial} object.
    ## @return a list of \code{time} and \code{clean}. \code{time} is
    ## \code{Inf} if the condition cannot be met, or cannot be evaluated
    ## yet, e.g., when it refers to an arm to be added by another milestone.
    ## \code{clean} is \code{TRUE} if \code{time} is finite and no warning
    ## was raised, in which case \code{time} can be passed to
    ## \code{trigger_milestone()} as is.
    probe_trigger_time = function(trial){

      ## conditions created by at() can refer to each other in a circle
      if(private$probing){
        stop('Triggering condition of milestone <', self$get_name(),
             '> depends on itself through at(). ')
      }
      private$probing <- TRUE
      on.exit(private$probing <- FALSE, add = TRUE)

      clean <- TRUE
      time <- tryCatch(
        withCallingHandlers(
          as.numeric(private$get_trigger_condition()$get_trigger_time(trial)),
          warning = function(w){
            clean <<- FALSE
            invokeRestart('muffleWarning')
          }
        ),
        error = function(e) Inf
      )

      if(length(time) != 1 || is.na(time)){
        time <- Inf
      }

      list(time = time, clean = clean && is.finite(time))
    },

    ## @description
    ## return the trigger condition in effect; \code{NULL} if the
    ## milestone is cancelled.
    get_condition = function(){
      if(!is.null(private$cancelled_at)){
        return(NULL)
      }
      private$get_trigger_condition()
    },

    ## @description
    ## \code{TRUE} if the milestone waits for a milestone of another trial
    ## that is not triggered yet, see \code{at()}. It then goes after that
    ## milestone when both are due at the same time.
    ## @param trial a \code{Trial} object.
    is_waiting = function(trial){
      isTRUE(tryCatch(private$get_trigger_condition()$is_waiting(trial),
                      error = function(e) FALSE))
    },

    ## @description
    ## cancel the milestone in the current replicate: it will not be
    ## triggered. See \code{Trials$cancel_milestone()}.
    ## @param at character. Name of the milestone whose action function
    ## cancels it.
    cancel = function(at){
      private$cancelled_at <- at
      invisible(NULL)
    },

    ## @description
    ## \code{TRUE} if the milestone is cancelled in the current replicate.
    is_cancelled = function(){
      !is.null(private$cancelled_at)
    },

    ## @description
    ## \code{TRUE} if the milestone is neither triggered nor cancelled.
    is_pending = function(){
      !private$triggered && is.null(private$cancelled_at)
    },

    ## @description
    ## return the name of the milestone whose action function cancels this
    ## milestone in the current replicate; \code{NULL} if it is not
    ## cancelled.
    get_cancelled_at = function(){
      private$cancelled_at
    },

    ## @description
    ## return what the trigger condition waits for in other trials that
    ## will never happen, see \code{Condition$get_vain_waits()}. The
    ## milestone can never be triggered if it is not empty.
    ## @param trial a \code{Trial} object.
    get_vain_waits = function(trial){
      tryCatch(private$get_trigger_condition()$get_vain_waits(trial),
               error = function(e) list())
    },

    ## TRUE while probe_trigger_time() is running
    probing = FALSE,

    ## name of the milestone whose action function cancels this milestone
    ## in the current replicate; NULL if it is not cancelled. See cancel()
    cancelled_at = NULL,

    name = NULL,
    type = NULL,
    trigger_condition = NULL,
    action = NULL,
    action_args = list(),
    triggered = FALSE, ## logical. Whether this milestone has been triggered
                      ## (to avoid repeated execution)
    silent = FALSE,

    ## as-designed trigger condition and action, fixed at construction.
    ## reset() unconditionally restores them between simulation replicates,
    ## undoing any in-run replacement made through set_trigger_condition()
    ## or set_action_function() (i.e., via Trials$update_milestone() within
    ## an action function), so that every replicate starts from the
    ## original design.
    original_trigger_condition = NULL,
    original_action = NULL,
    original_action_args = list(),

    ## shared validation of an action function and its fixed arguments;
    ## used by initialize() and set_action_function()
    validate_action = function(action, dots, name){
      if(!is.function(action)){
        stop('The action of milestone <', name, '> must be a function. ',
             'Use doNothing if no action is intended. ')
      }

      if(length(dots) && (is.null(names(dots)) || any(names(dots) == ''))){
        stop('All extra arguments to milestone(...) must be named; ',
             'they are passed to `action`.')
      }

      args_in_action <- names(formals(action))
      if(length(args_in_action) == 0 || args_in_action[1] != 'trial'){
        stop('Action function of milestone <', name, '> must have ',
             '\'trial\' as its first argument.')
      }

      if(!('...' %in% args_in_action)){
        allowed_args <- setdiff(args_in_action, 'trial')
        unknown_args <- setdiff(names(dots), allowed_args)
        if(length(unknown_args)){
          stop('Unknown argument(s) <',
               paste0(unknown_args, collapse = ', '),
               '> in the action function of milestone <',
               name, '>. ')
        }

        req_mask <- vapply(formals(action)[allowed_args],
                           function(x)
                             identical(x, quote(expr=)), logical(1))
        required <- allowed_args[req_mask]
        missing_req <- setdiff(required, names(dots))
        if(length(missing_req)){
          stop('Missing required argument(s) <',
               paste0(missing_req, collapse = ', '),
               '> in action function of milestone <',
               name, '>. ')
        }
      }

      invisible(NULL)
    },

    ## @description
    ## execute action function
    ## @param trial a \code{Trial} object.
    execute_action = function(trial){

      action <- do.call(private$get_action(), c(list(trial), private$action_args))

      if(!private$silent && !is.null(action)){
        message('Action for milestone <', self$get_name(), '> is executed. ')
      }

    },

    ## @description
    ## return type(s) of milestone
    get_type = function(){
      private$type
    },

    ## @description
    ## return trigger_condition function
    get_trigger_condition = function(){
      private$trigger_condition
    },

    ## @description
    ## return action function
    get_action = function(){
      private$action
    }
  ),

  public = list(

    #' @description
    #' initialize milestone
    #' @param name character. Name of milestone.
    #' @param type character vector. Milestone type(s) (futility, interim, final),
    #' a milestone can be of multiple types. This is for information purpose so
    #' can be any string.
    #' @param trigger_condition function to check if this milestone should
    #' trigger. See vignette \code{Condition System for Triggering Milestones in a Trial}.
    #' @param action function to execute when the milestone triggers.
    #' @param ... (optional) arguments of \code{action}.
    initialize = function(name,
                          type = name,
                          trigger_condition,
                          action = doNothing,
                          ...){
      stopifnot(is.character(name) && (length(name) == 1))
      stopifnot(is.character(type))
      if(!('Condition' %in% class(trigger_condition))){
        stop('trigger_condition should be created by functions <',
             'eventNumber, calendarTime, enrollment',
             '> and their combination using (), & and |. ')
      }
      # Capture fixed arguments for action; validation shared with
      # set_action_function()
      dots <- list(...)
      private$validate_action(action, dots, name)

      private$name <- name
      private$type <- type

      private$trigger_condition <- trigger_condition

      private$action <- action
      private$action_args <- dots
      private$triggered <- FALSE

      ## freeze the as-designed trigger condition and action for reset()
      private$original_trigger_condition <- trigger_condition
      private$original_action <- action
      private$original_action_args <- dots
    },

    #' @description
    #' \strong{INTERNAL MACHINERY: DO NOT CALL THIS METHOD DIRECTLY.}
    #'
    #' return name of milestone
    get_name = function(){
      private$name
    },

    #' @description
    #' \strong{INTERNAL MACHINERY: DO NOT CALL THIS METHOD DIRECTLY.}
    #'
    #' replace the trigger condition of a not-yet-triggered milestone. This
    #' is invoked by the listener when it applies an update requested through
    #' \code{Trials$update_milestone()} within an action function. The
    #' as-designed condition, frozen at construction, is restored by
    #' \code{reset()} between simulation replicates.
    #' @param trigger_condition an object of class \code{Condition}. See
    #' \code{trigger_condition} of \code{milestone()}.
    set_trigger_condition = function(trigger_condition){
      if(self$get_trigger_status()){
        stop('Milestone <', self$get_name(), '> has already been triggered ',
             'and its trigger condition can no longer be updated. ')
      }
      if(!('Condition' %in% class(trigger_condition))){
        stop('The replacement trigger condition of milestone <',
             self$get_name(), '> should be created by functions <',
             'eventNumber, calendarTime, enrollment',
             '> and their combination using (), & and |. ')
      }
      private$trigger_condition <- trigger_condition
    },

    #' @description
    #' \strong{INTERNAL MACHINERY: DO NOT CALL THIS METHOD DIRECTLY.}
    #'
    #' replace the action function (and its fixed arguments) of a
    #' not-yet-triggered milestone. This is invoked by the listener when it
    #' applies an update requested through \code{Trials$update_milestone()}
    #' within an action function. The action in effect at construction is
    #' restored by \code{reset()} between simulation replicates.
    #' @param action function to execute when the milestone triggers. See
    #' \code{action} of \code{milestone()}.
    #' @param action_args named list. Fixed arguments of \code{action},
    #' corresponding to \code{...} of \code{milestone()}.
    set_action_function = function(action, action_args = list()){
      if(self$get_trigger_status()){
        stop('Milestone <', self$get_name(), '> has already been triggered ',
             'and its action can no longer be updated. ')
      }
      if(!is.function(action)){
        stop('The replacement action of milestone <', self$get_name(),
             '> must be a function. ')
      }
      private$validate_action(action, action_args, self$get_name())
      private$action <- action
      private$action_args <- action_args
    },

    #' @description
    #' \strong{INTERNAL MACHINERY: DO NOT CALL THIS METHOD DIRECTLY.}
    #'
    #' return trigger status
    get_trigger_status = function(){
      private$triggered
    },

    #' @description
    #' \strong{INTERNAL MACHINERY: DO NOT CALL THIS METHOD DIRECTLY.}
    #'
    #' reset an milestone so that it can be triggered again. Usually, this is called
    #' before the controller of a trial can run additional replicates
    #' of simulation. If the trigger condition or the action was replaced
    #' in-run through \code{Trials$update_milestone()}, the as-designed
    #' version is restored so that every replicate starts from the original
    #' design.
    reset = function(){
      private$triggered <- FALSE
      private$cancelled_at <- NULL

      ## restore the as-designed trigger condition and action fixed at
      ## construction; for a milestone that was never updated in-run this
      ## reassigns the same objects and is a no-op
      private$trigger_condition <- private$original_trigger_condition
      private$action <- private$original_action
      private$action_args <- private$original_action_args
    },

    #' @description
    #' \strong{INTERNAL MACHINERY: DO NOT CALL THIS METHOD DIRECTLY.}
    #'
    #' trigger an milestone (always TRUE) and execute action accordingly. It calls
    #' Trial$get_data_lock_time() to lock data based on conditions implemented
    #' in Milestones$trigger_condition. If time that meets the condition cannot be
    #' found, Trial$get_data_lock_time() will throw an error and stop the
    #' program. This means that user needs to adjust their trigger_condition
    #' (e.g., target number of events (target_n_events) is impossible to
    #' reach).
    #' @param trial a \code{Trial} object.
    #' @param data_lock_time numeric. Time at which the trigger condition is
    #' met, if already known from \code{probe_trigger_time()}. The condition
    #' is evaluated if \code{NULL}.
    trigger_milestone = function(trial, data_lock_time = NULL){
      if(self$get_trigger_status()){
        if(!private$silent){
          message('Milestone <', self$get_name(),
                  '> has already been triggered before, thus is skipped. ')
        }
        return(NULL)
      }

      ## find time that meets the trigger condition to lock data in trial,
      ## so that action can be executed on it.
      if(!private$silent){
        message('Condition of milestone <', self$get_name(), '> is being checked. \n')
      }

      if(is.null(data_lock_time)){
        data_lock_time <- private$get_trigger_condition()$get_trigger_time(trial)
      }

      ## always lock data after an milestone and before taking actions
      trial$lock_data(data_lock_time, self$get_name())

      private$execute_action(trial)
      private$triggered <- TRUE
    },

    #' @description
    #' \strong{INTERNAL MACHINERY: DO NOT CALL THIS METHOD DIRECTLY.}
    #'
    #' mute all messages (not including warnings)
    #' @param silent logical.
    mute = function(silent){
      private$silent <- silent
    }
  )

)
