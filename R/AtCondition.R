#' Class of AtCondition
#' @description
#' Condition evaluated on another trial run together by \code{sync()}. See
#' \code{at()}.
#'
#' @docType class
#' @noRd
AtCondition <- R6::R6Class(
  'AtCondition',

  inherit = Condition,

  private = list(

    ## return the trial this condition refers to, and its listener
    get_peer = function(trial){

      trial_private <- private_of(trial)
      peers <- trial_private$peers

      if(is.null(peers)){
        stop('at() refers to trial <', self$trial_name, '>, but trial <',
             trial_private$get_name(), '> is run alone. at() can only be ',
             'used when both trials are run together, i.e., ',
             'sync(controller(trial1, listener1), ',
             'controller(trial2, listener2))$run(). ')
      }

      if(!(self$trial_name %in% names(peers))){
        stop('at() refers to trial <', self$trial_name, '>, which is not ',
             'run together with it in sync(). Trial(s) in sync(): <',
             paste0(names(peers), collapse = ', '), '>. ')
      }

      list(trial = peers[[self$trial_name]],
           listener = trial_private$peer_listeners[[self$trial_name]])
    }
  ),

  public = list(
    trial_name = NULL,
    when = NULL, ## a Condition, or name of a milestone

    initialize = function(trial_name, when){

      if(inherits(trial_name, 'Trials')){
        stop('trial in at() should be the name of a trial, not the trial ',
             'object, e.g., at(\'', private_of(trial_name)$get_name(),
             '\', ...). ')
      }

      if(!is.character(trial_name) || length(trial_name) != 1 ||
         is.na(trial_name)){
        stop('trial in at() should be a single character, the name of a ',
             'trial. ')
      }

      is_milestone_name <- is.character(when) && length(when) == 1 &&
        !is.na(when)
      if(!is_milestone_name && !inherits(when, 'Condition')){
        stop('when in at() should be the name of a milestone of trial <',
             trial_name, '>, or a condition created by functions <',
             'eventNumber, calendarTime, enrollment',
             '> and their combination using (), & and |. ')
      }

      self$trial_name <- trial_name
      self$when <- when
    },

    get_trigger_time = function(trial){

      peer <- private$get_peer(trial)

      if(is.character(self$when)){
        return(private_of(peer$listener)$probe_milestone(
          self$when, peer$trial)$time)
      }

      as.numeric(self$when$get_trigger_time(peer$trial))
    },

    is_waiting = function(trial){

      if(!is.character(self$when)){
        return(FALSE)
      }

      peer <- tryCatch(private$get_peer(trial), error = function(e) NULL)
      if(is.null(peer)){
        return(FALSE)
      }

      !(self$when %in% names(peer$trial$get_milestone_time()))
    },

    validate = function(trial){

      peer <- private$get_peer(trial)

      if(is.character(self$when) &&
         !(self$when %in% peer$listener$get_milestone_names())){
        stop('at() refers to milestone <', self$when, '> of trial <',
             self$trial_name, '>, which is not registered. Milestone(s) ',
             'of trial <', self$trial_name, '>: <',
             paste0(peer$listener$get_milestone_names(), collapse = ', '),
             '>. ')
      }

      if(inherits(self$when, 'Condition')){
        self$when$validate(peer$trial)
      }

      invisible(NULL)
    },

    print = function(){
      if(is.character(self$when)){
        cat('Milestone <', self$when, '> of trial <', self$trial_name,
            '> is triggered\n', sep = '')
      }else{
        cat('In trial <', self$trial_name, '>: ', sep = '')
        self$when$print()
      }
      invisible(self)
    }
  )
)
