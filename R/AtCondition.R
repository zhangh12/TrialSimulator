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

      time <- as.numeric(self$when$get_trigger_time(peer$trial))

      ## nothing happens in a trial after it is stopped, although its data
      ## are generated beyond that time
      if(private_of(peer$trial)$is_stopped() &&
         time > peer$trial$get_current_time()){
        return(Inf)
      }

      time
    },

    get_vain_waits = function(trial){

      peer <- tryCatch(private$get_peer(trial), error = function(e) NULL)
      if(is.null(peer)){
        return(list())
      }

      peer_private <- private_of(peer$trial)

      ## a trial that is stopped stays at the milestone where it is stopped
      stopped_at <- NULL
      if(peer_private$is_stopped()){
        stopped_at <- peer_private$get_current_milestone()
      }

      if(is.character(self$when)){
        probe <- tryCatch(
          private_of(peer$listener)$probe_milestone(self$when, peer$trial),
          error = function(e) NULL)
        if(is.null(probe) || probe$triggered){
          return(list())
        }

        what <- paste0('milestone <', self$when, '> of trial <',
                       self$trial_name, '>')

        if(!is.null(probe$cancelled_at)){
          return(list(list(
            what = what,
            why = paste0('which is cancelled at milestone <',
                         probe$cancelled_at, '>'),
            respond_at = c(trial = self$trial_name,
                           when = probe$cancelled_at))))
        }

        if(!is.null(stopped_at)){
          return(list(list(
            what = what,
            why = paste0('which is not triggered as trial <',
                         self$trial_name, '> is stopped at milestone <',
                         stopped_at, '>'),
            respond_at = c(trial = self$trial_name, when = stopped_at))))
        }

        return(list())
      }

      if(is.null(stopped_at)){
        return(self$when$get_vain_waits(peer$trial))
      }

      time <- tryCatch(
        suppressWarnings(as.numeric(self$when$get_trigger_time(peer$trial))),
        error = function(e) NA_real_)
      if(is.na(time) || time <= peer$trial$get_current_time()){
        return(list())
      }

      list(list(
        what = paste0('a condition in trial <', self$trial_name, '>'),
        why = paste0('which is not met when trial <', self$trial_name,
                     '> is stopped at milestone <', stopped_at, '>'),
        respond_at = c(trial = self$trial_name, when = stopped_at)))
    },

    get_awaited_milestones = function(){

      if(is.character(self$when)){
        return(list(c(trial = self$trial_name, milestone = self$when)))
      }

      self$when$get_awaited_milestones()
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
