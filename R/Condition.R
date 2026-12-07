

Condition <- R6::R6Class(
  'Condition',

  public = list(
    initialize = function() {},

    get_trigger_time = function(trial){
      stop('Abstract method: get_trigger_time must be implemented in subclass. ')
    },

    ## TRUE if the condition is met at the time a milestone of another
    ## trial is triggered, and that milestone is not triggered yet; see
    ## at(). A milestone with such a condition goes after the milestone it
    ## waits for when both are due at the same time.
    is_waiting = function(trial){
      FALSE
    },

    ## return what the condition waits for in other trials that will never
    ## happen: a milestone that is not triggered when its trial is stopped
    ## by stop_trial(), a milestone that is cancelled by
    ## cancel_milestone(), or a condition that is not met when its trial
    ## is stopped; see at(). Each of them is a list of \code{what},
    ## \code{why} and \code{respond_at}, the trial and the milestone where
    ## it is known. It is empty if the condition can still be met as far
    ## as other trials are concerned. A milestone with a condition waiting
    ## in vain can never be triggered.
    get_vain_waits = function(trial){
      list()
    },

    ## return milestones of trials that the condition waits for, i.e.,
    ## those given by name to at(), each a character vector of
    ## \code{trial} and \code{milestone}. They are used to find
    ## milestones waiting for each other, see Syncs$check_circular_waits().
    get_awaited_milestones = function(){
      list()
    },

    ## check a condition against the trial before a replicate starts, to
    ## fail early on what would otherwise be found when its milestone is
    ## triggered. Nothing to check by default.
    validate = function(trial){
      invisible(NULL)
    },

    print = function(){
      cat('Condition object\n')
      invisible(self)
    }
  )
)

## operator overloading methods
Condition$set('public',
              '|',
              function(other){
                ConditionCombiner$new(list(self, other), operation = 'or')
              })

Condition$set('public',
              '&',
              function(other){
                ConditionCombiner$new(list(self, other), operation = 'and')
              })

## operator overloading for condition objects
#' @export
`|.Condition` <- function(cond1, cond2){
  cond1$`|`(cond2)
}

#' @export
`&.Condition` <- function(cond1, cond2){
  cond1$`&`(cond2)
}


