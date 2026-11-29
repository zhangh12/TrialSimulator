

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


