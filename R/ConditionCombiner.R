


ConditionCombiner <- R6::R6Class(
  'ConditionCombiner',

  inherit = Condition,

  public = list(
    conditions = NULL,
    operation = NULL, ## 'and' or 'or'

    initialize = function(conditions, operation){

      if(!is.list(conditions)){
        conditions <- list(conditions)
      }

      operation <- match.arg(operation, choices = c('and', 'or'))

      self$conditions <- conditions
      self$operation <- operation

    },

    get_trigger_time = function(trial){

      trigger_times <- lapply(self$conditions,
                              function(condition){
                                condition$get_trigger_time(trial)
                              })

      if(self$operation == 'and'){
        idx <- which.max(unlist(trigger_times))
      }else{
        idx <- which.min(unlist(trigger_times))
      }

      time <- trigger_times[[idx]]

      return(time)
    },

    is_waiting = function(trial){

      waiting <- vapply(self$conditions,
                        function(condition) condition$is_waiting(trial),
                        logical(1))

      if(!any(waiting) || all(waiting)){
        return(any(waiting))
      }

      ## The combined condition is met at the time of some of its
      ## conditions, the earliest (|) or the latest (&) of them. It waits
      ## only if one of those waits, e.g., at() | calendarTime() does not
      ## wait when it is met by the calendar time first.
      times <- vapply(
        self$conditions,
        function(condition){
          time <- tryCatch(
            suppressWarnings(as.numeric(condition$get_trigger_time(trial))),
            error = function(e) Inf)
          if(length(time) != 1 || is.na(time)) Inf else time
        },
        numeric(1))

      time <- if(self$operation == 'and') max(times) else min(times)

      any(waiting[times == time])
    },

    get_vain_waits = function(trial){

      waits <- lapply(self$conditions,
                      function(condition) condition$get_vain_waits(trial))

      ## conditions combined by & cannot be met if any of them cannot;
      ## conditions combined by | can be met as long as one of them can
      if(self$operation == 'or' && !all(lengths(waits) > 0)){
        return(list())
      }

      do.call(c, waits)
    },

    get_awaited_milestones = function(){
      do.call(c, lapply(self$conditions,
                        function(condition){
                          condition$get_awaited_milestones()
                        }))
    },

    validate = function(trial){
      for(condition in self$conditions){
        condition$validate(trial)
      }
      invisible(NULL)
    },

    print = function(){
      cat('Combined Condition (', self$operation, '):\n', sep = '')
      for (i in seq_along(self$conditions)) {
        output <- capture.output(self$conditions[[i]]$print())
        cat(paste0(output, collapse = '\n    '), '\n', sep = '')
      }
      invisible(self)
    }

  )
)
