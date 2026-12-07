#' Triggering Condition Based on Another Trial
#'
#' @description
#' Define a condition to trigger a milestone of a trial based on another
#' trial, when trials are run together by \code{sync()}, i.e.,
#' \code{sync(controller(trial1, listener1), controller(trial2, listener2))}. It
#' lets a trial react to another one, e.g., a trial that starts when the
#' interim analysis of another trial is done, or a trial whose accrual
#' slows down once a competing trial starts enrolling.
#'
#' Trials run by \code{sync()} share the same calendar time, so the
#' milestone is triggered at the time when the condition is met in the
#' other trial.
#'
#' The milestone and a milestone of the other trial can be due at the same
#' time. If \code{when} is the name of that milestone, that milestone is
#' always triggered first. If \code{when} is a condition, it does not tell
#' which milestone of the other trial the milestone depends on, even when
#' the condition is the same as the triggering condition of that
#' milestone; the trial given first to \code{sync()} then goes first.
#' Therefore, use the name of a milestone if the milestone needs results
#' of the other trial at that time.
#'
#' Like other conditions, it can be combined using \code{&} and \code{|},
#' with \code{calendarTime()}, \code{enrollment()}, \code{eventNumber()},
#' or \code{at()} of the same or another trial, and be used in
#' \code{update_milestone()}. A condition given to \code{when} is evaluated
#' on the other trial, while a condition combined with \code{at()} is
#' evaluated on the trial that the milestone belongs to. See examples
#' below.
#'
#' If the other trial is stopped by \code{stop_trial()}, nothing happens in
#' it afterwards: a condition that is not met by then will never be met,
#' and a milestone waiting for it can never be triggered. The same holds
#' for a milestone waiting for a milestone that is cancelled by
#' \code{cancel_milestone()}. The trial should respond when that happens,
#' otherwise the simulation stops with an error. To respond, add a
#' milestone triggered by \code{at()} at the milestone where the other
#' trial is stopped, and in its action function, give the waiting
#' milestone a new condition by \code{update_milestone()}, cancel it by
#' \code{cancel_milestone()}, or stop the trial by \code{stop_trial()}.
#' See the last example below. No response is needed for a milestone that
#' can still be triggered, e.g., one with a condition
#' \code{at(trial = 'T1', when = 'final') | calendarTime(time = 36)}.
#'
#' In the action function of such a milestone, results of the other trial
#' are read by \code{trial$get_custom_data(name, from = )}, if the other
#' trial saved them by \code{trial$save_custom_data()}. Give \code{when} as
#' the name of the milestone of the other trial that saves them, so that
#' its action function is executed first. With a condition, they may not
#' be saved yet, which raises an error, or, if they are saved under the
#' same name at more than one milestone, a value saved at an earlier
#' milestone may be read without error.
#'
#' @param trial character. Name of another trial in \code{sync()}, i.e.,
#' \code{name} in \code{trial()}.
#' @param when either of
#' \itemize{
#' \item a condition returned by \code{calendarTime()},
#' \code{enrollment()}, \code{eventNumber()} or their combination. It is
#' evaluated on data of \code{trial}, e.g., names of endpoints and arms are
#' those of \code{trial}.
#' \item character. Name of a milestone of \code{trial}. The condition is
#' met when that milestone is triggered. The action function of that
#' milestone is executed first, so its results are available.
#' }
#'
#' @return an object of class \code{Condition}
#'
#' @examples
#' ## when the milestone <interim> of trial <T1> is triggered
#' at(trial = 'T1', when = 'interim')
#'
#' ## when 300 patients are enrolled in trial <T1>
#' at(trial = 'T1', when = enrollment(n = 300))
#'
#' ## whichever comes first: 100 events in trial <T1>, or month 24
#' at(trial = 'T1', when = eventNumber(endpoint = 'os', n = 100)) |
#'   calendarTime(time = 24)
#'
#' ## A condition combined with at() is evaluated on the trial that the
#' ## milestone belongs to: when the milestone <interim> of trial <T1> is
#' ## triggered and 100 patients are enrolled in this trial
#' at(trial = 'T1', when = 'interim') & enrollment(n = 100)
#'
#' ## A condition inside at() is evaluated on trial <T1>: when 300 patients
#' ## are enrolled and 100 events are observed, both in trial <T1>
#' at(trial = 'T1',
#'    when = enrollment(n = 300) & eventNumber(endpoint = 'os', n = 100))
#'
#' ## at() of more than one trial. Use parentheses when & and | are mixed:
#' ## when the milestone <final> of trial <T1> or of trial <T3> is
#' ## triggered, but not before month 12
#' (at(trial = 'T1', when = 'final') | at(trial = 'T3', when = 'final')) &
#'   calendarTime(time = 12)
#'
#' ## at() in update_milestone(): an action function that changes the
#' ## condition of the milestone <final> of this trial, so that it is
#' ## triggered when the milestone <final> of trial <T1> is triggered, or at
#' ## month 36, whichever comes first
#' wait_for_t1 <- function(trial){
#'   update_milestone(
#'     trial, name = 'final',
#'     when = at(trial = 'T1', when = 'final') | calendarTime(time = 36)
#'   )
#' }
#'
#' ## Trial <T1> can be stopped at its milestone <interim>, after which its
#' ## milestone <final> is not triggered. A trial with a milestone waiting
#' ## for <final> responds to it at <interim>, based on the decision that
#' ## <T1> saved by trial$save_custom_data() at <interim>
#' respond <- function(trial){
#'   decision <- trial$get_custom_data(name = 'decision', from = 'T1')
#'
#'   ## T1 is stopped for futility: stop this trial as well
#'   if(decision == 'futility'){
#'     stop_trial(trial)
#'   }
#'
#'   ## T1 is stopped for efficacy: go on without the adaptation
#'   if(decision == 'efficacy'){
#'     cancel_milestone(trial, name = 'adapt')
#'   }
#' }
#'
#' milestone(name = 'respond',
#'           when = at(trial = 'T1', when = 'interim'),
#'           action = respond)
#' milestone(name = 'adapt',
#'           when = at(trial = 'T1', when = 'final'))
#'
#' @export
#'
at <- function(trial, when){

  AtCondition$new(trial_name = trial, when = when)

}
