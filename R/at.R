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
#' and be used in \code{update_milestone()}.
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
#' at('T1', 'interim')
#'
#' ## when 300 patients are enrolled in trial <T1>
#' at('T1', enrollment(n = 300))
#'
#' ## whichever comes first: 100 events in trial <T1>, or month 24
#' at('T1', eventNumber(endpoint = 'os', n = 100)) | calendarTime(time = 24)
#'
#' @export
#'
at <- function(trial, when){

  AtCondition$new(trial_name = trial, when = when)

}
