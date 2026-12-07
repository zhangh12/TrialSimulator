#' Cancelling Not-Yet-Triggered Milestones of a Trial
#'
#' @description
#'
#' cancel milestone(s) that are not triggered yet, e.g., an analysis that
#' is no longer needed after a decision made at an earlier milestone. A
#' cancelled milestone is not triggered in the current simulation
#' replicate: its action function is not executed. Other milestones are
#' not affected. To cancel all milestones that are not triggered yet, use
#' \code{stop_trial()} instead.
#'
#' The cancellation is not applied immediately: it is queued and takes
#' effect right after the current action function returns, before the next
#' milestone is evaluated. A cancelled milestone cannot be updated by
#' \code{update_milestone()} afterwards. Between simulation replicates the
#' milestone is restored, so every replicate starts from the original
#' design.
#'
#' Simulation output of a replicate is affected in the same way as by
#' \code{stop_trial()}.
#' \itemize{
#' \item Time of a cancelled milestone is saved as \code{Inf} in column
#' \code{milestone_time_<...>}.
#' \item Columns saved by \code{trial$save()} in its action function are
#' \code{NA}, or absent from the output if none of the replicates executes
#' the action function.
#' }
#'
#' When trials are run together by \code{sync()}, a milestone of another
#' trial that waits for a cancelled milestone through \code{at()} can
#' never be triggered, which is an error unless that trial responds to it.
#' \code{cancel_milestone()} is also one of the ways to respond. See
#' \code{?at}.
#'
#' Note that this function should only be called within action functions of
#' milestones. Calling it before any milestone has been triggered is an
#' error.
#'
#' This is a user-friendly wrapper of the member function of trial, i.e.,
#' \code{Trials$cancel_milestone()}. Users who are not familiar with the
#' concept of classes may consider using this wrapper directly.
#'
#' @param trial a trial object returned by \code{trial()}.
#' @param name character. Name(s) of milestone(s) to be cancelled. They
#' must be registered with the listener and not yet triggered. A name
#' given more than once is an error.
#'
#' @return no return value, called for its side effect of updating
#' \code{trial}.
#'
#' @examples
#' ## skip the second interim analysis if the first one is promising
#' interim1_action <- function(trial){
#'   locked_data <- trial$get_locked_data(milestone_name = 'interim1')
#'   fit <- fitLogrank(Surv(os, os_event) ~ arm, placebo = 'pbo',
#'                     data = locked_data, alternative = 'less')
#'   if(fit$z < -2){
#'     cancel_milestone(trial, name = 'interim2')
#'   }
#' }
#'
#' @export
#'
cancel_milestone <- function(trial, name){

  trial$cancel_milestone(name = name)

}
