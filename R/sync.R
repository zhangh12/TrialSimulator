#' Run Trials Together
#'
#' @description
#' Run trials of several controllers together, on the same calendar time,
#' e.g., trials that compete for patients, or a trial whose design depends
#' on another one. Each trial is defined with its own listener and
#' controller as usual, and \code{sync()} runs them in the same simulation.
#'
#' All trials share the same calendar time, i.e., time 0 is the same for
#' all of them. A trial that starts later can have an accrual rate of 0 at
#' the beginning. Milestones of all trials are triggered in the order of
#' time. If milestones of two trials are triggered at the same time, the
#' trial given first to \code{sync()} goes first. Trials should have
#' different names.
#'
#' Outputs are kept in the controllers: \code{$get_output()} of each
#' controller returns the output of its trial, as when it is run alone. Row
#' \code{i} of every controller's output comes from the same replicate, so
#' outputs of two trials can be combined by columns, e.g.,
#' \code{data.frame(T1 = c1$get_output(), T2 = c2$get_output(),
#' check.names = FALSE)}.
#'
#' A replicate is determined by the seeds of all trials, which are saved
#' in column \code{seed} of each trial. To reproduce a replicate, set
#' \code{seed} of every trial in \code{trial()}, and create the trials one
#' after another, in the order they are given to \code{sync()}:
#' \code{trial()} followed by \code{add_arms()} for the first trial, then
#' for the second one, and so on.
#'
#' Like \code{controller$run()}, \code{$run()} cannot be called twice
#' without calling \code{$reset()} in between. Call \code{$reset()} of the
#' object returned by \code{sync()} rather than resetting the controllers
#' one by one, and do not run one of the controllers alone in between:
#' rows of their outputs would no longer come from the same replicates.
#'
#' @param ... two or more objects returned from \code{controller()}.
#'
#' @return an object of R6 class \code{Syncs}, with methods \code{$run()}
#' and \code{$reset()}. Arguments of \code{$run()} are the same as those of
#' \code{controller$run()}.
#'
#' @examples
#' make_trial <- function(name, accrual_rate){
#'   pbo <- arm(name = 'pbo')
#'   pbo$add_endpoints(endpoint(name = 'os', type = 'tte',
#'                              generator = rexp, rate = log(2) / 10))
#'   trt <- arm(name = 'trt')
#'   trt$add_endpoints(endpoint(name = 'os', type = 'tte',
#'                              generator = rexp, rate = log(2) / 14))
#'   trial <- trial(name = name, n_patients = 200,
#'                  enroller = StaggeredRecruiter,
#'                  accrual_rate = accrual_rate, silent = TRUE)
#'   trial$add_arms(sample_ratio = c(1, 1), pbo, trt)
#'   trial
#' }
#'
#' final <- function(trial){
#'   fit <- fitLogrank(Surv(os, os_event) ~ arm, placebo = 'pbo',
#'                     data = trial$get_locked_data('final'),
#'                     alternative = 'less')
#'   trial$save(value = fit$p < 0.025, name = 'success')
#' }
#'
#' ## the second trial starts to enroll patients at month 6
#' t1 <- make_trial('T1', data.frame(end_time = Inf, piecewise_rate = 20))
#' t2 <- make_trial('T2', data.frame(end_time = c(6, Inf),
#'                                   piecewise_rate = c(0, 20)))
#'
#' l1 <- listener(silent = TRUE)
#' l1$add_milestones(milestone(name = 'final', action = final,
#'                             when = eventNumber(endpoint = 'os', n = 100)))
#' l2 <- listener(silent = TRUE)
#' l2$add_milestones(milestone(name = 'final', action = final,
#'                             when = eventNumber(endpoint = 'os', n = 100)))
#'
#' c1 <- controller(t1, l1)
#' c2 <- controller(t2, l2)
#' sim <- sync(c1, c2)
#' sim$run(n = 5, plot_event = FALSE, silent = TRUE)
#'
#' ## probability that both trials succeed
#' mean(c1$get_output('success') & c2$get_output('success'))
#'
#' @export
sync <- function(...){

  Syncs$new(...)

}
