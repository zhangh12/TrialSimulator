#' Resizing a Trial
#'
#' @description
#'
#' change the maximum sample size of a trial. This function is used to update
#' the sample size adaptively, e.g., after sample size reassessment, or to stop
#' enrollment while enrolled patients are still followed. Note that this
#' function should be called within action functions.
#'
#' The sample size can be increased, or decreased to no less than the number
#' of patients enrolled by the current milestone. Setting it to that number,
#' e.g., \code{nrow(trial$get_locked_data(milestone_name))}, stops enrollment.
#'
#' Added patients are enrolled after the current milestone, at the accrual
#' rate planned for that time. To use another rate, call
#' \code{update_accrual_rate()} in the same action function; the order of the
#' two calls does not affect enrollment times.
#'
#' This is a user-friendly wrapper of the member function of trial, i.e.,
#' \code{Trials$resize()}, which is used in vignettes. Users who are not
#' familiar with the concept of classes may consider using this wrapper
#' directly.
#'
#'
#' @param trial a trial object returned by \code{trial()}.
#' @param n_patients integer. Number of maximum sample size of a trial.
#'
#' @return no return value, called for its side effect of updating \code{trial}.
#'
#' @export
#'
resize <- function(trial, n_patients){

  trial$resize(n_patients = n_patients)

}

