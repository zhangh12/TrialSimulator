
#' Summary of Milestone Time from Simulated Trials
#'
#' @param output a data frame.
#' It assumes that triggering time of milestones
#' are store in columns \code{milestone_time_<...>}. It can be a data frame
#' returned by \code{controller$get_output()}, or row-binded from multiple
#' data frames returned by \code{controller$get_output()} (e.g., users may
#' run simulation under the \code{targets} framework).
#'
#' @returns
#' A data frame of class \code{milestone_time_summary}, one row per
#' milestone. It comes with a \code{plot} method for visualization.
#'
#' A milestone is not triggered in a replicate stopped by
#' \code{stop_trial()} before it, in which case its time is \code{Inf}.
#' Column \code{triggered (\%)} is the percentage of replicates in which
#' the milestone is triggered. Columns \code{mean}, \code{median} and
#' \code{sd} summarize its time in those replicates only, and \code{n} is
#' their number.
#'
#'
#' @examples
#'
#' # a minimum, meaningful, and executable example,
#' # where a randomized trial with two arms is simulated and analyzed.
#'
#' control <- arm(name = 'control arm')
#' active <- arm(name = 'active arm')
#'
#' pfs_in_control <- endpoint(name = 'PFS', type = 'tte', generator = rexp, rate = log(2) / 5)
#' control$add_endpoints(pfs_in_control)
#'
#' pfs_in_active <- endpoint(name = 'PFS', type = 'tte', generator = rexp, rate = log(2) / 6)
#' active$add_endpoints(pfs_in_active)
#'
#' accrual_rate <- data.frame(end_time = c(10, Inf), piecewise_rate = c(30, 50))
#' trial <- trial(name = 'trial',
#'                n_patients = 1000,
#'                enroller = StaggeredRecruiter,
#'                accrual_rate = accrual_rate,
#'                dropout = rweibull, shape = 2, scale = 38,
#'                silent = TRUE)
#'
#' trial$add_arms(sample_ratio = c(1, 1), control, active)
#'
#' action_at_final <- function(trial){
#'   locked_data <- trial$get_locked_data('final analysis')
#'   fitLogrank(Surv(PFS, PFS_event) ~ arm, placebo = 'control arm',
#'              data = locked_data, alternative = 'less')
#'   invisible(NULL)
#' }
#'
#' final <- milestone(name = 'final analysis',
#'                    action = action_at_final,
#'                    when = eventNumber(endpoint = 'PFS', n = 300))
#'
#' listener <- listener(silent = TRUE)
#' listener$add_milestones(final)
#'
#' controller <- controller(trial, listener)
#' controller$run(n = 10, plot_event = FALSE, silent = TRUE)
#'
#' output <- controller$get_output()
#' time <- summarizeMilestoneTime(output)
#' time
#'
#' plot(time)
#'
#'
#' @export
#'
summarizeMilestoneTime <- function(output){

  stopifnot(is.data.frame(output))
  cols <- grep('^milestone_time_<.*>', names(output), value = TRUE)

  if(length(cols) == 0){
    stop('No columns of milestone time can be found. ',
         'This function looks for columns milestone_time_<...>. ')
  }

  milestone_name <- sub('^milestone_time_<(.+)>$', '\\1', cols)

  res <- lapply(seq_along(cols),
                function(i){
                  vals <- output[[cols[i]]]
                  vals <- vals[!is.na(vals)]
                  ## Inf: the milestone is not triggered, see stop_trial()
                  triggered <- vals[is.finite(vals)]
                  data.frame(
                    milestone = milestone_name[i],
                    mean = if(length(triggered) > 0) mean(triggered) else NA_real_,
                    median = if(length(triggered) > 0) median(triggered) else NA_real_,
                    sd = sd(triggered),
                    n = length(triggered),
                    `triggered (%)` = 100 * length(triggered) / length(vals),
                    check.names = FALSE
                  )
                }) %>%
    bind_rows()

  class(res) <- c('milestone_time_summary', class(res))
  time <- output[cols]
  colnames(time) <- milestone_name
  attr(res, 'time') <- time
  res
}

#' Plot Triggering Time of Milestones in Simulated Trials
#'
#' @param x an object returned by \code{summarizeMilestoneTime()}.
#' @param ... currently not supported.
#'
#' @return no return value, called to display a boxplot of milestone
#' triggering times. Replicates in which a milestone is not triggered are
#' excluded for that milestone, and the percentage of replicates in which
#' it is triggered is shown in its label if lower than 100\%. Long labels
#' are wrapped at spaces.
#'
#' @export
#'
plot.milestone_time_summary <- function(x, ...){

  df <- attr(x, 'time') %>% stack()
  df <- df[is.finite(df$values), , drop = FALSE]

  ## Labels are horizontal, and wrapped at spaces to avoid overlapping.
  ## The number of characters available to a label is estimated from the
  ## number of milestones: about 100 characters fit across a plot of
  ## default size. strwrap() breaks a line before it reaches width.
  width <- max(8, floor(100 / nrow(x))) + 1
  wrap <- function(text){
    vapply(text, function(s) paste(strwrap(s, width = width), collapse = '\n'),
           character(1), USE.NAMES = FALSE)
  }

  triggered <- x[['triggered (%)']]
  labels <- setNames(
    ifelse(!is.na(triggered) & triggered < 100,
           paste0(wrap(x$milestone), '\n',
                  wrap(paste0('(triggered: ', round(triggered, 1), '%)'))),
           wrap(x$milestone)),
    x$milestone
  )

  p <- ggplot(df, aes(x = .data$ind, y = .data$values)) +
    geom_boxplot(fill = 'lightgreen') +
    scale_x_discrete(labels = labels, drop = FALSE) +
    labs(title = 'Distribution of Milestone Time',
         y = 'Time',
         x = 'Milestone') +
    theme_minimal() +
    theme(axis.title.x = element_text(margin = margin(t = 12)))

  print(p)

}

