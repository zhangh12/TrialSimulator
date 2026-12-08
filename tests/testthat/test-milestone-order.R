# Milestones are triggered in the order of time, whatever the order in
# which they are registered. The order is determined as the trial goes.

make_arm <- function(name, rate) {
  a <- arm(name = name)
  a$add_endpoints(endpoint(name = 'os', type = 'tte', generator = rexp, rate = rate))
  a
}

make_trial <- function(seed = 1, silent = TRUE, n_patients = 300) {
  tr <- trial(name = 't', n_patients = n_patients, seed = seed, silent = silent,
              enroller = StaggeredRecruiter,
              accrual_rate = data.frame(end_time = Inf, piecewise_rate = 15))
  tr$add_arms(sample_ratio = c(1, 1), make_arm('pbo', .05), make_arm('trt', .04))
  tr
}

## an adaptive design with four milestones; <interim> drops nothing but
## changes the future of the trial, so later trigger times depend on it
design <- function() {
  list(
    milestone(name = 'safety', when = enrollment(n = 60),
              action = function(trial) {
                trial$save(nrow(trial$get_locked_data('safety')), 'n_safety')
              }),
    milestone(name = 'interim', when = eventNumber(endpoint = 'os', n = 50),
              action = function(trial) {
                resize(trial, n_patients = 360)
                update_accrual_rate(trial, data.frame(end_time = Inf,
                                                      piecewise_rate = 10))
              }),
    milestone(name = 'lpi', when = enrollment(n = 360)),
    milestone(name = 'final', when = eventNumber(endpoint = 'os', n = 200),
              action = function(trial) {
                fit <- fitLogrank(Surv(os, os_event) ~ arm, placebo = 'pbo',
                                  data = trial$get_locked_data('final'),
                                  alternative = 'less')
                trial$save(fit$z, 'z')
              })
  )
}

run_design <- function(index, n = 3) {
  lstn <- listener(silent = TRUE)
  do.call(lstn$add_milestones, design()[index])
  ctl <- controller(make_trial(), lstn)
  ctl$run(n = n, plot_event = FALSE, silent = TRUE)
  ctl$get_output()
}

test_that('results do not depend on the order of registration', {

  chronological <- run_design(1:4)

  for(index in list(4:1, c(2, 4, 1, 3), c(3, 1, 4, 2))){
    shuffled <- run_design(index)
    expect_setequal(names(shuffled), names(chronological))
    expect_equal(shuffled[, names(chronological)], chronological)
  }

  times <- chronological[, paste0('milestone_time_<',
                                  c('safety', 'interim', 'lpi', 'final'), '>')]
  expect_true(all(apply(times, 1, function(x) !is.unsorted(x))))

})

test_that('the order of milestones can differ between replicates', {

  ## <interim> is at about month 12 on average, sometimes before and
  ## sometimes after the calendar-time milestone <dmc>
  order_seen <- NULL
  lstn <- listener(silent = TRUE)
  lstn$add_milestones(
    milestone(name = 'dmc', when = calendarTime(time = 12),
              action = function(trial) order_seen <<- c(order_seen, 'dmc')),
    milestone(name = 'interim', when = eventNumber(endpoint = 'os', n = 38),
              action = function(trial) order_seen <<- c(order_seen, 'interim')),
    milestone(name = 'final', when = calendarTime(time = 40))
  )
  ctl <- controller(make_trial(seed = 2), lstn)
  ctl$run(n = 30, plot_event = FALSE, silent = TRUE)

  out <- ctl$get_output()
  interim_first <- out[['milestone_time_<interim>']] < 12

  expect_true(any(interim_first) && any(!interim_first))
  expect_identical(
    order_seen,
    as.vector(rbind(ifelse(interim_first, 'interim', 'dmc'),
                    ifelse(interim_first, 'dmc', 'interim')))
  )

})

test_that('milestones at the same time are triggered in the order of registration', {

  order_seen <- NULL
  lstn <- listener(silent = TRUE)
  lstn$add_milestones(
    milestone(name = 'late', when = calendarTime(time = 20)),
    milestone(name = 'b', when = calendarTime(time = 10),
              action = function(trial) order_seen <<- c(order_seen, 'b')),
    milestone(name = 'a', when = calendarTime(time = 10),
              action = function(trial) order_seen <<- c(order_seen, 'a'))
  )
  controller(make_trial(), lstn)$run(n = 1, plot_event = FALSE, silent = TRUE)

  expect_identical(order_seen, c('b', 'a'))

})

test_that('a milestone that cannot be reached is an error after the others are triggered', {

  tr <- make_trial()
  lstn <- listener(silent = TRUE)
  lstn$add_milestones(
    milestone(name = 'never', when = eventNumber(endpoint = 'os', n = 1000)),
    milestone(name = 'final', when = calendarTime(time = 20))
  )

  expect_error(
    controller(tr, lstn)$run(n = 1, plot_event = FALSE, silent = TRUE),
    'Check your triggering condition for the milestone <never>'
  )
  expect_equal(tr$get_milestone_time(), c(final = 20))

})

test_that('a condition can refer to an arm added by another milestone', {

  tr <- make_trial()
  lstn <- listener(silent = TRUE)
  lstn$add_milestones(
    ## registered first, but <high> is not in the trial until <add>
    milestone(name = 'high_50', when = enrollment(n = 50, arms = 'high')),
    milestone(name = 'add', when = calendarTime(time = 5),
              action = function(trial) {
                trial$add_arms(sample_ratio = 2, make_arm('high', .03))
              })
  )
  controller(tr, lstn)$run(n = 1, plot_event = FALSE, silent = TRUE)

  times <- tr$get_milestone_time()
  expect_equal(names(times), c('add', 'high_50'))
  expect_equal(sum(tr$get_locked_data('high_50')$arm == 'high'), 50)

})

test_that('an arm that is never added is still an error', {

  lstn <- listener(silent = TRUE)
  lstn$add_milestones(
    milestone(name = 'typo', when = enrollment(n = 50, arms = 'hihg')),
    milestone(name = 'final', when = calendarTime(time = 20))
  )

  expect_error(
    controller(make_trial(), lstn)$run(n = 1, plot_event = FALSE, silent = TRUE),
    'milestone <typo>.*have never been in the trial'
  )

})

test_that('looking for the next milestone raises no extra warning', {

  ## <trt> is removed at <drop>, then listed in the condition of <final>,
  ## which is warned about once, when <final> is triggered
  tr <- suppressMessages(make_trial(silent = FALSE))
  lstn <- listener(silent = TRUE)
  lstn$add_milestones(
    milestone(name = 'final', when = enrollment(n = 300, arms = c('pbo', 'trt'))),
    milestone(name = 'm8', when = calendarTime(time = 8)),
    milestone(name = 'drop', when = calendarTime(time = 5),
              action = function(trial) {
                remove_arms(trial, arms_name = 'trt', additional_followup = Inf)
              })
  )
  ctl <- controller(tr, lstn)

  warned <- NULL
  suppressMessages(
    withCallingHandlers(
      ctl$run(n = 1, plot_event = FALSE, silent = FALSE),
      warning = function(w) {
        warned <<- c(warned, conditionMessage(w))
        invokeRestart('muffleWarning')
      })
  )

  expect_length(grep('were removed', warned), 1)

})
