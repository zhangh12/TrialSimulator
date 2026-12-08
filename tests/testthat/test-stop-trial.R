# stop_trial() ends a replicate at the current milestone: milestones that
# are not yet triggered are skipped and their time is saved as Inf.

make_arm <- function(name, rate) {
  a <- arm(name = name)
  a$add_endpoints(endpoint(name = 'os', type = 'tte', generator = rexp, rate = rate))
  a
}

make_trial <- function(seed = 1, silent = TRUE) {
  tr <- trial(name = 't', n_patients = 300, seed = seed, silent = silent,
              enroller = StaggeredRecruiter,
              accrual_rate = data.frame(end_time = Inf, piecewise_rate = 15))
  tr$add_arms(sample_ratio = c(1, 1), make_arm('pbo', .05), make_arm('trt', .05))
  tr
}

## stop for futility at <interim> when z > 0
make_listener <- function(interim_action = NULL, silent = TRUE) {
  if(is.null(interim_action)){
    interim_action <- function(trial) {
      fit <- fitLogrank(Surv(os, os_event) ~ arm, placebo = 'pbo',
                        data = trial$get_locked_data('interim'),
                        alternative = 'less')
      trial$save(fit$z > 0, 'futile')
      if(fit$z > 0){
        stop_trial(trial)
      }
    }
  }

  lstn <- listener(silent = silent)
  lstn$add_milestones(
    milestone(name = 'interim', when = eventNumber(endpoint = 'os', n = 60),
              action = interim_action),
    milestone(name = 'lpi', when = enrollment(n = 300)),
    milestone(name = 'final', when = eventNumber(endpoint = 'os', n = 200),
              action = function(trial) {
                trial$save(nrow(trial$get_locked_data('final')), 'n_final')
              })
  )
  lstn
}

test_that('milestones after stop_trial() are not triggered', {

  ctl <- controller(make_trial(), make_listener())
  ctl$run(n = 20, plot_event = FALSE, silent = TRUE)
  out <- ctl$get_output()

  ## some replicates are stopped and some are not
  expect_true(any(out$futile) && any(!out$futile))

  stopped <- out[out$futile, ]
  expect_true(all(is.finite(stopped[['milestone_time_<interim>']])))
  expect_true(all(stopped[['milestone_time_<lpi>']] == Inf))
  expect_true(all(stopped[['milestone_time_<final>']] == Inf))
  ## columns saved by skipped actions are missing
  expect_true(all(is.na(stopped$n_final)))
  expect_true(all(is.na(stopped[['n_events_<final>_<os>']])))

  ## replicates that are not stopped are complete
  completed <- out[!out$futile, ]
  expect_true(all(is.finite(completed[['milestone_time_<lpi>']])))
  expect_true(all(is.finite(completed[['milestone_time_<final>']])))
  expect_true(all(completed$n_final == 300))

})

test_that('replicates that are not stopped are the same as without stop_trial()', {

  ctl <- controller(make_trial(), make_listener())
  ctl$run(n = 20, plot_event = FALSE, silent = TRUE)
  out <- ctl$get_output()

  ## same decision saved, but the trial always continues
  ctl0 <- controller(
    make_trial(),
    make_listener(function(trial) {
      fit <- fitLogrank(Surv(os, os_event) ~ arm, placebo = 'pbo',
                        data = trial$get_locked_data('interim'),
                        alternative = 'less')
      trial$save(fit$z > 0, 'futile')
    })
  )
  ctl0$run(n = 20, plot_event = FALSE, silent = TRUE)
  out0 <- ctl0$get_output()

  expect_identical(out$futile, out0$futile)
  expect_identical(out[['milestone_time_<interim>']],
                   out0[['milestone_time_<interim>']])
  expect_equal(out[!out$futile, names(out0)], out0[!out0$futile, ],
               ignore_attr = TRUE)

})

test_that('the rest of the action function is executed after stop_trial()', {

  tr <- make_trial()
  lstn <- make_listener(function(trial) {
    stop_trial(trial)
    trial$save('yes', 'after_stop')
  })
  ctl <- controller(tr, lstn)
  ctl$run(n = 1, plot_event = FALSE, silent = TRUE)
  out <- ctl$get_output()

  expect_identical(out$after_stop, 'yes')
  expect_equal(out[['milestone_time_<final>']], Inf)

  ## only triggered milestones are known to the trial
  expect_identical(names(tr$get_milestone_time()), 'interim')
  expect_error(tr$get_locked_data('final'))

})

test_that('stop_trial() at the last milestone changes nothing', {

  run_final <- function(action) {
    lstn <- listener(silent = TRUE)
    lstn$add_milestones(
      milestone(name = 'interim', when = eventNumber(endpoint = 'os', n = 60)),
      milestone(name = 'final', when = eventNumber(endpoint = 'os', n = 200),
                action = action)
    )
    ctl <- controller(make_trial(), lstn)
    ctl$run(n = 2, plot_event = FALSE, silent = TRUE)
    ctl$get_output()
  }

  expect_identical(run_final(function(trial) stop_trial(trial)),
                   run_final(doNothing))

})

test_that('milestones stopped at the same time are skipped as well', {

  lstn <- listener(silent = TRUE)
  lstn$add_milestones(
    milestone(name = 'a', when = calendarTime(time = 10),
              action = function(trial) stop_trial(trial)),
    milestone(name = 'b', when = calendarTime(time = 10)),
    milestone(name = 'early', when = calendarTime(time = 5))
  )
  ctl <- controller(make_trial(), lstn)
  ctl$run(n = 1, plot_event = FALSE, silent = TRUE)
  out <- ctl$get_output()

  expect_equal(out[['milestone_time_<early>']], 5)
  expect_equal(out[['milestone_time_<a>']], 10)
  expect_equal(out[['milestone_time_<b>']], Inf)

})

test_that('stop_trial() cannot be called outside an action function', {

  expect_error(stop_trial(make_trial()), 'within an action function')

})

test_that('stop_trial() reports what is skipped', {

  tr <- suppressMessages(make_trial(silent = FALSE))
  lstn <- suppressMessages(
    make_listener(function(trial) stop_trial(trial), silent = FALSE)
  )
  ctl <- controller(tr, lstn)

  msg <- NULL
  withCallingHandlers(
    suppressWarnings(ctl$run(n = 1, plot_event = FALSE, silent = FALSE)),
    message = function(m) {
      msg <<- c(msg, conditionMessage(m))
      invokeRestart('muffleMessage')
    })

  expect_length(grep('Trial is stopped at milestone <interim>', msg), 1)
  expect_length(grep('<lpi, final> are not triggered', msg), 1)

})

test_that('the milestone being triggered is named when milestones are due at the same time', {

  ## <a> and <b> are triggered at the same time, <a> first; the action
  ## function of <b> is the one calling stop_trial() and update_milestone()
  run_b <- function(b_action) {
    tr <- suppressMessages(make_trial(silent = FALSE))
    lstn <- listener(silent = TRUE)
    lstn$add_milestones(
      milestone(name = 'a', when = calendarTime(time = 10)),
      milestone(name = 'b', when = calendarTime(time = 10), action = b_action),
      milestone(name = 'c', when = calendarTime(time = 20))
    )
    private_of(lstn)$mute(FALSE)
    controller(tr, lstn)$run(n = 1, plot_event = FALSE, silent = FALSE)
  }

  msg <- NULL
  withCallingHandlers(
    run_b(function(trial) stop_trial(trial)),
    message = function(m) {
      msg <<- c(msg, conditionMessage(m))
      invokeRestart('muffleMessage')
    })
  expect_length(grep('Trial is stopped at milestone <b>', msg), 1)

  expect_error(
    suppressMessages(run_b(function(trial) {
      update_milestone(trial, name = 'unknown', when = calendarTime(time = 30))
    })),
    'cannot be modified in milestone <b>')

})
