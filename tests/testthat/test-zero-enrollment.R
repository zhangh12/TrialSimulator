# A milestone can be triggered before the first patient is enrolled, e.g.,
# when accrual starts with a pause (piecewise_rate = 0). The locked data
# are empty, and the trial carries on normally afterwards.

make_arm <- function(name, rate) {
  a <- arm(name = name)
  a$add_endpoints(
    endpoint(name = 'os', type = 'tte', generator = rexp, rate = rate),
    endpoint(name = 'orr', type = 'non-tte', readout = c(orr = 2),
             generator = rbinom, size = 1, prob = .3)
  )
  a
}

## accrual is paused until month 20; <early> is triggered at month 12.5
run_one <- function(action) {
  tr <- trial(name = 't', n_patients = 120, seed = 1, silent = TRUE,
              enroller = StaggeredRecruiter,
              accrual_rate = data.frame(end_time = c(20, Inf),
                                        piecewise_rate = c(0, 6)))
  tr$add_arms(sample_ratio = c(1, 1), make_arm('pbo', .05), make_arm('trt', .04))

  lstn <- listener(silent = TRUE)
  lstn$add_milestones(
    milestone(name = 'early', when = calendarTime(time = 12.5), action = action),
    milestone(name = 'final', when = eventNumber(endpoint = 'os', n = 60),
              action = function(trial) {
                locked <- trial$get_locked_data('final')
                trial$save(value = nrow(locked), name = 'n_final')
                trial$save(value = min(locked$enroll_time), name = 'first_in')
              })
  )

  ctl <- controller(tr, lstn)
  ctl$run(n = 1, plot_event = FALSE, silent = TRUE)
  ctl$get_output()
}

test_that('a milestone triggered before the first enrollment locks empty data', {

  n_early <- NA
  out <- run_one(function(trial) {
    n_early <<- nrow(trial$get_locked_data('early'))
  })

  expect_identical(n_early, 0L)
  expect_equal(out[['milestone_time_<early>']], 12.5)
  expect_true(out[['milestone_time_<final>']] > 20)
  expect_true(out$first_in > 20)
  expect_true(out$n_final > 0)

  ## event counts saved for the empty snapshot are all zero
  expect_equal(out[['n_events_<early>_<patient_id>']], 0)
  expect_equal(out[['n_events_<early>_<os>']], 0)
  expect_equal(out[['n_events_<early>_<orr>']], 0)

})

test_that('an empty snapshot is not warned about, a snapshot without event is', {

  run_early <- function(time) {
    tr <- trial(name = 't', n_patients = 120, seed = 1, silent = TRUE,
                enroller = StaggeredRecruiter,
                accrual_rate = data.frame(end_time = c(20, Inf),
                                          piecewise_rate = c(0, 6)))
    tr$add_arms(sample_ratio = c(1, 1), make_arm('pbo', 1e-6), make_arm('trt', 1e-6))
    lstn <- listener(silent = TRUE)
    lstn$add_milestones(
      milestone(name = 'early', when = calendarTime(time = time), action = doNothing)
    )
    controller(tr, lstn)$run(n = 1, plot_event = FALSE, silent = TRUE)
  }

  ## no patient yet
  expect_no_warning(run_early(12.5))
  ## locked right when the first patient is enrolled: nothing is observed
  expect_warning(run_early(20 + 1 / 6), 'No TTE event or non-TTE readout')
  ## patients are followed for less than a month: no event (rate is tiny)
  ## and no readout (2 months) yet. It used not to be warned about, as
  ## follow-up time was counted instead of events.
  expect_warning(run_early(21), 'No TTE event or non-TTE readout')
  ## readouts are available
  expect_no_warning(run_early(25))

})

test_that('adaptations work at a milestone with no patient enrolled', {

  ## accrual restarts 3 months after <early> instead of at month 20
  out <- run_one(function(trial) {
    update_accrual_rate(trial, data.frame(end_time = c(3, Inf),
                                          piecewise_rate = c(0, 6)))
  })
  expect_true(out$first_in > 15.5 && out$first_in < 20)

  out <- run_one(function(trial) resize(trial, n_patients = 150))
  expect_true(out$n_final > 0)

  out <- run_one(function(trial) {
    update_sample_ratio(trial, arm_names = c('pbo', 'trt'), sample_ratios = c(1, 2))
  })
  expect_true(out$n_final > 0)

  out <- run_one(function(trial) {
    remove_arms(trial, arms_name = 'trt', additional_followup = 0)
  })
  expect_true(out$n_final > 0)

  out <- run_one(function(trial) {
    trial$add_arms(sample_ratio = 1, make_arm('trt2', .03))
  })
  expect_true(out$n_final > 0)

  out <- run_one(function(trial) {
    update_generator(trial, arm_name = 'trt', endpoint_name = 'os',
                     generator = rexp, rate = .02)
  })
  expect_true(out$n_final > 0)

})
