# resize() can reduce the sample size down to the number of patients
# enrolled by the current milestone; resizing to that number stops
# enrollment while enrolled patients are still followed.

make_arm <- function(name, rate) {
  a <- arm(name = name)
  a$add_endpoints(endpoint(name = 'os', type = 'tte', generator = rexp, rate = rate))
  a
}

## 120 patients at 6 per month: 60 are enrolled at month 10, enrollment is
## completed at month 20. Returns data locked at <final>, sorted by
## enroll time.
run_one <- function(action_10, action_30 = doNothing) {
  tr <- trial(name = 't', n_patients = 120, seed = 1, silent = TRUE,
              enroller = StaggeredRecruiter,
              accrual_rate = data.frame(end_time = Inf, piecewise_rate = 6))
  tr$add_arms(sample_ratio = c(1, 1), make_arm('pbo', .05), make_arm('trt', .04))

  locked <- NULL
  lstn <- listener(silent = TRUE)
  lstn$add_milestones(
    milestone(name = 'm10', when = calendarTime(time = 10), action = action_10),
    milestone(name = 'm30', when = calendarTime(time = 30), action = action_30),
    milestone(name = 'final', when = calendarTime(time = 60),
              action = function(trial) {
                d <- trial$get_locked_data('final')
                locked <<- d[order(d$enroll_time), ]
              })
  )

  controller(tr, lstn)$run(n = 1, plot_event = FALSE, silent = TRUE)
  locked
}

test_that('resize() reduces the sample size', {

  d <- run_one(function(trial) resize(trial, n_patients = 90))

  expect_equal(d$enroll_time, (1:90) / 6)
  expect_equal(as.vector(table(d$arm)), c(45, 45))

})

test_that('resize() to the number of enrolled patients stops enrollment', {

  enrolled <- NULL
  d <- run_one(function(trial) {
    enrolled <<- trial$get_locked_data('m10')
    resize(trial, n_patients = nrow(enrolled))
  })

  expect_equal(d$enroll_time, (1:60) / 6)
  ## enrolled patients are kept and followed
  expect_identical(sort(d$patient_id), sort(enrolled$patient_id))
  expect_gt(sum(d$os_event), sum(enrolled$os_event))

})

test_that('resize() cannot go below the number of enrolled patients', {

  expect_error(run_one(function(trial) resize(trial, n_patients = 59)),
               '<60> patients are already enrolled')

})

test_that('resize() to the current sample size changes nothing', {

  d0 <- run_one(doNothing)
  d1 <- run_one(function(trial) resize(trial, n_patients = 120))

  expect_identical(d1, d0)

  ## also after enrollment is completed
  d2 <- run_one(doNothing, function(trial) resize(trial, n_patients = 120))
  expect_identical(d2, d0)

})

test_that('a trial can be resized up after being resized down', {

  d <- run_one(function(trial) resize(trial, n_patients = 90),
               function(trial) resize(trial, n_patients = 150))

  expect_equal(d$enroll_time, c((1:90) / 6, 30 + (1:60) / 6))

  ## enrollment is stopped at month 10 and resumed at month 30
  d <- run_one(function(trial) resize(trial, n_patients = 60),
               function(trial) resize(trial, n_patients = 100))

  expect_equal(d$enroll_time, c((1:60) / 6, 30 + (1:40) / 6))

  ## resized up again while the reduced enrollment is ongoing: dropped
  ## enrollment times are reused first
  d <- run_one(function(trial) {
    resize(trial, n_patients = 90)
    resize(trial, n_patients = 130)
  })

  expect_equal(d$enroll_time, (1:130) / 6)

})

test_that('resize() to a smaller size works with other adaptations', {

  ## slower accrual for the 30 remaining patients
  d <- run_one(function(trial) {
    resize(trial, n_patients = 90)
    update_accrual_rate(trial, data.frame(end_time = Inf, piecewise_rate = 3))
  })
  expect_equal(d$enroll_time, c((1:60) / 6, 10 + (1:30) / 3))

  ## same result when called in the other order
  d <- run_one(function(trial) {
    update_accrual_rate(trial, data.frame(end_time = Inf, piecewise_rate = 3))
    resize(trial, n_patients = 90)
  })
  expect_equal(d$enroll_time, c((1:60) / 6, 10 + (1:30) / 3))

  ## an arm is removed together with the reduction
  d <- run_one(function(trial) {
    resize(trial, n_patients = 90)
    remove_arms(trial, arms_name = 'trt', additional_followup = Inf)
  })
  expect_equal(nrow(d), 90)
  expect_true(all(d$arm[d$enroll_time > 10] == 'pbo'))

  ## an arm is removed after enrollment was stopped
  d <- run_one(function(trial) resize(trial, n_patients = 60),
               function(trial) remove_arms(trial, arms_name = 'trt',
                                           additional_followup = 0))
  expect_equal(nrow(d), 60)

  ## accrual rate is updated after enrollment was stopped, then resized up
  d <- run_one(function(trial) resize(trial, n_patients = 60),
               function(trial) {
                 update_accrual_rate(trial, data.frame(end_time = Inf, piecewise_rate = 3))
                 resize(trial, n_patients = 70)
               })
  expect_equal(d$enroll_time, c((1:60) / 6, 30 + (1:10) / 3))

  ## sample ratio is updated together with the reduction
  d <- run_one(function(trial) {
    resize(trial, n_patients = 90)
    update_sample_ratio(trial, arm_names = c('pbo', 'trt'), sample_ratios = c(1, 2))
  })
  expect_equal(as.vector(table(d$arm[d$enroll_time > 10])), c(10, 20))

})

test_that('conditions on enrollment respect the reduced sample size', {

  tr <- trial(name = 't', n_patients = 120, seed = 1, silent = TRUE,
              enroller = StaggeredRecruiter,
              accrual_rate = data.frame(end_time = Inf, piecewise_rate = 6))
  tr$add_arms(sample_ratio = c(1, 1), make_arm('pbo', .05), make_arm('trt', .04))

  lstn <- listener(silent = TRUE)
  lstn$add_milestones(
    milestone(name = 'm10', when = calendarTime(time = 10),
              action = function(trial) resize(trial, n_patients = 90)),
    milestone(name = 'last_in', when = enrollment(n = 90)),
    milestone(name = 'final', when = calendarTime(time = 60))
  )
  ctl <- controller(tr, lstn)
  ctl$run(n = 1, plot_event = FALSE, silent = TRUE)

  expect_equal(ctl$get_output()[['milestone_time_<last_in>']], 15)

})

test_that('resize() to a smaller size works under stratified randomization', {

  set.seed(6)
  rng <- function(n) data.frame(sex = sample(c('M', 'F'), n, replace = TRUE))
  make_stratified_arm <- function(name) {
    a <- arm(name = name)
    a$add_endpoints(
      endpoint(name = 'sex', type = 'non-tte', readout = c(sex = 0), generator = rng),
      endpoint(name = 'os', type = 'tte', generator = rexp, rate = .05)
    )
    a
  }

  tr <- trial(name = 't', n_patients = 240, seed = 10, silent = TRUE,
              enroller = StaggeredRecruiter,
              accrual_rate = data.frame(end_time = Inf, piecewise_rate = 12),
              stratification_factors = 'sex')
  tr$add_arms(sample_ratio = c(1, 1),
              make_stratified_arm('pbo'), make_stratified_arm('trt'))

  lstn <- listener(silent = TRUE)
  lstn$add_milestones(
    milestone(name = 'm10', when = calendarTime(time = 10),
              action = function(trial) resize(trial, n_patients = 180)),
    milestone(name = 'final', when = calendarTime(time = 60))
  )
  controller(tr, lstn)$run(n = 1, plot_event = FALSE, silent = TRUE)

  d <- tr$get_locked_data('final')
  expect_equal(nrow(d), 180)
  expect_equal(sort(d$enroll_time), (1:180) / 12)

  ## patients randomized after the reduction are balanced within strata
  late <- d[d$enroll_time > 10, ]
  for(s in unique(late$sex)){
    counts <- table(late$arm[late$sex == s])
    expect_lte(abs(diff(as.vector(counts))), 1)
  }

})

test_that('crossover() works at a later milestone after enrollment is stopped', {

  switched <- NULL
  d <- run_one(
    function(trial) resize(trial, n_patients = 60),
    function(trial) {
      what <- function(patient_data)
        data.frame(patient_id = patient_data$patient_id,
                   new_treatment = ifelse(patient_data$arm == 'pbo', 'trt', NA_character_))
      how <- function(patient_data)
        data.frame(patient_id = patient_data$patient_id,
                   os = ifelse(patient_data$os > patient_data$switch_time,
                               patient_data$switch_time +
                                 2 * (patient_data$os - patient_data$switch_time),
                               patient_data$os))
      switched <<- trial$get_locked_data('m30')
      crossover(trial, what = what, how = how)
    })

  expect_equal(nrow(d), 60)
  ## pbo patients still at risk at month 30 have their remaining OS doubled
  at_risk <- switched$patient_id[switched$arm == 'pbo' & switched$os_event == 0]
  expect_gt(length(at_risk), 0)
  expect_true(all(d$n_switches[d$patient_id %in% at_risk] == 1))

})

test_that('analyses of locked data are unaffected by resizing down', {

  run_cp <- function(shrink) {
    res <- NULL
    run_one(function(trial) {
      if(shrink) resize(trial, n_patients = 60)
      res <<- trial$eventNumberReestimationFromConditionalPower(
        'm10', Surv(os, os_event) ~ arm,
        placebo = 'pbo', alternative = 'less',
        alpha = 0.025, target_cp = 0.9, effect = 'trend')
    })
    res
  }

  expect_identical(run_cp(shrink = TRUE), run_cp(shrink = FALSE))

})
