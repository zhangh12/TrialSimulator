# resize() enrolls the added patients after the current milestone, also
# when planned enrollment was completed before it.

make_arm <- function(name, rate) {
  a <- arm(name = name)
  a$add_endpoints(endpoint(name = 'os', type = 'tte', generator = rexp, rate = rate))
  a
}

## 120 patients at 6 per month, so enrollment is completed at month 20.
## The trial is resized to 150 at <interim> and data are inspected at <final>.
enroll_time_after_resize <- function(interim_time, final_time = 100) {
  tr <- trial(name = 't', n_patients = 120, seed = 1, silent = TRUE,
              enroller = StaggeredRecruiter,
              accrual_rate = data.frame(end_time = Inf, piecewise_rate = 6))
  tr$add_arms(sample_ratio = c(1, 1), make_arm('pbo', .05), make_arm('trt', .04))

  enroll_time <- NULL
  lstn <- listener(silent = TRUE)
  lstn$add_milestones(
    milestone(name = 'interim', when = calendarTime(time = interim_time),
              action = function(trial) resize(trial, n_patients = 150)),
    milestone(name = 'final', when = calendarTime(time = final_time),
              action = function(trial) {
                enroll_time <<- sort(trial$get_locked_data('final')$enroll_time)
              })
  )

  controller(tr, lstn)$run(n = 1, plot_event = FALSE, silent = TRUE)
  enroll_time
}

test_that('patients added after enrollment completion are enrolled after the milestone', {

  enroll_time <- enroll_time_after_resize(interim_time = 30)

  expect_length(enroll_time, 150)
  expect_equal(enroll_time[1:120], (1:120) / 6)

  added <- enroll_time[121:150]
  expect_true(all(added > 30))
  ## accrual resumes at 6 per month
  expect_equal(diff(added), rep(1 / 6, 29))
  expect_true(added[1] <= 30 + 1 / 6)

})

test_that('resize() during enrollment continues the accrual curve', {

  enroll_time <- enroll_time_after_resize(interim_time = 10)

  expect_equal(enroll_time, (1:150) / 6)

})

test_that('resize() fails clearly when no enrollment time is reserved after the milestone', {

  ## enrollment times are reserved up to month 200 (10 x 120 patients)
  expect_error(enroll_time_after_resize(interim_time = 198, final_time = 300),
               'at most <12> more patients can be enrolled')

})
