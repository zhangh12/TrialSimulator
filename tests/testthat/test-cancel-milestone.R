# cancel_milestone() cancels milestones that are not triggered yet: they
# are skipped and their time is saved as Inf, while other milestones are
# triggered as usual.

make_arm <- function(name, rate) {
  a <- arm(name = name)
  a$add_endpoints(endpoint(name = 'os', type = 'tte', generator = rexp, rate = rate))
  a
}

make_trial <- function(seed = 1, name = 't') {
  tr <- trial(name = name, n_patients = 300, seed = seed, silent = TRUE,
              enroller = StaggeredRecruiter,
              accrual_rate = data.frame(end_time = Inf, piecewise_rate = 15))
  tr$add_arms(sample_ratio = c(1, 1), make_arm('pbo', .05), make_arm('trt', .05))
  tr
}

## milestones <a>, <b>, <c> and <d> at month 5, 10, 15 and 20. a_action is
## executed at <a>; names of executed milestones are appended to
## <executed> in the calling environment of the test
make_listener <- function(a_action, record = function(name) NULL) {
  lstn <- listener(silent = TRUE)
  lstn$add_milestones(
    milestone(name = 'a', when = calendarTime(time = 5),
              action = function(trial) { record('a'); a_action(trial) }),
    milestone(name = 'b', when = calendarTime(time = 10),
              action = function(trial) record('b')),
    milestone(name = 'c', when = calendarTime(time = 15),
              action = function(trial) record('c')),
    milestone(name = 'd', when = calendarTime(time = 20),
              action = function(trial) record('d'))
  )
  lstn
}

run <- function(a_action, record = function(name) NULL, n = 1, seed = 1) {
  ctl <- controller(make_trial(seed = seed), make_listener(a_action, record))
  ctl$run(n = n, plot_event = FALSE, silent = TRUE)
  ctl
}

times <- function(ctl) {
  out <- ctl$get_output()
  unlist(out[1, paste0('milestone_time_<', c('a', 'b', 'c', 'd'), '>')],
         use.names = FALSE)
}

test_that('a cancelled milestone is not triggered, the others are', {

  executed <- NULL
  record <- function(name) executed <<- c(executed, name)

  tr <- make_trial()
  ctl <- controller(tr, make_listener(
    function(trial) cancel_milestone(trial, name = 'c'), record))
  ctl$run(n = 1, plot_event = FALSE, silent = TRUE)
  expect_equal(times(ctl), c(5, 10, Inf, 20))
  expect_identical(executed, c('a', 'b', 'd'))
  ## only triggered milestones have a time in the trial
  expect_named(tr$get_milestone_time(), c('a', 'b', 'd'))

  ## the method of the trial is equivalent
  executed <- NULL
  ctl <- run(function(trial) trial$cancel_milestone(name = 'b'), record)
  expect_equal(times(ctl), c(5, Inf, 15, 20))
  expect_identical(executed, c('a', 'c', 'd'))

})

test_that('several milestones can be cancelled', {

  ## in one call
  ctl <- run(function(trial) cancel_milestone(trial, name = c('b', 'd')))
  expect_equal(times(ctl), c(5, Inf, 15, Inf))

  ## in more than one call; cancelling a milestone again changes nothing
  ctl <- run(function(trial) {
    cancel_milestone(trial, name = 'b')
    cancel_milestone(trial, name = c('b', 'c'))
  })
  expect_equal(times(ctl), c(5, Inf, Inf, 20))

  ## a trial ends when all the milestones left are cancelled
  ctl <- run(function(trial) cancel_milestone(trial, name = c('b', 'c', 'd')))
  expect_equal(times(ctl), c(5, Inf, Inf, Inf))

})

test_that('a cancellation takes effect after the action function returns', {

  ## an update requested before the cancellation is discarded with it
  ctl <- run(function(trial) {
    update_milestone(trial, name = 'c', when = calendarTime(time = 7))
    cancel_milestone(trial, name = 'c')
  })
  expect_equal(times(ctl), c(5, 10, Inf, 20))

  ## a milestone due at the same time is cancelled before it is evaluated
  lstn <- listener(silent = TRUE)
  executed <- NULL
  lstn$add_milestones(
    milestone(name = 'a', when = calendarTime(time = 5),
              action = function(trial) cancel_milestone(trial, name = 'b')),
    milestone(name = 'b', when = calendarTime(time = 5),
              action = function(trial) executed <<- 'b')
  )
  ctl <- controller(make_trial(), lstn)
  ctl$run(n = 1, plot_event = FALSE, silent = TRUE)
  expect_equal(ctl$get_output()[['milestone_time_<b>']], Inf)
  expect_null(executed)

})

test_that('cancelled milestones are restored between replicates', {

  ## <c> is cancelled in some replicates only
  set.seed(1)
  ctl <- run(function(trial) {
    skip <- runif(1) < .5
    trial$save(value = skip, name = 'skip')
    if(skip) cancel_milestone(trial, name = 'c')
  }, n = 20, seed = NULL)
  out <- ctl$get_output()

  expect_true(any(out$skip) && any(!out$skip))
  expect_equal(out[['milestone_time_<c>']], ifelse(out$skip, Inf, 15))
  expect_true(all(out[['milestone_time_<d>']] == 20))

  res <- summarizeMilestoneTime(out)
  expect_equal(res[['triggered (%)']][res$milestone == 'c'],
               100 * mean(!out$skip))

})

test_that('cancel_milestone() can be used together with stop_trial()', {

  ctl <- run(function(trial) {
    cancel_milestone(trial, name = 'b')
    stop_trial(trial)
  })
  expect_equal(times(ctl), c(5, Inf, Inf, Inf))

})

test_that('cancel_milestone() checks what is cancelled', {

  expect_error(cancel_milestone(make_trial(), name = 'b'),
               'within an action function')

  expect_error(run(function(trial) cancel_milestone(trial, name = 2)),
               'name in cancel_milestone\\(\\) must be a character vector')
  expect_error(run(function(trial) cancel_milestone(trial, name = character(0))),
               'name in cancel_milestone\\(\\) must be a character vector')

  ## a name given more than once, likely a typo of another name
  expect_error(run(function(trial) cancel_milestone(trial, name = c('b', 'd', 'b'))),
               'Milestone\\(s\\) <b> are given more than once in name of cancel_milestone\\(\\)')

  expect_error(run(function(trial) cancel_milestone(trial, name = 'unknown')),
               'Milestone <unknown> is not registered with the trial and thus cannot be cancelled in milestone <a>')

  ## the milestone being triggered, or one triggered before
  expect_error(run(function(trial) cancel_milestone(trial, name = 'a')),
               'cancel_milestone\\(\\) called in the action function of milestone <a>: milestone <a> has already been triggered and cannot be cancelled')

  lstn <- make_listener(function(trial) NULL)
  lstn$add_milestones(
    milestone(name = 'e', when = calendarTime(time = 25),
              action = function(trial) cancel_milestone(trial, name = 'b')))
  expect_error(
    controller(make_trial(), lstn)$run(n = 1, plot_event = FALSE, silent = TRUE),
    'milestone <e>: milestone <b> has already been triggered and cannot be cancelled')

})

test_that('a cancelled milestone cannot be updated', {

  expect_error(
    run(function(trial) {
      cancel_milestone(trial, name = 'c')
      update_milestone(trial, name = 'c', when = calendarTime(time = 30))
    }),
    'update_milestone\\(\\) called in the action function of milestone <a>: milestone <c> is cancelled and cannot be updated')

  ## at a later milestone
  lstn <- listener(silent = TRUE)
  lstn$add_milestones(
    milestone(name = 'a', when = calendarTime(time = 5),
              action = function(trial) cancel_milestone(trial, name = 'c')),
    milestone(name = 'b', when = calendarTime(time = 10),
              action = function(trial) {
                update_milestone(trial, name = 'c', when = calendarTime(time = 30))
              }),
    milestone(name = 'c', when = calendarTime(time = 15))
  )
  expect_error(
    controller(make_trial(), lstn)$run(n = 1, plot_event = FALSE, silent = TRUE),
    'milestone <b>: milestone <c> is cancelled and cannot be updated')

})

test_that('cancel_milestone() reports what is cancelled', {

  lstn <- make_listener(function(trial) cancel_milestone(trial, name = c('b', 'd')))
  private_of(lstn)$mute(FALSE)
  ctl <- controller(make_trial(), lstn)

  msg <- NULL
  withCallingHandlers(
    suppressWarnings(ctl$run(n = 1, plot_event = FALSE, silent = FALSE)),
    message = function(m) {
      msg <<- c(msg, conditionMessage(m))
      invokeRestart('muffleMessage')
    })

  expect_length(
    grep('Milestone <b> is cancelled at milestone <a> and will not be triggered', msg), 1)
  expect_length(
    grep('Milestone <d> is cancelled at milestone <a> and will not be triggered', msg), 1)

})

test_that('a milestone cancelled in a trial of sync() does not affect other trials', {

  executed <- NULL
  record <- function(name) executed <<- c(executed, name)

  c1 <- controller(make_trial(seed = 1, name = 'T1'),
                   make_listener(function(trial) cancel_milestone(trial, name = 'c'),
                                 record))
  c2 <- controller(make_trial(seed = 2, name = 'T2'),
                   make_listener(function(trial) NULL))
  sync(c1, c2)$run(n = 2, plot_event = FALSE, silent = TRUE)

  expect_true(all(c1$get_output()[['milestone_time_<c>']] == Inf))
  expect_true(all(c1$get_output()[['milestone_time_<d>']] == 20))
  expect_true(all(c2$get_output()[['milestone_time_<c>']] == 15))
  expect_identical(executed, rep(c('a', 'b', 'd'), 2))

})
