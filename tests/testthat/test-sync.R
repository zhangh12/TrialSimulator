# sync() runs trials of several controllers together. Trials share the same
# calendar time, and milestones of all trials are triggered in the order of
# time. Outputs stay in the controllers.

make_arm <- function(name, rate) {
  a <- arm(name = name)
  a$add_endpoints(endpoint(name = 'os', type = 'tte', generator = rexp, rate = rate))
  a
}

## T1 enrolls from time 0; T2 starts at month 12
## Arms are created before trial(): creating an arm draws random numbers,
## which would otherwise fall between setting the seed and generating data.
make_t1 <- function(seed = 1) {
  pbo <- make_arm('pbo', .05)
  trt <- make_arm('trt', .04)
  tr <- trial(name = 'T1', n_patients = 200, seed = seed, silent = TRUE,
              enroller = StaggeredRecruiter,
              accrual_rate = data.frame(end_time = Inf, piecewise_rate = 10))
  tr$add_arms(sample_ratio = c(1, 1), pbo, trt)
  tr
}

make_t2 <- function(seed = 2, name = 'T2') {
  soc <- make_arm('soc', .06)
  new <- make_arm('new', .04)
  tr <- trial(name = name, n_patients = 120, seed = seed, silent = TRUE,
              enroller = StaggeredRecruiter,
              accrual_rate = data.frame(end_time = c(12, Inf),
                                        piecewise_rate = c(0, 8)))
  tr$add_arms(sample_ratio = c(1, 2), soc, new)
  tr
}

make_listener <- function(...) {
  lstn <- listener(silent = TRUE)
  lstn$add_milestones(...)
  lstn
}

t1_milestones <- function(log = function(...) NULL) {
  list(
    milestone(name = 'ia', when = eventNumber(endpoint = 'os', n = 40),
              action = function(trial) {
                log('T1', 'ia', trial$get_current_time())
                trial$save(nrow(trial$get_locked_data('ia')), 'n_ia')
              }),
    milestone(name = 'fa', when = eventNumber(endpoint = 'os', n = 120),
              action = function(trial) log('T1', 'fa', trial$get_current_time()))
  )
}

t2_milestones <- function(log = function(...) NULL) {
  list(
    milestone(name = 'start', when = calendarTime(time = 12),
              action = function(trial) log('T2', 'start', trial$get_current_time())),
    milestone(name = 'lpi', when = enrollment(n = 120),
              action = function(trial) {
                log('T2', 'lpi', trial$get_current_time())
                trial$save(sum(trial$get_locked_data('lpi')$os_event), 'events_lpi')
              }),
    milestone(name = 'fa', when = calendarTime(time = 60),
              action = function(trial) log('T2', 'fa', trial$get_current_time()))
  )
}

## controllers of trials whose actions draw random numbers, so that a
## replicate depends on seeds of both trials and on the order of their
## milestones
random_controllers <- function(seed1 = NULL, seed2 = NULL) {
  t1 <- make_t1(seed = seed1)
  t2 <- make_t2(seed = seed2)
  list(
    c1 = controller(t1, make_listener(
      milestone(name = 'ia', when = eventNumber(endpoint = 'os', n = 40),
                action = function(trial) {
                  trial$save(runif(1), 'u_ia')
                  resize(trial, n_patients = 260)
                }),
      milestone(name = 'fa', when = eventNumber(endpoint = 'os', n = 150),
                action = function(trial) {
                  trial$save(sum(trial$get_locked_data('fa')$os), 'sum_os')
                })
    )),
    c2 = controller(t2, make_listener(
      milestone(name = 'start', when = calendarTime(time = 12),
                action = function(trial) {
                  update_sample_ratio(trial, arm_names = c('soc', 'new'),
                                      sample_ratios = c(1, 1))
                }),
      milestone(name = 'fa', when = eventNumber(endpoint = 'os', n = 80),
                action = function(trial) {
                  trial$save(sum(trial$get_locked_data('fa')$os), 'sum_os')
                  trial$save(runif(1), 'u_fa')
                })
    ))
  )
}

## controllers of T1 and T2 with their default milestones
make_controllers <- function(log = function(...) NULL) {
  list(c1 = controller(make_t1(), do.call(make_listener, t1_milestones(log))),
       c2 = controller(make_t2(), do.call(make_listener, t2_milestones(log))))
}

test_that('controller(trial, listener)$run() is not affected by sync()', {

  ctl0 <- controller(make_t1(), do.call(make_listener, t1_milestones()))
  ctl0$run(n = 3, plot_event = FALSE, silent = TRUE)

  ctl1 <- controller(make_t1(), do.call(make_listener, t1_milestones()))
  ctl1$run(n = 3, plot_event = FALSE, silent = TRUE)

  expect_identical(ctl1$get_output(), ctl0$get_output())

})

test_that('trials without interaction give the same results as when run alone', {

  ctls <- make_controllers()
  sync(ctls$c1, ctls$c2)$run(n = 1, plot_event = FALSE, silent = TRUE)

  ctl1 <- controller(make_t1(), do.call(make_listener, t1_milestones()))
  ctl1$run(n = 1, plot_event = FALSE, silent = TRUE)
  ctl2 <- controller(make_t2(), do.call(make_listener, t2_milestones()))
  ctl2$run(n = 1, plot_event = FALSE, silent = TRUE)

  ## output of a controller is the same as when its trial is run alone
  expect_identical(ctls$c1$get_output(), ctl1$get_output())
  expect_identical(ctls$c2$get_output(), ctl2$get_output())

})

test_that('milestones of all trials are triggered in the order of time', {

  seen <- NULL
  log <- function(trial, milestone, time) {
    seen <<- rbind(seen, data.frame(trial = trial, milestone = milestone,
                                    time = time))
  }

  ctls <- make_controllers(log)
  sync(ctls$c2, ctls$c1)$run(n = 1, plot_event = FALSE, silent = TRUE)

  expect_equal(nrow(seen), 5)
  expect_false(is.unsorted(seen$time))
  ## milestones of the two trials are interleaved
  expect_gt(length(rle(seen$trial)$lengths), 2)

})

test_that('the trial given first goes first when milestones are at the same time', {

  seen <- NULL
  ctl <- function(tr, name) {
    controller(tr, make_listener(
      milestone(name = 'm', when = calendarTime(time = 30),
                action = function(trial) seen <<- c(seen, name))
    ))
  }

  sync(ctl(make_t1(), 'T1'), ctl(make_t2(), 'T2'))$run(
    n = 1, plot_event = FALSE, silent = TRUE)
  sync(ctl(make_t2(), 'T2'), ctl(make_t1(), 'T1'))$run(
    n = 1, plot_event = FALSE, silent = TRUE)

  expect_identical(seen, c('T1', 'T2', 'T2', 'T1'))

})

test_that('every controller keeps one row per replicate', {

  ctls <- make_controllers()
  sync(ctls$c1, ctls$c2)$run(n = 4, plot_event = FALSE, silent = TRUE)

  out1 <- ctls$c1$get_output()
  out2 <- ctls$c2$get_output()
  expect_equal(nrow(out1), 4)
  expect_equal(nrow(out2), 4)
  expect_true(all(out2[['milestone_time_<start>']] == 12))
  expect_equal(ctls$c1$get_output(cols = 'n_ia'), out1$n_ia)

  ## columns of the other trial are not in the output
  expect_false('n_ia' %in% names(out2))
  expect_false('events_lpi' %in% names(out1))

  ## replicates differ, and every replicate has seeds of its own
  expect_gt(length(unique(out2$events_lpi)), 1)
  expect_equal(length(unique(c(out1$seed, out2$seed))), 8)

})

test_that('tidy = TRUE is applied to all trials', {

  ctls <- make_controllers()
  sync(ctls$c1, ctls$c2)$run(n = 2, plot_event = FALSE, silent = TRUE,
                             tidy = TRUE)

  ## tidy = TRUE drops the per-arm table of event counts
  for(ctl in ctls){
    expect_length(grep('^n_events_<.*>_<arms>$', names(ctl$get_output()),
                       value = TRUE), 0)
  }

})

test_that('stop_trial() stops one trial only', {

  c1 <- controller(make_t1(), make_listener(
    milestone(name = 'ia', when = calendarTime(time = 10),
              action = function(trial) stop_trial(trial)),
    milestone(name = 'fa', when = calendarTime(time = 40))
  ))
  c2 <- controller(make_t2(), do.call(make_listener, t2_milestones()))
  sync(c1, c2)$run(n = 2, plot_event = FALSE, silent = TRUE)

  expect_true(all(c1$get_output()[['milestone_time_<fa>']] == Inf))
  expect_true(all(c2$get_output()[['milestone_time_<fa>']] == 60))

})

test_that('an error in one trial stops the simulation', {

  t1 <- make_t1()
  t2 <- make_t2()
  c1 <- controller(t1, do.call(make_listener, t1_milestones()))
  c2 <- controller(t2, make_listener(
    milestone(name = 'never', when = eventNumber(endpoint = 'os', n = 1000)),
    milestone(name = 'start', when = calendarTime(time = 12))
  ))

  expect_error(sync(c1, c2)$run(n = 2, plot_event = FALSE, silent = TRUE),
               'Check your triggering condition for the milestone <never>')

  ## every milestone that can be reached is triggered before the error
  expect_identical(names(t1$get_milestone_time()), c('ia', 'fa'))
  expect_identical(names(t2$get_milestone_time()), 'start')

  ## both controllers have a row of the failed replicate
  for(ctl in list(c1, c2)){
    out <- ctl$get_output()
    expect_equal(nrow(out), 1)
    expect_false(is.na(out$error_message))
  }

})

test_that('an error in an action function reports seeds of all trials', {

  c1 <- controller(make_t1(seed = 11), make_listener(
    milestone(name = 'ia', when = calendarTime(time = 10),
              action = function(trial) stop('oops'))
  ))
  c2 <- controller(make_t2(seed = 22), do.call(make_listener, t2_milestones()))

  expect_error(sync(c1, c2)$run(n = 1, plot_event = FALSE, silent = TRUE),
               'milestone <ia> of trial <T1>.*seed = <11> in trial <T1>, seed = <22> in trial <T2>')

})

test_that('reset() of sync() resets all controllers', {

  ctls <- make_controllers()
  sim <- sync(ctls$c1, ctls$c2)
  sim$run(n = 1, plot_event = FALSE, silent = TRUE)
  expect_error(sim$run(n = 1, plot_event = FALSE, silent = TRUE),
               'Trial <T1> has already been run.*reset\\(\\) of the object returned by sync')

  ## the controllers cannot be run alone either before being reset
  expect_error(ctls$c2$run(n = 1, plot_event = FALSE, silent = TRUE),
               'has already been called')

  sim$reset()
  sim$run(n = 2, plot_event = FALSE, silent = TRUE)
  expect_equal(nrow(ctls$c1$get_output()), 2)
  expect_equal(nrow(ctls$c2$get_output()), 2)

})

test_that('a controller that has been run alone cannot be synced before reset', {

  ctls <- make_controllers()
  ctls$c1$run(n = 1, plot_event = FALSE, silent = TRUE)
  sim <- sync(ctls$c1, ctls$c2)
  expect_error(sim$run(n = 1, plot_event = FALSE, silent = TRUE),
               'Trial <T1> has already been run')

  sim$reset()
  sim$run(n = 1, plot_event = FALSE, silent = TRUE)
  expect_equal(nrow(ctls$c1$get_output()), 1)

})

test_that('arguments of sync() are validated', {

  t1 <- make_t1()
  l1 <- do.call(make_listener, t1_milestones())
  l2 <- do.call(make_listener, t2_milestones())
  c1 <- controller(t1, l1)

  expect_error(sync(c1, controller(make_t2(name = 'T1'), l2)),
               'different names')
  expect_error(sync(c1, c1), 'different names')
  expect_error(sync(c1, controller(make_t2(), l1)), 'share the same listener')
  expect_error(sync(c1), 'at least two controllers')
  expect_error(sync(c1, make_t2()), 'controllers returned from controller')

})

test_that('a replicate is reproduced from the seeds of all trials', {

  ctls <- random_controllers()
  sync(ctls$c1, ctls$c2)$run(n = 3, plot_event = FALSE, silent = TRUE)
  third1 <- ctls$c1$get_output()[3, ]
  third2 <- ctls$c2$get_output()[3, ]

  again <- random_controllers(seed1 = third1$seed, seed2 = third2$seed)
  sync(again$c1, again$c2)$run(n = 1, plot_event = FALSE, silent = TRUE)

  expect_equal(again$c1$get_output(), third1, ignore_attr = TRUE)
  expect_equal(again$c2$get_output(), third2, ignore_attr = TRUE)

})

test_that('trials of sync() are run in parallel', {

  skip_if(Sys.getenv("R_COVR") == "true",
          "n_workers > 1 spawns R processes that covr cannot trace")
  skip_if_not_installed('mirai')
  ## workers load the installed package
  installed <- tryCatch(
    utils::packageDescription('TrialSimulator', lib.loc = .libPaths(),
                              fields = 'Version'),
    warning = function(w) NA, error = function(e) NA)
  skip_if(!identical(as.character(installed),
                     as.character(utils::packageVersion('TrialSimulator'))),
          'installed TrialSimulator is not the version being tested')

  ctls <- random_controllers()
  sync(ctls$c1, ctls$c2)$run(n = 5, n_workers = 2, plot_event = FALSE,
                             silent = TRUE)
  out1 <- ctls$c1$get_output()
  out2 <- ctls$c2$get_output()

  expect_equal(nrow(out1), 5)
  expect_equal(nrow(out2), 5)
  ## workers do not repeat each other
  expect_equal(anyDuplicated(c(out1$seed, out2$seed)), 0)
  expect_equal(anyDuplicated(out1$u_ia), 0)

  ## a replicate run on a worker is reproduced sequentially from its seeds
  again <- random_controllers(seed1 = out1$seed[4], seed2 = out2$seed[4])
  sync(again$c1, again$c2)$run(n = 1, plot_event = FALSE, silent = TRUE)
  expect_equal(again$c1$get_output(), out1[4, ], ignore_attr = TRUE)
  expect_equal(again$c2$get_output(), out2[4, ], ignore_attr = TRUE)

  ## more workers than replicates
  ctls <- random_controllers()
  sync(ctls$c1, ctls$c2)$run(n = 1, n_workers = 2, plot_event = FALSE,
                             silent = TRUE)
  expect_equal(nrow(ctls$c1$get_output()), 1)

  ## an error on a worker stops the simulation
  ctls <- random_controllers()
  c3 <- controller(make_t2(name = 'T3'), make_listener(
    milestone(name = 'start', when = calendarTime(time = 12),
              action = function(trial) stop('something is wrong'))
  ))
  expect_error(sync(ctls$c1, c3)$run(n = 4, n_workers = 2,
                                     plot_event = FALSE, silent = TRUE),
               'something is wrong')

})

test_that('trials can have milestones of the same name', {

  ctl <- function(tr, time) {
    controller(tr, make_listener(
      milestone(name = 'm', when = calendarTime(time = time),
                action = function(trial) trial$save(time, 'when'))
    ))
  }
  c1 <- ctl(make_t1(), 20)
  c2 <- ctl(make_t2(), 30)
  sync(c1, c2)$run(n = 2, plot_event = FALSE, silent = TRUE)

  expect_equal(c1$get_output()[['milestone_time_<m>']], c(20, 20))
  expect_equal(c1$get_output()$when, c(20, 20))
  expect_equal(c2$get_output()[['milestone_time_<m>']], c(30, 30))
  expect_equal(c2$get_output()$when, c(30, 30))

})

test_that('messages and warnings of trials in sync() are labeled with trial names', {

  ctl <- function(tr) {
    controller(tr, make_listener(
      milestone(name = 'm', when = calendarTime(time = 20),
                action = function(trial) {
                  message('hello')
                  warning('careful')
                })
    ))
  }

  ## every milestone that prints messages is preceded by the trial name;
  ## warnings are prefixed one by one
  msgs <- character(0)
  warns <- character(0)
  withCallingHandlers(
    sync(ctl(make_t1()), ctl(make_t2()))$run(
      n = 1, plot_event = FALSE, silent = FALSE),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart('muffleMessage')
    },
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart('muffleWarning')
    }
  )

  expect_identical(warns, c('Trial <T1>: careful', 'Trial <T2>: careful'))
  labels <- which(msgs %in% c('Trial <T1>:\n', 'Trial <T2>:\n'))
  expect_identical(msgs[labels], c('Trial <T1>:\n', 'Trial <T2>:\n'))
  ## the label goes first, then messages of the package and of the action
  expect_identical(labels[1], 1L)
  expect_match(msgs[2], 'Condition of milestone <m> is being checked',
               fixed = TRUE)
  expect_true('hello\n' %in% msgs[1:(labels[2] - 1)])
  expect_true('hello\n' %in% msgs[labels[2]:length(msgs)])

  ## not labeled when a trial is run alone
  expect_message(
    expect_warning(
      controller(make_t1(), make_listener(
        milestone(name = 'm', when = calendarTime(time = 20),
                  action = function(trial) {
                    message('hello')
                    warning('careful')
                  })
      ))$run(n = 1, plot_event = FALSE, silent = TRUE),
      '^careful$'),
    '^hello\n$')

})

test_that('outputs are written to the controllers by trial names', {

  ctls <- make_controllers()
  sim <- sync(ctls$c1, ctls$c2)
  row <- data.frame(x = 1)

  expect_error(
    private_of(sim)$write_output(list(list(T2 = row, T1 = row))),
    'do not match the controllers')

  private_of(sim)$write_output(list(list(T1 = data.frame(x = 1),
                                         T2 = data.frame(x = 2))))
  expect_equal(ctls$c1$get_output(), 1)
  expect_equal(ctls$c2$get_output(), 2)

})
