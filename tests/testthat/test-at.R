# at() triggers a milestone of a trial based on another trial run together
# by sync(): on a condition evaluated on the other trial, or when a
# milestone of the other trial is triggered.

make_arm <- function(name, rate) {
  a <- arm(name = name)
  a$add_endpoints(endpoint(name = 'os', type = 'tte', generator = rexp, rate = rate))
  a
}

## T1: 200 patients at 10 per month
make_t1 <- function(seed = 1) {
  pbo <- make_arm('pbo', .05)
  trt <- make_arm('trt', .04)
  tr <- trial(name = 'T1', n_patients = 200, seed = seed, silent = TRUE,
              enroller = StaggeredRecruiter,
              accrual_rate = data.frame(end_time = Inf, piecewise_rate = 10))
  tr$add_arms(sample_ratio = c(1, 1), pbo, trt)
  tr
}

## T2: 120 patients at 8 per month. Accrual is paused at the beginning;
## it is started by an action function.
make_t2 <- function(seed = 2) {
  soc <- make_arm('soc', .06)
  new <- make_arm('new', .04)
  tr <- trial(name = 'T2', n_patients = 120, seed = seed, silent = TRUE,
              enroller = StaggeredRecruiter,
              accrual_rate = data.frame(end_time = c(1000, Inf),
                                        piecewise_rate = c(0, 8)))
  tr$add_arms(sample_ratio = c(1, 1), soc, new)
  tr
}

start_accrual <- function(trial) {
  update_accrual_rate(trial, data.frame(end_time = Inf, piecewise_rate = 8))
}

make_listener <- function(...) {
  lstn <- listener(silent = TRUE)
  lstn$add_milestones(...)
  lstn
}

## run trials of pairs of a trial and its listener by sync(); return their
## controllers in a list named by trial names
run <- function(..., n = 1) {
  pairs <- list(...)
  ctls <- lapply(pairs, function(pair) controller(pair[[1]], pair[[2]]))
  names(ctls) <- vapply(pairs, function(pair) private_of(pair[[1]])$get_name(),
                        character(1))
  do.call(sync, unname(ctls))$run(n = n, plot_event = FALSE, silent = TRUE)
  ctls
}

test_that('a milestone is triggered when a milestone of another trial is', {

  for(t2_first in c(FALSE, TRUE)){

    seen <- NULL
    pair1 <- list(make_t1(), make_listener(
      milestone(name = 'ia', when = eventNumber(endpoint = 'os', n = 40),
                action = function(trial) seen <<- c(seen, 'T1 ia')),
      milestone(name = 'fa', when = eventNumber(endpoint = 'os', n = 120))
    ))
    pair2 <- list(make_t2(), make_listener(
      milestone(name = 'start', when = at('T1', 'ia'),
                action = function(trial) {
                  seen <<- c(seen, 'T2 start')
                  start_accrual(trial)
                }),
      milestone(name = 'lpi', when = enrollment(n = 120))
    ))

    ## the milestone of T1 goes first whatever the order of trials
    ctl <- if(t2_first) run(pair2, pair1) else run(pair1, pair2)

    out1 <- ctl$T1$get_output()
    out2 <- ctl$T2$get_output()

    expect_identical(seen, c('T1 ia', 'T2 start'))
    expect_equal(out2[['milestone_time_<start>']], out1[['milestone_time_<ia>']])
    ## T2 enrolls 120 patients at 8 per month from <start>
    expect_equal(out2[['milestone_time_<lpi>']],
                 out1[['milestone_time_<ia>']] + 15)
  }

})

test_that('a condition is evaluated on data of another trial', {

  pair1 <- list(make_t1(), make_listener(
    milestone(name = 'fa', when = eventNumber(endpoint = 'os', n = 120))
  ))
  pair2 <- list(make_t2(), make_listener(
    ## T1 has 200 patients at 10 per month
    milestone(name = 'start', when = at('T1', enrollment(n = 150)),
              action = start_accrual),
    ## endpoint <os> and arm <pbo> are those of T1
    milestone(name = 'm30', when = at('T1', eventNumber(endpoint = 'os', n = 30,
                                                        arms = 'pbo'))),
    milestone(name = 'lpi', when = enrollment(n = 120))
  ))

  t1 <- pair1[[1]]
  ctl <- run(pair1, pair2)
  out2 <- ctl$T2$get_output()

  expect_equal(out2[['milestone_time_<start>']], 15)
  expect_equal(out2[['milestone_time_<lpi>']], 30)

  d <- t1$get_locked_data('fa')
  pbo_event_time <- sort((d$enroll_time + d$os)[d$arm == 'pbo' & d$os_event == 1])
  expect_equal(out2[['milestone_time_<m30>']], pbo_event_time[30])

})

test_that('a trial can react to another one in both directions', {

  ## T1 slows down when T2 starts; T2 starts at the interim of T1
  pair1 <- list(make_t1(), make_listener(
    milestone(name = 'ia', when = enrollment(n = 100)),
    milestone(name = 'slow', when = at('T2', 'start'),
              action = function(trial) {
                update_accrual_rate(trial, data.frame(end_time = Inf,
                                                      piecewise_rate = 5))
              }),
    milestone(name = 'lpi', when = enrollment(n = 200))
  ))
  pair2 <- list(make_t2(), make_listener(
    milestone(name = 'start', when = at('T1', 'ia'), action = start_accrual),
    milestone(name = 'lpi', when = enrollment(n = 120))
  ))

  ctl <- run(pair1, pair2)
  out1 <- ctl$T1$get_output()
  out2 <- ctl$T2$get_output()

  expect_equal(out1[['milestone_time_<ia>']], 10)
  expect_equal(out2[['milestone_time_<start>']], 10)
  expect_equal(out1[['milestone_time_<slow>']], 10)
  ## 100 remaining patients at 5 per month
  expect_equal(out1[['milestone_time_<lpi>']], 30)
  expect_equal(out2[['milestone_time_<lpi>']], 25)

})

test_that('at() follows what action functions change in the other trial', {

  ## T1 postpones its final analysis at the interim; T2 follows
  pair1 <- list(make_t1(), make_listener(
    milestone(name = 'ia', when = calendarTime(time = 10),
              action = function(trial) {
                update_milestone(trial, 'fa', when = calendarTime(time = 40))
              }),
    milestone(name = 'fa', when = calendarTime(time = 30))
  ))
  pair2 <- list(make_t2(), make_listener(
    milestone(name = 'm5', when = calendarTime(time = 5)),
    milestone(name = 'after_fa', when = at('T1', 'fa')),
    ## evaluated on T1 before and after T1 is resized at <ia2>
    milestone(name = 'lpi_t1', when = at('T1', enrollment(n = 200)))
  ))
  ctl <- run(pair1, pair2)
  out2 <- ctl$T2$get_output()

  expect_equal(out2[['milestone_time_<after_fa>']], 40)
  expect_equal(out2[['milestone_time_<lpi_t1>']], 20)

  ## T1 stops enrollment early: its 150th patient is never enrolled
  pair1 <- list(make_t1(), make_listener(
    milestone(name = 'ia', when = calendarTime(time = 10),
              action = function(trial) {
                resize(trial, n_patients = 120)
                update_accrual_rate(trial, data.frame(end_time = Inf,
                                                      piecewise_rate = 2))
              }),
    milestone(name = 'fa', when = calendarTime(time = 30))
  ))
  pair2 <- list(make_t2(), make_listener(
    milestone(name = 'm5', when = calendarTime(time = 5)),
    milestone(name = 'n110', when = at('T1', enrollment(n = 110)))
  ))
  ctl <- run(pair1, pair2)

  ## 100 patients by month 10, then 2 per month
  expect_equal(ctl$T2$get_output()[['milestone_time_<n110>']], 15)

})

test_that('at() can be combined with other conditions and used in update_milestone()', {

  pair1 <- list(make_t1(), make_listener(
    milestone(name = 'ia', when = calendarTime(time = 10)),
    milestone(name = 'fa', when = calendarTime(time = 30))
  ))
  pair2 <- list(make_t2(), make_listener(
    milestone(name = 'or', when = at('T1', 'fa') | calendarTime(time = 20)),
    milestone(name = 'and', when = at('T1', 'ia') & calendarTime(time = 4)),
    milestone(name = 'm2', when = calendarTime(time = 2),
              action = function(trial) {
                update_milestone(trial, 'later', when = at('T1', 'fa'))
              }),
    milestone(name = 'later', when = calendarTime(time = 99))
  ))
  ctl <- run(pair1, pair2)
  out2 <- ctl$T2$get_output()

  expect_equal(out2[['milestone_time_<or>']], 20)
  expect_equal(out2[['milestone_time_<and>']], 10)
  expect_equal(out2[['milestone_time_<later>']], 30)

})

test_that('milestones waiting on each other in a chain go in order', {

  seen <- NULL
  note <- function(x) function(trial) seen <<- c(seen, x)

  t3 <- {
    a <- make_arm('a', .05)
    tr <- trial(name = 'T3', n_patients = 50, seed = 3, silent = TRUE,
                enroller = StaggeredRecruiter,
                accrual_rate = data.frame(end_time = Inf, piecewise_rate = 5))
    tr$add_arms(sample_ratio = 1, a)
    tr
  }

  ctl <- run(
    list(t3, make_listener(
      milestone(name = 'c', when = at('T2', 'b'), action = note('c')))),
    list(make_t2(), make_listener(
      milestone(name = 'b', when = at('T1', 'a'), action = note('b')))),
    list(make_t1(), make_listener(
      milestone(name = 'a', when = calendarTime(time = 7), action = note('a'))))
  )

  expect_identical(seen, c('a', 'b', 'c'))
  expect_equal(ctl$T1$get_output()[['milestone_time_<a>']], 7)
  expect_equal(ctl$T2$get_output()[['milestone_time_<b>']], 7)
  expect_equal(ctl$T3$get_output()[['milestone_time_<c>']], 7)

})

test_that('the order of milestones across trials is random between replicates', {

  ## T2 reacts to the interim of T1, which is event driven
  seen <- NULL
  pair1 <- list(make_t1(seed = NULL), make_listener(
    milestone(name = 'ia', when = eventNumber(endpoint = 'os', n = 30))
  ))
  pair2 <- list(make_t2(seed = NULL), make_listener(
    milestone(name = 'm12', when = calendarTime(time = 12)),
    milestone(name = 'react', when = at('T1', 'ia'),
              action = function(trial) {
                seen <<- c(seen, length(trial$get_milestone_time()))
              })
  ))
  set.seed(5)
  ctl <- run(pair1, pair2, n = 30)

  ia <- ctl$T1$get_output()[['milestone_time_<ia>']]
  expect_equal(ctl$T2$get_output()[['milestone_time_<react>']], ia)
  expect_true(any(ia < 12) && any(ia > 12))
  ## <react> is the first or the second milestone of T2
  expect_identical(seen, ifelse(ia < 12, 1L, 2L))

})

test_that('misuse of at() is reported', {

  expect_error(at(make_t1(), 'ia'), 'name of a trial, not the trial object')
  expect_error(at('T1', 5), 'name of a milestone of trial <T1>, or a condition')
  expect_error(at(c('T1', 'T2'), 'ia'), 'single character')

  t1_pair <- function() list(make_t1(), make_listener(
    milestone(name = 'ia', when = calendarTime(time = 10))))
  t2_pair <- function(when) list(make_t2(), make_listener(
    milestone(name = 'start', when = when)))

  ## unknown trial or milestone: found before anything is triggered
  pair1 <- t1_pair()
  expect_error(run(pair1, t2_pair(at('T3', 'ia'))),
               'milestone <start> of trial <T2>.*trial <T3>, which is not run')
  expect_length(pair1[[1]]$get_milestone_time(), 0)

  expect_error(run(t1_pair(), t2_pair(at('T1', 'interim'))),
               'milestone <interim> of trial <T1>, which is not registered')

  expect_error(run(t1_pair(), t2_pair(calendarTime(time = 5) | at('T1', 'interim'))),
               'which is not registered')

  ## a trial run alone
  ctl <- controller(make_t2(), make_listener(
    milestone(name = 'start', when = at('T1', 'ia'))))
  expect_error(ctl$run(n = 1, plot_event = FALSE, silent = TRUE),
               'trial <T2> is run alone')

  ## milestones waiting for each other
  expect_error(
    run(list(make_t1(), make_listener(
          milestone(name = 'a', when = at('T2', 'b')))),
        list(make_t2(), make_listener(
          milestone(name = 'b', when = at('T1', 'a'))))),
    'Check your triggering condition')

})

test_that('trial data of another trial is not altered by at()', {

  with_at <- run(
    list(make_t1(), make_listener(
      milestone(name = 'fa', when = eventNumber(endpoint = 'os', n = 120)))),
    list(make_t2(), make_listener(
      milestone(name = 'watch', when = at('T1', eventNumber(endpoint = 'os', n = 60)))))
  )

  alone <- controller(make_t1(), make_listener(
    milestone(name = 'fa', when = eventNumber(endpoint = 'os', n = 120))))
  alone$run(n = 1, plot_event = FALSE, silent = TRUE)

  out1 <- with_at$T1$get_output()
  expect_equal(out1[, names(alone$get_output())], alone$get_output())

})

## ---- reading results of another trial ---------------------------------------

test_that('custom data saved by another trial can be read with from =', {

  seen <- list()
  pair1 <- list(make_t1(), make_listener(
    milestone(name = 'ia', when = calendarTime(time = 10),
              action = function(trial) {
                trial$save_custom_data(nrow(trial$get_locked_data('ia')), 'n_ia')
                trial$save_custom_data(data.frame(x = 1:2), 'table')
              }),
    milestone(name = 'fa', when = calendarTime(time = 30))
  ))
  pair2 <- list(make_t2(), make_listener(
    milestone(name = 'start', when = at('T1', 'ia'),
              action = function(trial) {
                trial$save_custom_data('mine', 'own')
                seen$n_ia <<- trial$get_custom_data('n_ia', from = 'T1')
                seen$table <<- trial$get('table', from = 'T1')
                seen$own <<- trial$get_custom_data('own', from = 'T2')
                trial$save(seen$n_ia, 'n_ia_of_t1')
              })
  ))
  ctl <- run(pair1, pair2, n = 2)

  expect_equal(seen$n_ia, 100)
  expect_identical(seen$table, data.frame(x = 1:2))
  expect_identical(seen$own, 'mine')
  expect_equal(ctl$T2$get_output()$n_ia_of_t1, c(100, 100))

})

test_that('a trial starts only if the interim of another trial is positive', {

  pair1 <- list(make_t1(seed = NULL), make_listener(
    milestone(name = 'ia', when = eventNumber(endpoint = 'os', n = 60),
              action = function(trial) {
                fit <- fitLogrank(Surv(os, os_event) ~ arm, placebo = 'pbo',
                                  data = trial$get_locked_data('ia'),
                                  alternative = 'less')
                trial$save_custom_data(fit$z < -0.5, 'go')
                trial$save(fit$z < -0.5, 'go')
              }),
    milestone(name = 'fa', when = eventNumber(endpoint = 'os', n = 120))
  ))
  pair2 <- list(make_t2(seed = NULL), make_listener(
    milestone(name = 'start', when = at('T1', 'ia'),
              action = function(trial) {
                if(trial$get_custom_data('go', from = 'T1')){
                  start_accrual(trial)
                }else{
                  stop_trial(trial)
                }
              }),
    milestone(name = 'lpi', when = enrollment(n = 120),
              action = function(trial) {
                trial$save(min(trial$get_locked_data('lpi')$enroll_time), 'first_in')
              })
  ))
  set.seed(8)
  ctl <- run(pair1, pair2, n = 20)

  out1 <- ctl$T1$get_output()
  out2 <- ctl$T2$get_output()

  expect_true(any(out1$go) && any(!out1$go))
  expect_equal(out2[['milestone_time_<start>']], out1[['milestone_time_<ia>']])

  ## go: T2 enrolls 120 patients at 8 per month from the interim of T1
  expect_equal(out2[['milestone_time_<lpi>']][out1$go],
               out1[['milestone_time_<ia>']][out1$go] + 15)
  expect_equal(out2$first_in[out1$go],
               out1[['milestone_time_<ia>']][out1$go] + 1 / 8)
  ## no go: T2 never starts
  expect_true(all(out2[['milestone_time_<lpi>']][!out1$go] == Inf))
  expect_true(all(is.na(out2$first_in[!out1$go])))

  ## T1 is not affected by T2
  expect_true(all(is.finite(out1[['milestone_time_<fa>']])))

})

test_that('custom data of another trial cannot be altered through from =', {

  Counter <- R6::R6Class('Counter', public = list(n = 0))
  seen <- list()

  pair1 <- list(make_t1(), make_listener(
    milestone(name = 'ia', when = calendarTime(time = 10),
              action = function(trial) {
                trial$save_custom_data(Counter$new(), 'counter')
                trial$save_custom_data(list(counter = Counter$new()), 'nested')
              }),
    milestone(name = 'fa', when = calendarTime(time = 30),
              action = function(trial) {
                seen$own <<- trial$get_custom_data('counter')$n
                seen$own_nested <<- trial$get_custom_data('nested')$counter$n
              })
  ))
  pair2 <- list(make_t2(), make_listener(
    milestone(name = 'm', when = at('T1', 'ia'),
              action = function(trial) {
                counter <- trial$get_custom_data('counter', from = 'T1')
                counter$n <- 99
                nested <- trial$get_custom_data('nested', from = 'T1')
                nested$counter$n <- 99
                seen$copy <<- counter$n
              })
  ))
  run(pair1, pair2)

  ## T2 works on its copies; objects saved by T1 are not changed
  expect_equal(seen$copy, 99)
  expect_equal(seen$own, 0)
  expect_equal(seen$own_nested, 0)

})

test_that('misuse of from = is reported', {

  t1_pair <- function() list(make_t1(), make_listener(
    milestone(name = 'ia', when = calendarTime(time = 10),
              action = function(trial) trial$save_custom_data(1, 'x'))))
  t2_pair <- function(time, name, from) list(make_t2(), make_listener(
    milestone(name = 'm', when = calendarTime(time = time),
              action = function(trial) trial$get_custom_data(name, from = from))))

  ## not saved yet, as the milestone of T2 comes first
  expect_error(run(t1_pair(), t2_pair(5, 'x', 'T1')),
               "<x> cannot be found in custom data of trial <T1> at time <5>.*at\\('T1', milestone_name\\)")
  ## typo in data name
  expect_error(run(t1_pair(), t2_pair(15, 'y', 'T1')),
               '<y> cannot be found in custom data of trial <T1>')
  ## unknown trial
  expect_error(run(t1_pair(), t2_pair(15, 'x', 'T3')),
               'Trial <T3> is not run together with it in sync')
  expect_error(run(t1_pair(), t2_pair(15, 'x', c('T1', 'T2'))),
               'single character')

  ## a trial run alone
  ctl <- controller(make_t2(), make_listener(
    milestone(name = 'm', when = calendarTime(time = 5),
              action = function(trial) trial$get_custom_data('x', from = 'T1'))))
  expect_error(ctl$run(n = 1, plot_event = FALSE, silent = TRUE),
               'trial <T2> is run alone')

})

test_that('at() works on parallel workers', {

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

  c1 <- controller(make_t1(seed = NULL), make_listener(
    milestone(name = 'ia', when = eventNumber(endpoint = 'os', n = 40))))
  c2 <- controller(make_t2(seed = NULL), make_listener(
    milestone(name = 'start', when = at('T1', 'ia'), action = start_accrual),
    milestone(name = 'lpi', when = enrollment(n = 120))))
  sync(c1, c2)$run(n = 4, n_workers = 2, plot_event = FALSE, silent = TRUE)

  ia <- c1$get_output()[['milestone_time_<ia>']]
  expect_equal(c2$get_output()[['milestone_time_<start>']], ia)
  expect_equal(c2$get_output()[['milestone_time_<lpi>']], ia + 15)

})
