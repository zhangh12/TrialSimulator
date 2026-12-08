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

test_that('a combined condition waits for a milestone of another trial only if it is met when that milestone is triggered', {

  note <- function(x) function(trial) seen <<- c(seen, x)

  ## Order of the action functions. Trial T2 is given first to sync(). Its
  ## milestone <A> has the condition under test and is registered before
  ## its milestone <B>, which is triggered at month 5. Milestone <m> of
  ## trial T1 is triggered at time t.
  order_of <- function(when, t){
    seen <<- NULL
    run(
      list(make_t2(), make_listener(
        milestone(name = 'A', when = when, action = note('A')),
        milestone(name = 'B', when = calendarTime(time = 5),
                  action = note('B')))),
      list(make_t1(), make_listener(
        milestone(name = 'm', when = calendarTime(time = t),
                  action = note('m'))))
    )
    seen
  }
  seen <- NULL

  ## met by the calendar time before <m> is triggered: <A> does not wait,
  ## and goes before <B> as it is registered first
  expect_identical(
    order_of(at(trial = 'T1', when = 'm') | calendarTime(time = 5), t = 10),
    c('A', 'B', 'm'))

  ## met when <m> is triggered: <A> waits for <m>
  expect_identical(
    order_of(at(trial = 'T1', when = 'm') | calendarTime(time = 9), t = 5),
    c('B', 'm', 'A'))

  ## met by the calendar time when <m> is triggered at the same time: <A>
  ## still waits for <m>
  expect_identical(
    order_of(at(trial = 'T1', when = 'm') | calendarTime(time = 5), t = 5),
    c('B', 'm', 'A'))
  expect_identical(
    order_of(at(trial = 'T1', when = 'm') & calendarTime(time = 5), t = 5),
    c('B', 'm', 'A'))

  ## <m> is triggered earlier, so that there is nothing to wait for
  expect_identical(
    order_of(at(trial = 'T1', when = 'm') & calendarTime(time = 5), t = 3),
    c('m', 'A', 'B'))

  ## nested conditions
  expect_identical(
    order_of((at(trial = 'T1', when = 'm') & calendarTime(time = 2)) |
               calendarTime(time = 5), t = 10),
    c('A', 'B', 'm'))
  expect_identical(
    order_of((at(trial = 'T1', when = 'm') | calendarTime(time = 5)) &
               calendarTime(time = 4), t = 10),
    c('A', 'B', 'm'))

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
  ## trials do not keep references to each other after the failed run
  expect_null(private_of(pair1[[1]])$peers)
  expect_null(private_of(pair1[[1]])$peer_listeners)

  expect_error(run(t1_pair(), t2_pair(at('T1', 'interim'))),
               'milestone <interim> of trial <T1>, which is not registered')

  expect_error(run(t1_pair(), t2_pair(calendarTime(time = 5) | at('T1', 'interim'))),
               'which is not registered')

  ## a trial run alone
  ctl <- controller(make_t2(), make_listener(
    milestone(name = 'start', when = at('T1', 'ia'))))
  expect_error(ctl$run(n = 1, plot_event = FALSE, silent = TRUE),
               'trial <T2> is run alone')

})

test_that('milestones waiting for each other are reported', {

  t1_pair <- function(...) list(make_t1(), make_listener(...))
  t2_pair <- function(...) list(make_t2(), make_listener(...))

  ## two milestones
  err <- expect_error(
    run(t1_pair(milestone(name = 'a', when = at(trial = 'T2', when = 'b'))),
        t2_pair(milestone(name = 'b', when = at(trial = 'T1', when = 'a')))),
    'wait for each other through at()', fixed = TRUE)
  expect_match(
    conditionMessage(err),
    'milestone <a> of trial <T1> waits for milestone <b> of trial <T2>',
    fixed = TRUE)
  expect_match(
    conditionMessage(err),
    'milestone <b> of trial <T2> waits for milestone <a> of trial <T1>',
    fixed = TRUE)
  expect_match(conditionMessage(err), 'seed = <1> in trial <T1>', fixed = TRUE)

  ## a milestone waiting for itself
  expect_error(
    run(t1_pair(milestone(name = 'a', when = at(trial = 'T1', when = 'a'))),
        t2_pair(milestone(name = 'b', when = calendarTime(time = 5)))),
    'milestone <a> of trial <T1> waits for milestone <a> of trial <T1>',
    fixed = TRUE)

  ## milestones not in the circle are triggered first, and those waiting
  ## for the circle are not reported as part of it
  t1 <- make_t1()
  ctl1 <- controller(t1, make_listener(
    milestone(name = 'ia', when = calendarTime(time = 10)),
    milestone(name = 'a', when = at(trial = 'T2', when = 'b') &
                calendarTime(time = 12)),
    milestone(name = 'later', when = at(trial = 'T1', when = 'a'))))
  ctl2 <- controller(make_t2(), make_listener(
    milestone(name = 'b', when = at(trial = 'T1', when = 'a'))))
  err <- expect_error(
    sync(ctl1, ctl2)$run(n = 1, plot_event = FALSE, silent = TRUE),
    'wait for each other through at()', fixed = TRUE)
  expect_no_match(conditionMessage(err), '<later>', fixed = TRUE)
  expect_equal(unname(t1$get_milestone_time()), 10)

  ## a circle made by update_milestone()
  move_fa <- function(trial){
    update_milestone(trial, name = 'fa', when = at(trial = 'T2', when = 'b'))
  }
  expect_error(
    run(t1_pair(milestone(name = 'ia', when = calendarTime(time = 10),
                          action = move_fa),
                milestone(name = 'fa', when = calendarTime(time = 30))),
        t2_pair(milestone(name = 'b', when = at(trial = 'T1', when = 'fa')))),
    'milestone <fa> of trial <T1> waits for milestone <b> of trial <T2>',
    fixed = TRUE)

  ## not an error if a milestone has another way to be triggered
  ctls <- run(
    t1_pair(milestone(name = 'a', when = at(trial = 'T2', when = 'b') &
                        calendarTime(time = 3))),
    t2_pair(milestone(name = 'b', when = at(trial = 'T1', when = 'a') |
                        calendarTime(time = 5))))
  expect_equal(ctls$T1$get_output()[['milestone_time_<a>']], 5)
  expect_equal(ctls$T2$get_output()[['milestone_time_<b>']], 5)

  ## a milestone that cannot be reached for another reason is reported as
  ## before
  expect_error(
    run(t1_pair(milestone(name = 'a',
                          when = eventNumber(endpoint = 'os', n = 1e6))),
        t2_pair(milestone(name = 'b', when = at(trial = 'T1', when = 'a')))),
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

## ---- waiting for something that will never happen ----------------------------

## T1 is stopped at <ia> (month 10), so <fa> (month 30) is not triggered
stopping_t1 <- function(stop_it = TRUE) {
  list(make_t1(), make_listener(
    milestone(name = 'ia', when = calendarTime(time = 10),
              action = function(trial) if(stop_it) stop_trial(trial)),
    milestone(name = 'fa', when = calendarTime(time = 30))
  ))
}

## T2 with <after_fa> waiting for <fa> of T1. respond is executed at <ia>
## of T1, if given.
waiting_t2 <- function(respond = NULL, after_fa = at(trial = 'T1', when = 'fa'),
                       record = function(name) NULL) {
  lstn <- make_listener(
    milestone(name = 'm5', when = calendarTime(time = 5)),
    milestone(name = 'after_fa', when = after_fa,
              action = function(trial) record('after_fa')),
    milestone(name = 'm20', when = calendarTime(time = 20)),
    milestone(name = 'm50', when = calendarTime(time = 50))
  )
  if(!is.null(respond)){
    lstn$add_milestones(
      milestone(name = 'at_ia', when = at(trial = 'T1', when = 'ia'),
                action = respond))
  }
  list(make_t2(), lstn)
}

t2_times <- function(ctl) {
  out <- ctl$T2$get_output()
  unlist(out[1, paste0('milestone_time_<', c('m5', 'after_fa', 'm20', 'm50'), '>')],
         use.names = FALSE)
}

test_that('a milestone waiting for a milestone of a stopped trial is an error without a response', {

  ## in either order of trials in sync()
  for(t2_first in c(FALSE, TRUE)){
    pairs <- list(stopping_t1(), waiting_t2())
    if(t2_first) pairs <- rev(pairs)

    err <- tryCatch(do.call(run, pairs), error = function(e) conditionMessage(e))

    expect_match(err, 'Milestone(s) <after_fa> of trial <T2> can never be triggered',
                 fixed = TRUE)
    expect_match(err, paste0('Milestone <after_fa> waits for milestone <fa> of trial <T1>, ',
                             'which is not triggered as trial <T1> is stopped at milestone <ia>'),
                 fixed = TRUE)
    expect_match(err, paste0('in the action function of a milestone triggered by ',
                             'at(trial = \'T1\', when = \'ia\'), call update_milestone() ',
                             'or cancel_milestone() for milestone(s) <after_fa>, or stop_trial()'),
                 fixed = TRUE)
    expect_match(err, 'Milestone(s) of trial <T2> that are not triggered yet: <after_fa, m20, m50>',
                 fixed = TRUE)
    expect_match(err, 'seed = <1> in trial <T1>', fixed = TRUE)
  }

  ## no error if T1 is not stopped
  executed <- NULL
  ctl <- run(stopping_t1(stop_it = FALSE),
             waiting_t2(record = function(name) executed <<- c(executed, name)))
  expect_equal(t2_times(ctl), c(5, 30, 20, 50))
  expect_identical(executed, 'after_fa')

})

test_that('a trial responds by cancelling or updating the milestone, or stopping', {

  for(t2_first in c(FALSE, TRUE)){

    go <- function(respond, record = function(name) NULL) {
      pairs <- list(stopping_t1(), waiting_t2(respond, record = record))
      if(t2_first) pairs <- rev(pairs)
      do.call(run, pairs)
    }

    ## cancelled: other milestones are triggered as usual
    executed <- NULL
    ctl <- go(function(trial) cancel_milestone(trial, name = 'after_fa'),
              record = function(name) executed <<- c(executed, name))
    expect_equal(t2_times(ctl), c(5, Inf, 20, 50))
    expect_null(executed)
    expect_equal(ctl$T2$get_output()[['milestone_time_<at_ia>']], 10)
    expect_equal(ctl$T1$get_output()[['milestone_time_<fa>']], Inf)

    ## updated
    ctl <- go(function(trial) {
      update_milestone(trial, name = 'after_fa', when = calendarTime(time = 25))
    })
    expect_equal(t2_times(ctl), c(5, 25, 20, 50))

    ## stopped
    ctl <- go(function(trial) stop_trial(trial))
    expect_equal(t2_times(ctl), c(5, Inf, Inf, Inf))

    ## a response that leaves the milestone waiting is not one
    expect_error(go(function(trial) NULL),
                 'Milestone(s) <after_fa> of trial <T2> can never be triggered',
                 fixed = TRUE)
    expect_error(
      go(function(trial) {
        update_milestone(trial, name = 'after_fa',
                         when = at(trial = 'T1', when = 'fa') & calendarTime(time = 40))
      }),
      'Milestone(s) <after_fa> of trial <T2> can never be triggered',
      fixed = TRUE)
  }

})

test_that('a response after the time the other trial is stopped is too late', {

  lstn <- make_listener(
    milestone(name = 'after_fa', when = at(trial = 'T1', when = 'fa')),
    ## triggered after T1 is stopped at month 10
    milestone(name = 'm20', when = calendarTime(time = 20),
              action = function(trial) cancel_milestone(trial, name = 'after_fa'))
  )

  expect_error(run(stopping_t1(), list(make_t2(), lstn)),
               'Milestone(s) <after_fa> of trial <T2> can never be triggered',
               fixed = TRUE)

})

test_that('no response is needed for a milestone that can still be triggered', {

  ## the other condition combined by | can be met
  ctl <- run(stopping_t1(),
             waiting_t2(after_fa = at(trial = 'T1', when = 'fa') |
                          calendarTime(time = 40)))
  expect_equal(t2_times(ctl), c(5, 40, 20, 50))

  ## combined by &, the milestone can never be triggered
  expect_error(
    run(stopping_t1(),
        waiting_t2(after_fa = at(trial = 'T1', when = 'fa') &
                     calendarTime(time = 5))),
    'Milestone(s) <after_fa> of trial <T2> can never be triggered',
    fixed = TRUE)

  ## neither of the conditions combined by | can be met because of T1
  err <- tryCatch(
    run(stopping_t1(),
        waiting_t2(after_fa = at(trial = 'T1', when = 'fa') |
                     at(trial = 'T1', when = enrollment(n = 150)))),
    error = function(e) conditionMessage(e))
  expect_match(err, paste0('Milestone <after_fa> waits for milestone <fa> of trial <T1>, ',
                           'which is not triggered as trial <T1> is stopped at milestone <ia>, ',
                           'and for a condition in trial <T1>, which is not met when ',
                           'trial <T1> is stopped at milestone <ia>'),
               fixed = TRUE)

})

test_that('a condition on a stopped trial is not met after the trial is stopped', {

  ## T1 enrolls 10 per month and is stopped at month 10
  t2 <- function(...) list(make_t2(), make_listener(
    milestone(name = 'n80', when = at(trial = 'T1', when = enrollment(n = 80))),
    milestone(name = 'n150', when = at(trial = 'T1', when = enrollment(n = 150))),
    milestone(name = 'either', when = at(trial = 'T1', when = enrollment(n = 150)) |
                calendarTime(time = 40)),
    ...
  ))

  err <- tryCatch(run(stopping_t1(), t2()), error = function(e) conditionMessage(e))
  expect_match(err, paste0('Milestone <n150> waits for a condition in trial <T1>, ',
                           'which is not met when trial <T1> is stopped at milestone <ia>'),
               fixed = TRUE)
  expect_match(err, 'at(trial = \'T1\', when = \'ia\')', fixed = TRUE)

  ctl <- run(stopping_t1(), t2(
    milestone(name = 'at_ia', when = at(trial = 'T1', when = 'ia'),
              action = function(trial) cancel_milestone(trial, name = 'n150'))))
  out2 <- ctl$T2$get_output()

  expect_equal(out2[['milestone_time_<n80>']], 8)
  expect_equal(out2[['milestone_time_<n150>']], Inf)
  expect_equal(out2[['milestone_time_<either>']], 40)

})

test_that('trials waiting for a cancelled milestone should respond in turn', {

  make_t3 <- function() {
    tr <- trial(name = 'T3', n_patients = 50, seed = 3, silent = TRUE,
                enroller = StaggeredRecruiter,
                accrual_rate = data.frame(end_time = Inf, piecewise_rate = 5))
    tr$add_arms(sample_ratio = 1, make_arm('a', .05))
    tr
  }

  ## <c> of T3 waits for <b> of T2, which waits for <fa> of T1. T2 responds
  ## to the stop of T1 at <r2>, T3 responds to T2 at <r3> if t3_respond is
  ## given
  pairs <- function(t2_respond, t3_respond = NULL) {
    lstn3 <- make_listener(
      milestone(name = 'c', when = at(trial = 'T2', when = 'b')),
      milestone(name = 'c2', when = calendarTime(time = 45)))
    if(!is.null(t3_respond)){
      lstn3$add_milestones(
        milestone(name = 'r3', when = at(trial = 'T2', when = 'r2'),
                  action = t3_respond))
    }
    list(
      list(make_t3(), lstn3),
      list(make_t2(), make_listener(
        milestone(name = 'b', when = at(trial = 'T1', when = 'fa')),
        milestone(name = 'r2', when = at(trial = 'T1', when = 'ia'),
                  action = t2_respond))),
      stopping_t1()
    )
  }

  cancel_b <- function(trial) cancel_milestone(trial, name = 'b')
  cancel_c <- function(trial) cancel_milestone(trial, name = 'c')

  ## whatever the order of trials in sync()
  orders <- list(1:3, c(1, 3, 2), c(2, 1, 3), c(2, 3, 1), c(3, 1, 2), 3:1)
  for(idx in orders){

    ## T3 does not respond to the milestone cancelled in T2
    err <- tryCatch(do.call(run, pairs(cancel_b)[idx]),
                    error = function(e) conditionMessage(e))
    expect_match(err, 'Milestone(s) <c> of trial <T3> can never be triggered',
                 fixed = TRUE)
    expect_match(err, paste0('Milestone <c> waits for milestone <b> of trial <T2>, ',
                             'which is cancelled at milestone <r2>'),
                 fixed = TRUE)
    expect_match(err, 'at(trial = \'T2\', when = \'r2\')', fixed = TRUE)

    ## T3 responds
    ctl <- do.call(run, pairs(cancel_b, cancel_c)[idx])
    expect_equal(ctl$T2$get_output()[['milestone_time_<b>']], Inf)
    expect_equal(ctl$T3$get_output()[['milestone_time_<c>']], Inf)
    expect_equal(ctl$T3$get_output()[['milestone_time_<r3>']], 10)
    expect_equal(ctl$T3$get_output()[['milestone_time_<c2>']], 45)

    ## T2 stops instead of cancelling the milestone
    err <- tryCatch(do.call(run, pairs(function(trial) stop_trial(trial))[idx]),
                    error = function(e) conditionMessage(e))
    expect_match(err, paste0('Milestone <c> waits for milestone <b> of trial <T2>, ',
                             'which is not triggered as trial <T2> is stopped at milestone <r2>'),
                 fixed = TRUE)
  }

})

test_that('all milestones of a trial that can never be triggered are reported', {

  lstn <- make_listener(
    milestone(name = 'x', when = at(trial = 'T1', when = 'fa')),
    milestone(name = 'y', when = at(trial = 'T1', when = 'fa') &
                calendarTime(time = 35)),
    milestone(name = 'z', when = calendarTime(time = 40))
  )
  err <- tryCatch(run(stopping_t1(), list(make_t2(), lstn)),
                  error = function(e) conditionMessage(e))

  expect_match(err, 'Milestone(s) <x, y> of trial <T2> can never be triggered',
               fixed = TRUE)
  expect_match(err, 'Milestone <x> waits for milestone <fa> of trial <T1>', fixed = TRUE)
  expect_match(err, 'Milestone <y> waits for milestone <fa> of trial <T1>', fixed = TRUE)
  expect_match(err, 'cancel_milestone() for milestone(s) <x, y>', fixed = TRUE)
  expect_match(err, 'not triggered yet: <x, y, z>', fixed = TRUE)

})

test_that('a milestone that cannot be reached on its own data is still an error', {

  ## not because of another trial
  pair2 <- waiting_t2(
    respond = function(trial) cancel_milestone(trial, name = 'after_fa'))
  pair2[[2]]$add_milestones(
    milestone(name = 'never', when = eventNumber(endpoint = 'os', n = 1000)))
  expect_error(run(stopping_t1(), pair2),
               'Check your triggering condition for the milestone <never>')

  ## the other condition combined by | cannot be met on its own data
  expect_error(
    run(stopping_t1(),
        waiting_t2(after_fa = at(trial = 'T1', when = 'fa') |
                     eventNumber(endpoint = 'os', n = 1000))),
    'Check your triggering condition for the milestone <after_fa>')

  ## a condition that cannot be met in a trial that is not stopped
  pair2 <- list(make_t2(), make_listener(
    milestone(name = 'never', when = at(trial = 'T1', when = enrollment(n = 1000)))
  ))
  expect_error(run(stopping_t1(stop_it = FALSE), pair2),
               'Check your triggering condition for the milestone <never>')

})

test_that('a response is needed only in replicates where the other trial is stopped', {

  ## T1 is stopped in some replicates only
  pair1 <- list(make_t1(seed = NULL), make_listener(
    milestone(name = 'ia', when = calendarTime(time = 10),
              action = function(trial) {
                futile <- runif(1) < .5
                trial$save(value = futile, name = 'futile')
                trial$save_custom_data(value = futile, name = 'futile')
                if(futile) stop_trial(trial)
              }),
    milestone(name = 'fa', when = calendarTime(time = 30))
  ))
  pair2 <- list(make_t2(seed = NULL), make_listener(
    milestone(name = 'after_fa', when = at(trial = 'T1', when = 'fa')),
    milestone(name = 'at_ia', when = at(trial = 'T1', when = 'ia'),
              action = function(trial) {
                if(trial$get_custom_data(name = 'futile', from = 'T1')){
                  cancel_milestone(trial, name = 'after_fa')
                }
              })
  ))
  set.seed(3)
  ctl <- run(pair1, pair2, n = 20)

  futile <- ctl$T1$get_output()$futile
  expect_true(any(futile) && any(!futile))
  expect_equal(ctl$T2$get_output()[['milestone_time_<after_fa>']],
               ifelse(futile, Inf, 30))

  res <- summarizeMilestoneTime(ctl$T2$get_output())
  expect_equal(res[['triggered (%)']][res$milestone == 'after_fa'],
               100 * mean(!futile))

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
