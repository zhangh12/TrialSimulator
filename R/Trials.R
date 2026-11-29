#' Class of Trial
#' @description
#' Create a class of trial.
#'
#' Public methods in this R6 class are used in developing
#' this package. Thus, we have to export the whole R6 class which exposures all
#' public methods. However, only the public methods in the sections below are
#' useful to end users, and users are encouraged to restrict themselves to
#' them. The remaining public methods are internal machinery of the package
#' and should not be called directly (see the last section).
#'
#' \strong{Adaptation methods.} The following methods adapt an ongoing trial
#' and should be called within action functions of milestones. Each of them
#' has a user-friendly wrapper of the same name, e.g., \code{resize(trial, ...)}
#' for \code{trial$resize(...)}.
#' \itemize{
#' \item \code{$resize()} set maximum sample size of a trial. This function can
#' be used to increase sample size under adaptive designs (e.g., sample size
#' reassessment).
#' \item \code{$remove_arms()} drop arms from a trial. This function can be
#' used in adaptive designs, e.g., dose selection, enrichment design, etc.
#' \item \code{$update_sample_ratio()} change sample ratio of arm. This function
#' can be used under adaptive designs, e.g., response-adaptive design, etc.
#' \item \code{$update_generator()} change endpoint generator of arm. This
#' function can be used in enrichment design.
#' \item \code{$add_arms()} add arms to a trial. This function is used to add
#' arms to a newly defined trial, or add arms under adaptive design, e.g.,
#' dose-ranging, etc.
#' \item \code{$crossover()} apply a milestone-triggered crossover to eligible
#' patients in the trial. Called inside a milestone action; only alters patients'
#' post-switch endpoint values and leaves already-observed data intact.
#' \item \code{$stop_followup()} stop follow-up of a subset of enrolled
#' patients at or after a milestone. Their data are censored (time-to-event
#' endpoints) or set to missing (non-time-to-event endpoints) accordingly.
#' This function can be used in adaptive designs, e.g., to simulate
#' treatment discontinuation, early termination of follow-up for a
#' sub-population, or enrichment design where follow-up of a de-selected
#' sub-population is stopped after an interim analysis. It can also stop
#' follow-up of an earlier cohort at a pre-specified, event-driven milestone
#' (e.g., the last patient of the first cohort), optionally with a fixed
#' additional follow-up beyond it, making statistics of the cohorts
#' independent to facilitate, e.g., combination tests.
#' \item \code{$update_accrual_rate()} update the accrual rate of the
#' recruitment curve at a milestone, e.g., to revise or pause recruitment
#' after dose selection or enrichment. \code{end_time} of the new accrual
#' rate is measured from the milestone; patients not yet enrolled are
#' re-planned and re-randomized under the new schedule.
#' \item \code{$update_milestone()} update the trigger condition and/or the
#' action of a not-yet-triggered milestone. The update takes effect right
#' after the current action function returns.
#' \item \code{$cancel_milestone()} cancel not-yet-triggered milestone(s),
#' which are then not triggered. Their time is saved as \code{Inf}.
#' }
#'
#' \strong{Methods callable within action functions.} In addition to the
#' adaptation methods above, users can call the following methods within
#' action functions to access and manipulate data, to query the current
#' status of a trial, and to carry out statistical testing.
#'
#' Data access and manipulation:
#' \itemize{
#' \item \code{$get_locked_data()} request for data snapshot at a milestone.
#' Calling this function is recommended as the first action in any action
#' function as long as trial data is needed in statistical analysis or decision
#' making.
#' \item \code{$save()} save intermediate result for simulation summary.
#' Results across multiple replicates of simulation are saved, which can be
#' retrieved by calling \code{get_output()} anytime.
#' \item \code{$bind()} row bind and save intermediate results across
#' milestones if those results are data frames of similar formats. The life
#' cycle of the save results is within a single replicate of simulation and
#' is reset to NULL in next simulated trial. Saved results
#' can be retrieved by calling \code{get()} anytime.
#' \item \code{$save_custom_data()} save intermediate results of any format.
#' The life cycle of the saved result is within a single replicate of simulation
#' and is cleared before the next simulated trial. Saved results can be retrieved
#' by calling \code{get()} anytime.
#' \item \code{$get()} retrieve intermediate results saved by calling functions
#' \code{save_custom_data()} or \code{bind()}.
#' \item \code{$get_global_data()} retrieve read-only data registered through
#' the \code{global_data} argument of \code{trial()}, e.g., design
#' parameters or a template object of a testing procedure, which is
#' available in every replicate of a simulation. R6 objects are returned as
#' independent deep clones so the registered template is never changed.
#' \item \code{$get_output()} retrieve intermediate results saved by calling
#' function \code{save()}.
#' }
#'
#' Trial status queries:
#' \itemize{
#' \item \code{$get_current_time()} return the triggering time of the
#' milestone that the calling action function is attached to.
#' \item \code{$get_milestone_time()} return milestone time when triggering a
#' given milestone.
#' \item \code{$get_sample_ratio()} return current sample ratios of arms.
#' \item \code{$get_arms_name()} return names of the arms in the trial at
#' the time of calling, i.e., arms that have been added and not yet removed
#' by \code{$remove_arms()}. Note that this can differ from the arms present
#' in locked data, where data of removed arms remain available (censored at
#' the time of removal, or later if \code{additional_followup} was granted).
#' }
#'
#' Statistical testing:
#' \itemize{
#' \item \code{$dunnettTest()} perform Dunnett's test.
#' \item \code{$closedTest()} perform combination test based on Dunnett's test.
#' \item \code{$conditionalPower()} compute conditional power at a triggered
#' interim milestone for each treatment-vs-placebo comparison of a
#' time-to-event endpoint, under a design with one interim and one final
#' analysis and a constant allocation ratio.
#' \item \code{$eventNumberReestimationFromConditionalPower()} re-estimate
#' the number of events at the final analysis: the smallest whole number of
#' events at which conditional power reaches a target, given the
#' observations at a triggered interim milestone, optionally bounded by a
#' practical cap.
#' }
#'
#' \strong{Trial setup.}
#' \itemize{
#' \item \code{$add_regimen()} register a \code{regimen} object to a trial.
#' Must be called before \code{$add_arms()}. Applied at enrollment. Unlike
#' the adaptation methods above, it belongs to the setup stage of a trial
#' and must not be called within action functions.
#' }
#'
#' \strong{Internal machinery.} The remaining public methods
#' (\code{$lock_data()}, \code{$get_data_lock_time_by_calendar_time()},
#' \code{$get_data_lock_time_by_event_number()},
#' \code{$get_data_lock_time_by_enrollment()}, \code{$has_arm()},
#' \code{$event_plot()}, \code{$mute()}, \code{$tidy_output()}, \code{$reset()},
#' \code{$make_arms_snapshot()}, \code{$has_been_run()} and
#' \code{$pop_milestone_updates()}) are
#' public only because they are invoked on
#' a trial object by other components of the package (milestones, listeners,
#' controllers and triggering conditions), which R6 cannot grant through
#' private members. Users should not call them directly. Note that
#' \code{$save()} and \code{$get_output()} are invoked by those components
#' too, but they are part of the user-facing API above at the same time.
#'
#' @docType class
#'
#' @examples
#' # Instead of using Trials$new, please use trial(), a user-friendly
#' # wrapper. See examples in ?trial.
#'
#' @return an \code{R6Class} generator object; use \code{trial()} to create a trial.
#'
#' @export
Trials <- R6::R6Class(
  'Trials',

  public = list(

    #' @description
    #' initialize a trial
    #' @param name character. Name of trial. Usually, hmm..., useless.
    #' @param n_patients integer. Maximum (and initial) number of patients
    #' could be enrolled when planning the trial. It can be altered adaptively
    #' during a trial.
    #' @param description character. Optional for description of the trial. By
    #' default it is set to be trial's \code{name}. Usually useless.
    #' @param seed random seed. If \code{NULL}, seed is set for each simulated
    #' trial automatically and saved in output. It can be retrieved in the
    #' \code{seed} column in \code{$get_output()}. Setting it to be \code{NULL}
    #' is recommended. For debugging, set it to a specific integer.
    #' @param enroller enrollment-time generator. Must be
    #' \code{StaggeredRecruiter} (the default); any other value is rejected.
    #' Supply its \code{accrual_rate} via \code{...}. See
    #' \code{?TrialSimulator::StaggeredRecruiter}. Kept (rather than dropped) for
    #' backward compatibility, so existing code that passes
    #' \code{enroller = StaggeredRecruiter} explicitly keeps working unchanged.
    #' @param dropout a function returning a vector of dropout time for patients.
    #' It can be any random number generator with first argument \code{n},
    #' the number of enrolled patients. Usually \code{rexp} if dropout rate
    #' is set at a single time point, or \code{rweibull} if dropout rates are
    #' set at two time points. See \code{?TrialSimulator::weibullDropout}.
    #' @param stratification_factors character. Names of baseline characteristics
    #' to define stratums in stratified permuted block randomization.
    #' Stratification factors must be defined in \code{endpoint()} with
    #' \code{readout = 0}. As a natural assumption for randomized trial,
    #' \code{TrialSimulator} assumes that the baseline
    #' characteristics share the same distribution across arms, but endpoints
    #' can have same or different distributions given baseline characteristics.
    #' \code{NULL} by default, i.e., unstratified permuted block randomization is
    #' executed.
    #' @param global_data a list with named components, e.g., design
    #' parameters or a template object of a testing procedure, to be shared
    #' by all replicates of a simulation. It is read-only and can be
    #' accessed in action functions by calling
    #' \code{Trials$get_global_data()}. For temporary results passed
    #' between action functions within a single replicate, use
    #' \code{Trials$save_custom_data()} instead.
    #' @param silent logical. \code{TRUE} to mute messages. However, warning
    #' message is still displayed.
    #' @param ... (optional) arguments of \code{enroller} and \code{dropout}.
    initialize =
      function(
        name,
        n_patients,
        description = name,
        seed = NULL,
        enroller = StaggeredRecruiter,
        dropout = NULL,
        stratification_factors = NULL,
        global_data = list(),
        silent = FALSE,
        ...
      ){

        # stratification_factors will be checked again when an arm is added
        private$validate_arguments(
          name, n_patients, description, seed,
          enroller, dropout, stratification_factors, global_data, silent,
          ...)

        private$silent <- silent

        if(is.null(seed)){
          seed <- sample(.Machine$integer.max, 1)
          if(!private$silent){
            message('Seed is not specified. TrialSimulator sets it to <', seed, '>. ')
          }
        }

        private$arms <- list()
        private$name <- name
        private$description <- description
        private$n_patients <- n_patients
        private$now <- 0
        private$trial_data <- NULL
        private$locked_data <- list()
        private$output <- data.frame(trial = private$get_name())
        private$custom_data <- list()

        ## the trial owns independent copies of reference-semantics entries
        ## (R6, data.table), so the caller's objects and the registered
        ## templates never share mutable state. Set before make_snapshot(),
        ## so that reset() restores the identical, never-mutated list.
        if(is.null(global_data)){
          global_data <- list()
        }
        private$global_data <- copy_reference_object(global_data)

        private$seed <- seed
        self$save(seed, 'seed')
        self$save('', 'error_message')

        if(is.null(dropout)){
          private$set_dropout(rconst, value = Inf)
        }else{
          private$set_dropout(dropout, ...)
        }

        private$set_enroller(enroller, ...)

        private$stratification_factors <- stratification_factors

        private$make_snapshot()

        set.seed(private$seed)
        ## Why we need enroll_time_with_redundant?
        ## This is for resize(), i.e. resizing a trial adaptively.
        ## We generate enroll time more than enough for potential patients
        ## that are more than the planned size. Currently it is 10x
        ## The enroll_time is then initialized to be the first n_patients
        ## elements in enroll_time_with_redundant. If the trial is later resized
        ## to be more than 10 * n_patients, an error message will be prompted.
        ##
        ## Sort enrollment time
        private$enroll_time_with_redundant <-
          sort(private$get_enroller()(n = n_patients * 10), decreasing = FALSE)
        private$enroll_time <- head(private$enroll_time_with_redundant, n_patients)
        private$enroll_time_with_redundant <- private$enroll_time_with_redundant[-c(1:n_patients)]

      },

    ## ---- adaptation methods (call within action functions) ------------------

    #' @description
    #' change the maximum sample size of a trial. This function is used to
    #' update the sample size adaptively, e.g., after sample size
    #' reassessment, or to stop enrollment while enrolled patients are still
    #' followed. Note that this function should be called within action
    #' functions.
    #'
    #' The sample size can be increased, or decreased to no less than the
    #' number of patients enrolled by the current milestone. Setting it to
    #' that number, e.g.,
    #' \code{nrow(trial$get_locked_data(milestone_name))}, stops enrollment.
    #'
    #' Added patients are enrolled after the current milestone, at the
    #' accrual rate planned for that time. To use another rate, call
    #' \code{update_accrual_rate()} in the same action function; the order
    #' of the two calls does not affect enrollment times.
    #'
    #' @param n_patients integer. Number of maximum sample size of a trial.
    resize = function(n_patients){

      if(length(self$get_milestone_time()) == 0){
        stop('resize() can only be called within an action ',
             'function of a milestone, i.e., after at least one milestone ',
             'has been triggered. ')
      }

      stopifnot(is.numeric(n_patients) &&
                  (length(n_patients) == 1) &&
                  is.wholenumber(n_patients))

      n_enrolled <- sum(private$get_trial_data()$enroll_time <=
                          self$get_current_time())

      if(n_patients < n_enrolled){
        stop('resize() cannot reduce the sample size to <', n_patients,
             '>: <', n_enrolled, '> patients are already enrolled at time <',
             self$get_current_time(), '>. ')
      }

      if(n_patients == private$get_number_patients()){
        return(invisible(NULL))
      }

      ## Reserved enroll times that are already in the past cannot be used:
      ## they exist when planned enrollment was completed before the current
      ## milestone. Added patients are enrolled after the current time, at
      ## the accrual rate in effect then.
      reserved <- private$enroll_time_with_redundant
      reserved <- reserved[reserved > self$get_current_time()]

      if(n_patients - private$get_number_patients() > length(reserved)){
        stop('resize() cannot add <',
             n_patients - private$get_number_patients(),
             '> patients at time <', self$get_current_time(), '>: ',
             'at most <', length(reserved), '> more patients can be ',
             'enrolled after it. ',
             'Enrollment is planned for up to 10 times the initial ',
             'sample size, so this setting is likely unrealistic. Check: \n',
             '(1) Is the sample size increased far beyond the initial one?\n',
             '(2) Is enrollment resumed long after it was completed?')
      }

      private$enroll_time_with_redundant <- reserved
      private$n_patients <- n_patients

      private$roll_back()

      private$enroll_patients()

    },

    #' @description
    #' remove arms from a trial. \code{enroll_patients()} will be called
    #' at the end of this function to enroll all remaining patients after
    #' \code{Trials$get_current_time()}, i.e. no more unenrolled patients
    #' could be randomized to removed arms. This function may be used with
    #' futility analysis, dose selection, enrichment analysis (sub-population)
    #' or interim analysis (early stop for efficacy).
    #'
    #' Note that this function should only be called within action functions.
    #' It is users' responsibility to ensure it and \code{TrialSimulator} has
    #' no way to track this.
    #' In addition, data of the removed arms are censored or truncated at
    #' the time of arm removal, or \code{additional_followup} later, but
    #' stay in the trial data and thus in the locked data of later
    #' milestones. A removed arm is no longer in the set of arms of the
    #' trial: \code{arms = NULL} in \code{eventNumber()} and
    #' \code{enrollment()} excludes it, listing it in \code{arms} includes
    #' it, and a subset that depends on which arm was removed requires
    #' \code{$update_milestone()} in the same action function.
    #' See \code{?remove_arms} for the three patterns and examples.
    #' @param arms_name character vector. Name of arms to be removed.
    #' @param additional_followup numeric. Extra follow-up time granted to
    #' the patients of the removed arms after the current milestone, shared
    #' by all arms in \code{arms_name}. No default: 0 stops their follow-up
    #' at the milestone itself. \code{Inf} keeps following them for
    #' the rest of the trial. To grant different times to different arms,
    #' call this function once per arm.
    remove_arms = function(arms_name, additional_followup){

      if(length(self$get_milestone_time()) == 0){
        stop('remove_arms() can only be called within an action ',
             'function of a milestone, i.e., after at least one milestone ',
             'has been triggered. ')
      }

      stopifnot(is.character(arms_name))
      stopifnot(all(arms_name %in% self$get_arms_name()))

      if(missing(additional_followup)){
        stop('additional_followup in remove_arms() must be specified: 0 to ',
             'stop follow-up of the removed arm(s) at the current milestone, ',
             'a positive value to grant extra follow-up time beyond it, or ',
             'Inf to keep following them for the rest of the trial. ')
      }

      if(!is.numeric(additional_followup) ||
         length(additional_followup) != 1 ||
         is.na(additional_followup)){
        stop('additional_followup in remove_arms() must be a single ',
             'numeric value. ')
      }

      if(additional_followup < 0){
        stop('additional_followup in remove_arms() cannot be negative. <',
             additional_followup, '> is invalid. Use 0 to stop ',
             'follow-up of the removed arm(s) at the current milestone, a ',
             'positive value to grant extra follow-up time beyond it, or ',
             'Inf to keep following them for the rest of the trial. ')
      }

      private$sample_ratio <-
        private$sample_ratio[!(names(private$sample_ratio) %in% arms_name)]

      for(arm_name in arms_name){
        private$arms[[arm_name]] <- NULL

        ## I have to assume that the function Trials$remove_arms() can only be called in an action function.
        ## Thus, the time an arm is removed from the trial is the triggering time of the most recent milestone
        ## This assumption can be problematic but for now I do not have other solution.
        ## In Trials$dunnettTest(), I need to know at a given milestone whether an arm is still in the trial.
        ##
        existing_milestone_time <- self$get_milestone_time()
        if(is.null(existing_milestone_time)){
          latest_milestone_time <- 0
        }else{
          latest_milestone_time <- max(existing_milestone_time)
        }
        private$set_arm_removal_time(arm = arm_name,
                                  time = latest_milestone_time)
      }

      if(!private$silent){
        message('Arm <', paste0(arms_name, collapse = ', '), '> is removed. \n')

        message('Sample ratio is updated to be <',
                paste0(paste0(names(self$get_sample_ratio()),
                              ': ', self$get_sample_ratio()), collapse = ', '),
                '>. \n')
      }

      ## data of removed arms are censored at the milestone time plus
      ## additional_followup, so that their number of events is fixed from
      ## then on: it can no longer grow and affect a triggering condition
      ## that lists the removed arms explicitly (arms = NULL never counts
      ## them). With the default 0 the count is frozen at removal and
      ## flattens in Trial$event_plot(); with Inf, censor_trial_data() skips
      ## administrative censoring and the arm is followed like the others.
      ## Trial data are pre-generated, so censoring at a future calendar
      ## time is applied right away.
      private$censor_trial_data(censor_at = self$get_current_time() + additional_followup,
                             selected_arms = arms_name)
      ## with an arm is removed, unenrolled patient at current time should be
      ## randomized again.
      ##
      ## roll_back() is indispensable here, and must follow the censoring
      ## above: censor_trial_data() is not restricted to enrolled patients,
      ## so rows of the removed arms whose enroll_time is later than the
      ## censoring time have just been administratively censored at a
      ## calendar time before their enrollment. Their event time was clipped
      ## to 0 and their event indicator set to 0, which is meaningless data.
      ## roll_back() discards every row with enroll_time later than the
      ## current time, so none of them survives; enroll_patients() below then
      ## regenerates the unenrolled patients under the remaining arms.
      private$roll_back()

      ## update data for unrolled patients based on new arms and possibly
      ## new sample ratio.
      private$enroll_patients()


    },

    #' @description
    #' update sample ratios of arms. This could happen after an arm is added
    #' or removed. Note that we may update sample ratios of unaffected arms as
    #' well. Once sample ratio is updated, trial data should be rolled back with
    #' updated randomization queue. Data of unenrolled patients are
    #' re-sampled as well.
    #' @param arm_names character vector. Name of arms.
    #' @param sample_ratios numeric vector. New sample ratios of arms. If
    #' sample ratio is a whole number, the permuted block randomization is
    #' adopted; otherwise, \code{sample()} will be used instead, which can
    #' cause imbalance between arms by chance. However, this is fine for
    #' simulation.
    update_sample_ratio = function(arm_names, sample_ratios){

      if(length(self$get_milestone_time()) == 0){
        stop('update_sample_ratio() can only be called within an action ',
             'function of a milestone, i.e., after at least one milestone ',
             'has been triggered. ')
      }

      stopifnot(is.character(arm_names))
      # stopifnot(length(arm_name) == 1)
      # stopifnot(is.numeric(sample_ratio) && all(is.wholenumber(sample_ratio)))
      stopifnot(is.numeric(sample_ratios) && all(sample_ratios > 0))
      # stopifnot(length(sample_ratio) == 1)

      for(arm_name in arm_names){
        if(is.null(private$arms[[arm_name]])){
          stop('Arm <', arm_name, '> is not in the trial. ')
        }

        if(!(arm_name %in% names(self$get_sample_ratio()))){
          stop('Sample ratio of arm <', arm_name, '> is not in the trial. ')
        }
      }

      for(i in seq_along(arm_names)){
        private$sample_ratio[arm_names[i]] <- sample_ratios[i]
      }

      if(!private$silent){
        message('Sample ratio has been udpated to be <',
                paste0(paste0(names(self$get_sample_ratio()),
                              ': ', self$get_sample_ratio()), collapse = ', '),
                '>. ')
      }

      ## with sample ratio of an arm is updated, unenrolled patient at current
      ## time should be randomized again.
      private$roll_back()

      ## update data for unrolled patients based on new sample ratios.
      ## Note that if sample ratio is not whole number,
      ## the permuted block algorithm will be switched to sample() because
      ## it is not easy to specify a block with proper size automatically.
      private$enroll_patients()
    },

    #' @description
    #' update endpoint generator in an arm
    #'
    #' @param arm_name character. Name of an arm.
    #' @param endpoint_name character. A vector of endpoint names whose
    #' generator is updated. It must cover all names registered together in
    #' the corresponding \code{endpoint()} call, but their order does not
    #' matter.
    #' @param generator a random number generation (RNG) function.
    #' See \code{generator} of \code{endpoint()}.
    #' @param ... optional arguments for \code{generator}.
    update_generator = function(arm_name, endpoint_name, generator, ...){

      if(length(self$get_milestone_time()) == 0){
        stop('update_generator() can only be called within an action ',
             'function of a milestone, i.e., after at least one milestone ',
             'has been triggered. ')
      }

      stopifnot(is.character(arm_name))
      if(length(arm_name) != 1){
        stop('Only one arm can be updated at a time. ',
             'You specified <', length(arm_name), '> arms: <',
             paste0(arm_name, collapse = ', '), '>. ')
      }

      if(!(arm_name %in% self$get_arms_name())){
        stop('The arm <', arm_name,
             '> is not in the trial or has been dropped from the trial. ')
      }

      selected_arm <- private$get_an_arm(arm_name)

      stopifnot(is.character(endpoint_name))

      unknown_endpoints <- setdiff(endpoint_name, private_of(selected_arm)$get_endpoints_name())

      if(length(unknown_endpoints) > 0){
        stop('Endpoint(s) <', paste0(unknown_endpoints, collapse = ', '),
             '> are not in the arm <', private_of(selected_arm)$get_name(), '>. ')
      }

      ## radix sort mirrors the canonical uid built in Endpoints$initialize(),
      ## so endpoint_name can be given in any order.
      endpoint_name_ <- paste0(sort(endpoint_name, method = 'radix'), collapse = '/')
      if(!(endpoint_name_ %in% names(selected_arm$get_endpoints()))){
        ## every name in endpoint_name is in the arm (checked above) and
        ## names are unique within an arm, so each name belongs to exactly
        ## one endpoint() registration. Either endpoint_name is a proper
        ## subset of one registration, or it spans several; print the
        ## registration(s) so users know what to pass.
        registrations <- lapply(selected_arm$get_endpoints(),
                                function(ep) ep$get_name())
        as_code <- function(names_){
          paste0('c(', paste0("'", names_, "'", collapse = ', '), ')')
        }
        covering <- Filter(function(x) all(endpoint_name %in% x), registrations)
        if(length(covering) == 1){
          stop('Endpoint(s) <', paste0(endpoint_name, collapse = ', '),
               '> are registered to the arm <', private_of(selected_arm)$get_name(),
               '> together with <',
               paste0(setdiff(covering[[1]], endpoint_name), collapse = ', '),
               '> through a single call of endpoint(), thus sharing a ',
               'generator that can only be updated as a whole. ',
               'Please call update_generator() with endpoint_name = ',
               as_code(covering[[1]]), '. ')
        }else{
          involved <- Filter(function(x) any(endpoint_name %in% x), registrations)
          stop('Endpoint(s) <', paste0(endpoint_name, collapse = ', '),
               '> are not registered to the arm <', private_of(selected_arm)$get_name(),
               '> through a single call of endpoint(), thus not sharing a ',
               'generator. Please update their generators one at a time, ',
               'calling update_generator() with endpoint_name = ',
               paste0(vapply(involved, as_code, character(1)),
                      collapse = ' or '), '. ')
        }
      }

      stopifnot(is.function(generator))

      private_of(private$arms[[arm_name]])$update_endpoint_generator(
        endpoint_name, generator, ...)

      if(!private$silent){
        message('Generator of endpoints <',
                paste0(endpoint_name, collapse = ', '),
                '> in the arm <', arm_name, '> has been udpated. ')
      }

      ## with generator of an arm is updated, unenrolled patient at current
      ## time should be randomized again.
      private$roll_back()

      ## update data for unrolled patients based on new generator in arm.
      private$enroll_patients()

    },

    #' @description
    #' add one or more arms to the trial. \code{enroll_patients()} will be
    #' called at the end to enroll all remaining patients in
    #' \code{private$randomization_queue}. This function can be used in two
    #' scenarios:
    #' (1) add arms right after a trial is created (i.e., \code{Trials$new(...)}).
    #' \code{sample_ratio} and arms added through \code{...} should be of same
    #' length;
    #' (2) add arms to a trial already with arm(s).
    #'
    #' Note that this function should only be called within action functions.
    #' It is users' responsibility to ensure it and \code{TrialSimulator} has
    #' no way to track this.
    #'
    #' The trial captures an independent deep copy of every arm it registers.
    #' Subsequent changes to the original arm object or its endpoint objects
    #' do not affect the trial, and adaptations within the trial (e.g.,
    #' \code{update_generator()}) do not modify the original arm. Complete
    #' the configuration of an arm before registering it; after registration,
    #' change it only through the trial's adaptation methods. The copy covers
    #' the arm and endpoint objects themselves; a mutable environment or R6
    #' object captured by a generator function is shared by design of R
    #' closures and is not isolated, so generators should not carry external
    #' mutable state.
    #'
    #' @param sample_ratio integer vector. Sample ratio for permuted block
    #' randomization. It will be appended to existing sample ratio in the trial.
    #' @param ... one or more objects returned from \code{arm()}.
    #' Randomization is carried out with updated
    #' sample ratio of newly added arm. It rolls back all patients after
    #' \code{Trials$get_current_time()}, i.e. redo randomization for those
    #' patients. This can be useful to add arms one by one when creating a trial.
    #' Note that we can run \code{Trials$add_arm(sample_ratio1, arm1)} followed
    #' by \code{Trials$add_arm(sample_ratio2, arm2)}.
    #' We would expected similar result with
    #' \code{Trials$add_arms(c(sample_ratio1, sample_ratio2), arm1, arm2)}. Note
    #' that these two method won't return exactly the same trial because
    #' randomization_queue were generated twice in the first approach but only
    #' once in the second approach. But statistically, they are equivalent and
    #' of the same distribution.
    add_arms = function(sample_ratio, ...){

      # stopifnot(is.numeric(sample_ratio) && all(is.wholenumber(sample_ratio)))
      stopifnot(is.numeric(sample_ratio))

      arm_list <- list(...)
      enforce <- arm_list$enforce
      if(is.null(enforce)){
        enforce <- FALSE
      }

      ## This line ensures that enforce = TRUE is no longer needed by end users.
      ## However, specifying enforce = TRUE when calling $add_arms() is still valid,
      ## it is simply unnecessary.
      if(self$has_arm()){
        enforce = TRUE
      }

      arm_list$enforce <- NULL
      stopifnot(length(arm_list) == length(sample_ratio))

      ## transactional registration: validate every incoming arm and clone
      ## them all before any trial state is mutated, so a failure in the
      ## middle of a batch cannot leave the trial partially modified.
      arm_names <- NULL
      for(arm in arm_list){
        stopifnot(inherits(arm, 'Arms'))

        if(!private_of(arm)$has_endpoint()){
          stop('No endpoint in the arm <', private_of(arm)$get_name(), '>. ',
               'Make sure that Arm$add_endpoints() has been executed before adding this arm into the trial. ')
        }

        if(private_of(arm)$get_name() %in% c(self$get_arms_name(), arm_names)){
          stop('Arm <', private_of(arm)$get_name(), '> already exists in the trial. ',
               'Do you want to update it instead? \n',
               'If so you need to revise your code, ',
               'currently updating an arm is not yet supported. ')
        }

        ## an arm that was added and later removed leaves its history in
        ## arm_time; re-adding the same name would corrupt that history, so
        ## reject it here, before any state is touched, to keep this
        ## function transactional. Use a different name for the new arm.
        if(!is.null(private$arm_time[[private_of(arm)$get_name()]][['time_added']])){
          stop('Arm <', private_of(arm)$get_name(), '> was added to the trial at time <',
               private$arm_time[[private_of(arm)$get_name()]][['time_added']],
               '> and has been removed since then. ',
               'Re-adding an arm of the same name is not supported; ',
               'give the new arm a different name. ')
        }

        arm_names <- c(arm_names, private_of(arm)$get_name())
      }

      endpoint_names <- NULL
      for(arm in c(private$get_arms(), arm_list)){
        if(is.null(endpoint_names)){
          endpoint_names <- private_of(arm)$get_endpoints_name()
        }else{
          if(!setequal(endpoint_names, private_of(arm)$get_endpoints_name())){
            stop('Arm <', private_of(arm)$get_name(), '> ',
                 'has endpoint(s) that are different from other arm(s): \n',
                 '<', paste0(private_of(arm)$get_endpoints_name(), collapse = ', '),
                 '> v.s. <',
                 paste0(endpoint_names, collapse = ', '), '>. \n',
                 'You may have typo when naming the endpoints in function endpoint(). ')
          }
        }
      }

      ## the trial takes ownership of every registered arm by capturing an
      ## independent deep copy: later changes to the caller's arm objects do
      ## not affect the trial, and adaptations within the trial (e.g.,
      ## update_generator()) do not modify the caller's objects. reset()
      ## relies on this to pass the snapshot arms in directly.
      owned <- lapply(arm_list, function(arm) arm$clone(deep = TRUE))

      ## I have to assume that the function Trials$add_arms() can only be called in an action function.
      ## Thus, the time an arm is added to the trial is the triggering time of the most recent milestone
      ## This assumption can be problematic but for now I do not have other solution.
      ## In Trials$dunnettTest(), I need to know at a given milestone whether an arm is still in the trial.
      ##
      existing_milestone_time <- self$get_milestone_time()
      if(is.null(existing_milestone_time)){
        latest_milestone_time <- 0
      }else{
        latest_milestone_time <- max(existing_milestone_time)
      }

      for(arm in owned){
        private$arms[[private_of(arm)$get_name()]] <- arm
        private$set_arm_added_time(arm = private_of(arm)$get_name(),
                                time = latest_milestone_time)
      }

      if(!private$silent){
        message('Arm(s) <', paste0(arm_names, collapse = ', '),
                '> are added to the trial. \n')
      }

      names(sample_ratio) <- arm_names
      private$sample_ratio <- c(private$sample_ratio, sample_ratio)
      rm(sample_ratio)

      if(enforce){
        private$roll_back()
      }

      private$enroll_patients()

    },

    #' @description
    #' Apply a milestone-triggered crossover to eligible patients in the trial.
    #'
    #' Unlike a regimen registered via \code{add_regimen()} (applied at
    #' enrollment), \code{crossover()} is meant to be called inside a milestone's
    #' action function. At the earliest crossover (calendar) time
    #' \code{T = get_current_time() + delay}, eligible patients may switch to a
    #' new treatment, and only their \emph{post-switch} endpoint values are
    #' altered. The triplet is stacked onto the trial's regimen (so it is also
    #' re-applied to patients enrolled later), and applied immediately, in place,
    #' to all currently-eligible patients.
    #'
    #' Eligibility (the pool passed to \code{what()}) = patients with at least
    #' one endpoint still "open" (unobserved, dropout-aware) at
    #' \code{T}; fully-observed patients are excluded. \code{when()} must return
    #' a switch time with \code{enroll_time + switch_time >= T} (a crossover
    #' cannot predate its opening), otherwise an error is raised. \code{how()}
    #' may only change post-switch outcomes; returning a changed value for a
    #' pre-switch/locked cell raises an error.
    #'
    #' Two helper columns are injected into \code{patient_data} for the triplet
    #' functions: \code{earliest_crossover_calendar_time} (= \code{T}) and
    #' \code{earliest_crossover_time_from_enrollment} (= \code{max(T - enroll_time, 0)}).
    #'
    #' @param what a function selecting which eligible patients crossover and to
    #' what \code{new_treatment} (\code{NA} = no crossover). See \code{regimen()}.
    #' Values of \code{new_treatment} must not contain \code{'@'} or
    #' \code{';'}, which are reserved for encoding \code{regimen_trajectory}.
    #' @param how a function returning the modified post-switch endpoint values.
    #' @param when (optional) a function returning \code{switch_time} from
    #' enrollment. If \code{NULL} (default), patients switch at \code{T}
    #' (\code{switch_time = earliest_crossover_time_from_enrollment}).
    #' @param delay numeric. Time after the milestone before crossover opens;
    #' \code{T = get_current_time() + delay}. Default \code{0}.
    #' @param ... (optional) named arguments routed to \code{what}, \code{when},
    #' and/or \code{how}.
    crossover = function(what, how, when = NULL, delay = 0, ...){

      stopifnot(is.function(what), is.function(how))
      if(!is.null(when)) stopifnot(is.function(when))
      stopifnot(is.numeric(delay), length(delay) == 1, delay >= 0)

      ## get_current_time() guarantees tnow >= 0 and delay >= 0, so Tx >= 0; the
      ## only invalid value is exactly 0, which happens iff called at setup
      ## (tnow == 0, no milestone triggered yet) with delay == 0. Tx > 0 is the
      ## flag for is_crossover = Tx > 0 in apply_regimens().
      tnow <- self$get_current_time()
      Tx   <- tnow + delay
      if(Tx == 0){
        stop('The earliest crossover time is 0. A crossover cannot open at ',
             'calendar time 0; call crossover() within a milestone action ',
             '(so the current trial time is > 0), or pass delay > 0. ')
      }

      ## default when(): switch at the earliest crossover time
      if(is.null(when)){
        when <- function(patient_data){
          data.frame(patient_id  = patient_data$patient_id,
                     switch_time = patient_data$earliest_crossover_time_from_enrollment)
        }
      }

      ## stack the crossover triplet onto the trial's regimen
      if(private$has_regimen()){
        private_of(private$regimen)$append_triplet(
          what, when, how,
          earliest_crossover_calendar_time = Tx, ...)
      }else{
        private$regimen <- Regimens$new(
          what, when, how,
          earliest_crossover_calendar_time = Tx, ...)
      }

      ## apply the newly-appended triplet in place to all current patients
      new_index <- private_of(private$regimen)$get_number_treatment_allocator()
      td <- private$get_trial_data()
      if(!is.null(td) && nrow(td) > 0){
        td <- private$apply_regimens(td, new_index)
        private$trial_data <- td
        ## what() may have rewritten endpoints past the dropout time; no
        ## administrative censoring is needed here,
        ## but need to re-apply dropout
        private$censor_trial_data(censor_at = Inf)
      }

      if(!private$silent){
        message('Crossover triplet registered with earliest crossover time = <',
                Tx, '> (milestone ', tnow, ' + delay ', delay, '). ')
      }

      invisible(NULL)
    },

    #' @description
    #' stop follow-up of a subset of patients at a specified time at or after
    #' the current milestone. Data of affected patients are censored
    #' (time-to-event endpoints) or set to missing (non-time-to-event endpoints
    #' with readout after the stopping time), as if those patients were no
    #' longer followed since then. This function can be used in adaptive
    #' designs, e.g., to simulate treatment discontinuation, early
    #' termination of follow-up for a sub-population, or enrichment design
    #' where follow-up of a de-selected sub-population is stopped after an
    #' interim analysis. It can also be called at a pre-specified milestone
    #' that splits a trial into cohorts, e.g., a milestone marking the last
    #' patient of the first cohort and the first patient of the second
    #' cohort. Such a milestone is usually event driven, so its time is
    #' unknown until the trial is simulated. Stopping follow-up of the
    #' earlier cohort at that milestone, or after a pre-specified, fixed
    #' \code{additional_followup} beyond it, makes statistics computed from
    #' the two cohorts independent, which facilitates tests requiring
    #' independence, e.g., combination tests.
    #'
    #' Only patients who are enrolled by the time this function is called and
    #' satisfy the subset conditions in \code{...} (if any) are affected.
    #' Patients enrolled afterwards are followed as usual.
    #'
    #' Note that this function should only be called within action functions.
    #' It is users' responsibility to ensure it and \code{TrialSimulator} has
    #' no way to track this. Calling it before any milestone has been
    #' triggered is an error.
    #' @param ... subset conditions compatible with \code{dplyr::filter}.
    #' Follow-up is stopped for selected patients only. If no condition is
    #' provided, follow-up is stopped for all patients enrolled by the time
    #' this function is called.
    #' @param additional_followup numeric. Extra follow-up time granted to the
    #' selected patients after the current milestone. No default: 0 stops
    #' follow-up at the milestone itself.
    stop_followup = function(..., additional_followup){

      ## context check first: outside an action function there is no cohort
      ## to act on. lock_data() saves the milestone time right before an
      ## action is executed, so within an action a triggered milestone always
      ## exists, and the messages below can rely on its name.
      milestone_time <- self$get_milestone_time()
      if(length(milestone_time) == 0){
        stop('stop_followup() can only be called within an action function ',
             'of a milestone, i.e., after at least one milestone has been ',
             'triggered. ')
      }

      if(missing(additional_followup)){
        stop('additional_followup in stop_followup() must be specified: 0 to ',
             'stop follow-up at milestone <',
             private$get_current_milestone(),
             '>, or a positive value to grant extra follow-up time beyond it. ')
      }

      if(!is.numeric(additional_followup) ||
         length(additional_followup) != 1 ||
         is.na(additional_followup)){
        stop('additional_followup in stop_followup() must be a single ',
             'numeric value. ')
      }

      if(additional_followup < 0){
        stop('additional_followup in stop_followup() cannot be negative. <',
             additional_followup, '> is invalid. Use 0 to stop ',
             'follow-up at milestone <',
             private$get_current_milestone(),
             '>, or a positive value to grant extra follow-up time beyond it. ')
      }

      current_time <- self$get_current_time()
      stop_time <- current_time + additional_followup

      ## the affected cohort is fixed at the time this function is called
      ## (i.e., the current milestone): patients enrolled afterwards are not
      ## part of the decision and are followed as usual. This also keeps
      ## pre-generated rows of future patients untouched (no roll_back()
      ## here). enrolled_before (base R) is used for this instead of a ...
      ## condition, so a call without user conditions stays free of dplyr
      ## overhead.
      private$censor_trial_data(censor_at = stop_time, ...,
                             enrolled_before = current_time)

      if(!private$silent){
        message('Follow-up of selected patients is stopped at time <',
                stop_time, '>. ')
      }

      ## no roll_back()/enroll_patients(): no design parameter (arms, sample
      ## ratio, generator) changes, so unenrolled patients are
      ## unaffected and the RNG stream must not advance.

      invisible(NULL)
    },

    #' @description
    #' update the accrual rate of the recruitment curve at a milestone. The
    #' enroller of a trial is always \code{StaggeredRecruiter}; this function
    #' replaces its \code{accrual_rate} for patients not yet enrolled, while
    #' enrolled patients are left unchanged. It can be used in adaptive
    #' designs, e.g., to revise recruitment after dose selection or
    #' enrichment, or to pause recruitment for a period after an interim
    #' decision.
    #'
    #' \code{end_time} in \code{accrual_rate} is measured from the time this
    #' function is called (i.e., the current milestone), not from the start
    #' of the trial. A milestone is usually event driven, so its calendar
    #' time is unknown until the trial is simulated, and a schedule on the
    #' calendar time scale could not be pre-specified. Measuring
    #' \code{end_time} from the milestone also lets users state the new plan
    #' simply as "from now on": e.g.,
    #' \code{data.frame(end_time = c(3, Inf), piecewise_rate = c(20, 35))}
    #' means 20 patients per month for the 3 months following the milestone
    #' and 35 per month thereafter, whenever the milestone occurs. Following
    #' the convention of \code{StaggeredRecruiter}, the first re-planned
    #' patient is enrolled \code{1 / piecewise_rate} after the milestone; a
    #' leading window with \code{piecewise_rate = 0} defers enrollment
    #' further. As with other adaptations, patients not yet enrolled are
    #' re-randomized and their data are regenerated under the new schedule.
    #'
    #' Note that this function should only be called within action functions.
    #' Calling it before any milestone has been triggered is an error.
    #' @param accrual_rate a data frame of columns \code{end_time} and
    #' \code{piecewise_rate} as in \code{StaggeredRecruiter}, with
    #' \code{end_time} measured from the current milestone. The last
    #' \code{end_time} must be \code{Inf} with a positive rate.
    update_accrual_rate = function(accrual_rate){

      milestone_time <- self$get_milestone_time()
      if(length(milestone_time) == 0){
        stop('update_accrual_rate() can only be called within an action ',
             'function of a milestone, i.e., after at least one milestone ',
             'has been triggered. ')
      }

      current_time <- self$get_current_time()

      ## n1: patients planned but not yet enrolled; n2: redundant enroll
      ## times reserved for resize(). Both are re-planned under the new
      ## accrual rate so that a later resize() continues the new curve and
      ## roll_back()'s pool-ordering invariant keeps holding.
      n1 <- sum(private$get_trial_data()$enroll_time > current_time)
      n2 <- sum(private$enroll_time_with_redundant > current_time)

      if(n1 + n2 == 0){
        if(!private$silent){
          message('All planned patients and resize reserves are enrolled ',
                  'by time <', current_time,
                  '>. Accrual rate update has no effect. ')
        }
        return(invisible(NULL))
      }

      ## StaggeredRecruiter validates the schedule; an error at this point
      ## is assumed to be an invalid accrual_rate and is re-signaled with
      ## update_accrual_rate() context. This happens before any trial state
      ## is altered.
      new_times <- tryCatch(
        current_time +
          StaggeredRecruiter(n = n1 + n2, accrual_rate = accrual_rate),
        error = function(e){
          stop('Invalid accrual_rate passed to update_accrual_rate() at ',
               'milestone <',
               private$get_current_milestone(),
               '>. Note that its end_time is measured from the current ',
               'milestone, not from the start of the trial. ',
               'The actual error is:\n', conditionMessage(e),
               call. = FALSE)
        }
      )

      if(!private$silent){
        if(n1 == 0){
          message('Accrual rate is updated at time <', current_time, '>. ',
                  'All planned patients are already enrolled; only the ',
                  'enrollment reserves for resize(), if any, are re-planned under ',
                  'the new accrual rate. ')
        }else{
          message('Accrual rate is updated at time <', current_time, '>. ',
                  'Enrollment of <', n1, '> unenrolled patient(s) is ',
                  're-planned under the new accrual rate. ')
        }
      }

      ## discard data of unenrolled patients; roll_back() re-derives the old
      ## planned enroll times from trial data, which are overwritten right
      ## after. Regeneration in enroll_patients() (rather than shifting
      ## existing rows in place) keeps the generation contract simple: a
      ## patient's data are generated when the patient is enrolled, under
      ## the randomization plan in effect at that time.
      private$roll_back()

      private$enroll_time <- head(new_times, n1)
      private$enroll_time_with_redundant <- tail(new_times, n2)

      private$enroll_patients()

      invisible(NULL)
    },

    #' @description
    #' stop a trial at the current milestone. Milestones that are not yet
    #' triggered will not be triggered: their action functions are not
    #' executed, and their time is saved as \code{Inf} in the output. The
    #' rest of the current action function is still executed.
    #'
    #' Note that this function should only be called within action functions.
    #' Calling it before any milestone has been triggered is an error. See
    #' \code{?stop_trial} for its implications on summarizing simulation
    #' results.
    stop_trial = function(){

      milestone_time <- self$get_milestone_time()
      if(length(milestone_time) == 0){
        stop('stop_trial() can only be called within an action ',
             'function of a milestone, i.e., after at least one milestone ',
             'has been triggered. ')
      }

      private$stopped <- TRUE

      if(!private$silent){
        message('Trial is stopped at milestone <',
                private$get_current_milestone(),
                '>, time = <', self$get_current_time(), '>. ')
      }

      invisible(NULL)
    },

    #' @description
    #' update the trigger condition and/or the action of a not-yet-triggered
    #' milestone at a milestone. The milestone to be updated is identified by
    #' its name, which cannot be changed. This function can be used in
    #' adaptive designs, e.g., when conditional power at an interim analysis
    #' is lower than expected, the final analysis can be postponed by
    #' increasing the target number of events in its triggering condition,
    #' or its triggering condition can be switched from a calendar time to
    #' an event count entirely.
    #'
    #' The update is not applied immediately: it is queued and takes effect
    #' right after the current action function returns, before the next
    #' milestone is evaluated. The new trigger condition and action replace
    #' the old ones as a whole. Between simulation replicates the milestone
    #' is restored to its as-designed trigger condition and action, so every
    #' replicate starts from the original design. A milestone that has
    #' already been triggered cannot be updated.
    #'
    #' Note that this function should only be called within action functions.
    #' Calling it before any milestone has been triggered is an error.
    #' Milestones are triggered in the order of time, so an update can
    #' change the order in which the remaining milestones are triggered. An
    #' updated triggering condition that is met before the current
    #' milestone stops the simulation with an error.
    #' @param name character. Name of the milestone to be updated. It must be
    #' registered with the listener and not yet triggered.
    #' @param when (optional) new triggering condition, an object returned by
    #' \code{calendarTime()}, \code{enrollment()}, \code{eventNumber()} or
    #' their combinations using \code{&} and \code{|}. If \code{NULL}, the
    #' triggering condition is left unchanged.
    #' @param action (optional) new action function. See \code{action} of
    #' \code{milestone()}. If \code{NULL}, the action is left unchanged.
    #' @param ... (optional) named arguments of the new \code{action}. Only
    #' allowed when \code{action} is provided.
    #' The new action is executed with exactly the arguments supplied
    #' here: fixed arguments of the previous action are never carried over.
    update_milestone = function(name, when = NULL, action = NULL, ...){

      milestone_time <- self$get_milestone_time()
      if(length(milestone_time) == 0){
        stop('update_milestone() can only be called within an action ',
             'function of a milestone, i.e., after at least one milestone ',
             'has been triggered. ')
      }

      if(!is.character(name) || length(name) != 1){
        stop('name in update_milestone() must be a single character, ',
             'the name of a registered milestone. ')
      }

      action_args <- list(...)
      if(is.null(action) && length(action_args) > 0){
        stop('Arguments in ... of update_milestone() are fixed arguments ',
             'of the new action, thus can only be used when action is ',
             'provided. ')
      }

      if(is.null(when) && is.null(action)){
        stop('At least one of <when, action> must be provided in ',
             'update_milestone() to update milestone <', name, '>. ')
      }

      if(!is.null(when) && !('Condition' %in% class(when))){
        stop('when in update_milestone() should be created by functions <',
             'eventNumber, calendarTime, enrollment',
             '> and their combination using (), & and |. ')
      }
      if(!is.null(action) && !is.function(action)){
        stop('action in update_milestone() must be a function. ')
      }

      ## the request is queued here and applied by the listener right after
      ## the current action function returns: an action function can only
      ## reach the trial object, while the milestones are owned by the
      ## listener, so the trial serves as the mailbox between the two.
      ## Deeper validation (the milestone exists and is not yet triggered,
      ## the action signature is valid) happens at that point.
      private$milestone_update_queue[[length(private$milestone_update_queue) + 1]] <-
        list(name = name, when = when, action = action,
             action_args = action_args,
             ## the milestone whose action function scheduled this request;
             ## carried along so that errors raised when the update is
             ## applied can name their origin
             requested_by = private$get_current_milestone())

      if(!private$silent){
        message('An update to milestone <', name, '> is scheduled and will ',
                'be applied right after the current action function ',
                'returns. ')
      }

      invisible(NULL)
    },

    #' @description
    #' cancel not-yet-triggered milestone(s) at a milestone. A cancelled
    #' milestone is not triggered in the current simulation replicate: its
    #' action function is not executed, and its time is saved as \code{Inf}
    #' in the output. Other milestones are not affected. To cancel all
    #' milestones that are not triggered yet, use \code{$stop_trial()}
    #' instead.
    #'
    #' The cancellation is not applied immediately: it is queued and takes
    #' effect right after the current action function returns, before the
    #' next milestone is evaluated. A cancelled milestone cannot be updated
    #' by \code{$update_milestone()} afterwards. Between simulation
    #' replicates the milestone is restored, so every replicate starts from
    #' the original design.
    #'
    #' Note that this function should only be called within action functions.
    #' Calling it before any milestone has been triggered is an error.
    #' @param name character. Name(s) of milestone(s) to be cancelled. They
    #' must be registered with the listener and not yet triggered. A name
    #' given more than once is an error.
    cancel_milestone = function(name){

      if(length(self$get_milestone_time()) == 0){
        stop('cancel_milestone() can only be called within an action ',
             'function of a milestone, i.e., after at least one milestone ',
             'has been triggered. ')
      }

      if(!is.character(name) || length(name) == 0 || anyNA(name)){
        stop('name in cancel_milestone() must be a character vector, ',
             'the name(s) of registered milestone(s). ')
      }

      ## likely a typo of another name
      if(anyDuplicated(name) > 0){
        stop('Milestone(s) <',
             paste0(unique(name[duplicated(name)]), collapse = ', '),
             '> are given more than once in name of cancel_milestone(). ')
      }

      ## queued and applied by the listener right after the current action
      ## function returns, like requests of update_milestone()
      for(milestone_name in name){
        private$milestone_update_queue[[length(private$milestone_update_queue) + 1]] <-
          list(name = milestone_name, cancel = TRUE,
               requested_by = private$get_current_milestone())
      }

      invisible(NULL)
    },


    ## ---- methods callable within action functions ---------------------------

    #' @description
    #' return locked data, i.e. snapshot at a milestone. TTE data is censored
    #' and non-TTE data is truncated accounting for readout time and dropout
    #' time simultaneously by the triggering time of milestone.
    #' @param milestone_name character. Milestone name of which the locked
    #' data to be extracted.
    get_locked_data = function(milestone_name){
      if(!(milestone_name %in% names(private$locked_data))){
        triggered_milestone_names <- private$get_locked_data_name()
        if(length(triggered_milestone_names) == 0){
          stop('Locked data for milestone <', milestone_name, '> cannot be found. ',
               'No milestone has been triggered yet. ',
               'Make sure the controller has run before calling get_locked_data(). ')
        }else{
          stop('Locked data for milestone <', milestone_name, '> cannot be found. ',
               'Triggered milestone(s): <',
               paste0(triggered_milestone_names, collapse = ', '), '>. ')
        }
      }

      private$locked_data[[milestone_name]]
    },

    #' @description
    #' save a single value or a one-row data frame to trial's output
    #' for further analysis/summary later. Results saved by calling this
    #' function have a life cycle of the whole simulation. This means that
    #' all results are accumulated across multiple simulated trial and can be
    #' used for summary later.
    #' @param value value to be saved. It can be a scalar (vector of length 1)
    #' or a data frame (of one row).
    #' @param name character to name the saved object. It will be used to
    #' name a column in trial's output if \code{value} is a scalar.
    #' If \code{value} is a data frame, \code{name} will be the prefix pasted
    #' with the column name of \code{value} in trial's output.
    #' If user want to use
    #' \code{value}'s column name as is in trial's output, set \code{name}
    #' to be \code{''} as default. Otherwise, column name would be, e.g.,
    #' \code{"{<name>}_<{colnames(value)}>"}.
    #' @param overwrite logic. \code{TRUE} if overwriting existing entries
    #' with warning, otherwise, throwing an error and stop.
    save = function(value, name = '', overwrite = FALSE){

      is_vector_length1 <- function(x) {
        length(x) == 1 && is.atomic(unclass(x))
      }

      is_vector <- function(x) {
        is.atomic(unclass(x))
      }

      if(!(is.character(name) && length(name) == 1)){
        stop('The argument `name` should be a character of length 1',
             ' when calling Trial$save(). You specify it to be <',
             name, '> however, which is of class <',
             paste0(class(name), collapse = ', '), '>. ')
      }

      if(is.null(private$output)){
        private$output <- data.frame(trial = private$get_name())
      }

      if(!is_vector_length1(value) && !is.data.frame(value)){
        stop('For now only vector or data.frame can be saved during a trial. ')
      }

      if(is_vector(value)){
        if(length(value) > 1){
          stop('A vector object to be saved can only be of length one. ')
        }
        value <- data.frame(col = as.vector(value))
        colnames(value) <- name
      }else{ ## value is a data frame
        if(nrow(value) > 1){
          stop('A data frame to be saved can only contain one row. ')
        }

        if(name != ''){
          colnames(value) <- paste0(name, '_<', colnames(value), '>')
        }
      }

      for(cname in names(value)){
        if(cname %in% names(private$output)){
          if(!overwrite){
            stop('<', cname, '> has been used to name something in the output. ',
                 'Pick another name and try again. ')
          }else{
            if(cname != 'error_message'){
              warning('<', cname, '> exists in the output and is overwritten. ',
                      'Set overwrite = FALSE in save() if it is not intended. ',
                      immediate. = TRUE)
            }
          }
        }

        ## this is flexible to assign scale value or a data frame to a cell in output
        private$output[, cname] <- I(list(value[, cname]))

      }

      ## move error message to the last column for a better display
      error_message <- private$output$error_message
      private$output$error_message <- NULL
      private$output$error_message <- error_message

      invisible(NULL)

    },

    #' @description
    #' return a data frame of all current outputs saved by calling
    #' \code{Trials$save()}. Usually this function is call at the end of
    #' simulation for summary.
    #'
    #' @param cols columns to be returned from \code{Trial$output}. If
    #' \code{NULL}, all columns are returned.
    #' @param simplify logical. Return value rather than a data frame of one
    #' column when \code{length(col) == 1} and \code{simplify == TRUE}.
    #' @param tidy logical. \code{TrialSimulator} automatically records a set
    #' of standard outputs at milestones, even when \code{doNothing} is used
    #' as action functions. These includes time of triggering milestones,
    #' number of observed events for time-to-event endpoints, and number of
    #' non-missing readouts for non-TTE endpoints
    #' (see \code{vignette('actionFunctions')}). This usually mean a large
    #' number of columns in outputs. If users have no intent to summarize a
    #' trial on these columns, setting \code{tidy = TRUE} can eliminate these
    #' columns from \code{get_output()}. Note that currently we use regex
    #' \code{"^n_events_<.*?>_<.*?>$"} and
    #' \code{"^milestone_time_<.*?>$"} to match columns to be eliminated.
    #' If users plan to use \code{tidy = TRUE}, caution is needed when naming
    #' custom outputs in \code{save()}. Default \code{FALSE}.
    get_output = function(cols = NULL, simplify = TRUE, tidy = FALSE){
      if(is.null(cols)){
        cols <- colnames(private$output)
      }

      if(!all(cols %in% names(private$output))){
        stop('Columns <', paste0(setdiff(cols, names(private$output)), collapse = ', '),
             '> are not found in trial$output. Check if there is a typo. ')
      }
      ret <- private$output[, cols, drop = FALSE]

      if(tidy){
        ret <- ret %>%
          select(!matches("^n_events_<.*?>_<.*?>$")) %>%
          select(!matches("^milestone_time_<.*?>$"))
      }

      if(simplify && ncol(ret) == 1){
        return(ret[1, 1])
      }else{
        return(ret)
      }
    },

    #' @description
    #' row bind a data frame to existing data frame. If a data frame \code{name}
    #' is not existing in a trial, then it is equivalent to
    #' calling \code{Trials$save_custom_data()}.
    #' Extra columns in \code{value} are ignored. Columns in
    #' \code{Trials$custom_data[[name]]} but not in \code{value} are filled
    #' with \code{NA}.
    #'
    #' This function can be used to save results across multiple milestones.
    #' For example, p-values and effect estimates of endpoints may be computed
    #' at multiple milestones. Users may want to bind them into a data frame
    #' for combination test or graphical test. In this case, this function
    #' can be called repeatedly in milestones. Once the data frame is fully
    #' conducted, statistical test can be performed on its final version
    #' retrieved by calling \code{Trials$get()}.
    #'
    #' Note that data saved by calling this function has a short life cycle
    #' within a single simulated trial. It will be reset to \code{NULL} before
    #' simulated another trial. Thus, it cannot be used to save results that
    #' are used for summarizing the simulation.
    #'
    #' @param value a data frame to be saved. It can consist of one or
    #' multiple rows.
    #' @param name character. Name of object to be saved.
    bind = function(value, name){
      if(!(is.character(name) && length(name) == 1)){
        stop('name should be a character of length 1')
      }

      if(!is.data.frame(value)){
        stop('value should be a data frame. ')
      }

      if(is.null(private$custom_data[[name]])){
        private$custom_data[[name]] <- value
        return(invisible(NULL))
      }

      new_cols <- names(value)
      old_cols <- names(private$custom_data[[name]])

      if(!any(new_cols %in% old_cols)){
        stop('None of columns in <value> can be found in <', name, '>. ',
             'Cannot bind data to <', name, '>. \n',
             'Columns in <value>: \n<', paste0(new_cols, collapse = ', '), '>. \n',
             'Columns in <', name, '>: \n<', paste0(old_cols, collapse = ', '), '>. ')
      }

      miss_cols <- setdiff(old_cols, new_cols)
      extra_cols <- setdiff(new_cols, old_cols)

      if(length(extra_cols) > 0){
        warning('Extra columns <', paste0(extra_cols, collapse = ', '),
                '> present in <', name, '>, and are omitted. ')
        value <- value %>%
          dplyr::select(-all_of(extra_cols))
        print(value)
      }

      if(length(miss_cols) > 0){
        warning('Columns <', paste0(miss_cols, collapse = ', '),
                '> are missing when binding to <', name, '>. ',
                'Entries are filled with NA')
      }

      private$custom_data[[name]] <- bind_rows(private$custom_data[[name]], value)
      invisible(NULL)
    },

    #' @description
    #' save temporary data into a trial to pass intermediate results between
    #' action functions of milestones within a single simulated trial, e.g.,
    #' a testing procedure object updated at every interim analysis. The
    #' saved data live only within the current replicate: the storage is
    #' cleared before every replicate, so nothing saved here can leak into
    #' the next replicate or be used to summarize a simulation (use
    #' \code{Trials$save()} for outputs, and the \code{global_data} argument
    #' of \code{trial()} for read-only data that must be available in all
    #' replicates). After \code{run()} returns, the storage still holds the
    #' data of the last replicate, which can be inspected like the rest of
    #' the trial's final state; the next \code{run()} clears it when it
    #' starts.
    #' @param value value to be saved. Any type except \code{NULL}.
    #' @param name character. Name of the value to be accessed later.
    #' @param overwrite logic. \code{TRUE} if overwriting existing entries
    #' with warning, otherwise, throwing an error and stop.
    save_custom_data = function(value, name, overwrite = FALSE){

      if(!(is.character(name) && length(name) == 1) || is.na(name) ||
         name == ''){
        stop('name in custom_data should be a non-empty character of length 1. ')
      }

      if(is.null(value)){
        ## assigning NULL into a list silently removes the entry, so a NULL
        ## would be unrecoverable by get_custom_data() anyway
        stop('value saved in custom_data cannot be NULL. ')
      }

      if(name %in% names(private$custom_data)){
        if(!overwrite){
          stop('<', name, '> has been used to name something in custom data. ',
               'Pick another name, or set overwrite = TRUE to update it. ')
        }else{
          if(!private$silent){
            warning('<', name, '> exists in custom_data and is overwritten. ',
                    'Set overwrite = FALSE in save_custom_data() ',
                    'if it is not intended. ',
                    immediate. = TRUE)
          }
        }
      }

      private$custom_data[[name]] <- value

      invisible(NULL)
    },

    #' @description
    #' return custom data saved by calling \code{Trials$save_custom_data()}
    #' or \code{Trials$bind()} with its name.
    #' @param name character. Name of custom data to be accessed.
    #' @param from character. Name of another trial run together by
    #' \code{sync()}, to read custom data saved by that trial, e.g., a decision
    #' made at its interim analysis. \code{NULL} (default) for this trial.
    #' Custom data of another trial can be read but not altered: R6
    #' objects and \code{data.table}s, also when nested in lists, are
    #' returned as copies, as in \code{get_global_data()}; a plain
    #' environment is not copied, and should not be modified. To read
    #' what a milestone of another trial saves as soon as it is saved,
    #' trigger the milestone reading it by \code{at(from, milestone_name)};
    #' see \code{at()}.
    get_custom_data = function(name, from = NULL){

      if(!is.null(from)){
        if(!is.character(from) || length(from) != 1 || is.na(from)){
          stop('from in get_custom_data() should be a single character, ',
               'the name of a trial. ')
        }

        if(identical(from, private$get_name())){
          return(self$get_custom_data(name))
        }

        if(is.null(private$peers)){
          stop('Custom data of trial <', from, '> cannot be accessed: ',
               'trial <', private$get_name(), '> is run alone. ',
               'Both trials should be run together, i.e., ',
               'sync(controller(trial1, listener1), ',
               'controller(trial2, listener2))$run(). ')
        }

        if(!(from %in% names(private$peers))){
          stop('Trial <', from, '> is not run together with it in sync(). ',
               'Trial(s) in sync(): <',
               paste0(names(private$peers), collapse = ', '), '>. ')
        }

        ## R6 objects and data.tables are copied, as in get_global_data(),
        ## so that the other trial cannot be altered through them
        value <- tryCatch(
          private$peers[[from]]$get_custom_data(name),
          error = function(e){
            stop('<', name, '> cannot be found in custom data of trial <',
                 from, '> at time <', self$get_current_time(), '>. ',
                 'Trial <', from, '> should save it by using ',
                 'trial$save_custom_data(value, name) in a milestone ',
                 'triggered before. To trigger a milestone of trial <',
                 private$get_name(), '> right after a milestone of trial <',
                 from, '>, use at(\'', from, '\', milestone_name) as ',
                 'its triggering condition. ', call. = FALSE)
          }
        )

        return(copy_reference_object(value))
      }

      if(!(name %in% names(private$custom_data))){
        stop('<', name, '> cannot be found in custom_data. ',
             'Check for bug or typo in data name. ',
             'Did you really save <', name, '> ',
             'by using trial$save_custom_data(value, name) ',
             'in this replicate before? Note that custom data is cleared ',
             'between replicates; for data that should be available in ',
             'every replicate, use the global_data argument of trial(). ')
      }

      private$custom_data[[name]]
    },

    #' @description
    #' alias of function \code{get_custom_data} to make it short and cool.
    #' @param name character. Name of custom data to be accessed.
    #' @param from character. Name of another trial run together by
    #' \code{sync()}, to read custom data saved by that trial. \code{NULL}
    #' (default) for this trial. See \code{get_custom_data()}.
    get = function(name, from = NULL){
      self$get_custom_data(name, from = from)
    },

    #' @description
    #' return global data registered through the \code{global_data} argument
    #' of \code{trial()} with its name. Global data is read-only and
    #' available in every replicate of a simulation: an R6 object is
    #' returned as an independent deep clone and a \code{data.table} as a
    #' copy (also when nested inside plain lists), so updating the returned
    #' object never changes the registered template. To carry an updated
    #' object across milestones within a replicate, save the returned object
    #' with \code{Trials$save_custom_data()}.
    #' @param name character. Name of global data to be accessed.
    get_global_data = function(name){
      if(!(name %in% names(private$global_data))){
        stop('<', name, '> cannot be found in global_data. ',
             'Check for bug or typo in data name. ',
             'Did you really define <', name, '> ',
             'in the global_data argument of trial()? ')
      }

      copy_reference_object(private$global_data[[name]])
    },

    #' @description
    #' return current time of a trial
    get_current_time = function(){
      stopifnot(private$now >= 0)
      private$now
    },

    #' @description
    #' return milestone time when triggering a given milestone
    #' @param milestone_name character. Name of milestone. If \code{NULL},
    #' time of all triggered milestones are returned.
    get_milestone_time = function(milestone_name = NULL){

      if(is.null(milestone_name)){
        return(private$milestone_time)
      }

      if(!all(milestone_name %in% names(private$milestone_time))){
        stop('Milestone(s) <',
             paste0(setdiff(milestone_name, names(private$milestone_time)), collapse = ', '),
             '> cannot be found. ',
             'Make sure that milestone(s) have be triggered ',
             'and their triggering time has been saved by calling get_milestone_time. ',
             'Usually this function is called automatically while locking a data. ')
      }

      private$milestone_time[milestone_name]
    },

    #' @description
    #' return current sample ratio of the trial. The ratio can probably change
    #' during the trial (e.g., arm is removed or added)
    #' @param arm_names character vector of arms.
    get_sample_ratio = function(arm_names = NULL){
      if(is.null(arm_names)){
        arm_names <- names(private$sample_ratio)
      }
      stopifnot(all(arm_names %in% names(private$sample_ratio)))
      private$sample_ratio[arm_names]
    },

    #' @description
    #' return arms' name of trial
    get_arms_name = function(){
      lapply(private$arms, function(arm){private_of(arm)$get_name()}) %>% unlist() %>% unname()
    },

    #' @description
    #' carry out closed test based on Dunnett method under group sequential
    #' design.
    #' @param formula An object of class \code{formula} that can be used with
    #' \code{survival::coxph}. Must consist \code{arm} and endpoint in \code{data}.
    #' No covariate is allowed. Stratification variables are supported and can be
    #' added using \code{strata(...)}.
    #' @param placebo character. Name of placebo arm.
    #' @param treatments character vector. Name of treatment arms to be used in
    #' comparison.
    #' @param milestones character vector. Names of triggered milestones at which either
    #' adaptation is applied or statistical testing for endpoint is performed.
    #' Milestones in \code{milestones} does not need to be sorted by their triggering time.
    #' @param alternative a character string specifying the alternative hypothesis,
    #' must be one of \code{"greater"} or \code{"less"}. No default value.
    #' \code{"greater"} means superiority of treatment over placebo is established
    #' by an hazard ratio greater than 1 when a log-rank test is used.
    #' @param planned_info a data frame of planned number of events of
    #' time-to-event endpoint in each stage and each arm. Milestone names, i.e.,
    #' \code{milestones} are row names of \code{planned_info}, and arm names, i.e.,
    #' \code{c(placebo, treatments)} are column names.
    #' Note that it is not the accumulative but stage-wise event numbers.
    #' It is usually not easy to determine these numbers in practice, simulation
    #' may be used to get estimates.
    #' Note: \code{planned_info} can also be a character
    #' \code{"default"} so that \code{planned_info} are set to be number
    #' of newly randomized patients in the control arm in each of the stages.
    #' This assumes that
    #' event rate do not change over time and/or sample ratio between placebo
    #' and a treatment arm does not change as well, which may not be true.
    #' It is for the purpose of debugging or rapid implementation
    #' only. Using simulation to pick \code{planned_info} is recommended in
    #' formal simulation study. Another issue with \code{planned_info} set to
    #' be \code{"default"} is that it is possible patient recruitment is done
    #' before a specific stage, as a result, \code{planned_info} is zero which
    #' can crash the program.
    #' @param ... subset condition that is compatible with \code{dplyr::filter}.
    #' \code{survdiff} will be fitted on this subset only to compute one-sided
    #' logrank statistics. It could be useful when comparison is made on a
    #' subset of treatment arms. By default it is not specified,
    #' all data (placebo plus one treatment arm at a time) in the locked data
    #' are used to fit the model.
    #'
    #' @details
    #' This function computes stage-wise p-values for each of the intersection
    #' hypotheses based on Dunnett test. If only one treatment arm is present,
    #' it is equivalent to compute the stage-wise p-values of elemental
    #' hypotheses. This function also computes inverse normal combination
    #' test statistics at each of the stages.
    #' The choice of \code{planned_info} can affect the calculation of
    #' stage-wise p-values. Specifically, it is used to compute
    #' the columns \code{observed_info} and \code{p_inverse_normal} in returned
    #' data frame, which will be used in \code{Trial$closedTest()}.
    #' The choice of \code{planned_info} can affect the result of
    #' \code{Trial$closedTest()} so user should chose it with caution.
    #'
    #' Note that in \code{Trial$closedTest()},
    #' \code{observed_info}, which is derived from \code{planned_info}, will
    #' lead to the same closed testing results up to a constant. This is because
    #' the closed test uses information fraction
    #' \code{observed_info/sum(observed_info)}. As a result, setting
    #' \code{planned_info} to, e.g., \code{10 * planned_info} should give same
    #' closed test results.
    #'
    #' Based on numerical study, setting \code{planned_info = "default"} leads
    #' to a much higher power (roughly 10\%) than setting \code{planned_info} to
    #' median of event numbers at stages, which can be determined by simulation.
    #' I am not sure if regulator would support such practice. For example,
    #' if a milestone (e.g., interim analysis) is triggered at a pre-specified
    #' calendar time, the number of randomized patients is random and is unknown
    #' when planning the trial. If I understand it correctly, regulator may want
    #' the information fraction in closed test (combined with Dunnett test) to
    #' be pre-fixed. In addition, this choice for \code{planned_info} assumes
    #' that the event rates does not change over time which is obviously not
    #' true. It is recommended to always use pre-fixed \code{planned_info} for
    #' restrict control of family-wise error rate. It should be pointed out
    #' that the choice of pre-fixed \code{planned_info} can affect statistical
    #' power significantly so fine-tuning may be required.
    #'
    #' @return a list with element names like \code{arm_name},
    #' \code{arm1_name|arm2_name}, \code{arm1_name|arm2_name|arm3_name}, etc.,
    #' i.e., all possible combination of treatment arms in comparison. Each
    #' element is a data frame, with its column names self-explained. Specifically,
    #' the columns \code{p_inverse_normal}, \code{observed_info},
    #' \code{is_final} can be used with \code{GroupSequentialTest} to perform
    #' significance test.
    #'
    #' @examples
    #' \dontrun{
    #' trial$dunnettTest(Surv(pfs, pfs_event) ~ arm, 'pbo', c('high dose', 'low dose'),
    #'                   listener$get_milestone_names(), 'default')
    #' }
    #'
    dunnettTest = function(formula, placebo, treatments, milestones, alternative,
                           planned_info, ...){

      alternative <- match.arg(alternative, choices = c('greater', 'less'))

      if(!identical(planned_info, 'default')){
        if(!('data.frame' %in% class(planned_info))){
          stop('planned_info should be a data frame of planned information at each of the stages. ')
        }
        if(nrow(planned_info) != length(milestones)){
          stop('milestones and planned_info should be of same length. ')
        }

        if(ncol(planned_info) != length(treatments) + 1){
          stop('length(planned_info) should be equal to length(treatments) + 1, i.e., <',
               length(treatments) + 1, '>. ')
        }

        if(!setequal(names(planned_info), c(placebo, treatments))){
          stop('planned_info should use placebo and treatments\' names, <',
               paste0(c(placebo, treatments), collapse = ', '),
               '>, for its column names. <',
               paste0(setdiff(names(planned_info), c(placebo, treatments)), collapse = ', '),
               '> are not accepted. ')
        }

        planned_info <- planned_info[, c(placebo, treatments), drop = FALSE]

        if(!setequal(rownames(planned_info), milestones)){
          stop('planned_info should use milestone names for its row names. ')
        }

        planned_info <- planned_info[milestones, , drop = FALSE]
      }

      ## by doing this, milestones in function argument can be in arbitrary order

      if(!all(milestones %in% names(private$milestone_time))){
        stop('Milestone(s) <', paste0(setdiff(milestones, names(private$milestone_time)), collapse = ', '),
             '> haven\'t been triggered yet, so are unable to be used as "milestones" in dunnettTest(). ')
      }

      milestone_time <- sort(self$get_milestone_time(milestones))
      milestones <- names(milestone_time)

      ii <- list() ## calculate independent increments for each of treatment arms
      for(i in seq_along(treatments)){
        trt_str <- treatments[i]

        if(identical(planned_info, 'default')){
          planned_info_ <- 'oracle'
        }else{
          ## this is a vector named by milestone names
          planned_info_ <- planned_info[milestones, , drop = FALSE] %>%
            select(c(placebo, trt_str)) %>%
            rowSums()
        }

        ii[[trt_str]] <-
          private$independentIncrement(formula, placebo, milestones, alternative,
                                    ## it doesn't matter what is used for planned_info
                                    ## because we only use z_ii in returned object
                                    ## which is irrelevant to planned_info
                                    planned_info = planned_info_,
                                    arm %in% c(placebo, trt_str), ...)

      }


      all_trt <- names(ii)

      all_combn <-
        unlist(
          lapply(seq_along(all_trt),
                 function(k)
                   combn(all_trt, k, simplify = FALSE)
                 ),
          recursive = FALSE
        )

      createArmCombination <- function(comb){
        ## use sort() to allow user ignore order of treatments in argument
        paste0(sort(comb), collapse = '|')
      }

      stage_dunnett_pvalue <- list()
      inverse_normal_dunnett_pvalue <- list()
      for(comb in all_combn){
        inverse_normal_dunnett_pvalue[[createArmCombination(comb)]] <- NULL
        for(milestone_name in milestones){ ## milestones is already ordered by triggering time
          z_ii <- NULL
          ratio_trt <- NULL
          stage_n_pbo <- NULL
          available_trt <- NULL
          if(!identical(planned_info, 'default')){
            pinfo <- planned_info[milestone_name, placebo]
          }
          for(trt in comb){
            ii0 <- ii[[trt]] %>% dplyr::filter(milestone %in% milestone_name)

            if(!identical(planned_info, 'default')){
              pinfo <- pinfo + planned_info[milestone_name, trt]
            }

            ## we expect stage_n_pbo is a constant vector
            stage_n_pbo <- c(stage_n_pbo, ii0$stage_n_pbo)


            arm_removal_time <- private$get_arm_removal_time(arm = trt)
            milestone_triggering_time <- self$get_milestone_time(milestone_name = milestone_name)


            if(arm_removal_time >= milestone_triggering_time){
              z_ii <- c(z_ii, ii0$z_ii)
              ratio_trt <- c(ratio_trt,
                             sqrt(ii0$stage_n_trt / (ii0$stage_n_pbo + ii0$stage_n_trt)))

              available_trt <- c(available_trt, trt)
            }
          }

          name1 <- paste0(createArmCombination(comb), '@', milestone_name)
          if(length(available_trt) > 0){
            name2 <- paste0(paste0(sort(available_trt), collapse = '|'), '@', milestone_name)
            if(!is.null(stage_dunnett_pvalue[[name2]])){
              stage_dunnett_pvalue[[name1]] <- stage_dunnett_pvalue[[name2]]
            }else{
              if(alternative == 'greater'){
                lower <- rep(-Inf, length(available_trt))
                upper <- rep(max(z_ii), length(available_trt))
              }else{
                lower <- rep(min(z_ii), length(available_trt))
                upper <- rep(Inf, length(available_trt))
              }

              corr <- outer(ratio_trt, ratio_trt,
                            function(x, y) x * y)
              diag(corr) <- 1.

              if(length(available_trt) > 1){
                ## no matter what alternative is
                stage_dunnett_pvalue[[name1]] <-
                  1 - pmvnorm(lower = lower, upper = upper, sigma = corr)
              }else{
                if(alternative == 'greater'){
                  stage_dunnett_pvalue[[name1]] <- 1 - pnorm(upper)
                }else{
                  stage_dunnett_pvalue[[name1]] <- pnorm(lower)
                }
              }

              stage_dunnett_pvalue[[name2]] <- stage_dunnett_pvalue[[name1]]
            }

          }else{
            stage_dunnett_pvalue[[name1]] <- 1
          }

          if(identical(planned_info, 'default')){
            pinfo <- unique(stage_n_pbo)
            stopifnot(length(pinfo) == 1)
          }

          get_time_variable <- function(formula) {
            lhs <- formula[[2]]  # extract LHS of Surv(...)
            if(as.character(lhs[[1]]) != 'Surv'){
              stop('Left side is not a Surv() object')
            }

            time_var <- lhs[[2]] # the second element is column name of time (the first one is "Surv")
            as.character(time_var)
          }

          tmp <-
            data.frame(
              endpoint = get_time_variable(formula),
              milestone = milestone_name,
              milestone_time = unname(milestone_time[milestone_name]),
              p_logrank = ii0$p_logrank,
              stage_p = stage_dunnett_pvalue[[name1]],
              stage_planned_info = pinfo)

          inverse_normal_dunnett_pvalue[[createArmCombination(comb)]] <-
            rbind(inverse_normal_dunnett_pvalue[[createArmCombination(comb)]], tmp)
          rm(tmp)

          tmp_ <- inverse_normal_dunnett_pvalue[[createArmCombination(comb)]]
          if(any(tmp_$stage_planned_info == 0)){
            idx_ <- which(tmp_$stage_planned_info == 0)[1]
            if(idx_ == 1){
              stop('Using planned_info = "default" in dunnettTest() causes issues under your simulation settings. \n',
                   'It specified weights of closed test based on number of newly randomized patients between milestones. \n',
                   'In your case, no patient is recruited before milestone <', tmp_$milestone[idx_], '>. \n',
                   'Contact the package author if you do not know how to specify <planned_info> after reading manual of Trials$dunnettTest. \n')
            }else{
              stop('Using planned_info = "default" in dunnettTest() causes issues under your simulation settings. \n',
                   'It specified weights of closed test based on number of newly randomized patients between milestones. \n',
                   'In your case, no patient is recruited between milestones <', tmp_$milestone[idx_ - 1],
                   '> and <', tmp_$milestone[idx_], '>. \n',
                   'Contact the package author if you do not know how to specify <planned_info> after reading manual of Trials$dunnettTest. \n')
            }
          }

        }

      }

      for(i in seq_along(inverse_normal_dunnett_pvalue)){
        tmp <- inverse_normal_dunnett_pvalue[[i]]
        tmp$wt <- sqrt(tmp$stage_planned_info)

        tmp$z_inverse_normal <- cumsum(tmp$wt * qnorm(1 - tmp$stage_p)) / sqrt(cumsum(tmp$wt^2))
        tmp$p_inverse_normal <- 1 - pnorm(tmp$z_inverse_normal)
        tmp$planned_info <- cumsum(tmp$stage_planned_info) ## used as observed_info in GroupSequentialTest
        ## the last entry in is_final should be set to TRUE when calling GroupSequentialTest
        ## However, we don't do this here because not all rows in inverse_normal_dunnett_pvalue
        ## will be used to test a specific endpoint (e.g., PFS may not be tested
        ## at all milestone time). Instead, set the last entry to TRUE before
        ## performing the significance test
        # tmp$is_final <- FALSE
        inverse_normal_dunnett_pvalue[[i]] <- tmp
        rm(tmp)
      }

      class(inverse_normal_dunnett_pvalue) <- c('dunnett', class(inverse_normal_dunnett_pvalue))
      inverse_normal_dunnett_pvalue

    },

    #' @description
    #' perform closed test based on Dunnett test
    #' @param dunnett_test object returned by \code{Trial$dunnettTest()}.
    #' @param treatments character vector. Name of treatment arms to be used in
    #' comparison.
    #' @param milestones character vector. Names of triggered milestones at which
    #' significance testing for endpoint is performed in closed test.
    #' Milestones in \code{milestones} does not need to be sorted by their triggering time.
    #' @param alpha numeric. Allocated alpha.
    #' @param alpha_spending alpha spending function. It can be \code{"asP"} or
    #' \code{"asOF"}. Note that theoretically it can be \code{"asUser"}, but
    #' it is not tested. It may be supported in the future.
    #'
    #' @return a data frame of columns \code{arm}, \code{decision}
    #' (final decision on a hypothesis at the end of trial, \code{"accept"} or \code{"reject"}),
    #' \code{milestone_at_reject}, and \code{reject_time}.
    #' If a hypothesis is accepted at then end of a trial,
    #' \code{milestone_at_reject} is \code{NA}, and \code{reject_time} is \code{Inf}.
    #'
    #' Note that if a hypothesis is tested at multiple milestones, the final
    #' \code{decision} will be \code{"accept"} if it is accepted at at least
    #' one milestone. The \code{decision} is \code{"reject"} only if the hypothesis
    #' is rejected at all milestones.
    #'
    #' @examples
    #' \dontrun{
    #' dt <- trial$dunnettTest(
    #'   Surv(pfs, pfs_event) ~ arm,
    #'   placebo = 'pbo',
    #'   treatments = c('high dose', 'low dose'),
    #'   milestones = c('dose selection', 'interim', 'final'),
    #'   data.frame(pbo = c(100, 160, 80),
    #'              low = c(100, 160, 80),
    #'              high = c(100, 160, 80),
    #'              row.names = c('dose selection', 'interim', 'final'))
    #'
    #' trial$closedTest(dt, treatments = c('high dose', 'low dose'),
    #'                  milestones = c('interim', 'final'),
    #'                  alpha = 0.025, alpha_spending = 'asOF')
    #' }
    #'
    closedTest = function(dunnett_test, treatments, milestones, alpha, alpha_spending = c('asP', 'asOF')){

      alpha_spending <- match.arg(alpha_spending)

      if(!('dunnett' %in% class(dunnett_test))){
        stop('dunnett_test must be of class "dunnett". ',
             'Make sure that it is returned by dunnettTest(). ')
      }

      all_combn <-
        unlist(
          lapply(seq_along(treatments),
                 function(k)
                   combn(treatments, k, simplify = FALSE)
          ),
          recursive = FALSE
        )

      for(i in seq_along(dunnett_test)){

        if(all(milestones %in% dunnett_test[[i]]$milestone)){
          dunnett_test[[i]] <- dunnett_test[[i]] %>%
            dplyr::filter(milestone %in% milestones) %>%
            arrange(milestone_time) %>%
            mutate(is_final = FALSE)

          dunnett_test[[i]]$is_final[nrow(dunnett_test[[i]])] <- TRUE
        }else{
          stop('Milestones <',
               paste0(setdiff(milestones, dunnett_test[[i]]$milestone), collapse = ', '),
               '> are not in dunnett_test. ')
        }
      }

      createArmCombination <- function(comb){
        ## use sort() to allow user ignore order of treatments in argument
        paste0(sort(comb), collapse = '|')
      }

      for(comb in all_combn){
        name1 <- createArmCombination(comb)
        if(!(name1 %in% names(dunnett_test))){
          stop('Combination <', name1, '> is not found in dunnett_test. ',
               'Make sure that <', paste0(treatments, collapse = ', '),
               '> are all used with dunnettTest() when computing dunnett_test. ')
        }
      }

      gst <- list()
      gst_res <- list()
      for(i in seq_along(dunnett_test)){
        comb <- names(dunnett_test)[i]
        gst[[comb]] <- GroupSequentialTest$new(
          name = comb,
          alpha = alpha, alpha_spending = alpha_spending,
          planned_max_info = max(dunnett_test[[comb]]$planned_info)
        )

        gst[[comb]]$test(observed_info = dunnett_test[[comb]]$planned_info,
                         is_final = dunnett_test[[comb]]$is_final,
                         p_values = dunnett_test[[comb]]$p_inverse_normal)

        gst_res[[comb]] <- gst[[comb]]$get_trajectory() %>%
          mutate(milestone = dunnett_test[[comb]]$milestone) %>%
          mutate(milestone_time = dunnett_test[[comb]]$milestone_time)
      }


      tmp0 <-
        data.frame(
          arm = NA,
          comb = NA,
          reject = FALSE,
          milestone_at_reject = NA,
          reject_time = Inf,
          stageLevels = NA_real_,
          obs_p_value = NA_real_
        )

      ret <- list()
      for(trt in treatments){

        ret[[trt]] <- NULL
        for(comb in names(gst_res)){
          if(!(trt %in% unlist(strsplit(comb, split = '\\|')))){
            next
          }

          tmp <- tmp0
          tmp$arm <- trt
          tmp$comb <- comb
          if('reject' %in% gst_res[[comb]]$decision){ ## trial reach the endpoint
            tmp$reject <- TRUE
            idx <- which(gst_res[[comb]]$decision %in% 'reject')[1]
            tmp$milestone_at_reject <- gst_res[[comb]]$milestone[idx]
            tmp$reject_time <- gst_res[[comb]]$milestone_time[idx]
            tmp$stageLevels <- gst_res[[comb]]$stageLevels[idx]
            tmp$obs_p_value <- gst_res[[comb]]$obs_p_value[idx]
          }

          ret[[trt]] <- rbind(ret[[trt]], tmp)
          rm(tmp)
        }

      }


      ret_ <- NULL
      for(trt in names(ret)){
        if(all(ret[[trt]]$reject)){
          idx <- which.max(ret[[trt]]$reject_time)[1]
          ret_ <- rbind(ret_,
                        data.frame(
                          arm = trt,
                          decision = 'reject',
                          milestone_at_reject = ret[[trt]]$milestone_at_reject[idx],
                          reject_time = ret[[trt]]$reject_time[idx]))
        }else{
          ret_ <- rbind(ret_,
                        data.frame(
                          arm = trt,
                          decision = 'accept',
                          milestone_at_reject = NA,
                          reject_time = Inf))
        }
      }
      ret_
    },

    #' @description
    #' compute conditional power at a triggered interim milestone for each
    #' treatment-vs-placebo comparison of a time-to-event endpoint, under a
    #' group sequential design with one interim and one final analysis.
    #' Locked data of the milestone is pulled automatically;
    #' \code{fitLogrank()} is called internally to obtain, for every
    #' treatment arm vs \code{placebo}, the observed z statistic and the
    #' observed number of events \code{d} on the two arms of that
    #' comparison (after applying subset conditions in \code{...}, if
    #' any). Conditional power is then
    #' \deqn{CP = \Phi\left(\frac{\Phi^{-1}(\alpha) - \sqrt{d/D}\,z -
    #' \theta\sqrt{\omega D}\,(1 - d/D)}{\sqrt{1 - d/D}}\right)}
    #' under \code{alternative = 'less'} (mirrored for \code{'greater'}),
    #' where \eqn{\theta} is the log hazard ratio at which conditional
    #' power is evaluated and \eqn{\omega = r/(1+r)^2} with \eqn{r} the
    #' allocation ratio of the pair recorded when the milestone's data was
    #' locked. Like \eqn{z} and \eqn{d}, \eqn{r} is an interim quantity:
    #' the result depends on the requested milestone only, not on
    #' adaptations applied after it.
    #'
    #' The calculation assumes the trial continues as designed: the
    #' allocation ratio of the compared arms is constant from the start of
    #' enrollment through the final analysis, and the final analysis tests
    #' the planned statistic at the planned boundary. A data-dependent
    #' design change (e.g., updating the sample ratio based on interim
    #' results) alters both the final test statistic and its boundary;
    #' such adaptations require a combination-test analysis instead (see
    #' \code{$dunnettTest()} and \code{$closedTest()}). It is users'
    #' responsibility to call this function only when the calculation is
    #' legitimate -- in particular, the allocation ratio of the compared
    #' arms has not been updated before the milestone, the compared arms
    #' are enrolled concurrently with placebo, and subset conditions in
    #' \code{...} are independent of randomization --
    #' \code{TrialSimulator} has no way to track this.
    #'
    #' Conditional power can be requested for an arm that has been removed
    #' from the trial: its z and \code{d} are well-defined historical
    #' quantities, although no further event will accrue on it. With a
    #' numeric \code{effect}, however, an error is raised for an arm
    #' removed before the milestone, as no allocation ratio of the pair is
    #' recorded at the milestone.
    #' @param milestone character. Name of a triggered milestone at which
    #' the interim results are observed.
    #' @param formula an object of class \code{formula} as in
    #' \code{fitLogrank()}, e.g., \code{Surv(pfs, pfs_event) ~ arm}.
    #' Stratification via \code{strata(...)} is supported; no covariate is
    #' allowed.
    #' @param placebo character. Name of the placebo arm.
    #' @param alternative a character string specifying the alternative
    #' hypothesis, must be one of \code{"greater"} or \code{"less"}. No
    #' default value. \code{"greater"} means superiority of treatment over
    #' placebo is established by a hazard ratio greater than 1. See
    #' \code{fitLogrank()}.
    #' @param alpha numeric. The one-sided nominal significance level(s)
    #' corresponding to the planned final critical boundary, in (0, 1):
    #' under \code{alternative = 'less'} the final z statistic is compared
    #' with \code{qnorm(alpha)}. Under a group sequential design it is
    #' implied by the alpha spending function, e.g., \code{1 - pnorm(c)}
    #' for a final critical value \code{c} on the upper scale; in general
    #' it differs from both the total design alpha and the alpha spent,
    #' cumulatively or incrementally, at the final look. If a single
    #' treatment arm is compared with placebo, an unnamed scalar is
    #' accepted; otherwise \code{alpha} must be a named vector using
    #' treatment arm names, matching the names of \code{D}. Entries are
    #' matched to \code{D} by name, so the order of components does not
    #' matter.
    #' @param D numeric. Planned number of events at the final analysis for
    #' each comparison, counted on the two arms of that comparison (placebo
    #' plus one treatment arm). If a single treatment arm is compared with
    #' placebo, an unnamed scalar is accepted; otherwise \code{D} must be a
    #' named vector using treatment arm names. A subset of the treatment
    #' arms can be specified, in which case conditional power is computed
    #' for that subset of comparisons only. \code{D} and \code{alpha} must
    #' be of the same length and, when named, use the identical set of arm
    #' names. An error is raised if the observed number of events \code{d}
    #' of a comparison already reaches \code{D}.
    #' @param effect the treatment effect at which conditional power is
    #' evaluated. No default value. \code{'trend'} extrapolates the effect
    #' observed at the interim; \code{'null'} assumes no effect for the
    #' remaining events (conditional type I error); a single positive
    #' numeric value is interpreted as a hazard ratio (e.g.,
    #' \code{effect = 0.75}), which is converted internally using the
    #' allocation ratio of each pair recorded at the milestone.
    #' @param ... subset conditions compatible with \code{dplyr::filter},
    #' passed to \code{fitLogrank()}.
    #'
    #' @return a data frame with one row per treatment-vs-placebo
    #' comparison, with columns \code{arm}, \code{placebo}, \code{z},
    #' \code{d}, \code{D}, \code{info_fraction}, \code{alpha},
    #' \code{effect} and \code{cp}.
    #'
    #' @examples
    #' \donttest{
    #' ## a two-arm trial with a calendar-time interim
    #' pbo <- arm(name = 'pbo')
    #' pbo$add_endpoints(endpoint(name = 'pfs', type = 'tte',
    #'                            generator = rexp, rate = log(2) / 10))
    #' trt <- arm(name = 'trt')
    #' trt$add_endpoints(endpoint(name = 'pfs', type = 'tte',
    #'                            generator = rexp, rate = log(2) / 14))
    #'
    #' accrual <- data.frame(end_time = Inf, piecewise_rate = 30)
    #' tr <- trial(name = 'ex', n_patients = 400,
    #'             seed = 31416, enroller = StaggeredRecruiter,
    #'             accrual_rate = accrual, silent = TRUE)
    #' add_arms(tr, sample_ratio = c(1, 1), pbo, trt)
    #'
    #' lstn <- listener(silent = TRUE)
    #' lstn$add_milestones(
    #'   milestone(name = 'interim', when = calendarTime(time = 15)),
    #'   milestone(name = 'final', when = calendarTime(time = 40))
    #' )
    #' controller(tr, lstn)$run(n = 1, silent = TRUE, plot_event = FALSE)
    #'
    #' ## conditional power at the interim trend, with 300 events planned
    #' ## at the final analysis and a final boundary at nominal level 0.022
    #' tr$conditionalPower('interim', Surv(pfs, pfs_event) ~ arm,
    #'                     placebo = 'pbo', alternative = 'less',
    #'                     alpha = 0.022, D = 300, effect = 'trend')
    #'
    #' ## under an assumed hazard ratio instead of the interim trend
    #' tr$conditionalPower('interim', Surv(pfs, pfs_event) ~ arm,
    #'                     placebo = 'pbo', alternative = 'less',
    #'                     alpha = 0.022, D = 300, effect = 0.75)
    #' }
    conditionalPower = function(milestone, formula, placebo, alternative,
                                alpha, D, effect, ...){

      if(!is.character(milestone) || length(milestone) != 1){
        stop('milestone in conditionalPower() must be a single character, ',
             'the name of a triggered milestone. ')
      }

      alternative <- match.arg(alternative, choices = c('greater', 'less'))

      if(is.character(effect)){
        if(length(effect) != 1 || !(effect %in% c('trend', 'null'))){
          stop('effect in conditionalPower() must be "trend", "null", or a ',
               'single positive numeric value on the hazard ratio scale. ')
        }
      }else if(is.numeric(effect)){
        if(length(effect) != 1 || is.na(effect) ||
           !is.finite(effect) || effect <= 0){
          stop('A numeric effect in conditionalPower() is interpreted as a ',
               'hazard ratio, thus must be a single positive finite value. ')
        }
      }else{
        stop('effect in conditionalPower() must be "trend", "null", or a ',
             'single positive numeric value on the hazard ratio scale. ')
      }

      locked_data <- self$get_locked_data(milestone)

      ## fitLogrank() owns validation of formula and placebo, the subset
      ## conditions in ..., and the model fitting; any error is re-signaled
      ## with conditional power context. The most common failure is a
      ## comparison without informative risk-set variation at the milestone,
      ## which fitLogrank() reports as a zero-variance warning; conditional
      ## power is undefined then, so that warning is escalated to an error.
      fit <- tryCatch(
        withCallingHandlers(
          fitLogrank(formula, placebo, locked_data, alternative, ...,
                     tidy = FALSE),
          warning = function(w){
            if(grepl('variance is zero', conditionMessage(w), fixed = TRUE)){
              stop(conditionMessage(w), call. = FALSE)
            }
          }
        ),
        error = function(e){
          stop('Unable to fit logrank models on the data locked at ',
               'milestone <', milestone, '> when computing conditional ',
               'power. A common cause is that the milestone has no ',
               'informative event comparison (is it triggered too early?). ',
               'The actual error is:\n', conditionMessage(e),
               call. = FALSE)
        }
      )

      available_arms <- fit$arm

      if(!is.numeric(D) || length(D) == 0 || any(is.na(D)) ||
         any(!is.finite(D)) ||
         !all(is.wholenumber(D)) || any(D <= 0)){
        stop('D in conditionalPower() must be positive whole number(s): ',
             'the planned number of events at the final analysis, counted ',
             'on the two arms of each comparison. ')
      }

      if(!is.numeric(alpha) || length(alpha) == 0 || any(is.na(alpha)) ||
         any(alpha <= 0) || any(alpha >= 1)){
        stop('alpha in conditionalPower() must be one-sided nominal ',
             'level(s) in (0, 1) corresponding to the planned final ',
             'critical boundary. ')
      }

      if(length(D) != length(alpha)){
        stop('D and alpha in conditionalPower() must be of the same ',
             'length. You specified <', length(D), '> value(s) in D but <',
             length(alpha), '> in alpha. ')
      }

      is_fully_named <- function(x){
        !is.null(names(x)) && !any(is.na(names(x))) && all(names(x) != '')
      }

      if(!is_fully_named(D) && !is_fully_named(alpha)){
        if(length(D) > 1){
          stop('Unnamed D and alpha in conditionalPower() are only ',
               'accepted when a single treatment arm is compared with ',
               'placebo. Name their entries by treatment arms <',
               paste0(available_arms, collapse = ', '), '>. ')
        }
        if(length(available_arms) > 1){
          stop('Treatment arms <',
               paste0(available_arms, collapse = ', '),
               '> are compared with placebo <', placebo, '> at milestone <',
               milestone, '>, but D and alpha in conditionalPower() are ',
               'unnamed scalars. Name their entries by treatment arms to ',
               'specify the comparison(s). ')
        }
        names(D) <- available_arms
        names(alpha) <- available_arms
      }else{
        if(!is_fully_named(D) || !is_fully_named(alpha)){
          stop('D and alpha in conditionalPower() must be both named by ',
               'treatment arms, or both unnamed scalars when a single ',
               'treatment arm is compared with placebo. ')
        }
        if(any(duplicated(names(D))) || any(duplicated(names(alpha)))){
          stop('Duplicated arm names are not allowed in D or alpha in ',
               'conditionalPower(). ')
        }
        if(!setequal(names(D), names(alpha))){
          stop('D and alpha in conditionalPower() must be named by the ',
               'same set of treatment arms. In D: <',
               paste0(sort(names(D)), collapse = ', '), '>; in alpha: <',
               paste0(sort(names(alpha)), collapse = ', '), '>. ')
        }
        unknown_arms <- setdiff(names(D), available_arms)
        if(length(unknown_arms) > 0){
          stop('Arm(s) <', paste0(unknown_arms, collapse = ', '),
               '> in D and alpha of conditionalPower() are not among the ',
               'treatment arms available for comparison at milestone <',
               milestone, '>: <',
               paste0(available_arms, collapse = ', '), '>. ')
        }
        ## order-free: entries of alpha are matched to D by arm name,
        ## never positionally
        alpha <- alpha[names(D)]
      }

      selected_arms <- names(D)
      idx <- match(selected_arms, fit$arm)
      z <- fit$z[idx]
      d <- fit$info[idx]

      exhausted <- d >= D
      if(any(exhausted)){
        stop('Cannot compute conditional power at milestone <', milestone,
             '> vs placebo <', placebo, '>: ',
             paste0('arm <', selected_arms[exhausted],
                    '> observed events d = <', d[exhausted],
                    '> >= planned final events D = <', D[exhausted], '>',
                    collapse = '; '),
             '. Check D, or whether this milestone is triggered too late. ')
      }

      ## omega = r / (1 + r)^2 converts a hazard ratio into the drift of
      ## the z statistic; it is needed only when effect is numeric. r comes
      ## from the sample ratio recorded when the milestone's data was
      ## locked, so the result depends on the milestone only. An arm
      ## removed before the milestone has no recorded ratio there.
      omega <- rep(NA_real_, length(selected_arms))
      if(is.numeric(effect)){
        ratio_here <- private$get_sample_ratio_at_milestone(milestone)
        missing_arms <- setdiff(c(placebo, selected_arms),
                                names(ratio_here))
        if(length(missing_arms) > 0){
          stop('Arm(s) <', paste0(missing_arms, collapse = ', '),
               '> are not in the sample ratio recorded at milestone <',
               milestone, '> (e.g., removed from the trial before it). ',
               'Conditional power at a user-specified hazard ratio ',
               'requires the allocation ratio of the compared arms at ',
               'the milestone. Use effect = "trend" or "null", or a ',
               'milestone at which the arm(s) were still in the trial. ')
        }
        r <- unname(ratio_here[selected_arms]) / ratio_here[[placebo]]
        omega <- r / (1 + r)^2
      }

      cp <- .conditional_power(z = z, d = d, D = unname(D),
                               alpha = unname(alpha), effect = effect,
                               omega = omega, alternative = alternative)

      ret <- data.frame(
        arm = selected_arms,
        placebo = placebo,
        z = z,
        d = d,
        D = unname(D),
        info_fraction = d / unname(D),
        alpha = unname(alpha),
        effect = effect,
        cp = cp,
        stringsAsFactors = FALSE
      )
      rownames(ret) <- NULL
      ret

    },

    #' @description
    #' re-estimate the number of events at the final analysis for each
    #' treatment-vs-placebo comparison of a time-to-event endpoint: the
    #' smallest whole number of events \code{D}, strictly greater than the
    #' event number observed at the interim, at which the conditional power
    #' computed by \code{$conditionalPower()} reaches a target, under a group
    #' sequential design with one interim and one final analysis. Locked
    #' data of the milestone is pulled automatically; \code{fitLogrank()}
    #' is called internally to obtain, for every treatment arm vs
    #' \code{placebo}, the observed z statistic and the observed number of
    #' events \code{d} on the two arms of that comparison (after applying
    #' subset conditions in \code{...}, if any).
    #'
    #' @details
    #' The method returns the smallest whole number \code{D > d} satisfying
    #' \deqn{CP(D) \ge \gamma,}
    #' where \eqn{\gamma} is \code{target_cp} and \eqn{CP(D)} is the
    #' conditional power of \code{$conditionalPower()} at the same
    #' \code{milestone}, \code{alpha} and \code{effect}. The strict inequality
    #' requires a genuine future final analysis. It also applies when the
    #' interim z statistic already reaches the final boundary, because future
    #' observations can dilute the interim result and reduce conditional
    #' power below \code{target_cp}.
    #'
    #' Conditional power need not be monotone in \code{D}, particularly when
    #' a numeric effect differs from the interim trend. The method finds the
    #' stationary points of conditional power by solving a cubic equation,
    #' partitions the integer search range into monotone intervals, and
    #' searches them from left to right. Integer bisection within the first
    #' interval that reaches \code{target_cp} therefore returns the earliest
    #' crossing required by the rule above, even if conditional power later
    #' falls below the target and recovers.
    #'
    #' \code{D_cap} bounds the search by the largest event number considered
    #' practical. The complete integer range through the cap is searched:
    #' \itemize{
    #' \item if a finite solution exists in the requested range, the smallest
    #' such \code{D} is returned with its conditional power and
    #' \code{target_reached = TRUE};
    #' \item if no finite solution exists in the requested range,
    #' \code{D} and \code{achieved_cp} are \code{NA}, while
    #' \code{target_reached = FALSE}. \code{D_cap} continues to report the
    #' requested search cap.
    #' }
    #'
    #' \code{effect = 'null'} is not supported; use
    #' \code{$conditionalPower()} to compute the conditional type I error
    #' at a given \code{D} instead.
    #'
    #' Like \code{$conditionalPower()}, the calculation assumes the trial
    #' continues as designed: constant allocation ratio of the compared
    #' arms, planned final statistic, and the planned final boundary held
    #' fixed at nominal level \code{alpha} while \code{D} varies.
    #' Increasing the event number based on a promising interim while
    #' keeping the boundary unchanged is the practice studied in the
    #' sample size re-estimation literature; whether it is legitimate for
    #' the design at hand is users' responsibility, as
    #' \code{TrialSimulator} has no way to track this.
    #' @param milestone character. Name of a triggered milestone at which
    #' the interim results are observed.
    #' @param formula an object of class \code{formula} as in
    #' \code{fitLogrank()}, e.g., \code{Surv(pfs, pfs_event) ~ arm}.
    #' Stratification via \code{strata(...)} is supported; no covariate is
    #' allowed.
    #' @param placebo character. Name of the placebo arm.
    #' @param alternative a character string specifying the alternative
    #' hypothesis, must be one of \code{"greater"} or \code{"less"}. No
    #' default value. \code{"greater"} means superiority of treatment over
    #' placebo is established by a hazard ratio greater than 1. See
    #' \code{fitLogrank()}.
    #' @param alpha numeric. The one-sided nominal significance level(s)
    #' corresponding to the planned final critical boundary, in (0, 1).
    #' See \code{$conditionalPower()}. If a single treatment arm is
    #' compared with placebo, an unnamed scalar is accepted; otherwise
    #' \code{alpha} must be a named vector using treatment arm names,
    #' matching the names of \code{target_cp}. A subset of the treatment
    #' arms can be specified, in which case the event number is
    #' re-estimated for that subset of comparisons only.
    #' @param target_cp numeric. Target conditional power(s) in (0, 1).
    #' \code{alpha} and \code{target_cp} must be of the same length and,
    #' when named, use the identical set of arm names. Entries are matched
    #' to \code{alpha} by name, so the order of components does not
    #' matter.
    #' @param effect the treatment effect at which conditional power is
    #' evaluated. No default value. \code{'trend'} extrapolates the effect
    #' observed at the interim; a single positive numeric value is
    #' interpreted as a hazard ratio (e.g., \code{effect = 0.75}), which
    #' is converted internally using the allocation ratio of each pair
    #' recorded at the milestone. \code{'null'} is not supported (see
    #' Details).
    #' @param ... subset conditions compatible with \code{dplyr::filter},
    #' passed to \code{fitLogrank()}.
    #' @param D_cap \code{NULL} or numeric. Practical upper bound(s) of the
    #' re-estimated event number, counted on the two arms of each comparison.
    #' Whole number(s) greater than the observed \code{d}, or \code{Inf} for
    #' an unbounded search. The default \code{NULL} is converted internally to
    #' scalar \code{Inf} for one comparison or a named vector of \code{Inf}
    #' for multiple comparisons. An explicit scalar \code{Inf} applies to all
    #' comparisons; a finite unnamed scalar is accepted when a single
    #' treatment arm is compared with placebo; otherwise \code{D_cap} must
    #' be a named vector over the same treatment arms as \code{alpha} and
    #' \code{target_cp}, in which individual entries may be \code{Inf}.
    #' Placed after \code{...}, so it must always be passed by name.
    #'
    #' @return a data frame with one row per treatment-vs-placebo
    #' comparison, with columns \code{arm}, \code{placebo}, \code{z},
    #' \code{d}, \code{D}, \code{D_cap}, \code{alpha}, \code{effect},
    #' \code{target_cp}, \code{achieved_cp} and \code{target_reached}.
    #' \code{D} is the smallest solution found in the requested range and
    #' \code{achieved_cp} is the conditional power at that \code{D}. Both are
    #' \code{NA} when no solution is found. \code{target_cp} always records
    #' the requested target, \code{D_cap} always records the requested search
    #' cap (with the default \code{NULL} represented as \code{Inf}), and
    #' \code{target_reached} indicates whether a solution was found.
    #'
    #' @examples
    #' \donttest{
    #' ## a two-arm trial with a calendar-time interim
    #' pbo <- arm(name = 'pbo')
    #' pbo$add_endpoints(endpoint(name = 'pfs', type = 'tte',
    #'                            generator = rexp, rate = log(2) / 10))
    #' trt <- arm(name = 'trt')
    #' trt$add_endpoints(endpoint(name = 'pfs', type = 'tte',
    #'                            generator = rexp, rate = log(2) / 14))
    #'
    #' accrual <- data.frame(end_time = Inf, piecewise_rate = 30)
    #' tr <- trial(name = 'ex', n_patients = 400,
    #'             seed = 31416, enroller = StaggeredRecruiter,
    #'             accrual_rate = accrual, silent = TRUE)
    #' add_arms(tr, sample_ratio = c(1, 1), pbo, trt)
    #'
    #' lstn <- listener(silent = TRUE)
    #' lstn$add_milestones(
    #'   milestone(name = 'interim', when = calendarTime(time = 15)),
    #'   milestone(name = 'final', when = calendarTime(time = 40))
    #' )
    #' controller(tr, lstn)$run(n = 1, silent = TRUE, plot_event = FALSE)
    #'
    #' ## smallest number of final events reaching conditional power 0.9
    #' ## under an assumed hazard ratio
    #' tr$eventNumberReestimationFromConditionalPower(
    #'   'interim', Surv(pfs, pfs_event) ~ arm,
    #'   placebo = 'pbo', alternative = 'less',
    #'   alpha = 0.022, target_cp = 0.9, effect = 0.75)
    #'
    #' ## with a practical cap: when no event number through the cap reaches
    #' ## the target, D and achieved_cp are NA and target_reached is FALSE
    #' tr$eventNumberReestimationFromConditionalPower(
    #'   'interim', Surv(pfs, pfs_event) ~ arm,
    #'   placebo = 'pbo', alternative = 'less',
    #'   alpha = 0.022, target_cp = 0.9, effect = 'trend', D_cap = 500)
    #' }
    eventNumberReestimationFromConditionalPower = function(milestone,
                                                           formula, placebo,
                                                           alternative,
                                                           alpha, target_cp,
                                                           effect, ...,
                                                           D_cap = NULL){

      if(!is.character(milestone) || length(milestone) != 1){
        stop('milestone in eventNumberReestimationFromConditionalPower() ',
             'must be a single character, the name of a triggered ',
             'milestone. ')
      }

      alternative <- match.arg(alternative, choices = c('greater', 'less'))

      if(identical(effect, 'null')){
        stop('effect = "null" is not supported in ',
             'eventNumberReestimationFromConditionalPower(). Use ',
             'conditionalPower() to compute the conditional type I error ',
             'at a given D instead. ')
      }
      if(is.character(effect)){
        if(length(effect) != 1 || effect != 'trend'){
          stop('effect in eventNumberReestimationFromConditionalPower() ',
               'must be "trend" or a single positive numeric value on ',
               'the hazard ratio scale. ')
        }
      }else if(is.numeric(effect)){
        if(length(effect) != 1 || is.na(effect) ||
           !is.finite(effect) || effect <= 0){
          stop('A numeric effect in ',
               'eventNumberReestimationFromConditionalPower() is ',
               'interpreted as a hazard ratio, thus must be a single ',
               'positive finite value. ')
        }
      }else{
        stop('effect in eventNumberReestimationFromConditionalPower() ',
             'must be "trend" or a single positive numeric value on the ',
             'hazard ratio scale. ')
      }

      locked_data <- self$get_locked_data(milestone)

      ## fitLogrank() owns validation of formula and placebo, the subset
      ## conditions in ..., and the model fitting; any error is re-signaled
      ## with re-estimation context. The most common failure is a
      ## comparison without informative risk-set variation at the milestone,
      ## which fitLogrank() reports as a zero-variance warning; re-estimation
      ## is undefined then, so that warning is escalated to an error.
      fit <- tryCatch(
        withCallingHandlers(
          fitLogrank(formula, placebo, locked_data, alternative, ...,
                     tidy = FALSE),
          warning = function(w){
            if(grepl('variance is zero', conditionMessage(w), fixed = TRUE)){
              stop(conditionMessage(w), call. = FALSE)
            }
          }
        ),
        error = function(e){
          stop('Unable to fit logrank models on the data locked at ',
               'milestone <', milestone, '> when re-estimating the event ',
               'number. A common cause is that the milestone has no ',
               'informative event comparison (is it triggered too early?). ',
               'The actual error is:\n', conditionMessage(e),
               call. = FALSE)
        }
      )

      available_arms <- fit$arm

      if(!is.numeric(alpha) || length(alpha) == 0 || any(is.na(alpha)) ||
         any(alpha <= 0) || any(alpha >= 1)){
        stop('alpha in eventNumberReestimationFromConditionalPower() must ',
             'be one-sided nominal level(s) in (0, 1) corresponding to ',
             'the planned final critical boundary. ')
      }

      if(!is.numeric(target_cp) || length(target_cp) == 0 ||
         any(is.na(target_cp)) ||
         any(target_cp <= 0) || any(target_cp >= 1)){
        stop('target_cp in eventNumberReestimationFromConditionalPower() ',
             'must be target conditional power(s) in (0, 1). ')
      }

      if(length(alpha) != length(target_cp)){
        stop('alpha and target_cp in ',
             'eventNumberReestimationFromConditionalPower() must be of ',
             'the same length. You specified <', length(alpha),
             '> value(s) in alpha but <', length(target_cp),
             '> in target_cp. ')
      }

      is_fully_named <- function(x){
        !is.null(names(x)) && !any(is.na(names(x))) && all(names(x) != '')
      }

      if(!is_fully_named(alpha) && !is_fully_named(target_cp)){
        if(length(alpha) > 1){
          stop('Unnamed alpha and target_cp in ',
               'eventNumberReestimationFromConditionalPower() are only ',
               'accepted when a single treatment arm is compared with ',
               'placebo. Name their entries by treatment arms <',
               paste0(available_arms, collapse = ', '), '>. ')
        }
        if(length(available_arms) > 1){
          stop('Treatment arms <',
               paste0(available_arms, collapse = ', '),
               '> are compared with placebo <', placebo,
               '> at milestone <', milestone,
               '>, but alpha and target_cp in ',
               'eventNumberReestimationFromConditionalPower() are ',
               'unnamed scalars. Name their entries by treatment arms ',
               'to specify the comparison(s). ')
        }
        names(alpha) <- available_arms
        names(target_cp) <- available_arms
      }else{
        if(!is_fully_named(alpha) || !is_fully_named(target_cp)){
          stop('alpha and target_cp in ',
               'eventNumberReestimationFromConditionalPower() must be ',
               'both named by treatment arms, or both unnamed scalars ',
               'when a single treatment arm is compared with placebo. ')
        }
        if(any(duplicated(names(alpha))) ||
           any(duplicated(names(target_cp)))){
          stop('Duplicated arm names are not allowed in alpha or ',
               'target_cp in ',
               'eventNumberReestimationFromConditionalPower(). ')
        }
        if(!setequal(names(alpha), names(target_cp))){
          stop('alpha and target_cp in ',
               'eventNumberReestimationFromConditionalPower() must be ',
               'named by the same set of treatment arms. In alpha: <',
               paste0(sort(names(alpha)), collapse = ', '),
               '>; in target_cp: <',
               paste0(sort(names(target_cp)), collapse = ', '), '>. ')
        }
        unknown_arms <- setdiff(names(alpha), available_arms)
        if(length(unknown_arms) > 0){
          stop('Arm(s) <', paste0(unknown_arms, collapse = ', '),
               '> in alpha and target_cp of ',
               'eventNumberReestimationFromConditionalPower() are not ',
               'among the treatment arms available for comparison at ',
               'milestone <', milestone, '>: <',
               paste0(available_arms, collapse = ', '), '>. ')
        }
        ## order-free: entries of target_cp are matched to alpha by arm
        ## name, never positionally
        target_cp <- target_cp[names(alpha)]
      }

      selected_arms <- names(alpha)

      if(is.null(D_cap)){
        D_cap <- if(length(selected_arms) == 1){
          Inf
        }else{
          setNames(rep(Inf, length(selected_arms)), selected_arms)
        }
      }

      if(!is.numeric(D_cap) || length(D_cap) == 0 || any(is.na(D_cap)) ||
         any(D_cap <= 0) ||
         !all(is.infinite(D_cap) | is.wholenumber(D_cap))){
        stop('D_cap in eventNumberReestimationFromConditionalPower() ',
             'must be positive whole number(s) or Inf: an upper bound of ',
             'the re-estimated event number of each comparison, counted ',
             'on its two arms. ')
      }

      if(length(D_cap) == 1 && !is_fully_named(D_cap) &&
         is.infinite(D_cap)){
        ## no cap on any comparison
        D_cap <- rep(Inf, length(selected_arms))
        names(D_cap) <- selected_arms
      }else if(!is_fully_named(D_cap)){
        if(length(D_cap) > 1 || length(selected_arms) > 1){
          stop('An unnamed D_cap in ',
               'eventNumberReestimationFromConditionalPower() is only ',
               'accepted as a scalar Inf, or as a finite scalar when a ',
               'single treatment arm is compared with placebo. Name its ',
               'entries by treatment arms <',
               paste0(selected_arms, collapse = ', '), '>. ')
        }
        names(D_cap) <- selected_arms
      }else{
        if(any(duplicated(names(D_cap)))){
          stop('Duplicated arm names are not allowed in D_cap in ',
               'eventNumberReestimationFromConditionalPower(). ')
        }
        if(!setequal(names(D_cap), selected_arms)){
          stop('D_cap in eventNumberReestimationFromConditionalPower() ',
               'must be named by the same set of treatment arms as alpha ',
               'and target_cp: <',
               paste0(sort(selected_arms), collapse = ', '),
               '>. Entries may be Inf for comparisons without a cap. ')
        }
        D_cap <- D_cap[selected_arms]
      }

      idx <- match(selected_arms, fit$arm)
      z <- fit$z[idx]
      d <- fit$info[idx]

      exhausted <- d >= D_cap
      if(any(exhausted)){
        stop('Cannot re-estimate the event number at milestone <',
             milestone, '> vs placebo <', placebo, '>: ',
             paste0('arm <', selected_arms[exhausted],
                    '> observed events d = <', d[exhausted],
                    '> >= D_cap = <', unname(D_cap)[exhausted], '>',
                    collapse = '; '),
             '. Check D_cap, or whether this milestone is triggered too ',
             'late. ')
      }

      ## omega = r / (1 + r)^2 converts a hazard ratio into the drift of
      ## the z statistic; it is needed only when effect is numeric. r
      ## comes from the sample ratio recorded when the milestone's data
      ## was locked, so the result depends on the milestone only. An arm
      ## removed before the milestone has no recorded ratio there.
      omega <- rep(NA_real_, length(selected_arms))
      if(is.numeric(effect)){
        ratio_here <- private$get_sample_ratio_at_milestone(milestone)
        missing_arms <- setdiff(c(placebo, selected_arms),
                                names(ratio_here))
        if(length(missing_arms) > 0){
          stop('Arm(s) <', paste0(missing_arms, collapse = ', '),
               '> are not in the sample ratio recorded at milestone <',
               milestone, '> (e.g., removed from the trial before it). ',
               'Event number re-estimation at a user-specified hazard ',
               'ratio requires the allocation ratio of the compared arms ',
               'at the milestone. Use effect = "trend", or a milestone ',
               'at which the arm(s) were still in the trial. ')
        }
        r <- unname(ratio_here[selected_arms]) / ratio_here[[placebo]]
        omega <- r / (1 + r)^2
      }

      D <- .event_number_reestimation(z = z, d = d,
                                      alpha = unname(alpha),
                                      target_cp = unname(target_cp),
                                      D_cap = unname(D_cap),
                                      effect = effect, omega = omega,
                                      alternative = alternative)

      target_reached <- !is.na(D)
      achieved <- rep(NA_real_, length(D))
      if(any(target_reached)){
        achieved[target_reached] <- .conditional_power(
          z = z[target_reached], d = d[target_reached],
          D = D[target_reached],
          alpha = unname(alpha)[target_reached],
          effect = effect, omega = omega[target_reached],
          alternative = alternative
        )
      }

      ret <- data.frame(
        arm = selected_arms,
        placebo = placebo,
        z = z,
        d = d,
        D = D,
        D_cap = unname(D_cap),
        alpha = unname(alpha),
        effect = effect,
        target_cp = unname(target_cp),
        achieved_cp = achieved,
        target_reached = target_reached,
        stringsAsFactors = FALSE
      )
      rownames(ret) <- NULL
      ret

    },

    ## ---- trial setup --------------------------------------------------------

    #' @description
    #' register regimen to a trial. The regimen consists of three functions
    #' to determine the patients who may switch to other treatment during a
    #' a trial, to determine the switching time and how to update patients'
    #' endpoint data accordingly.
    #'
    #' The trial captures an independent deep copy of the regimen: triplets
    #' appended in-run by \code{crossover()} do not modify the caller's
    #' regimen object. The copy covers the regimen object itself; a mutable
    #' environment or R6 object captured by a \code{what}/\code{when}/\code{how}
    #' function is shared by design of R closures and is not isolated.
    #' @param regimen an object created by \code{regimen()}.
    add_regimen = function(regimen){
      if(self$has_arm()){
        stop('Member function trial$add_regimen() must be called before trial$add_arms(). ',
             'A good practice is to call trial$add_regimen() immediately after trial() is executed. ')
      }

      stopifnot(inherits(regimen, 'Regimens'))
      ## the trial owns an independent copy: crossover() appends triplets to
      ## the active regimen in-run, and that must not modify the caller's
      ## regimen object (which may be reused for another trial).
      private$regimen <- regimen$clone(deep = TRUE)
      ## keep a pristine clone so reset() can restore it between replicates,
      ## undoing any triplets appended in-run by crossover(). The init-time
      ## make_snapshot() ran before any regimen existed, so it is captured here.
      private$.snapshot[['regimen']] <- regimen$clone(deep = TRUE)
    },

    ## ---- internal machinery (called by other components; not for users) -----

    #' @description
    #' \strong{INTERNAL MACHINERY: DO NOT CALL THIS METHOD DIRECTLY.}
    #'
    #' lock data at specific calendar time.
    #' For time-to-event endpoints, their event indicator \code{*_event} should be
    #' updated accordingly. Locked data should be stored separately.
    #' DO NOT OVERWRITE/UPDATE private$trial_data! which can lose actual
    #' time-to-event information. For example, a patient may be censored at
    #' the first data lock. However, he may have event being observed in a
    #' later data lock.
    #' @param at_calendar_time time point to lock trial data
    #' @param milestone_name assign milestone name as the name of locked data for
    #' future reference.
    lock_data = function(at_calendar_time, milestone_name){

      if(is.infinite(at_calendar_time)){
        stop('Trial data can only be locked at a finite calendar time. \n',
             'Check your triggering condition for the milestone <',
             milestone_name, '>. If it is composite, ',
             'make sure that at least one condition can be reached in a realistic time window. ',
             'If not, you may consider reducing the target number in milestone(), ',
             'increasing the sample size, or lowering the dropout rate. ')
      }

      ## validate chronology before any state is touched: a milestone must
      ## not lock data earlier than the current trial time. This is the
      ## early, user-facing guard; save_milestone_time() re-checks the same
      ## invariant as an internal assertion after the lock.
      if(at_calendar_time < private$now){
        latest <- private$milestone_time[which.max(private$milestone_time)]
        stop('Cannot lock data for milestone <', milestone_name, '> at time <',
             round(at_calendar_time, 2), '>: the trial clock is already at time <',
             round(private$now, 2), '>',
             if(length(latest) > 0){
               paste0(', set by milestone <', names(latest), '>')
             },
             '. A milestone cannot be triggered earlier than a previously triggered one. \n',
             'A possible reason is mis-specification of milestone order or triggering conditions. \n',
             'Use seed = <', private$get_seed(), '> to debug it. ')
      }

      trial_data <- private$get_trial_data()

      event_cols <- grep('_event$', names(trial_data), value = TRUE)
      tte_cols   <- sub('_event$', '', event_cols)

      ## Censor TTE endpoints: if event falls after lock time, mark as censored.
      for(k in seq_along(event_cols)){
        event_col <- event_cols[k]
        tte_col   <- tte_cols[k]
        cal_time  <- trial_data$enroll_time + trial_data[[tte_col]]
        late      <- cal_time > at_calendar_time
        trial_data[[event_col]][late] <- 0L
        trial_data[[tte_col]][late]   <- at_calendar_time - trial_data$enroll_time[late]
      }

      readout_cols <- grep('_readout$', names(trial_data), value = TRUE)
      ep_cols      <- sub('_readout$', '', readout_cols)

      ## Null-out non-TTE readouts that have not yet occurred by lock time.
      for(k in seq_along(readout_cols)){
        readout_col <- readout_cols[k]
        ep_col      <- ep_cols[k]
        cal_time    <- trial_data$enroll_time + trial_data[[readout_col]]
        ## in locked data, some patients may have been enrolled, but
        ## their non-tte endpoints have no readout, thus set to be NA
        trial_data[[ep_col]][cal_time > at_calendar_time] <- NA
      }

      enrolled_mask <- trial_data$enroll_time <= at_calendar_time
      locked_data   <- trial_data[enrolled_mask, , drop = FALSE]
      locked_data   <- locked_data[order(locked_data$enroll_time), , drop = FALSE]
      rownames(locked_data) <- NULL

      if(!is.null(locked_data$regimen_trajectory)){
        ## keep only the switches that have happened by the lock time, and
        ## count them
        truncated <- private$truncate_regimen_trajectory(
          locked_data$regimen_trajectory, locked_data$enroll_time, at_calendar_time)
        locked_data$regimen_trajectory <- truncated$trajectory
        locked_data$n_switches <- truncated$n_switches
      }

      n_events_or_readouts <- NULL
      for(event_col in event_cols){
        n_events_or_readouts <- c(n_events_or_readouts, sum(locked_data[[event_col]] != 0))
      }

      for(ep_col in ep_cols){
        n_events_or_readouts <- c(n_events_or_readouts, sum(!is.na(locked_data[[ep_col]])))
      }

      ## A snapshot without any patient is not warned about: the milestone
      ## is triggered before enrollment starts, e.g., in a trial that
      ## starts later than another one.
      if(all(n_events_or_readouts == 0) && nrow(locked_data) > 0){
        warning('No TTE event or non-TTE readout of endpoints <',
                paste0(c(tte_cols, ep_cols), collapse = ', '),
                '> in data snapshot locked at milestone <',
                milestone_name, '>. Check: \n',
                '(1) Is this milestone triggered too early?\n',
                '(2) Is the dropout rate too high?\n',
                '(3) Do you use the same unit for readout time, calendar time of milestones, and dropout time?')
      }

      ## Build per-arm event/readout counts without dplyr group_by+summarise.
      arms_in_locked <- sort(unique(locked_data$arm))
      arm_factor     <- factor(locked_data$arm, levels = arms_in_locked)

      event_counts_per_arm <- data.frame(arm = arms_in_locked, stringsAsFactors = FALSE)

      for(event_col in event_cols){
        tte_col <- sub('_event$', '', event_col)
        event_counts_per_arm[[tte_col]] <- as.integer(
          tapply(locked_data[[event_col]], arm_factor, sum)
        )
      }

      for(readout_col in readout_cols){
        ep_col <- sub('_readout$', '', readout_col)
        event_counts_per_arm[[ep_col]] <- as.integer(
          tapply(!is.na(locked_data[[ep_col]]), arm_factor, sum)
        )
      }

      ## nbins is needed when no patient is enrolled yet: tabulate() on an
      ## empty factor returns one bin, not zero.
      event_counts_per_arm[['patient_id']] <- as.integer(
        tabulate(arm_factor, nbins = length(arms_in_locked))
      )

      n_events <- as.data.frame(t(colSums(event_counts_per_arm[, -1])))
      n_events[['arms']] <- I(list(event_counts_per_arm))

      unenrolled_mask <- trial_data$enroll_time > at_calendar_time
      unenrolled_data <- trial_data[unenrolled_mask, c('enroll_time', 'arm'), drop = FALSE]
      unenrolled_data <- unenrolled_data[order(unenrolled_data$enroll_time), , drop = FALSE]
      rm(trial_data)

      attr(at_calendar_time, 'n_events') <- n_events
      attr(locked_data, 'lock_time') <- at_calendar_time
      attr(locked_data, 'n_enrolled_patients') <- length(unique(locked_data$patient_id))
      attr(locked_data, 'milestone_name') <- milestone_name
      private$locked_data[[milestone_name]] <- locked_data
      private$set_current_time(at_calendar_time)
      private$save_milestone_time(at_calendar_time, milestone_name)
      ## sample ratio in effect when the data is locked, i.e., before the
      ## milestone's action can adapt it. Keyed by milestone name, in
      ## parallel to milestone_time. Consumed by conditionalPower(), whose
      ## result must depend on the milestone only, not on adaptations
      ## applied after it.
      private$sample_ratio_at_milestone[[milestone_name]] <-
        self$get_sample_ratio()

      self$save(value = at_calendar_time, name = paste0('milestone_time_<', milestone_name, '>'))

      ## the per-arm table (list column `arms`) is by far the most expensive
      ## part of the output to save and bind; it is skipped when the
      ## controller runs with tidy = TRUE. The attribute on locked data
      ## keeps the full table either way.
      n_events_to_save <- attr(at_calendar_time, 'n_events')
      if(!private$save_event_count_per_arm){
        n_events_to_save[['arms']] <- NULL
      }
      self$save(value = n_events_to_save,
                name = paste0('n_events_<', milestone_name, '>'))

      if(!private$silent){
        message('Data is locked at time = <', at_calendar_time, '> for milestone <',
                milestone_name, '>.\n',
                'Locked data can be accessed in Trial$get_locked_data(\'',
                milestone_name, '\'). \n',
                'Number of events at lock time: \n')
        out <- as.data.frame(attr(at_calendar_time, 'n_events'))
        if('patient_id' %in% names(out)){
          colnames(out)[names(out) == 'patient_id'] <- 'patient'
        }
        message(paste0(capture.output(out), collapse = "\n"))
        message('\n')
      }

      ## I am not sure about this part yet.
      ## Once data is locked for a milestone, it is not always necessary to
      ## roll back. For example, all arms are keeping moving without anything
      ## change is possible. This could happen except for futility analysis
      ## (early stop), or adding/removing arms. It seems like this part should
      ## be done in action() depending on the type of milestone.
      ##
      ## updated note: Yes, should be done by users in action function of milestone
      ## Actually, $add_arms, $remove_arms, and $update_sample_ratio can be
      ## called by users in action function. All these three functions will
      ## do randomization, and patient enrollment again. We possibly support
      ## update enrollment curve in the future.
      if(0){
      private$enroll_time <- unenrolled_data$enroll_time
      private$randomization_queue <- unenrolled_data$arm


      private$trial_data <- private$get_trial_data() %>%
        dplyr::filter(enroll_time <= at_calendar_time)

      private$enroll_patients()
      }

      NULL
    },

    #' @description
    #' \strong{INTERNAL MACHINERY: DO NOT CALL THIS METHOD DIRECTLY.}
    #'
    #' given the calendar time to lock the data, return it with event counts of
    #' each of the endpoints.
    #' @param calendar_time numeric. Calendar time to lock the data
    #' @return data lock time
    #'
    get_data_lock_time_by_calendar_time = function(calendar_time){

      stopifnot(is.numeric(calendar_time) && length(calendar_time) && calendar_time >= 0)

      lock_time <- calendar_time
      lock_time

    },

    #' @description
    #' \strong{INTERNAL MACHINERY: DO NOT CALL THIS METHOD DIRECTLY.}
    #'
    #' given a set of endpoints and target number of events, determine the data
    #' lock time for a milestone (futility, interim, final, etc.). This function does
    #' not change trial object (e.g. rolling back not yet randomized patients after
    #' the found data lock time).
    #' @param endpoints character vector. Data lock time is determined by a set
    #' of endpoints.
    #' @param target_n_events target number of events for each of the
    #' \code{endpoints}.
    #' @param arms a vector of arms' name on which number of events will be
    #' counted. If \code{NULL}, arms in the trial when this function is
    #' called. Otherwise, every name must be an arm ever added to the trial
    #' (an error otherwise), and arms removed before this call are counted
    #' as specified, with a warning unless the trial is silent.
    #' @param type \code{all} if all target number of events are reached.
    #' \code{any} if the any target number of events is reached.
    #' @param ... subset conditions compatible with \code{dplyr::filter}. Number
    #' Time of milestone is based on event counts on the subset of trial data.
    #' @return data lock time
    #'
    get_data_lock_time_by_event_number = function(endpoints, arms,
                                                  target_n_events,
                                                  type = c('all', 'any'),
                                                  ...){

      type <- match.arg(type)

      stopifnot(is.character(endpoints))
      stopifnot(all(is.wholenumber(target_n_events)))
      stopifnot(length(endpoints) == length(target_n_events))

      if(is.null(arms)){
        arms <- self$get_arms_name()
      }else{
        ## arms is checked here, at the shared entry of the C++ and R
        ## paths, so that both behave the same. Names of arms that have
        ## never been in the trial are an error: the C++ path used to drop
        ## them silently, which only delayed the milestone. Arms removed
        ## before this milestone are accepted, with a warning unless the
        ## trial is silent, and their patients are counted as specified.
        ## Listing removed arms is a legitimate design, e.g., enrollment()
        ## on all arms for the total sample size, so the warning is muted
        ## in batch runs. arm_time records every arm
        ## ever added in the current replicate, including arms added and
        ## removed within the trial, which neither the current arms nor
        ## the run-start snapshot hold.
        unknown_arms <- setdiff(arms, names(private$arm_time))
        if(length(unknown_arms) > 0){
          stop('Arm(s) <', paste0(unknown_arms, collapse = ', '),
               '> in arms of the triggering condition have never been ',
               'in the trial. Arm(s) ever added: <',
               paste0(names(private$arm_time), collapse = ', '), '>. ')
        }
        removed_arms <- setdiff(arms, self$get_arms_name())
        if(length(removed_arms) > 0 && !private$silent){
          warning('Arm(s) <', paste0(removed_arms, collapse = ', '),
                  '> in arms of the triggering condition <eventNumber()> were ',
                  'removed from the trial at time <',
                  paste0(vapply(removed_arms, private$get_arm_removal_time,
                                numeric(1)), collapse = ', '),
                  '>, before this milestone is evaluated. Their patients ',
                  'are still counted as specified. ',
                  'Ignore this warning if it is intended. \n',
                  'Use arms = NULL to count on arms in the trial only. ',
                  immediate. = TRUE)
        }
      }

      ## Fast path (the default): C++ helpers compute the lock time directly
      ## without building the per-endpoint event-count data frames of
      ## get_event_tables(). Subset conditions in ... are reduced to a
      ## logical mask by filter_mask(), with dplyr::filter() semantics, so
      ## filtered conditions take the fast path too. The pure-R fallback is
      ## kept for options(trialsimulator.use_cpp = FALSE).
      if(.use_cpp_lock_time()){
        td <- private$get_trial_data()
        td <- td[td$arm %in% arms, , drop = FALSE]
        conditions <- rlang::enquos(...)
        if(length(conditions) > 0L){
          td <- td[private$filter_mask(td, conditions), , drop = FALSE]
        }
        milestone_times <- vapply(seq_along(endpoints), function(i){
          ep <- endpoints[i]
          n  <- as.integer(target_n_events[i])
          ec <- paste0(ep, '_event')
          rc <- paste0(ep, '_readout')
          if(ec %in% names(td)){
            mt <- find_event_lock_time_cpp(
              td$enroll_time, td[[ep]], as.integer(td[[ec]]), n)
          }else if(rc %in% names(td)){
            mt <- find_readout_lock_time_cpp(
              td$enroll_time, td[[rc]], !is.na(td[[ep]]), n)
          }else{
            stop('Endpoint <', ep, '> is missing in trial data when ',
                 'determining data lock time. ')
          }
          if(!private$silent && is.infinite(mt)){
            warning('No enough events/samples for endpoint <', ep,
                    '> to reach the target number <', n, '>. ',
                    immediate. = TRUE)
          }
          mt
        }, numeric(1))
      }else{
        event_counts <- private$get_event_tables(arms, ...)
        missing_endpoints <- setdiff(endpoints, names(event_counts))
        if(length(missing_endpoints) > 0){
          stop('Endpoints <',
               paste0(missing_endpoints, collapse = ', '),
               '> are missing in event_counts when determining data lock time. ')
        }
        milestone_times <- NULL
        for(i in seq_along(endpoints)){
          if(max(event_counts[[endpoints[i]]]$n_events) < target_n_events[i]){
            if(!private$silent){
              warning('No enough events/samples for endpoint <', endpoints[i],
                   '> to reach the target number <', target_n_events[i], '>. ',
                   immediate. = TRUE)
            }
            milestone_times <- c(milestone_times, Inf)
          }else{
            milestone_times <-
              c(milestone_times,
                min(event_counts[[endpoints[i]]]$calendar_time[
                  event_counts[[endpoints[i]]]$n_events >= target_n_events[i]
                ]))
          }
        }
      }

      lock_time <- if(type == 'all') max(milestone_times) else min(milestone_times)

      lock_time

    },

    #' @description
    #' \strong{INTERNAL MACHINERY: DO NOT CALL THIS METHOD DIRECTLY.}
    #'
    #' given a target number of enrolled patients, determine the data
    #' lock time for a milestone (futility, interim, final, etc.). This function does
    #' not change trial object (e.g. rolling back not yet randomized patients after
    #' the found data lock time). It is similar to get_data_lock_time_by_event_number
    #' but only focus on patient_id.
    #' @param target_n_patients target number of enrolled patients.
    #' @param arms a vector of arms' name on which number of patients will be
    #' counted. If \code{NULL}, arms in the trial when this function is
    #' called. Otherwise, every name must be an arm ever added to the trial
    #' (an error otherwise), and arms removed before this call are counted
    #' as specified, with a warning unless the trial is silent.
    #' @param min_treatment_duration numeric. Zero or positive value.
    #' minimum treatment duration of enrolled patients.
    #' If 0, it looks for triggering time based on number of enrolled
    #' patients in population specified by \code{...} and \code{arms}. If positive,
    #' it means that milestone is triggered when a specific number of enrolled
    #' patients have received treatment for at least \code{min_treatment_duration}
    #' duration. It is users' responsibility to assure that the unit of
    #' \code{min_treatment_duration} are consistent with
    #' readout of non-tte endpoints, dropout time, and calendar time of milestones.
    #' @param ... subset conditions compatible with \code{dplyr::filter}. Number
    #' Time of milestone is based on event counts on the subset of trial data.
    #' @return data lock time
    #'
    get_data_lock_time_by_enrollment = function(arms,
                                                target_n_patients,
                                                min_treatment_duration,
                                                ...){

      stopifnot(all(is.wholenumber(target_n_patients)))
      stopifnot(min_treatment_duration >= 0)

      if(is.null(arms)){
        arms <- self$get_arms_name()
      }else{
        ## arms is checked here, at the shared entry of the C++ and R
        ## paths, so that both behave the same. Names of arms that have
        ## never been in the trial are an error: the C++ path used to drop
        ## them silently, which only delayed the milestone. Arms removed
        ## before this milestone are accepted, with a warning unless the
        ## trial is silent, and their patients are counted as specified.
        ## Listing removed arms is a legitimate design, e.g., enrollment()
        ## on all arms for the total sample size, so the warning is muted
        ## in batch runs. arm_time records every arm
        ## ever added in the current replicate, including arms added and
        ## removed within the trial, which neither the current arms nor
        ## the run-start snapshot hold.
        unknown_arms <- setdiff(arms, names(private$arm_time))
        if(length(unknown_arms) > 0){
          stop('Arm(s) <', paste0(unknown_arms, collapse = ', '),
               '> in arms of the triggering condition have never been ',
               'in the trial. Arm(s) ever added: <',
               paste0(names(private$arm_time), collapse = ', '), '>. ')
        }
        removed_arms <- setdiff(arms, self$get_arms_name())
        if(length(removed_arms) > 0 && !private$silent){
          warning('Arm(s) <', paste0(removed_arms, collapse = ', '),
                  '> in arms of the triggering condition <enrollment()> were ',
                  'removed ',
                  'from the trial at time <',
                  paste0(vapply(removed_arms, private$get_arm_removal_time,
                                numeric(1)), collapse = ', '),
                  '>, before this milestone is evaluated. Their patients ',
                  'are still counted as specified. ',
                  'Ignore this warning if it is intended. \n',
                  'Use arms = NULL to count on arms in the trial only. ',
                  immediate. = TRUE)
        }
      }

      ## Fast path (the default): the C++ helper computes the enrollment lock
      ## time directly; subset conditions in ... are reduced to a logical
      ## mask by filter_mask() (dplyr::filter() semantics). The pure-R
      ## fallback is kept for options(trialsimulator.use_cpp = FALSE).
      if(.use_cpp_lock_time()){
        td <- private$get_trial_data()
        td <- td[td$arm %in% arms, , drop = FALSE]
        conditions <- rlang::enquos(...)
        if(length(conditions) > 0L){
          td <- td[private$filter_mask(td, conditions), , drop = FALSE]
        }
        et <- td$enroll_time
        milestone_time <- find_enrollment_lock_time_cpp(
          et, as.integer(target_n_patients))
        if(!private$silent && is.infinite(milestone_time)){
          warning('No enough patients to reach the target number <',
                  target_n_patients, '>. ', immediate. = TRUE)
        }else{
          milestone_time <- milestone_time + min_treatment_duration
        }
      }else{
        event_counts <- private$get_event_tables(arms, ...)
        if(max(event_counts[['patient_id']]$n_events) < target_n_patients){
          if(!private$silent){
            warning('No enough patients to reach the target number <', target_n_patients, '>. ',
                    immediate. = TRUE)
          }
          milestone_time <- Inf
        }else{
          milestone_time <- min(event_counts[['patient_id']]$calendar_time[
                event_counts[['patient_id']]$n_events >= target_n_patients
              ]) + min_treatment_duration
        }
      }

      lock_time <- milestone_time

      lock_time

    },

    #' @description
    #' \strong{INTERNAL MACHINERY: DO NOT CALL THIS METHOD DIRECTLY.}
    #'
    #' check if the trial has any arm. Return \code{TRUE} or \code{FALSE}.
    has_arm = function(){
      private$get_number_arms() > 0
    },

    #' @description
    #' \strong{INTERNAL MACHINERY: DO NOT CALL THIS METHOD DIRECTLY.}
    #'
    #' plot of cumulative number of events/samples over calendar time.
    event_plot = function(){

      trial_data <- private$get_trial_data()

      event_number <- private$get_event_number()
      event_number$event_name <- paste0(1:nrow(event_number), ': ',
                                        event_number$event_name)

      event_cols <- grep('_event$', names(trial_data), value = TRUE)
      readout_cols <- grep('_readout$', names(trial_data), value = TRUE)

      all_data_list <- NULL
      for(col in c(event_cols, readout_cols)){
        tte_col <- gsub('_event$', '', col)
        ep_col <- gsub('_readout$', '', col)

        stopifnot((tte_col != col) || (ep_col != col))

        data_list <- list()

        if(ep_col == col){ ## a tte endpoint
          event_counts <- trial_data %>%
            dplyr::select(all_of(c('patient_id', 'arm', 'enroll_time', tte_col, col))) %>%
            mutate(calendar_time := enroll_time + !!sym(tte_col)) %>%
            arrange(calendar_time)
          col_ <- tte_col

          data_list[['0: overall']] <- event_counts %>%
            mutate(n_events = cumsum(get(col)))

          idx <- 0
          for(arm_ in sort(unique(trial_data$arm))){
            idx <- idx + 1
            data_list[[paste0(idx, ': ', arm_)]] <- event_counts %>%
              dplyr::filter(arm %in% arm_) %>%
              arrange(calendar_time) %>%
              mutate(n_events = cumsum(get(col)))
          }

        }else{ ## a non-tte endpoint
          event_counts <- trial_data %>%
            dplyr::select(all_of(c('patient_id', 'arm', 'enroll_time', ep_col, col))) %>%
            dplyr::filter(!is.na(!!sym(ep_col))) %>%
            mutate(calendar_time := enroll_time + !!sym(col)) %>%
            arrange(calendar_time)
          col_ <- ep_col

          data_list[['0: overall']] <- event_counts %>%
            mutate(n_events = row_number())

          idx <- 0
          for(arm_ in sort(unique(trial_data$arm))){
            idx <- idx + 1
            data_list[[paste0(idx, ': ', arm_)]] <- event_counts %>%
              dplyr::filter(arm %in% arm_) %>%
              arrange(calendar_time) %>%
              mutate(n_events = row_number())
          }

        }

        all_data_list <- bind_rows(
          all_data_list,
          lapply(names(data_list), function(name){
            data_list[[name]] %>%
              mutate(arm = name) %>%
              mutate(endpoint = col_)
          })
        )

      }


      ## prepare stacked area chart. Trial data hold the full, generated
      ## follow-up of every patient; the plot shows the trial as it was
      ## observed, i.e., up to the time of the last triggered milestone.
      t_end <- if(nrow(event_number) > 0){
        max(event_number$lock_time)
      }else{
        max(all_data_list$calendar_time)
      }
      all_data <- all_data_list %>%
        dplyr::filter(!(arm %in% '0: overall')) %>%
        dplyr::filter(calendar_time <= t_end)

      endpoints <- sort(unique(all_data$endpoint))
      arms <- sort(unique(all_data$arm))
      ct <- sort(unique(all_data$calendar_time))

      new_data <- NULL
      for(col in c(event_cols, readout_cols)){
        tte_col <- gsub('_event$', '', col)
        ep_col <- gsub('_readout$', '', col)
        is_tte <- (ep_col == col)
        ep <- ifelse(is_tte, tte_col, ep_col)

        for(arm_ in arms){
          ## Using filter(endpoint %in% ep & ...) is dangerous because all_data
          ## has a column named ep. This will apply %in% between the two columns
          ## endpoint and ep in the data frame, rather than comparing column
          ## endpoint with the character vector ep. Using pronoun .env$ep
          ## forces R to look for ep in environment, not in the data frame columns
          ## Consider this example:
          ## x <- 'x'
          ## data.frame(x = rnorm(4), y = c('x', 'b', 'a', 'x'), z = 1:4) %>%
          ##   filter(y %in% x)
          dat <- all_data %>%
            dplyr::filter(endpoint %in% .env$ep & arm %in% .env$arm_) %>%
            dplyr::select(c('arm', all_of(col), 'calendar_time', 'endpoint')) %>%
            rename(has_event = !!sym(col))

          if(!is_tte){
            dat$has_event <- 1
          }

          time <- sort(setdiff(ct, dat$calendar_time))
          if(length(time) == 0){
            new_data <- bind_rows(new_data, dat)
            next
          }

          dat <- bind_rows(dat,
                           data.frame(
                             arm = arm_,
                             has_event = 0,
                             calendar_time = time,
                             endpoint = ep
                           ))
          dat <- dat[!duplicated(dat), ] %>%
            arrange(calendar_time) %>%
            mutate(n_events = cumsum(has_event)) %>%
            dplyr::select(-has_event)

          new_data <- bind_rows(new_data, dat)
        }
      }

      new_data$arm <- factor(new_data$arm, levels = arms)

      soft_colors <- function(n) {
        hcl(h = seq(0, 360 * (n-1)/n, length.out = n), c = 60, l = 70)
      }

      p <- ggplot(new_data, aes(x = calendar_time, y = n_events, fill = arm)) +
        xlim(0, t_end * 1.05) +
        labs(
          x = 'Calendar Time',
          y = 'Cumulative N'
        ) +
        geom_area() +
        scale_fill_manual(
          values = soft_colors(length(arms)),
          name = "Arm"
        ) +
        geom_vline(
          data = event_number,
          aes(xintercept = lock_time),
          linetype = 'dashed'
        ) +
        facet_wrap(~ endpoint, scales = 'free_x') +
        theme_minimal() +
        theme(legend.position = 'bottom')

      plot(p)

    },

    #' @description
    #' \strong{INTERNAL MACHINERY: DO NOT CALL THIS METHOD DIRECTLY.}
    #'
    #' mute all messages (not including warnings)
    #' @param silent logical.
    mute = function(silent){
      private$silent <- silent
    },

    #' @description
    #' \strong{INTERNAL MACHINERY: DO NOT CALL THIS METHOD DIRECTLY.}
    #'
    #' control whether the per-arm event count table is saved in trial
    #' output at every milestone. It is set by \code{controller$run()}
    #' through its argument \code{tidy}.
    #' @param tidy logical. If \code{TRUE}, the per-arm event count table
    #' (output column \code{n_events_<milestone>_<arms>}) is not saved in
    #' trial output; the per-endpoint totals and milestone times are still
    #' saved. The table remains available in the attributes of locked data,
    #' so \code{event_plot()} is unaffected.
    tidy_output = function(tidy){
      stopifnot(is.logical(tidy) && length(tidy) == 1 && !is.na(tidy))
      private$save_event_count_per_arm <- !tidy
    },

    #' @description
    #' \strong{INTERNAL MACHINERY: DO NOT CALL THIS METHOD DIRECTLY.}
    #'
    #' reset a trial to its snapshot taken before it was executed. Seed will be
    #' reassigned with a new one. Enrollment time are re-generated. If the trial
    #' already have arms when this function is called, they are added back to
    #' recruit patients again.
    reset = function() {

      arms <- private$.snapshot[['arms']]
      sample_ratio <- private$.snapshot[['sample_ratio']]

      if(is.null(arms) || is.null(sample_ratio)){
        warning('arms is not found in the snapshot. ',
                'There is nothing to be reset. ')
        return(invisible(NULL))
      }

      for (field in names(private$.snapshot)){
        private[[field]] <- private$.snapshot[[field]]
      }

      ## the loop above restored regimen by reference; re-clone so the snapshot
      ## stays pristine and in-run crossover triplets do not leak across reps.
      private$reset_regimen()

      private$milestone_time <- c()
      private$stopped <- FALSE
      private$sample_ratio_at_milestone <- list()
      private$trial_data <- NULL
      private$enroll_time <- NULL
      private$enroll_time_with_redundant <- NULL
      private$randomization_queue <- NULL
      private$n_enrolled_patients <- NULL
      private$sample_ratio <- NULL
      private$arms <- list()

      private$seed <- sample(.Machine$integer.max, 1)
      private$output$seed <- private$seed
      set.seed(private$seed)

      ## see comments in initialize()
      private$enroll_time_with_redundant <-
        sort(private$get_enroller()(n = private$n_patients * 10), decreasing = FALSE)
      private$enroll_time <- head(private$enroll_time_with_redundant, private$n_patients)
      private$enroll_time_with_redundant <- private$enroll_time_with_redundant[-c(1:private$n_patients)]

      ## add_arms() deep-clones every arm it registers, so the snapshot arms
      ## can be passed in directly: each replicate starts from fresh
      ## trial-owned clones and the snapshot stays pristine, with a single
      ## clone per arm per reset.
      arms <- private$.snapshot[['arms']]
      sample_ratio <- private$.snapshot[['sample_ratio']]

      if(length(arms) > 0){
        stopifnot(length(arms) == length(sample_ratio))
        ## must call add_arms to add arms back to the trial
        ## because this will generate some data as well.
        ## set self$arms <- ... does not fulfill the purpose of
        ## resetting a trial.
        ## unname() is required: the snapshot list is keyed by arm name, and
        ## an arm named "enforce" or "sample_ratio" would otherwise be
        ## matched to the function argument of that name by do.call().
        do.call(self$add_arms,
                c(list(sample_ratio = sample_ratio), unname(arms)))
      }

    },

    #' @description
    #' \strong{INTERNAL MACHINERY: DO NOT CALL THIS METHOD DIRECTLY.}
    #'
    #' make a snapshot of arms
    make_arms_snapshot = function(){
      arm_names <- self$get_arms_name()
      arms <- private$get_arms()
      sample_ratio <- self$get_sample_ratio()
      stopifnot(length(arms) == length(sample_ratio))
      stopifnot(length(arm_names) == length(sample_ratio))

      private$.snapshot$arms <- list()
      for(arm_name in arm_names){
        private$.snapshot$arms[[arm_name]] <- arms[[arm_name]]$clone(deep = TRUE)
      }
      private$.snapshot$sample_ratio <- sample_ratio

      ## start each run() from the pristine regimen (also clears any crossover
      ## triplets left over from a previous run() on the same trial object).
      private$reset_regimen()

      ## make_arms_snapshot() is the run-start hook on the trial: replicate 1
      ## starts with an empty replicate-local storage, like every later
      ## replicate (reset() restores it empty from the init-time snapshot).
      ## This discards data saved between trial() and run(), which would
      ## otherwise be seen by replicate 1 only (data every replicate needs
      ## belongs in the global_data argument of trial()), as well as the
      ## previous run()'s last-replicate data, which is deliberately kept
      ## after a run for inspection.
      private$custom_data <- list()

    },

    #' @description
    #' \strong{INTERNAL MACHINERY: DO NOT CALL THIS METHOD DIRECTLY.}
    #'
    #' report whether the trial has left its as-designed state, i.e., at
    #' least one replicate has been (partially) executed on it. The
    #' controller refuses to start \code{run()} on such a trial: wrapping an
    #' already-run trial in a new controller would otherwise bypass the
    #' run-twice guard and simulate from a dirty state.
    has_been_run = function(){
      private$now > 0 || length(private$milestone_time) > 0
    },

    #' @description
    #' \strong{INTERNAL MACHINERY: DO NOT CALL THIS METHOD DIRECTLY.}
    #'
    #' return and clear the queue of requests scheduled by
    #' \code{update_milestone()} and \code{cancel_milestone()} within the
    #' current action function. It is called by the listener right after
    #' each action function returns, to apply the requests to its
    #' registered milestones.
    pop_milestone_updates = function(){
      requests <- private$milestone_update_queue
      private$milestone_update_queue <- list()
      requests
    },

    #' @description
    #' print a trial
    print = function(){
      white_text_blue_bg <- "" ## "\033[37;44m"
      reset <- "" ## "\033[0m"  # Reset to default color
      logo <- '\u2695\u2695' ## stringi::stri_escape_unicode('⚕')

      cat(white_text_blue_bg, logo, '        Trial Name: ', private$get_name(), reset, '\n')
      cat(white_text_blue_bg, logo, '       Description: ', private$get_description(), reset, '\n')
      cat(white_text_blue_bg, logo, '    Number of Arms: ', private$get_number_arms(), reset, '\n')
      cat(white_text_blue_bg, logo, '   Registered Arms: ',
          paste0(self$get_arms_name(), collapse = ', '), reset, '\n')
      cat(white_text_blue_bg, logo, '      Sample Ratio: ',
          paste0(self$get_sample_ratio(), collapse = ', '), reset, '\n')
      cat(white_text_blue_bg, logo, 'Number of Patients: ', private$get_number_patients(), reset, '\n')
      cat(white_text_blue_bg, logo, '           Regimen: ', ifelse(is.null(private$get_regimen()), 'not set', 'set'), reset, '\n')
      cat(white_text_blue_bg, logo, '       Random Seed: ', private$get_seed(), reset, '\n')

      invisible(self)

    }

  ),

  private = list(
    ## @description
    ## return everything in a trial that triggering conditions of milestones
    ## are evaluated on: trial data, and names of arms in the trial or ever
    ## added. The listener compares it between milestones with
    ## \code{identical()}, to know whether trigger times that are already
    ## computed remain valid. The comparison is by reference when trial data
    ## are not altered, thus cheap.
    ##
    ## When trials are run by sync(), a condition can be evaluated on
    ## another trial, see at(). The state is then made of all trials, the
    ## triggering conditions of all their milestones, and which trials are
    ## stopped.
    ## @param with_peers logical. \code{FALSE} to return the part of this
    ## trial only.
    get_condition_state = function(with_peers = TRUE){

      state <- list(
        trial_data = private$get_trial_data(),
        arms = self$get_arms_name(),
        arms_ever_added = names(private$arm_time)
      )

      if(!with_peers || is.null(private$peers)){
        return(state)
      }

      list(
        trials = lapply(private$peers,
                        function(peer){
                          private_of(peer)$get_condition_state(FALSE)
                        }),
        conditions = lapply(private$peer_listeners,
                            function(listener){
                              private_of(listener)$get_conditions()
                            }),
        stopped = vapply(private$peers,
                         function(peer) private_of(peer)$is_stopped(),
                         logical(1))
      )
    },

    ## @description
    ## return the name of the milestone triggered most recently, i.e., the
    ## one whose action function is being executed when it is called
    ## within an action function. Milestones triggered at the same time
    ## are told apart by the order in which they are triggered.
    get_current_milestone = function(){
      tail(names(private$milestone_time), 1)
    },

    ## @description
    ## \code{TRUE} if \code{stop_trial()} has been called in the current
    ## replicate. It is checked by the listener right after each action
    ## function returns.
    is_stopped = function(){
      private$stopped
    },

    ## @description
    ## record that milestones are not triggered because the trial is
    ## stopped or they are cancelled: their time is saved as \code{Inf} in
    ## the output. They are not added to \code{get_milestone_time()}, which
    ## holds triggered milestones only.
    ## @param milestone_names character vector. Names of milestones.
    save_untriggered_milestones = function(milestone_names){
      for(milestone_name in milestone_names){
        self$save(value = Inf,
                  name = paste0('milestone_time_<', milestone_name, '>'))
      }
      invisible(NULL)
    },
    seed = NULL,
    name = NULL,
    description = NULL,
    n_patients = NULL,
    n_enrolled_patients = NULL,
    sample_ratio = NULL,

    arms = list(),
    now = 0, # current time point of a trial. Change to the data of patients
             # enrolled before are not allowed. When a trial is created,
             # now = 0. If a milestone triggers a data lock (in Milestones class),
             # now will be set to the time of data lock (e.g. futility, interim).
             # When adding or removing a arm at a milestone,
             # private$randomizatioon_queue[private$enroll_time > now] will be
             # regenerated. This is important because randomization needs to be
             # done with possibly changed sample ratio. enroll_patients() is
             # then executed with updated randomizatioon_queue.
    randomization_queue = NULL,
    enroller = NULL,
    enroll_time = NULL,
    enroll_time_with_redundant = NULL,
    stratum_queue = NULL,

    dropout = NULL, # function to generate dropout time

    stratification_factors = NULL,

    trial_data = NULL,
    locked_data = list(),

    milestone_time = c(),

    ## sample ratio (per-arm numbers) in effect at each triggered
    ## milestone, keyed by milestone name; recorded by lock_data() before
    ## the milestone's action executes, and cleared between replicates.
    sample_ratio_at_milestone = list(),

    ## requests queued by Trials$update_milestone() and
    ## Trials$cancel_milestone() within an action function; consumed by
    ## the listener right after the action returns. A plain data field,
    ## so it is covered by make_snapshot() and cleared by reset()
    ## automatically.
    milestone_update_queue = list(),

    ## TRUE once stop_trial() is called in the current replicate
    stopped = FALSE,

    ## trials run together by sync(), including this one, in a list named by
    ## trial names. NULL when the trial is run alone. It is set by sync() at
    ## the beginning of every replicate and cleared at its end, because a
    ## trial holding references to other trials cannot be deep-cloned or
    ## serialized on its own.
    peers = NULL,

    ## listeners of peers, in a list named as peers
    peer_listeners = NULL,
    arm_time = list(), # time when arms are added to or removed from the trial

    regimen = NULL,

    silent = FALSE,

    ## whether lock_data() saves the per-arm event count table
    ## (output column n_events_<milestone>_<arms>) in addition to the
    ## per-endpoint totals. Set by tidy_output(); the controller re-applies
    ## it at every replicate because reset() restores the snapshot value.
    save_event_count_per_arm = TRUE,

    output = NULL,

    ## Replicate-local storage for intermediate results passed between
    ## action functions (save_custom_data()/get_custom_data()/bind()).
    ## Cleared at the start of every replicate: make_arms_snapshot() clears
    ## it when run() starts, and the init-time snapshot holds it empty, so
    ## reset() restores it empty between replicates. After run() it keeps
    ## the last replicate's data, inspectable like the rest of the trial's
    ## final state.
    custom_data = list(),

    ## Read-only data available to every replicate (design parameters,
    ## template objects of testing procedures). Set only by the global_data
    ## argument of trial(); reference-semantics entries are copied at
    ## registration and again by get_global_data() on every read, so the
    ## registered templates are never mutated. Captured by make_snapshot()
    ## like any other field; reset() restores the identical list.
    global_data = list(),

    ## Apply the regimen triplet(s) `indices` to `patient_data` and return the
    ## modified data frame. Shared by enroll_patients() (whole fresh batch, all
    ## triplets) and crossover() (current trial_data, the newly appended triplet).
    ##
    ## One contract for every triplet, keyed off its earliest_crossover_calendar_time
    ## T (0 for an enrollment regimen, > 0 for a milestone crossover): only patients
    ## with >=1 open endpoint at reference max(T, enroll_time) are passed to what();
    ## the two helper columns are injected; when() must satisfy
    ## enroll_time + switch_time >= T; and how() may change only post-switch cells
    ## (a changed pre-switch/locked cell is an error).
    apply_regimens = function(patient_data, indices){

      reg <- private$get_regimen()

      isValidOutput <- function(op, req_cols, func_name){
        if(!is.data.frame(op)){
          stop('The user-defined function <', func_name,
               '> must return a data frame. ',
               'Please set a breakpoint in <', func_name, '> to debug it. ')
        }
        miss_cols <- setdiff(req_cols, names(op))
        if(length(miss_cols) > 0){
          stop('Column(s) <', paste0(miss_cols, collapse = ', '),
               '> are missing in data frame returned from the user-defined function <',
               func_name, '> for regimen. ',
               'Please set a breakpoint in <', func_name, '> to debug it. ')
        }
      }

      no_touch_cols <- c('patient_id', 'arm', 'enroll_time', 'dropout_time', 'regimen_trajectory')
      injected_cols <- c('earliest_crossover_calendar_time',
                         'earliest_crossover_time_from_enrollment')

      ## initialize trajectory if absent (fresh batch, or no enrollment regimen)
      if(is.null(patient_data$regimen_trajectory)){
        patient_data$regimen_trajectory <- paste0(as.character(patient_data$arm), '@0')
      }

      event_cols   <- grep('_event$',   names(patient_data), value = TRUE)
      tte_cols     <- sub('_event$',   '', event_cols)
      readout_cols <- grep('_readout$', names(patient_data), value = TRUE)
      ep_cols      <- sub('_readout$', '', readout_cols)
      tol          <- 1e-8

      for(i in indices){

        Tx <- private_of(reg)$get_earliest_crossover_calendar_time(i)

        ## inject the helper columns and filter to eligible patients: those with
        ## >=1 endpoint still open at the reference time max(Tx, enroll_time).
        cand <- patient_data
        cand$earliest_crossover_calendar_time        <- Tx
        cand$earliest_crossover_time_from_enrollment <- pmax(Tx - cand$enroll_time, 0)

        ref      <- pmax(Tx, cand$enroll_time)
        open_any <- rep(FALSE, nrow(cand))
        for(tcol in tte_cols){
          open_any <- open_any |
            ((cand$enroll_time + pmin(cand[[tcol]], cand$dropout_time)) > ref)
        }
        for(k in seq_along(ep_cols)){
          rt <- cand[[readout_cols[k]]]
          ## baseline endpoints (readout 0) are observed at enrollment, so they
          ## are never open and cannot make a patient eligible. The _readout
          ## column is constant across patients, so one element settles it (O(1)).
          if(rt[1] == 0) next
          open_any <- open_any |
            ((cand$enroll_time + rt) > ref &
               rt <= cand$dropout_time)
        }
        cand <- cand[open_any, , drop = FALSE]
        if(nrow(cand) == 0) next

        new_treatment <- do.call(private_of(reg)$get_treatment_allocator(i),
                                 c(list(cand), private_of(reg)$get_treatment_allocator_args(i)))
        isValidOutput(new_treatment, c('patient_id', 'new_treatment'), 'what()')
        if(any(duplicated(new_treatment$patient_id))){
          stop('No duplicated patient ID is allowed in data frame returned from ',
               'user-defined function what(). ',
               'Set a breakpoint using browser() in your what() function to debug step-by-step. ')
        }
        new_treatment <- new_treatment[!is.na(new_treatment$new_treatment),
                                       c('patient_id', 'new_treatment'), drop = FALSE]
        ## '@' and ';' encode the switching history in regimen_trajectory
        reserved <- grepl('[@;]', new_treatment$new_treatment)
        if(any(reserved)){
          stop('new_treatment returned from user-defined function what() ',
               'must not contain \'@\' or \';\', which are reserved for ',
               'encoding regimen_trajectory: <',
               paste0(unique(head(new_treatment$new_treatment[reserved], 5)),
                      collapse = ', '), '>. ')
        }
        illegal <- setdiff(new_treatment$patient_id, cand$patient_id)
        if(length(illegal) > 0){
          stop('what() selected patient(s) not in the eligible pool: <',
               paste0(head(illegal, 10), collapse = ', '), '>. ',
               'Only patients with an endpoint still open at the earliest crossover ',
               'time may switch. ')
        }
        if(nrow(new_treatment) == 0) next

        pd_for_when <- cand[match(new_treatment$patient_id, cand$patient_id), , drop = FALSE]
        switch_time <- do.call(private_of(reg)$get_time_selector(i),
                               c(list(pd_for_when), private_of(reg)$get_time_selector_args(i)))
        isValidOutput(switch_time, c('patient_id', 'switch_time'), 'when()')
        if(any(duplicated(switch_time$patient_id))){
          stop('No duplicated patient ID is allowed in data frame returned from ',
               'user-defined function when(). ',
               'Set a breakpoint using browser() in your when() function to debug step-by-step. ')
        }
        switch_time <- switch_time[!is.na(switch_time$switch_time),
                                   c('patient_id', 'switch_time'), drop = FALSE]
        if(nrow(switch_time) != nrow(new_treatment) ||
           !setequal(switch_time$patient_id, new_treatment$patient_id) ||
           any(is.na(switch_time$switch_time))){
          stop('In the user-defined function when(), ',
               'switch_time must be specified to all patients who switch to new treatment regimen. ',
               'NA is not allowed, too. ',
               'Set a breakpoint using browser() in your when() function to debug step-by-step. ')
        }

        m       <- match(new_treatment$patient_id, switch_time$patient_id)
        nr_pid  <- new_treatment$patient_id
        nr_trt  <- new_treatment$new_treatment
        nr_time <- switch_time$switch_time[m]

        ## a switch cannot take effect before the earliest crossover time
        enr <- patient_data$enroll_time[match(nr_pid, patient_data$patient_id)]
        bad <- (enr + nr_time) < (Tx - tol)
        if(any(bad)){
          stop('In the user-defined function when(), the switch time of patient(s) <',
               paste0(head(nr_pid[bad], 10), collapse = ', '),
               '> predates the earliest crossover time (', Tx,
               '). enroll_time + switch_time must be >= the earliest crossover time. ')
        }

        idx <- match(nr_pid, patient_data$patient_id)
        patient_data$regimen_trajectory[idx] <- paste0(
          patient_data$regimen_trajectory[idx], ';', nr_trt, '@', nr_time)

        merged <- patient_data[idx, , drop = FALSE]
        merged$new_treatment                           <- nr_trt
        merged$switch_time                             <- nr_time
        merged$earliest_crossover_calendar_time        <- Tx
        merged$earliest_crossover_time_from_enrollment <- pmax(Tx - merged$enroll_time, 0)

        updated_data <- do.call(private_of(reg)$get_data_modifier(i),
                                c(list(merged), private_of(reg)$get_data_modifier_args(i)))
        isValidOutput(updated_data, 'patient_id', 'how()')
        if(any(duplicated(updated_data$patient_id))){
          stop('No duplicated patient ID is allowed in data frame returned from ',
               'user-defined function how(). ',
               'Set a breakpoint using browser() in your how() function to debug step-by-step. ')
        }
        stray <- setdiff(updated_data$patient_id, nr_pid)
        if(length(stray) > 0){
          stop('how() returned patient_id(s) not among the switching patients: <',
               paste0(head(stray, 10), collapse = ', '),
               '>. how() may only modify patients selected by what(). ')
        }

        touch_cols <- setdiff(names(updated_data),
                              c(no_touch_cols, injected_cols, 'new_treatment', 'switch_time'))
        if(!all(touch_cols %in% names(patient_data))){
          stop('The columns below must not be returned from user-defined function < how() >: \n',
               paste0(setdiff(touch_cols, names(patient_data)), collapse = ', '))
        }
        if(any(names(updated_data) %in% setdiff(no_touch_cols, 'patient_id'))){
          stop('The columns below must not be modified by user-defined function < how() >: \n',
               paste0(intersect(names(updated_data), setdiff(no_touch_cols, 'patient_id')),
                      collapse = ', '))
        }

        upd_idx    <- match(updated_data$patient_id, patient_data$patient_id)
        sw_for_upd <- nr_time[match(updated_data$patient_id, nr_pid)]

        for(col in touch_cols){
          new_vals <- updated_data[[col]]

          if(col %in% tte_cols || col %in% ep_cols){
            orig_val <- patient_data[[col]][upd_idx]
            if(col %in% tte_cols){
              post_switch <- orig_val > sw_for_upd
            }else{
              rt <- patient_data[[readout_cols[match(col, ep_cols)]]][upd_idx]
              post_switch <- (rt > sw_for_upd) &
                rt <= patient_data$dropout_time[upd_idx]
            }
            post_switch[is.na(post_switch)] <- FALSE
            if(is.numeric(new_vals) && is.numeric(orig_val)){
              differs <- abs(new_vals - orig_val) > tol
            }else{
              differs <- new_vals != orig_val
            }
            changed <- !is.na(new_vals) & (is.na(orig_val) | differs)
            illegal <- changed & !post_switch
            if(any(illegal)){
              stop('how() returned a changed value for a pre-switch/locked cell ',
                   'on endpoint <', col, '> for patient(s) <',
                   paste0(head(updated_data$patient_id[illegal], 10), collapse = ', '),
                   '>. Only post-switch outcomes may be altered. ')
            }
            keep <- !is.na(new_vals) & post_switch
          }else{
            keep <- !is.na(new_vals)
          }

          if(any(keep)) patient_data[[col]][upd_idx[keep]] <- new_vals[keep]
        }
      }

      patient_data
    },

    ## Restore the regimen to its pristine, pre-run state from the snapshot:
    ## a fresh deep clone (so the snapshot stays pristine), or NULL when no
    ## regimen was registered via add_regimen(). This undoes any crossover
    ## triplets appended in-run, preventing cross-replicate accumulation.
    reset_regimen = function(){
      if(is.null(private$.snapshot[['regimen']])){
        private$regimen <- NULL
      }else{
        private$regimen <- private$.snapshot[['regimen']]$clone(deep = TRUE)
      }
    },

    validate_arguments =
      function(name, n_patients, description, seed,
               enroller, dropout, stratification_factors, global_data,
               silent, ...){

      stopifnot(is.null(seed) || is.wholenumber(seed))
      stopifnot(is.character(name))
      stopifnot(is.character(description))
      stopifnot(is.null(stratification_factors) ||
                  is.character(stratification_factors))

      stopifnot(is.numeric(n_patients) &&
                  (length(n_patients) == 1) &&
                  is.wholenumber(n_patients))

      stopifnot(is.function(enroller))
      stopifnot(is.null(dropout) || is.function(dropout))

      if(!is.null(global_data)){

        if(!(is.list(global_data) && !is.object(global_data))){
          stop('global_data in trial() should be a plain list ',
               'with named components. ', call. = FALSE)
        }

        if(length(global_data) > 0){

          nm <- names(global_data)
          if(is.null(nm) || anyNA(nm) || any(nm == '')){
            stop('every component of global_data in trial() should be ',
                 'named. ', call. = FALSE)
          }

          if(anyDuplicated(nm) > 0){
            stop('names of components of global_data in trial() should be ',
                 'unique. Duplicated: <',
                 paste0(unique(nm[duplicated(nm)]), collapse = ', '),
                 '>. ', call. = FALSE)
          }

          is_null_entry <- vapply(global_data, is.null, logical(1))
          if(any(is_null_entry)){
            stop('component(s) <',
                 paste0(nm[is_null_entry], collapse = ', '),
                 '> of global_data in trial() cannot be NULL. ',
                 call. = FALSE)
          }

          if(holds_plain_environment(global_data)){
            stop('global_data in trial() cannot contain a plain ',
                 'environment: it cannot be protected from modification ',
                 'by reference. Use a list or an R6 object instead. ',
                 call. = FALSE)
          }

        }

      }

      stopifnot(is.logical(silent))

      ## duration was a named argument of trial() until 1.36.0. Now it would
      ## be swallowed by ... and forwarded to the enroller and dropout
      ## generators, which ignore it, so an old script keeps running with
      ## its follow-up no longer capped. Make it loud instead.
      if('duration' %in% names(list(...))){
        stop('duration is no longer an argument of trial() since ',
             'TrialSimulator 1.36.0 and must be removed. A trial ends when ',
             'its last milestone is triggered; the timing of each milestone ',
             'is determined by its triggering condition. ', call. = FALSE)
      }

    },

    ## Whenever arms are added or removed from the trial,
    ## permuted_block_randomization should be called to update the randomization
    ## plan for unenrolled patients, up to the maximum planned sample size.
    ## This function will be called by add_arms, remove_arms, etc.
    permuted_block_randomization = function(block_size = NULL){

      if(!is.null(private$get_randomization_queue())){
        message('condition check is triggered in permuted_block_randomization. ',
        ' Debug this.\n')
        stopifnot(
          length(private$get_randomization_queue()) ==
            private$get_number_unenrolled_patients())
      }

      if(private$get_number_unenrolled_patients() == 0){
        stop('All patients are enrolled. No further randomization is needed. \n',
             'If you see this message, there is probably an unexpected issue with your code. \n',
             'One known reason is that arms are added into the trial one right after one, \n',
             'e.g., calling $add_arms twice and no milestone happen in between. \n',
             'However, whenever a milestone is triggered during a trial, ',
             'patients being enrolled after the milestone time will be rolled back, ',
             'so that a new arm can be removed or added. \n',
             'Those patients will be randomized again. \n')
      }


      if(!all(is.wholenumber(private$sample_ratio))){

        ## fractional ratios force simple randomization, which cannot honor
        ## stratification; make this conflict loud rather than silent.
        if(private$has_stratification_factors() && !private$silent){
          warning('Stratified randomization is not supported when sample ',
                  'ratios are not whole numbers. Stratification factor(s) <',
                  paste0(private$get_stratification_factors(), collapse = ', '),
                  '> are ignored and unenrolled patients are randomized by ',
                  'sample() without stratification. ',
                  immediate. = TRUE)
        }

        if(!private$silent){
          message('Permuted block randomization is replaced with sample() ',
                  'as not all sample ratios are whole numbers. ',
                  'This is useful if response-adaptive randomization is adopted. ')
        }

        arm_names <- names(private$sample_ratio)
        private$randomization_queue <- sample(arm_names,
                                              size = private$get_number_unenrolled_patients(),
                                              replace = TRUE,
                                              prob = private$sample_ratio)
        private$stratum_queue <- rep('all', private$get_number_unenrolled_patients())

        if(!private$silent){
          message('Randomization is done for <',
                  private$get_number_unenrolled_patients(),
                  '> potential patients. \n')
        }

        return(invisible(NULL))
      }


      if(is.null(block_size)){
        block_size <- sum(self$get_sample_ratio())
      }

      ## create stratum and randomization queue
      if(!self$has_arm()){
        stop('No arm registered to the trial yet. Cannot randomize patients. ')
      }

      if(private$has_stratification_factors()){
        any_arm <- private$get_an_arm(self$get_arms_name()[1])
        stratum_queue <- any_arm$generate_data(private$get_number_unenrolled_patients())
        stratum_queue <-
          do.call(paste, c(stratum_queue[, private$get_stratification_factors(), drop = FALSE],
                           sep = '|')
          )

        size_per_stratum <- c(table(stratum_queue))
      }else{
        stratum_queue <- rep('all', private$get_number_unenrolled_patients())
        size_per_stratum <- c(all = private$get_number_unenrolled_patients())
      }

      arm_names <- names(private$sample_ratio)
      block <- rep(seq(private$sample_ratio), times = private$sample_ratio)
      randomization_queue <- list()
      for(str in names(size_per_stratum)){
        blocks <- rep(block, length.out = size_per_stratum[str])
        randomization_queue[[str]] <-
          lapply(
            split(blocks, ceiling(seq_along(blocks) / block_size)),
            sample
          ) %>%
          unlist() %>%
          unname()
        randomization_queue[[str]] <- arm_names[randomization_queue[[str]]]
      }

      private$randomization_queue <- rep(NA, private$get_number_unenrolled_patients())
      for(str in names(size_per_stratum)){
        private$randomization_queue[stratum_queue %in% str] <- randomization_queue[[str]]
      }

      private$stratum_queue <- stratum_queue

      stopifnot(length(private$stratum_queue) == length(private$randomization_queue))

      if(!private$silent){
        message('Randomization is done for <', length(randomization_queue),
                '> potential patients. \n')
      }
    },

    ## @description
    ## return trial data of enrolled patients at the time of this
    ## function is called
    get_trial_data = function(){
      private$trial_data
    },


    ## @description
    ## set recruitment curve when initialize a trial.
    ## @param func function to generate enrollment time. Must be
    ## \code{StaggeredRecruiter}; any other value is rejected.
    ## @param ... (optional) arguments for \code{func}.
    set_enroller = function(func, ...){

      # StaggeredRecruiter is the only supported enroller.
      if (!identical(func, StaggeredRecruiter)) {
        stop("enroller must be StaggeredRecruiter. Supply its accrual_rate via ",
             "... ; see ?StaggeredRecruiter.", call. = FALSE)
      }

      # Check that the first argument of enroller is "n"
      arg_names <- names(formals(func))
      if (length(arg_names) == 0 || arg_names[1] != "n") {
        stop("The first argument of enroller must be 'n'.")
      }

      n_ <- 2

      suppressWarnings(
        enroller_ <- DynamicRNGFunction(
          func, rng = deparse(substitute(func)), simplify = TRUE, ...)
      )

      example_data <- enroller_(n = n_)
      if(!is.vector(example_data)){
        stop('enroller must return a vector.')
      }

      if(length(example_data) != n_){
        stop('\'n\' in enroller does not work correctly.')
      }

      private$enroller <- enroller_
    },

    ## @description
    ## get function of recruitment curve
    get_enroller = function(){
      private$enroller
    },

    ## @description
    ## set distribution of drop out time when initializing a trial. This is
    ## not an adaptation method: dropout times of patients are generated
    ## when they are enrolled, so calling this function within an action
    ## function would not apply to patients already enrolled.
    ## @param func function to generate dropout time. It can be built-in
    ## function like `rexp` or customized functions.
    ## @param ... (optional) arguments for \code{func}.
    set_dropout = function(func, ...){

      arg_names <- names(formals(func))
      if (length(arg_names) == 0 || arg_names[1] != "n") {
        stop("The first argument of random number generator for dropout time must be 'n'.")
      }

      suppressWarnings(
        dropout_ <- DynamicRNGFunction(func, rng = deparse(substitute(func)),
                                       simplify = TRUE, ...)
      )

      n_ <- 2
      example_data <- dropout_(n = n_)
      if(!is.vector(example_data)){
        stop('dropout must return a vector.')
      }

      if(length(example_data) != n_){
        stop('\'n\' in dropout does not work correctly.')
      }

      private$dropout <- dropout_

    },

    ## @description
    ## get generator of dropout time
    get_dropout = function(){
      private$dropout
    },

    ## @description
    ## roll back data to current time of trial. By doing so,
    ## \code{Trial$trial_data} will be cut at current time, and data after then
    ## are deleted. However, \code{Trial$enroll_time} after current time are
    ## kept unchanged because that is planned enrollment curve.
    roll_back = function(){

      current_time <- self$get_current_time()

      td <- private$get_trial_data()
      future_mask <- td$enroll_time > current_time
      private$enroll_time <- sort(td$enroll_time[future_mask])

      ## private$get_number_patients(), i.e. private$n_patients may have been
      ## updated by calling Trials$resize() to resize the trial, in this case
      ## we need to add more enroll time into private$enroll_time from
      ## private$enroll_time_with_redundant.
      ##
      if(nrow(private$get_trial_data()) > private$get_number_patients()){

        ## The trial is resized to a smaller one. The latest planned enroll
        ## times are returned to the front of the reserve, so that they are
        ## the first to be used if the trial is resized up again.
        number_dropped <- nrow(private$get_trial_data()) - private$get_number_patients()
        number_planned <- length(private$enroll_time)
        stopifnot(number_dropped <= number_planned)

        private$enroll_time_with_redundant <-
          c(tail(private$enroll_time, number_dropped),
            private$enroll_time_with_redundant)
        private$enroll_time <- head(private$enroll_time, number_planned - number_dropped)

      }else if(nrow(private$get_trial_data()) < private$get_number_patients()){

        number_new_patients <- private$get_number_patients() - nrow(private$get_trial_data())
        if(length(private$enroll_time_with_redundant) < number_new_patients){
          stop('Debug roll_back(). ',
               'No sufficient redundant enroll time can be used when resizing the trial. ')
        }

        if(length(private$enroll_time) > 0 &&
           min(private$enroll_time_with_redundant) < max(private$enroll_time)){
          stop('Debug roll_back() if Trials$resize() is called. ',
               'Unlikely to trigger this error. ')
        }

        private$enroll_time <-
          c(private$enroll_time,
            head(private$enroll_time_with_redundant, number_new_patients))

        private$enroll_time_with_redundant <-
          private$enroll_time_with_redundant[-c(1:number_new_patients)]
      }

      past_mask <- td$enroll_time <= current_time
      past_td   <- td[past_mask, , drop = FALSE]
      private$trial_data <- past_td[order(past_td$enroll_time), , drop = FALSE]

      if(!private$silent){
        message('Trial data is rolling back to time = <', current_time, '>. \n',
                'Randomization will be carried out again for unenrolled patients. \n')
      }

    },

    ## @description
    ## return registered regimen.
    get_regimen = function(){
      private$regimen
    },

    ## @description
    ## return whether a regimen is registered
    has_regimen = function(){
      !is.null(private$regimen)
    },

    ## @description
    ## return name of trial
    get_name = function(){
      private$name
    },

    ## @description
    ## return description of trial
    get_description = function(){
      private$description
    },

    ## @description
    ## return a list of arms in the trial
    get_arms = function(){
      private$arms
    },

    ## @description
    ## get number of arms in the trial
    get_number_arms = function(){
      length(private$arms)
    },

    ## @description
    ## return an arm
    ## @param arm_name character, name of arm to be extracted
    get_an_arm = function(arm_name){
      if(!(arm_name %in% self$get_arms_name())){
        stop('<', arm_name, '> is not in the trial <', private$get_name(), '>. ')
      }

      private$get_arms()[[arm_name]]
    },

    ## @description
    ## return number of patients when planning the trial
    get_number_patients = function(){
      private$n_patients
    },

    ## @description
    ## return number of enrolled (randomized) patients
    get_number_enrolled_patients = function(){
      if(is.null(private$get_trial_data())){
        return(0)
      }
      nrow(private$get_trial_data())
    },

    ## @description
    ## return number of unenrolled patients
    get_number_unenrolled_patients = function(){
      private$get_number_patients() - private$get_number_enrolled_patients()
    },

    ## @description
    ## return stratum queue of planned but not yet enrolled patients.
    ## This function does not update stratum_queue, just return its value
    ## for debugging purpose.
    ## @param index index to be extracted. Return all queue if \code{NULL}.
    get_stratum_queue = function(index = NULL){
      if(length(private$stratum_queue) == 0){
        private$stratum_queue <- NULL
      }

      if(!is.null(index) && is.null(private$stratum_queue)){
        stop('Cannot randomize patients from empty list. ')
      }

      if(is.null(index)){ # return all
        return(private$stratum_queue)
      }
      stopifnot(max(abs(index)) <= length(private$stratum_queue))

      private$stratum_queue[index]

    },

    ## @description
    ## return randomization queue of planned but not yet enrolled patients.
    ## This function does not update randomization_queue, just return its value
    ## for debugging purpose.
    ## @param index index to be extracted. Return all queue if \code{NULL}.
    get_randomization_queue = function(index = NULL){
      if(length(private$randomization_queue) == 0){
        private$randomization_queue <- NULL
      }

      if(!is.null(index) && is.null(private$randomization_queue)){
        stop('Cannot randomize patients from empty list. ')
      }

      if(is.null(index)){ # return all
        return(private$randomization_queue)
      }
      stopifnot(max(abs(index)) <= length(private$randomization_queue))

      private$randomization_queue[index]

    },

    ## @description
    ## return enrollment time of planned but not yet enrolled patients.
    ## This function does not update enroll_time, just return its value
    ## for debugging purpose.
    ## @param index index to extract. Return all enroll time if \code{NULL}.
    get_enroll_time = function(index = NULL){

      if(length(private$enroll_time) == 0){
        private$enroll_time <- NULL
      }

      if(!is.null(index) && is.null(private$enroll_time)){
        stop('Cannot enroll patients from empty list. ')
      }

      if(is.null(index)){ # return all
        return(private$enroll_time)
      }
      stopifnot(max(abs(index)) <= length(private$enroll_time))

      private$enroll_time[index]
    },

    ## @description
    ## assign new patients to pre-planned randomization queue at pre-specified
    ## enrollment time.
    ## @param n_patients number of new patients to be enrolled. If \code{NULL},
    ## all remaining patients in plan are enrolled. Error may be triggered if
    ## n_patients is greater than remaining patients as planned.
    enroll_patients = function(n_patients = NULL){

      if(!self$has_arm()){
        stop('No arm is added in the trial yet. Patient cannot be enrolled. ')
      }

      if(private$get_number_unenrolled_patients() == 0){
        if(!private$silent){
          message('Maximum planned sample size has been reached. No more patient to be enrolled. ')
        }
        return(invisible(NULL))
      }

      if(is.null(n_patients)){
        n_patients <- private$get_number_unenrolled_patients()
      }

      if(n_patients > private$get_number_unenrolled_patients()){
        stop('Cannot enroll <', n_patients, '> patients for the trial. ',
             'Only <', private$get_number_unenrolled_patients(), '> left. ')
      }

      ## update randomization plan for unenrolled patients
      private$permuted_block_randomization()

      next_enroll_arms <- private$get_randomization_queue(1:n_patients)
      next_enroll_stratums <- private$get_stratum_queue(1:n_patients)

      ## update randomization_queue and stratum_queue after enrolling new patients.
      ## randomization_queue only keeps randomization queue for future patients
      ## stratum_queue only keeps stratum queue for future patients under
      ## stratified randomization. If simple randomization is used,
      ## stratum_queue is a constant vector of "all"
      private$randomization_queue <- private$get_randomization_queue(-c(1:n_patients))
      private$stratum_queue <- private$get_stratum_queue(-c(1:n_patients))

      next_enroll_time <- private$get_enroll_time(1:n_patients)
      private$enroll_time <- private$get_enroll_time(-c(1:n_patients))

      ## create patient pool
      arms_stratums_data <- list()
      arms_in_trial <- sort(unique(next_enroll_arms))
      stratums_in_trial <- sort(unique(next_enroll_stratums))

      make_stratum <- function(dat){
        ## when fractional sample ratios bypass stratified randomization,
        ## the stratum queue is a constant 'all'; the pool must be labeled
        ## the same way or the oversampling loop below never reaches its
        ## per-stratum targets and cannot terminate.
        if(!private$has_stratification_factors() ||
           identical(stratums_in_trial, 'all')){
          return(rep('all', nrow(dat)))
        }else{
          return(
            do.call(paste,
                    c(dat[, private$get_stratification_factors(),
                                   drop = FALSE],
                      sep = '|'))
          )
        }
      }

      ## Fast path without stratification (the common case): one pool per
      ## arm is always sufficient (generate_data() returns at least 1.1x the
      ## target), so the per-stratum bookkeeping of the general path below
      ## (table/merge/split/bind_rows) is skipped. Generator and dropout
      ## calls are made in exactly the same order and with the same sizes as
      ## on the general path, so the random number stream is unchanged.
      no_stratification <- !private$has_stratification_factors() ||
        identical(stratums_in_trial, 'all')

      if(no_stratification){
        n_enrolled <- private$get_number_enrolled_patients()
        for(i in seq_along(arms_in_trial)){
          arm <- arms_in_trial[i]
          patients_index <- which(next_enroll_arms == arm)
          n_patients_in_arm <- length(patients_index)
          ## The pool size max(ceiling(n * 1.1), 20) matches the request
          ## made by the general path's stratified sampling loop, so the
          ## generator's random draws (and therefore the trial output for
          ## a given seed) are identical to those produced by 1.35.0 and
          ## earlier. The over-sampling and the floor of 20 are otherwise
          ## unnecessary on this path: generate_data() always returns the
          ## requested number of rows, and there is no outer loop whose
          ## iterations they would reduce.
          patient_pool <- private$get_an_arm(arm)$generate_data(
            max(ceiling(n_patients_in_arm * 1.1), 20))
          arms_stratums_data[[arm]] <- cbind(
            data.frame(
              patient_id = n_enrolled + patients_index,
              arm = arm,
              enroll_time = next_enroll_time[patients_index],
              dropout_time = private$get_dropout()(n = n_patients_in_arm)
            ),
            patient_pool[seq_len(n_patients_in_arm), , drop = FALSE]
          )
        }
      }else{
        for(i in seq_along(arms_in_trial)){
          arm <- arms_in_trial[i]
          n_patients_in_arm <- sum(next_enroll_arms %in% arm)
          tbl <- table(next_enroll_stratums[next_enroll_arms %in% arm])
          target_size_per_stratum <- data.frame(
            stratum     = names(tbl),
            target_size = as.integer(tbl),
            stringsAsFactors = FALSE
          )

          patient_pool <- NULL
          prop <- 1.1
          min_sample_size <- 20
          while(TRUE){
            new_sets <- private$get_an_arm(arm)$generate_data(max(ceiling(n_patients_in_arm * prop), min_sample_size))
            new_sets$stratum <- make_stratum(new_sets)
            patient_pool <- rbind(patient_pool, new_sets)

            tbl1 <- table(patient_pool$stratum)
            size_per_stratum <- data.frame(
              stratum      = names(tbl1),
              current_size = as.integer(tbl1),
              stringsAsFactors = FALSE
            )

            tmp <- merge(size_per_stratum, target_size_per_stratum, by = 'stratum', all.y = TRUE)
            tmp$current_size[is.na(tmp$current_size)] <- 0
            if(with(tmp, all(current_size >= target_size))){
              break
            }
            prop <- ifelse(any(tmp$current_size <= 10), 1, .2)
            min_sample_size <- with(tmp, max((target_size - current_size) * 3, 10))
          }

          col_idx <- which(names(patient_pool) == 'stratum')
          patient_pool <- split(
            patient_pool[, -col_idx, drop = FALSE],
            patient_pool$stratum
          )

          arms_stratums_data[[arm]] <- list()
          for(j in seq_along(stratums_in_trial)){
            stratum <- stratums_in_trial[j]
            patients_index <- which(next_enroll_arms %in% arm &
                                      next_enroll_stratums %in% stratum)

            n_patients_in_arm_stratum <- length(patients_index)
            if(n_patients_in_arm_stratum == 0){
              next
            }

            stopifnot(target_size_per_stratum$target_size[target_size_per_stratum$stratum == stratum] == n_patients_in_arm_stratum)

            arms_stratums_data[[arm]][[stratum]] <-
              data.frame(
                patient_id = private$get_number_enrolled_patients() + patients_index,
                arm = arm,
                enroll_time = next_enroll_time[patients_index],
                dropout_time = private$get_dropout()(n = n_patients_in_arm_stratum)
              )

            arms_stratums_data[[arm]][[stratum]] <-
              cbind(
                arms_stratums_data[[arm]][[stratum]],
                patient_pool[[stratum]][1:n_patients_in_arm_stratum, ]
              )

          }

          arms_stratums_data[[arm]] <- bind_rows(arms_stratums_data[[arm]])
        }
      }

      patient_data <- do.call(rbind, arms_stratums_data)
      patient_data <- patient_data[order(patient_data$enroll_time), , drop = FALSE]
      rownames(patient_data) <- NULL

      if(private$has_regimen()){
        ## apply all registered regimen triplets (enrollment-time T=0 triplets
        ## and any milestone crossover triplets) to the freshly generated batch.
        patient_data <- private$apply_regimens(
          patient_data,
          seq_len(private_of(private$get_regimen())$get_number_treatment_allocator()))
      }

      private$trial_data <- bind_rows(private$get_trial_data(), patient_data)
      ## newly generated trial data are censored at dropout time only:
      ## non-tte endpoints are NA if readout time is after dropout time,
      ## and tte endpoints are censored at dropout time. No administrative
      ## censoring here: it happens in lock_data() at the time of each
      ## milestone, and through adaptations such as stop_followup().
      private$censor_trial_data(censor_at = Inf)

      if(!private$silent){
        message('Data of <', n_patients,
                '> potential patients are generated for the trial with <',
                private$get_number_arms(), '> arm(s) <',
                paste0(self$get_arms_name(), collapse = ", "), '>. \n')#,
                # 'Depending on the scenarios, ',
                # 'some of those patients may be eventually enrolled \n',
                # 'and used in data lock, \n',
                # 'while some will be abandoned and re-generated ',
                # '(e.g. arm is removed or added). \n')
      }

    },

    ## @description
    ## set current time of a trial. Any data collected before could not be
    ## changed. private$now should be set after a milestone is triggered
    ## (through Milestones class, futility, interim, etc), an arm is added or
    ## removed at a milestone
    ## @param time current calendar time of a trial.
    set_current_time = function(time){
      stopifnot(time >= 0)
      if(time < private$now){
        stop('Internal error: trial clock cannot move backward (current time = ',
             round(private$now, 2), ', attempted = ', round(time, 2), '). ',
             'This should have been caught when locking data. ',
             'Please report it at https://github.com/zhangh12/TrialSimulator/issues. ')
      }
      attributes(time) <- NULL
      private$now <- time
    },

    ## @description
    ## truncate regimen trajectories to the switches that have happened by a
    ## calendar lock time, and count those switches. Used by lock_data().
    ##
    ## A trajectory is a string "arm@0;trt1@t1;trt2@t2;...", one entry per
    ## treatment segment, where t is the switch time from enrollment (see
    ## apply_regimens()). '@' and ';' are reserved for this encoding: arm()
    ## rejects names containing either, and apply_regimens() rejects such
    ## values of new_treatment, so the text after the '@' of an entry is
    ## always its time.
    ##
    ## Non-switchers have the single entry "arm@0", which always survives,
    ## so only the (usually small) switcher subset is processed, and all
    ## switchers at once: their trajectories are split into one long vector
    ## of entries, `owner` records which switcher each entry belongs to, and
    ## `happened` marks entries whose switch time is before the lock time.
    ## The first entry "arm@0" is always kept, so n_switches is the number
    ## of kept entries minus 1.
    ##
    ## @param trajectory character vector, one trajectory per patient.
    ## @param enroll_time numeric vector, enrollment time of the same patients.
    ## @param lock_time numeric. Calendar time at which data is locked.
    ## @return a list with `trajectory`, the truncated trajectories, and
    ## `n_switches`, an integer vector.
    truncate_regimen_trajectory = function(trajectory, enroll_time, lock_time){

      stopifnot(length(trajectory) == length(enroll_time))
      n_switches <- integer(length(trajectory))

      switchers <- grep(';', trajectory, fixed = TRUE)
      if(length(switchers) > 0){
        entries_per_patient <- strsplit(trajectory[switchers], ';', fixed = TRUE)
        entries  <- unlist(entries_per_patient, use.names = FALSE)
        owner    <- rep.int(seq_along(entries_per_patient), lengths(entries_per_patient))
        ## an entry is "name@time": a non-empty name, exactly one '@', a
        ## numeric time. at < 2 catches a missing '@' or an empty name; a
        ## second '@' or a non-numeric time makes as.numeric() return NA.
        at    <- regexpr('@', entries, fixed = TRUE)
        times <- suppressWarnings(as.numeric(substring(entries, at + 1L)))
        malformed <- at < 2L | is.na(times)
        if(any(malformed)){
          stop('Internal error: malformed regimen_trajectory entries <',
               paste0(head(entries[malformed], 5), collapse = ', '),
               '>. Please report it at https://github.com/zhangh12/TrialSimulator/issues. ')
        }
        happened <- enroll_time[switchers][owner] + times <= lock_time

        ## the first entry of every switcher must survive; it is "arm@0",
        ## and locked data only holds patients enrolled by the lock time
        first_entry <- c(1L, head(cumsum(lengths(entries_per_patient)), -1) + 1L)
        if(!all(happened[first_entry])){
          stop('Internal error: the initial segment of a regimen_trajectory ',
               'was dropped when locking data. ',
               'Please report it at https://github.com/zhangh12/TrialSimulator/issues. ')
        }

        n_switches[switchers] <- tabulate(owner[happened], nbins = length(switchers)) - 1L
        ## factor levels keep a group for a switcher whose switches all
        ## happen after the lock time, so vapply() returns one string per
        ## switcher in the original order
        trajectory[switchers] <- vapply(
          split(entries[happened], factor(owner[happened], levels = seq_along(switchers))),
          paste, character(1), collapse = ';')
      }

      list(trajectory = trajectory, n_switches = n_switches)
    },

    ## @description
    ## reduce subset conditions (a list of quosures captured from ... of a
    ## milestone condition) to a logical row mask on a data frame, with the
    ## semantics of dplyr::filter(): conditions are combined with & and a row
    ## is dropped when any condition is NA. Used by the lock-time fast paths
    ## so that filtered conditions reuse the C++ helpers instead of building
    ## the per-endpoint event tables of get_event_tables(). Errors are
    ## re-signaled with the same message as the R path.
    ##
    ## @param data a data frame (trial data).
    ## @param conditions a list of quosures.
    filter_mask = function(data, conditions){
      tryCatch({
        filter_conditions_mask(data, conditions)
      },
      error = function(e){
        self$save(e$message, 'error_message', overwrite = TRUE)
        stop('Error in filtering data for table of event count. ',
             'Please check condition in ..., ',
             'which should be compatible with dplyr::filter. ')
      })
    },

    ## @description
    ## count accumulative number of events (for TTE) or non-missing samples (otherwise) over
    ## calendar time (enroll time + tte for TTE, or enroll time + readout otherwise)
    ##
    ## @param arms a vector of arms' name on which the event tables are created.
    ## if \code{NULL}, all arms in the trial will be used.
    ## @param ... subset conditions compatible with \code{dplyr::filter}.
    ## Event tables will be counted on subset of trial data only.
    get_event_tables = function(arms = NULL, ...){

      if(is.null(arms)){
        arms <- self$get_arms_name()
      }

      ## arm_time holds every arm ever added in the current replicate, so
      ## arms removed within the trial (including those added within the
      ## trial, which the run-start snapshot does not hold) pass this check.
      if(!all(arms %in% names(private$arm_time))){
        stop('Arm(s) <',
             paste0(setdiff(arms, names(private$arm_time)), collapse = ', '),
             '> have never been in the trial, debug Trial$get_event_tables ',
             'or report an issue. ')
      }

      trial_data <- private$get_trial_data()
      trial_data <- trial_data[trial_data$arm %in% arms, , drop = FALSE]

      ## Note: ...length() can report >0 when callers splice an empty list of
      ## quosures with !!!. Use enquos() to test for real filter expressions.
      if(length(rlang::enquos(...)) > 0L){
        trial_data <- tryCatch({
          trial_data %>% dplyr::filter(...)
        },
        error = function(e){
          self$save(e$message, 'error_message', overwrite = TRUE)
          stop('Error in filtering data for table of event count. ',
               'Please check condition in ..., ',
               'which should be compatible with dplyr::filter. ')
        })
      }

      n_rows <- nrow(trial_data)
      event_counts <- list()

      ## add event count for patient_id
      ## patient_id: sorted by enroll_time
      ord <- order(trial_data$enroll_time)
      event_counts[['patient_id']] <- data.frame(
        patient_id    = trial_data$patient_id[ord],
        arm           = trial_data$arm[ord],
        enroll_time   = trial_data$enroll_time[ord],
        calendar_time = trial_data$enroll_time[ord],
        n_events      = seq_len(n_rows),
        stringsAsFactors = FALSE
      )

      ## add event counts for time-to-event endpoints
      event_cols <- grep('_event$', names(trial_data), value = TRUE)
      for(event_col in event_cols){
        tte_col <- gsub('_event$', '', event_col)
        cal_time <- trial_data$enroll_time + trial_data[[tte_col]]
        ord      <- order(cal_time)
        event_counts[[tte_col]] <- data.frame(
          patient_id    = trial_data$patient_id[ord],
          arm           = trial_data$arm[ord],
          enroll_time   = trial_data$enroll_time[ord],
          calendar_time = cal_time[ord],
          n_events      = cumsum(trial_data[[event_col]][ord]),
          stringsAsFactors = FALSE
        )
      }

      ## add event counts for non-time-to-event endpoints
      readout_cols <- grep('_readout$', names(trial_data), value = TRUE)
      for(readout_col in readout_cols){
        ep_col <- gsub('_readout$', '', readout_col)
        valid    <- !is.na(trial_data[[ep_col]])
        td_sub   <- trial_data[valid, , drop = FALSE]
        cal_time <- td_sub$enroll_time + td_sub[[readout_col]]
        ord      <- order(cal_time)
        m        <- nrow(td_sub)
        event_counts[[ep_col]] <- data.frame(
          patient_id    = td_sub$patient_id[ord],
          arm           = td_sub$arm[ord],
          enroll_time   = td_sub$enroll_time[ord],
          calendar_time = cal_time[ord],
          n_events      = seq_len(m),
          stringsAsFactors = FALSE
        )
      }

      event_counts

    },

    ## @description
    ## return names of locked data
    get_locked_data_name = function(){
      names(private$locked_data)
    },

    ## @description
    ## return number of events at lock time of milestones
    ## @param milestone_name names of triggered milestones. Use all triggered milestones
    ## if \code{NULL}.
    get_event_number = function(milestone_name = NULL){
      if(is.null(milestone_name)){
        milestone_name <- private$get_locked_data_name()
      }

      n_events <- NULL
      lock_time <- NULL
      for(milestone in milestone_name){
        lock_time <- c(lock_time,
                       attr(self$get_locked_data(milestone), 'lock_time')[1])
        n_events <- bind_rows(n_events,
                              attr(attr(self$get_locked_data(milestone), 'lock_time'), 'n_events'))
      }

      n_events <- n_events %>%
        mutate(lock_time = lock_time) %>%
        mutate(milestone_name = milestone_name) %>%
        arrange(lock_time)

      n_events
    },

    ## @description
    ## save time of a new milestone.
    ## @param milestone_time numeric. Time of new milestone.
    ## @param milestone_name character. Name of new milestone.
    save_milestone_time = function(milestone_time, milestone_name){
      if(milestone_name %in% names(private$milestone_time)){
        stop('Time of milestone <', milestone_name, '> has already been saved before. ')
      }

      if(length(private$milestone_time) > 0){
        if(any(private$milestone_time > milestone_time)){
          en <- names(private$milestone_time)[private$milestone_time > milestone_time]
          et <- private$milestone_time[private$milestone_time > milestone_time]
          stop('New milestone <', milestone_name, '> (time = ', round(milestone_time, 2),
               ') happens before milestones <',
               paste0(en, ' (time = ', round(et, 2), ')', collapse = ', '), '>. \n',
               'A possible reason is mis-specification of milestone order or triggering conditions. \n',
               'Use seed = <', private$get_seed(), '> to debug it. ')
        }
      }

      private$milestone_time[milestone_name] <- milestone_time
    },

    ## @description
    ## return the sample ratio (per-arm numbers) in effect at a triggered
    ## milestone, as recorded by lock_data() right before the milestone's
    ## action function executed.
    ## @param milestone_name character. Name of a triggered milestone.
    get_sample_ratio_at_milestone = function(milestone_name){
      if(!(milestone_name %in% names(private$sample_ratio_at_milestone))){
        stop('No sample ratio is recorded at milestone <', milestone_name,
             '>. Make sure that the milestone has been triggered. ')
      }
      private$sample_ratio_at_milestone[[milestone_name]]
    },

    ## @description
    ## censor trial data at calendar time and dropout time. Patients to be
    ## censored are
    ## selected by \code{selected_arms}, \code{enrolled_before} and conditions
    ## in \code{...}; all of them are combined with AND. Although
    ## \code{selected_arms} and \code{enrolled_before} can be equally
    ## expressed through \code{...} (i.e., \code{arm \%in\% selected_arms},
    ## \code{enroll_time <= enrolled_before}), they are kept as dedicated
    ## arguments on purpose: they are evaluated in base R, while conditions in
    ## \code{...} go through \code{dplyr::filter}, which is measurably slower.
    ## Internal calls on simulation hot paths (\code{enroll_patients},
    ## \code{remove_arms}, \code{crossover},
    ## \code{stop_followup}) therefore use the two dedicated arguments only;
    ## \code{...} is reserved for user-specified conditions, e.g., those
    ## forwarded from \code{stop_followup}.
    ##
    ## Because \code{selected_arms} and \code{enrolled_before} follow
    ## \code{...} in the argument list, they must always be passed by name.
    ## This prevents unnamed filter conditions forwarded through \code{...}
    ## from being positionally matched to them.
    ## @param censor_at calendar time of administrative censoring. Events
    ## after it are censored at it and non-tte readouts after it are set to
    ## \code{NA}. No default: callers must state it. Two kinds of censoring
    ## are applied by this function: dropout censoring, which is relative to
    ## each patient's enrollment and is always applied, and administrative
    ## censoring at the calendar time \code{censor_at}. Set
    ## \code{censor_at = Inf} to apply dropout censoring only, i.e., no
    ## administrative censoring (e.g., right after new patients are
    ## generated); the administrative step is skipped entirely in that case.
    ## @param selected_arms censoring is applied to selected arms (e.g.,
    ## removed arms) only. If \code{NULL}, it will be set to all available arms
    ## in trial data. Otherwise, censoring is applied to user-specified arms only.
    ## This is necessary because number of events/sample size in removed arms
    ## should be fixed unchanged since corresponding milestone is triggered. In that
    ## case, one can update trial data by something like
    ## \code{censor_trial_data(censor_at = milestone_time, selected_arms = removed_arms)}.
    ## @param enrolled_before censoring is applied to patients enrolled at or
    ## before a specific calendar time, \code{Inf} (no cutoff) by default.
    ## \code{stop_followup} uses it to freeze the cohort enrolled by the
    ## current milestone, e.g., to keep their follow-up at the originally
    ## planned end of the trial after the trial is extended at an unblinded
    ## interim analysis, so that patients enrolled later are the only ones
    ## affected by the adaptation. Censoring is monotone, so repeated calls
    ## with later cutoffs are safe.
    ## @param ... subset conditions compatible with \code{dplyr::filter},
    ## further restricting the patients to be censored in addition to
    ## \code{selected_arms} and \code{enrolled_before}. When
    ## \code{selected_arms} and \code{enrolled_before} take their default
    ## values, i.e., all arms and no enrollment cutoff, conditions in
    ## \code{...} alone determine the patients to be censored. If, in
    ## addition, no condition is provided in \code{...}, all patients in
    ## trial data are censored. When \code{...} is empty, \code{dplyr} is
    ## not invoked at all.
    censor_trial_data = function(censor_at, ...,
                                 selected_arms = NULL, enrolled_before = Inf){

      stopifnot(is.numeric(censor_at), length(censor_at) == 1, !is.na(censor_at))
      calendar_censoring <- is.finite(censor_at)

      trial_data <- private$get_trial_data()

      if(is.null(selected_arms)){
        selected_arms <- unique(trial_data$arm)
      }

      event_cols <- grep('_event$', names(trial_data), value = TRUE)
      readout_cols <- grep('_readout$', names(trial_data), value = TRUE)

      ## base R: precompute the arm/enroll mask once (shared by all endpoint loops)
      sel <- (trial_data$arm %in% selected_arms) & (trial_data$enroll_time <= enrolled_before)

      ## conditions in ... (if any) further restrict the selection. This is
      ## the only branch that touches dplyr; internal callers pass only the
      ## base-R arguments above, so simulation hot paths never enter it.
      if(length(rlang::enquos(...)) > 0L){
        sel <- sel & tryCatch({
          indexed <- trial_data
          indexed$.row_index_for_censoring <- seq_len(nrow(indexed))
          kept <- indexed %>% dplyr::filter(...)
          seq_len(nrow(trial_data)) %in% kept$.row_index_for_censoring
        },
        error = function(e){
          self$save(e$message, 'error_message', overwrite = TRUE)
          stop('Error in filtering data for censoring. ',
               'Please check condition in ... (most likely of trial$stop_followup()), ',
               'which should be compatible with dplyr::filter. ')
        })
      }

      for(event_col in event_cols){
        tte_col <- gsub('_event$', '', event_col)
        ## dropout censoring: event falls after dropout
        drop_mask <- sel & (trial_data[[tte_col]] > trial_data$dropout_time)
        trial_data[[event_col]][drop_mask] <- 0L
        trial_data[[tte_col]][drop_mask]   <- trial_data$dropout_time[drop_mask]
        if(calendar_censoring){
          ## administrative censoring: event falls after censor_at
          cal_time  <- trial_data$enroll_time + trial_data[[tte_col]]
          late_mask <- sel & (cal_time > censor_at)
          trial_data[[event_col]][late_mask] <- 0L
          trial_data[[tte_col]][late_mask]   <- censor_at - trial_data$enroll_time[late_mask]
          ## defensive clip (censor_at - enroll_time can be negative for patients not yet enrolled)
          neg_mask <- trial_data[[tte_col]] < 0
          trial_data[[tte_col]][neg_mask] <- 0
        }
      }

      for(readout_col in readout_cols){
        ep_col <- gsub('_readout$', '', readout_col)
        ## dropout censoring
        drop_mask <- sel & (trial_data[[readout_col]] > trial_data$dropout_time)
        trial_data[[ep_col]][drop_mask] <- NA
        if(calendar_censoring){
          ## administrative censoring: readout falls after censor_at
          cal_time  <- trial_data$enroll_time + trial_data[[readout_col]]
          late_mask <- sel & (cal_time > censor_at)
          trial_data[[ep_col]][late_mask] <- NA
        }
      }

      ## sort once at the end (dplyr version re-sorted inside every loop iteration)
      private$trial_data <- trial_data[order(trial_data$enroll_time), , drop = FALSE]
      rownames(private$trial_data) <- NULL
    },

    ## @description
    ## calculate independent increments from a given set of milestones
    ## @param formula An object of class \code{formula} that can be used with
    ## \code{survival::coxph}. Must consist \code{arm} and endpoint in \code{data}.
    ## No covariate is allowed. Stratification variables are supported and can be
    ## added using \code{strata(...)}.
    ## @param placebo character. String of placebo in trial's locked data.
    ## @param milestones a character vector of milestone names in the trial, e.g.,
    ## \code{listener$get_milestone_names()}.
    ## @param alternative a character string specifying the alternative hypothesis,
    ## must be one of \code{"greater"} or \code{"less"}. No default value.
    ## \code{"greater"} means superiority of treatment over placebo is established
    ## by an hazard ratio greater than 1 when a log-rank test is used.
    ## @param planned_info a vector of planned accumulative number of event of
    ## time-to-event endpoint. It is named by milestone names.
    ## Note: \code{planned_info} can also be a character
    ## \code{"oracle"} so that planned number of events are set to be observed
    ## number of events, in that case inverse normal z statistics equal to
    ## one-sided logrank statistics. This is for the purpose of debugging only.
    ## In formal simulation, \code{"oracle"} should not be used if adaptation
    ## is present. Pre-fixed \code{planned_info} should be used to create
    ## weights in combination test that controls the family-wise error rate
    ## in the strong sense.
    ## @param ... subset condition that is compatible with \code{dplyr::filter}.
    ## \code{survdiff} will be fitted on this subset only to compute one-sided
    ## logrank statistics. It could be useful when a
    ## trial consists of more than two arms. By default it is not specified,
    ## all data will be used to fit the model.
    ##
    ## @return
    ## This function returns a data frame with columns:
    ## \describe{
    ## \item{\code{p_inverse_normal}}{one-sided p-value for inverse normal test
    ## based on logrank test (alternative hypothesis: risk is higher in placebo arm).
    ## Accumulative data is used. }
    ## \item{\code{z_inverse_normal}}{z statistics of \code{p_inverse_normal}.
    ## Accumulative data is used. }
    ## \item{\code{p_lr}}{one-sided p-value for logrank test
    ##  (alternative hypothesis: risk is higher in placebo arm).
    ## Accumulative data is used. }
    ## \item{\code{z_lr}}{z statistics of \code{p_lr}.
    ## Accumulative data is used. }
    ## \item{\code{info}}{observed accumulative event number. }
    ## \item{\code{planned_info}}{planned accumulative event number. }
    ## \item{\code{info_pbo}}{observed accumulative event number in placebo. }
    ## \item{\code{info_trt}}{observed accumulative event number in treatment arm. }
    ## \item{\code{wt}}{weights in \code{z_inverse_normal}. }
    ## }
    ##
    ## @examples
    ##
    ## \dontrun{
    ## trial$independentIncrement(Surv(pfs, pfs_event) ~ arm, 'pbo',
    ##                            listener$get_milestone_names(),
    ##                            'less', 'oracle')
    ## }
    independentIncrement = function(formula, placebo, milestones, alternative,
                                    planned_info,
                                    ...){

      if(!identical(planned_info, 'oracle') && length(milestones) != length(planned_info)){
        stop('milestones and planned_info should be of same length. ')
      }

      ## by doing this, milestones in function argument can be in arbitrary order
      milestone_time <- sort(self$get_milestone_time(milestones))
      milestones <- names(milestone_time)

      info <- c() ## observed accumulated events
      lr <- c() ## one-sided log rank statistics
      lr_p <- c() ## one-sided log rank p-values (including zero-variance policy)
      info_pbo <- c()
      info_trt <- c()
      plan_best_info <- ifelse(identical(planned_info, 'oracle'), TRUE, FALSE)
      if(plan_best_info){
        planned_info <- c()
      }else{
        ## make it accumulative
        planned_info <- planned_info[milestones] %>% cumsum()
      }


      ## Get label of treated arm from subset data (through ...)
      ## We need this label to call Trials$get_arm_removal_time

      # Prepare the data based on condition in ...
      analysis_set <- if(...length() == 0){
        self$get_locked_data(tail(milestones, 1))
      }else{
        tryCatch({
          self$get_locked_data(tail(milestones, 1)) %>% dplyr::filter(...)
        },
        error = function(e){
          self$save(e$message, 'error_message', overwrite = TRUE)
          stop('Error when filtering data in independentIncrement(). ',
               'Please check condition in ..., ',
               'which should be compatible with dplyr::filter. ')
        })
      }

      trt_arm <- setdiff(unique(analysis_set$arm), placebo)
      if(length(trt_arm) == 0){
        stop('No treatment arm can be used in independentIncrement(). ',
             'Check your ... argument. ')
      }

      if(length(trt_arm) > 1){
        stop('More than one treatment arm <',
             paste0(trt_arm, collapse = ', '),
             '> are passed into independentIncrement(). ',
             'Check your ... argument. ')
      }

      rm(analysis_set)

      n_pbo <- c()
      n_trt <- c()
      trt_str <- c()
      milestone_name <- c()
      for(i in seq_along(milestones)){
        milestone_name[i] <- milestones[i]

        ## We assume that placebo and only one treated arm are used in independentIncrement
        ## thus lr_fit should be a data frame of one row
        lr_fit <- fitLogrank(formula, placebo, self$get_locked_data(milestones[i]),
                             alternative, ..., tidy = FALSE)
        if(nrow(lr_fit) > 1){
          stop('Trials$independentIncrement() should be applied to one treated arm at a time. ',
               'Check the entry where you call independentIncrement(). ',
               'Usually you can use its subsetting argument ... to meet this assumption/requirement. ')
        }

        info[i] <- lr_fit$info
        lr[i] <- lr_fit$z
        lr_p[i] <- lr_fit$p
        info_pbo[i] <- lr_fit$info_pbo
        info_trt[i] <- lr_fit$info_trt

        n_pbo[i] <- lr_fit$n_pbo
        n_trt[i] <- lr_fit$n_trt
        trt_str[i] <- lr_fit$arm

        if(plan_best_info){
          planned_info[i] <- lr_fit$info
        }
      }

      names(info) <- milestones

      if(any(diff(planned_info) < 0)){
        stop('milestones and planned_info should be in the same order. ')
      }

      if(any(diff(info) < 0)){
        stop('Debug this as info should be non-decreasing. ')
      }

      ii <- c() ## independent increments
      wt <- c() ## weight in inverse normal statistics
      inverse_normal <- c() ## inverse normal test statistics

      stage_info <- c()
      stage_n_pbo <- c()
      stage_n_trt <- c()
      for(i in seq_along(info)){
        if(i == 1){
          wt[i] <- sqrt(planned_info[i])
          ii[i] <- lr[i]
          inverse_normal[i] <- lr[i]

          stage_info[i] <- info[i]
          stage_n_pbo[i] <- n_pbo[i]
          stage_n_trt[i] <- n_trt[i]

          next
        }

        stage_info[i] <- info[i] - info[i - 1]
        stage_n_pbo[i] <- n_pbo[i] - n_pbo[i - 1]
        stage_n_trt[i] <- n_trt[i] - n_trt[i - 1]
        wt[i] <- sqrt(planned_info[i] - planned_info[i - 1])

        arm_removal_time <- private$get_arm_removal_time(arm = trt_arm)
        milestone_triggering_time <- self$get_milestone_time(milestone_name = names(info)[i])


        ## Use "<", not "<="!!
        ## When arm_removal_time == milestone_triggering_time, it means the arm
        ## is just removed from the trial at that milestone. Thus, data from the
        ## arm can still be used to update testing statistics, no need to be
        ## specified as +/-Inf
        if(arm_removal_time < milestone_triggering_time){
          ## This means this treatment arm has been removed from the trial BEFORE milestone i
          ## Set z statistic of independent increment to be an extremely value
          ## so that inverse normal combination test would always accept
          ## the neutral null hypothesis (p-value is close or equal to 1.0)
          ii[i] <- ifelse(alternative == 'greater', -Inf, Inf) ## 10 * qnorm(.Machine$double.eps) ## about -81
        }else{
          ii[i] <- (sqrt(info[i]) * lr[i] - sqrt(info[i - 1]) * lr[i - 1]) /
            sqrt(stage_info[i])
        }
        inverse_normal[i] <- sum(wt * ii) / sqrt(sum(wt^2))
      }

      p_inverse_normal <-
        if(alternative == 'greater'){
          pnorm(inverse_normal, lower.tail = FALSE)
        }else{
          pnorm(inverse_normal)
        }
      ## A zero z paired with p = 1 is fitLogrank()'s explicit marker for an
      ## undefined zero-variance statistic, rather than an observed z of zero.
      p_inverse_normal[lr == 0 & lr_p == 1] <- 1

      ret <-
        data.frame(
          milestone = milestone_name,
          milestone_time = unname(milestone_time),
          p_inverse_normal = p_inverse_normal,
          z_inverse_normal = inverse_normal,
          p_logrank = lr_p,
          z_logrank = lr,
          info = info,
          planned_info = planned_info,
          info_pbo = info_pbo,
          info_trt = info_trt,
          wt = wt,
          z_ii = ii, # stage-wise, independent increment
          n_pbo = n_pbo,
          n_trt = n_trt,
          stage_info = stage_info,
          stage_n_pbo = stage_n_pbo,
          stage_n_trt = stage_n_trt,
          trt_str = trt_str
        )

      if(any(ret$stage_info < 30)){
        ret_ <- ret %>%
          dplyr::filter(stage_info < 30) %>%
          dplyr::select(milestone, milestone_time, planned_info, info, stage_info, stage_n_pbo, stage_n_trt, trt_str)

        warning('In the arm(s) <',
                paste0(unique(ret_$trt_str), collapse = ', '),
                '>, stage-wise information (number of events) are lower than 30 (see stage_* below). \n',
                'Make sure that such a low stage-wise information is sufficient to maintain normality of independent increments of logrank statistics. ',
                immediate. = TRUE)
        message(paste0(capture.output(ret_), collapse = "\n"))
        message("\033[31m>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>\033[0m\n")
      }

      ret
    },

    ## @description
    ## return random seed
    get_seed = function(){
      private$seed
    },

    ## @description
    ## return a snapshot of a trial before it is executed.
    get_snapshot_copy = function(){
      private$.snapshot
    },

    ## @description
    ## make a snapshot before running a trial. This can be useful when
    ## resetting a trial. This is only called when initializing a `Trial`
    ## object, when arms have not been added yet.
    make_snapshot = function() {

      private$.snapshot <- list()

      for(field in names(private)){
        ## R6 locks the binding of every member DEFINED as a function in the
        ## class (i.e., methods) and never locks data fields, so
        ## bindingIsLocked() separates the two exactly: methods are skipped
        ## (restoring them in reset() would fail on the locked binding),
        ## while fields declared as NULL that hold a function at run time,
        ## such as enroller/dropout, are unlocked and correctly snapshotted
        ## (an is.function() test would misclassify them as methods).
        if(field == '.snapshot' || bindingIsLocked(field, private)){
          next
        }
        ## single-bracket list assignment keeps NULL-valued fields in the
        ## snapshot; `[[<-` would silently drop them, leaving reset() to
        ## depend on its explicit re-null list for every such field
        private$.snapshot[field] <- list(private[[field]])
      }

    },

    ## @description
    ## save time when an arm is added to the trial
    ## @param arm name of added arm.
    ## @param time time when an arm is added.
    set_arm_added_time = function(arm, time){
      if(!is.null(private$arm_time[[arm]][['time_added']])){
        stop('The time the arm <', arm, '> was added to the trial has already been recorded <',
             private$arm_time[[arm]][['time_added']], '>. You cannot overwrite it. ',
             'Usually this indicates an error in your codes. ')
      }
      stopifnot(time >= 0)
      private$arm_time[[arm]][['time_added']] <- time
    },

    ## @description
    ## get time when an arm is added to the trial
    ## @param arm arm name.
    get_arm_added_time = function(arm){
      ## arm is not in the trial
      if(is.null(private$arm_time[[arm]][['time_added']])){
        if(!private$silent){
          message('Arm <', arm, '> is not in the trial. ')
        }
        return(Inf)
      }else{
        return(private$arm_time[[arm]][['time_added']])
      }
    },

    ## @description
    ## save time when an arm is removed to the trial
    ## @param arm name of removed arm.
    ## @param time time when an arm is removed.
    set_arm_removal_time = function(arm, time){
      if(!is.null(private$arm_time[[arm]][['time_removed']])){
        stop('The time the arm <', arm, '> was removed from the trial has already been recorded <',
             private$arm_time[[arm]][['time_removed']], '>. You cannot overwrite it. ',
             'Usually this indicates an error in your codes. ')
      }
      stopifnot(time >= 0)
      private$arm_time[[arm]][['time_removed']] <- time
    },

    ## @description
    ## get time when an arm is removed from the trial
    ## @param arm arm name.
    get_arm_removal_time = function(arm){
      ## arm is not in the trial
      if(is.null(private$arm_time[[arm]][['time_removed']])){
        if(!private$silent){
          # message('Arm <', arm, '> is still in the trial. ')
        }
        return(Inf)
      }else{
        return(private$arm_time[[arm]][['time_removed']])
      }
    },

    ## @description
    ## return stratification factors
    get_stratification_factors = function(){
      private$stratification_factors
    },

    ## @description
    ## has stratification factors
    has_stratification_factors = function(){
      !is.null(private$get_stratification_factors())
    },

    .snapshot = list()

  )
)
