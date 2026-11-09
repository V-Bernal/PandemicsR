#' Run the simulation
#'
#' @param params Simulation parameters.
#' @export
run_simulation <- function(params) {

  #==========================
  # 1. Initialization
  #==========================

  # Network
  network_state <- init_network(params)

  # Opinions
  opinion_state <- init_opinions(params)

  # Groups
  group_state <- init_groups(
    network_state$B0,
    opinion_state$opinions,
    params
  )

  #==========================
  # Build global state
  #==========================

  state <- list(

    opinions = opinion_state$opinions,

    members = group_state$members,
    red_members = group_state$red_members,
    blue_members = group_state$blue_members,
    outsiders = group_state$outsiders,
    groups_of_individual = group_state$groups_of_individual,

    Ri = group_state$Ri,
    Bi = group_state$Bi,

    Ei_red = group_state$Ei_red,
    Ei_blue = group_state$Ei_blue,

    B = network_state$B0,
    RIG = network_state$RIG0,
    rig_dirty = FALSE,

    members0 = group_state$members,
    in_group = logical(params$n)
  )

  #==========================
  # 2. Initialize epidemic
  #==========================

  if (isTRUE(params$runEpidemic)) {

    epi <- init_epidemic(
      params,
      state$opinions,
      seed_infections = FALSE
    )

    state[names(epi)] <- epi
  }

  state$epidemic_started <- FALSE
  state$epidemic_start_time <- NA_real_

  #==========================
  # 3. Stability monitor
  #==========================

  stability_monitor <- create_stability_monitor(
    window = params$stability_window,
    threshold = params$stability_threshold,
    trigger = params$epi_trigger,
    trigger_time = params$epi_time
  )

  #==========================
  # 4. Epidemic activation helper
  #==========================

  activate_epidemic <- function(state, params, time) {

    epi <- init_epidemic(
      params,
      state$opinions,
      seed_infections = TRUE
    )

    state[names(epi)] <- epi

    state$epidemic_started <- TRUE
    state$epidemic_start_time <- time

    check_epidemic_position_indexes(state)

    state
  }

  #==========================
  # 5. Initialize stability history
  #==========================

  if (
    isTRUE(params$runEpidemic) &&
    identical(params$epi_trigger, "global_stability")
  ) {

    stability_monitor <- update_stability(
      stability_monitor,
      state,
      time = 0
    )
  }

  #==========================
  # 6. Immediate time activation
  #==========================

  if (
    isTRUE(params$runEpidemic) &&
    identical(params$epi_trigger, "time") &&
    params$epi_time <= 0
  ) {

    state <- activate_epidemic(
      state,
      params,
      time = 0
    )
  }

  #==========================
  # 7. Trackers
  #==========================

  trackers <- init_trackers(
    params,
    state$opinions
  )

  #==========================
  # 8. Gillespie loop
  #==========================

  start_time <- Sys.time()

  t <- 0
  stop_reason <- "Reached maximum time"

  while (t < params$t_max) {

    #------------------------
    # Execute Gillespie step
    #------------------------

    step <- gillespie_step(
      state,
      params,
      t
    )

    state <- step$state
    t <- step$t

    if (isTRUE(step$stop)) {
      stop_reason <- step$reason
      break
    }

    #------------------------
    # Epidemic activation
    #------------------------

    if (
      isTRUE(params$runEpidemic) &&
      !isTRUE(state$epidemic_started)
    ) {

      time_triggered <- (
        identical(params$epi_trigger, "time") &&
          isTRUE(step$trigger_reached)
      )

      stability_triggered <- FALSE

      if (identical(params$epi_trigger, "global_stability")) {

        stability_monitor <- update_stability(
          stability_monitor,
          state,
          t
        )

        stability_triggered <- isTRUE(
          stability_monitor$is_stable
        )
      }

      if (time_triggered || stability_triggered) {

        state <- activate_epidemic(
          state,
          params,
          time = t
        )
      }
    }

    #------------------------
    # Stopping criteria
    #------------------------

    stop <- check_stopping(
      state,
      params
    )

    if (isTRUE(stop$stop)) {
      stop_reason <- stop$reason
      break
    }

    #------------------------
    # Record simulation
    #------------------------

    trackers$event_counter <- trackers$event_counter + 1

    if (
      t - trackers$last_record_time >=
      trackers$record_every
    ) {

      trackers$last_record_time <- t

      trackers <- update_trackers(
        trackers,
        state,
        t,
        params
      )
    }
  }

  #==========================
  # 9. Finalize
  #==========================

  end_time <- Sys.time()

  comp_time <- end_time - start_time

  result <- finalize_output(
    state,
    trackers,
    params,
    network_state,
    stop_reason,
    t,
    comp_time,
    trackers$event_counter
  )

  return(result)
}


