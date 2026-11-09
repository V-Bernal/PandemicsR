
#' Gillespie Step
#'
#' Perform one Gillespie simulation step, accounting for
#' scheduled epidemic activation.
#'
#' @param params Simulation parameters.
#' @param state Current simulation state.
#' @param t Current simulation time.
#'
#' @return Updated simulation state and time.
#' @export

gillespie_step <- function(state, params, t) {

  #==========================
  # Scheduled epidemic activation
  #==========================

  activation_time <- Inf

  if (
    isTRUE(params$runEpidemic) &&
    !isTRUE(state$epidemic_started) &&
    identical(params$epi_trigger, "time") &&
    !is.null(params$epi_time)
  ) {
    activation_time <- params$epi_time
  }

  # Activation is already due
  if (activation_time <= t) {

    return(list(
      state = state,
      t = t,
      stop = FALSE,
      trigger_reached = TRUE
    ))

  }

  #==========================
  # Compute rates
  #==========================

  rates <- compute_rates(state, params)

  #==========================
  # No stochastic events possible
  #==========================

  if (rates$lambda_tot <= 0) {

    # Wait for scheduled activation if it occurs
    # before the maximum simulation time.
    if (activation_time <= params$t_max) {

      return(list(
        state = state,
        t = activation_time,
        stop = FALSE,
        trigger_reached = TRUE
      ))

    }

    return(list(
      state = state,
      t = t,
      stop = TRUE,
      reason = "No events possible",
      trigger_reached = FALSE
    ))

  }

  #==========================
  # Gillespie waiting time
  #==========================

  dt <- stats::rexp(1, rates$lambda_tot)

  event_time <- t + dt

  # Determine the next simulation boundary
  next_boundary <- min(
    activation_time,
    params$t_max
  )

  # Does the next stochastic event occur beyond
  # the activation time or maximum simulation time?
  if (event_time >= next_boundary) {

    # Epidemic activation occurs first
    if (
      activation_time <= event_time &&
      activation_time <= params$t_max
    ) {

      return(list(
        state = state,
        t = activation_time,
        stop = FALSE,
        trigger_reached = TRUE
      ))

    }

    # Maximum simulation time reached
    return(list(
      state = state,
      t = params$t_max,
      stop = TRUE,
      reason = "Maximum time reached",
      trigger_reached = FALSE
    ))

  }

  # The stochastic event occurs before either boundary
  t <- event_time

  #==========================
  # Select Social or Epidemic event
  #==========================

  u_event <- stats::runif(1)

  stopifnot(
    all(is.finite(rates$lambda_i)),
    all(rates$lambda_i >= 0),
    is.finite(rates$social_rate),
    rates$social_rate >= 0
  )

  if (u_event < rates$social_rate / rates$lambda_tot) {

    #------------------------
    # Social event
    #------------------------

    event <- sample_social_event(
      state,
      rates,
      params
    )

    if (!is.null(event)) {

      state <- apply_social_move(
        state,
        event$move,
        event$group,
        params
      )

      check_epidemic_position_indexes(state)

    }

  } else {

    #------------------------
    # Epidemic event
    #------------------------

    if (
      isTRUE(state$epidemic_started) &&
      isTRUE(params$runEpidemic)
    ) {

      state <- apply_epidemic_event(
        state,
        rates,
        params,
        t
      )

      check_epidemic_position_indexes(state)

    }

  }

  #==========================
  # Return
  #==========================

  return(list(
    state = state,
    t = t,
    stop = FALSE,
    trigger_reached = FALSE
  ))

}
