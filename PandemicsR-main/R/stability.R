#' Stability Monitoring
#'
#' Monitor simulation stability over time.
#'
#' @param monitor Stability monitoring state.
#' @param state Current simulation state.
#' @param time Current simulation time.
#'
#' @return Updated stability monitor.
#' @export
# ------------------------------------------------------------
# Stability monitoring
# ------------------------------------------------------------
create_stability_monitor <- function(
    window,
    threshold,
    trigger = "global_stability",
    trigger_time = NULL
) {

  list(
    window = window,
    threshold = threshold,
    trigger = trigger,
    trigger_time = trigger_time,
    history = list(),
    stable_windows = 0,
    is_stable = FALSE
  )
}
# create_stability_monitor <- function(
#    window = stability_window,
#     threshold = stability_threshold
# ) {
#
#   list(
#     window = window,
#     threshold = threshold,
#
#     history = list(),
#     stable_windows = 0,
#     is_stable = FALSE
#   )
# }


# ------------------------------------------------------------
# Update stability monitor
update_stability <- function(monitor, state, time) {

  # Record current metrics
  metrics <- calculate_stability_metrics(state)

  monitor$history[[length(monitor$history) + 1]] <- list(
    time = time,
    metrics = metrics
  )

  # Evaluate trigger
  if (identical(monitor$trigger, "time")) {

    monitor$is_stable <- time >= monitor$trigger_time

  } else if (identical(monitor$trigger, "global_stability")) {

    monitor$is_stable <- calculate_stability(
      monitor$history,
      window = monitor$window,
      threshold = monitor$threshold
    )
  }

  # Prune history while preserving the baseline observation
  cutoff <- time - monitor$window

  times <- vapply(
    monitor$history,
    function(x) x$time,
    numeric(1)
  )

  previous_index <- which(times <= cutoff)

  if (length(previous_index) > 0) {

    keep_from <- max(previous_index)

    monitor$history <- monitor$history[
      keep_from:length(monitor$history)
    ]
  }

  monitor
}

# update_stability <- function(
#     monitor,
#     state,
#     time
# ) {
#
#   metrics <- calculate_stability_metrics(state)
#
#   # Add current observation
#   monitor$history[[length(monitor$history) + 1]] <- list(
#     time = time,
#     metrics = metrics
#   )
#
#   # Remove observations that are no longer needed
#   cutoff <- time - monitor$window
#
#   monitor$history <- Filter(
#     function(x) x$time >= cutoff,
#     monitor$history
#   )
#
#   # Calculate stability over the window
#   monitor$is_stable <- calculate_stability(
#     monitor$history,
#     window = monitor$window,
#     threshold = monitor$threshold
#   )
#
#   monitor
# }
# ------------------------------------------------------------
# Generic metric extraction
# ------------------------------------------------------------
calculate_stability_metrics <- function(state) {

  list(
    mean_opinion = mean(state$opinions),
    n_groups = length(state$members)
  )
}

#==============
calculate_stability <- function(history, window, threshold) {

  # Need at least two observations
  if (length(history) < 2) {
    return(FALSE)
  }

  # Current observation
  current <- history[[length(history)]]

  # Find the latest observation at or before the window cutoff
  cutoff <- current$time - window

  times <- vapply(
    history,
    function(x) x$time,
    numeric(1)
  )

  previous_index <- which(times <= cutoff)

  # The complete observation window has not elapsed
  if (length(previous_index) == 0) {
    return(FALSE)
  }

  previous <- history[[max(previous_index)]]

  # Calculate change in mean opinion
  opinion_change <- abs(
    current$metrics$mean_opinion -
      previous$metrics$mean_opinion
  )

  # Check whether the number of groups is unchanged
  groups_unchanged <- (
    current$metrics$n_groups ==
      previous$metrics$n_groups
  )

  # Both conditions must hold
  is_stable <- (
    is.finite(opinion_change) &&
      opinion_change < threshold &&
      groups_unchanged
  )

  is_stable
}
