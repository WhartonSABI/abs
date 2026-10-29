#!/usr/bin/env Rscript

# Fit-local acceleration of the current Bellman fitter.
# No production bindings are changed. Each fit has a fresh transition cache.
if (!exists("fit_joint_challenge_signal_mdp_1d", mode = "function")) {
  .pooling_project_root <- rprojroot::find_root(rprojroot::has_file("DESCRIPTION"))
  source(file.path(.pooling_project_root, "scripts", "load_functions.R"))
  load_abs_functions(.pooling_project_root)
}

.pooling_transition_kernels <- function(rows, current_stage, state_index,
                                        relative = FALSE) {
  total <- nrow(rows)
  empty <- list(index = integer(), weight = numeric())
  if (!total || !any(!rows$terminal)) return(rep(list(empty), 3L))
  live <- which(!rows$terminal)
  if (relative) {
    target_raw <- as.integer(current_stage) + rows$delta_raw_outs[live]
    target_stage <- collapse_mdp_stage(target_raw)
    target_key <- mdp_state_key(target_stage, rows$next_role[live])
    current_inning <- as.integer(current_stage) %/% 6L + 1L
    target_inning <- target_raw %/% 6L + 1L
    grant <- target_inning >= 10L & target_inning > current_inning
  } else {
    target_key <- rows$next_state_key[live]
    grant <- rows$extra_grant[live]
  }
  target_parts <- data.table::tstrsplit(target_key, "|", fixed = TRUE)
  target_index <- resolve_mdp_state_index(
    as.integer(target_parts[[1L]]), target_parts[[2L]],
    attr(state_index, "states"), state_index
  )
  state_count <- length(state_index)
  lapply(0:2, function(inventory) {
    next_inventory <- rep.int(as.integer(inventory), length(live))
    next_inventory[grant & next_inventory == 0L] <- 1L
    # R matrices are column-major. Inventory k is in matrix column k+1.
    linear_index <- target_index + state_count * next_inventory
    counts <- tabulate(linear_index, nbins = state_count * 3L)
    index <- which(counts > 0L)
    # Division by all rows retains the probability of termination (zero value).
    list(index = index, weight = counts[index] / total)
  })
}

.pooling_mix_kernel <- function(exact, parent, exact_weight, matrix_size) {
  index <- c(exact$index, parent$index)
  weight <- c(exact_weight * exact$weight, (1 - exact_weight) * parent$weight)
  if (!length(index)) return(list(index = integer(), weight = numeric()))
  combined <- rowsum(matrix(weight, ncol = 1L), index, reorder = TRUE)
  out_index <- as.integer(rownames(combined))
  out_weight <- as.numeric(combined)
  keep <- out_weight != 0
  stopifnot(all(out_index >= 1L & out_index <= matrix_size), all(out_weight >= 0),
            sum(out_weight) <= 1 + 1e-12)
  list(index = out_index[keep], weight = out_weight[keep])
}

.pooling_prepare_payoff_profile <- function(rows, lookups) {
  if (!nrow(rows)) return(NULL)
  groups <- list()
  structural <- which(rows$decision_mode == "structural")
  for (role in unique(rows$role[structural])) {
    for (context in unique(rows$count_state[structural][rows$role[structural] == role])) {
      index <- which(rows$decision_mode == "structural" &
        rows$role == role & rows$count_state == context)
      lookup <- lookups[[role]]
      table <- .challenge_signal_lookup_table_1d(lookup, context)
      group <- list(index = index, gain = rows$stake_G[index],
        log_gain = log(rows$stake_G[index]), context = context,
        lookup = lookup, table = table,
        optimized = inherits(lookup$prior_fit, "empirical_challenge_margin_prior_1d_fit") &&
          lookup$perception_sigma > 0)
      if (group$optimized) {
        # approxfun uses the same piecewise-linear interpolation as approx,
        # but verifies/prepares its unchanged x/y vectors only once per fit.
        group$inverse <- stats::approxfun(table$inverse_log_odds,
          table$inverse_signal, rule = 1, ties = "ordered")
        group$action <- stats::approxfun(table$signal,
          table$action_tail, rule = 2, ties = "ordered")
        group$success <- stats::approxfun(table$signal,
          table$success_tail, rule = 2, ties = "ordered")
        group$signal_bounds <- range(table$signal)
      }
      groups[[length(groups) + 1L]] <- group
    }
  }
  weight <- if ("row_weight" %in% names(rows)) as.numeric(rows$row_weight) else rep(1, nrow(rows))
  if (anyNA(weight) || any(!is.finite(weight)) || any(weight <= 0)) {
    stop("Invalid opportunity-profile weights")
  }
  list(groups = groups, rows = rows, weight = weight, weight_sum = sum(weight))
}

.pooling_payoff_profile_value <- function(profile, inventory, wait, loss) {
  if (is.null(profile) || inventory == 0L) return(wait)
  increment <- numeric(nrow(profile$rows))
  for (group in profile$groups) {
    if (!group$optimized) {
      increment[group$index] <- challenge_signal_payoff_terms_1d(group$lookup,
        gain = group$gain, inventory_loss = loss, context = group$context)$prior_expected_advantage_re
      next
    }
    if (loss == 0) {
      increment[group$index] <- pmax(0, group$table$prior_ball_rate * group$gain)
      next
    }
    threshold <- group$inverse(log(loss) - group$log_gain)
    missing <- which(!is.finite(threshold))
    if (length(missing)) for (j in missing) {
      threshold[j] <- .empirical_margin_payoff_root_scalar_1d(
        group$lookup$prior_fit, group$gain[j], loss,
        group$lookup$perception_sigma, group$table$component_weight,
        1e-10, 200L, 40L)$threshold
    }
    action <- group$action(threshold)
    success <- group$success(threshold)
    outside <- which(threshold < group$signal_bounds[1L] |
                     threshold > group$signal_bounds[2L])
    if (length(outside)) {
      action[outside] <- .empirical_margin_exact_tail_1d(group$lookup$prior_fit,
        threshold[outside], group$table$component_weight,
        group$lookup$perception_sigma, FALSE)
      success[outside] <- .empirical_margin_exact_tail_1d(group$lookup$prior_fit,
        threshold[outside], group$table$component_weight,
        group$lookup$perception_sigma, TRUE)
    }
    action <- pmin(1, pmax(0, action))
    success <- pmin(action, pmax(0, success))
    advantage <- success * group$gain - (action - success) * loss
    if (any(advantage < -2e-5)) stop("Empirical signal integration produced negative optimal advantage")
    increment[group$index] <- pmax(0, advantage)
  }
  exogenous <- which(profile$rows$decision_mode == "exogenous")
  if (length(exogenous)) {
    success <- profile$rows$exogenous_success_and_action_probability[exogenous]
    failure <- profile$rows$exogenous_action_probability[exogenous] - success
    increment[exogenous] <- success * profile$rows$stake_G[exogenous] - failure * loss
  }
  wait + sum(increment * profile$weight) / profile$weight_sum
}

fit_pooling_bellman_inner <- function(
  development_opportunities, prior_fits, effective_width,
  transition_n, profile_n = transition_n, tol = 1e-7, max_iter = 10000L,
  lookup_grid_step = 0.02, verify_operator = FALSE
) {
  strengths <- c(transition_n, profile_n)
  if (length(strengths) != 2L || anyNA(strengths) ||
      any(!is.finite(strengths)) || any(strengths < 0)) {
    stop("Transition and opportunity-profile pooling strengths must be nonnegative scalars")
  }
  opportunities <- data.table::copy(data.table::as.data.table(development_opportunities))
  opportunities[decision_mode == "structural" & stake_G <= 0, decision_mode := "passive"]
  if (is.data.frame(effective_width)) {
    effective_width <- stats::setNames(effective_width$sigma_inches, effective_width$role)
  }
  original_fit <- fit_joint_challenge_signal_mdp_1d
  original_operator <- .joint_challenge_signal_mdp_operator_1d
  original_value <- .joint_challenge_signal_opportunity_value_1d
  local <- new.env(parent = environment(original_fit))
  cache <- new.env(parent = emptyenv())
  cache$initialized <- FALSE
  cache$operator_calls <- 0L
  cache$initialization_count <- 0L
  cache$operator_difference <- NA_real_

  fast_operator <- function(fit_data, arrival_values) {
    states <- fit_data$states
    if (!cache$initialized) {
      cache$state_order <- order(states$stage, decreasing = TRUE)
      cache$profile_weight <- if (profile_n == 0) {
        as.numeric(states$n > 0L)
      } else states$n / (states$n + profile_n)
      cache$kernels <- lapply(seq_len(nrow(states)), function(i) {
        exact <- .pooling_transition_kernels(fit_data$exact_rows[[i]],
          states$stage[[i]], fit_data$state_index, relative = FALSE)
        parent <- .pooling_transition_kernels(fit_data$parent_rows[[i]],
          states$stage[[i]], fit_data$state_index, relative = TRUE)
        lapply(seq_len(3L), function(k) {
          .pooling_mix_kernel(exact[[k]], parent[[k]], states$shrink_weight[[i]],
                              nrow(states) * 3L)
        })
      })
      cache$exact_profiles <- lapply(fit_data$exact_policy_rows,
        .pooling_prepare_payoff_profile, lookups = fit_data$lookups)
      cache$parent_profiles <- lapply(fit_data$parent_policy_rows,
        .pooling_prepare_payoff_profile, lookups = fit_data$lookups)
      cache$initialized <- TRUE
      cache$initialization_count <- cache$initialization_count + 1L
      if (isTRUE(verify_operator)) {
        # A deterministic nonconstant, inventory-monotone arrival matrix checks
        # same-stage edges, relative remapping, replenishment and terminal mass.
        probe <- outer(seq_len(nrow(states)) / (10 * nrow(states)), 0:2, "+")
        dimnames(probe) <- dimnames(arrival_values)
        probe_fast <- fast_operator(fit_data, probe)
        if (transition_n == profile_n) {
          probe_original <- original_operator(fit_data, probe)
          cache$operator_difference <- max(abs(c(
            probe_fast$arrival - probe_original$arrival,
            probe_fast$continuation - probe_original$continuation)))
          stopifnot(cache$operator_difference < 1e-11)
        }
      }
    }
    cache$operator_calls <- cache$operator_calls + 1L
    continuation <- matrix(0, nrow = nrow(states), ncol = 3L,
      dimnames = list(states$state_key, as.character(0:2)))
    updated <- arrival_values
    # Preserve production Gauss-Seidel ordering: continuation is computed with
    # currently updated rows, then all inventories for this state are updated.
    for (i in cache$state_order) {
      for (k in seq_len(3L)) {
        kernel <- cache$kernels[[i]][[k]]
        continuation[i, k] <- sum(kernel$weight * updated[kernel$index])
      }
      profile_weight <- cache$profile_weight[[i]]
      for (inventory in 0:2) {
        wait <- continuation[i, inventory + 1L]
        if (inventory == 0L) {
          updated[i, inventory + 1L] <- wait
          next
        }
        loss <- wait - continuation[i, inventory]
        if (loss < -1e-8) stop("Joint Bellman step produced negative shared-inventory value")
        loss <- pmax(0, loss)
        exact_value <- .pooling_payoff_profile_value(cache$exact_profiles[[i]],
          inventory, wait, loss)
        parent_value <- .pooling_payoff_profile_value(cache$parent_profiles[[i]],
          inventory, wait, loss)
        updated[i, inventory + 1L] <-
          profile_weight * exact_value + (1 - profile_weight) * parent_value
      }
    }
    list(arrival = updated, continuation = continuation)
  }
  local$.joint_challenge_signal_mdp_operator_1d <- fast_operator
  accelerated_fit <- original_fit
  environment(accelerated_fit) <- local
  started <- proc.time()[["elapsed"]]
  fit <- accelerated_fit(opportunities, prior_fits = prior_fits,
    perception_sigma = effective_width, prior_n = transition_n,
    tol = tol, max_iter = max_iter, lookup_grid_step = lookup_grid_step,
    allow_factual_exogenous = FALSE)
  fit$transition_n <- transition_n
  fit$profile_n <- profile_n
  fit$states[, profile_shrink_weight := if (profile_n == 0) {
    as.numeric(n > 0L)
  } else n / (n + profile_n)]
  fit$state_values[, profile_shrink_weight := fit$states$profile_shrink_weight]
  fit$fast_fit_audit <- list(
    elapsed_seconds = proc.time()[["elapsed"]] - started,
    operator_calls = cache$operator_calls,
    kernel_initializations = cache$initialization_count,
    original_operator_max_abs_difference = cache$operator_difference,
    cache_scope = "fresh per fit; targets and weights only; arrival values never cached",
    production_helpers_unchanged = identical(original_fit, fit_joint_challenge_signal_mdp_1d) &&
      identical(original_operator, .joint_challenge_signal_mdp_operator_1d)
  )
  stopifnot(cache$initialization_count == 1L)
  fit
}

fit_pooling_bellman <- function(
  development_opportunities, prior_fits, effective_width,
  transition_n, profile_n = transition_n, tol = 1e-7, max_iter = 10000L,
  lookup_grid_step = 0.02, verify_operator = FALSE
) {
  if (is.data.frame(effective_width)) {
    effective_width <- stats::setNames(effective_width$sigma_inches, effective_width$role)
  }
  scenario <- data.table::data.table(
    scenario_id = "offense_kappa_1.00__defense_kappa_1.00",
    offense_kappa = 1, defense_kappa = 1)
  scenarios <- .fixed_clock_direct_normalize_scenarios_1d(scenario,
    effective_width = effective_width)
  fit <- fit_pooling_bellman_inner(development_opportunities, prior_fits,
    effective_width, transition_n, profile_n, tol, max_iter, lookup_grid_step,
    verify_operator)
  result <- list(
    schema = "fixed_clock_bellman_comparison_v1", scenarios = scenarios[],
    fits = stats::setNames(list(fit), scenario$scenario_id),
    training_games = fit$training_games, prior_n = transition_n,
    transition_n = transition_n, profile_n = profile_n,
    tol = tol, max_iter = max_iter, lookup_grid_step = lookup_grid_step,
    information_regime = paste("development-only empirical Bellman structural comparison;",
      "scenario-specific private signal and shared team inventory")
  )
  class(result) <- "fixed_clock_bellman_policies_1d"
  result
}
