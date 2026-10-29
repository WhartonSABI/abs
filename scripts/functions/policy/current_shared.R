# Shared adapters used by the current empirical-prior Bellman analysis.
# Bodies are preserved from the validated implementation. Historical fitting
# and orchestration entry points are archived outside the active source tree.

# perception/challenge_discrimination_1d.R

challenge_discrimination_1d_outcome_columns <- function() {
  c(
    "abs_call", "final_call", "description", "is_overturned",
    "challenge_outcome", "official_abs_call", "official_outcome",
    "official_success", "geometry_success", "actual_wrong", "overturned",
    "challenge_success", "outcome"
  )
}

# perception/defense_challenge_discrimination_1d.R

defense_challenge_discrimination_1d_outcome_columns <- function() {
  unique(c(
    challenge_discrimination_1d_outcome_columns(),
    "call_wrong", "correctable_opportunity", "potential_challenger_re",
    "potential_challenger_wpa"
  ))
}

# perception/joint_common_width_1d.R

normalize_joint_common_width_fold_assignment_1d <- function(
  fold_assignment, required_games
) {
  folds <- data.table::copy(data.table::as.data.table(fold_assignment))
  stop_if_missing_columns(
    folds, c("game_pk", "fold"), "joint common-width fold assignment"
  )
  folds <- folds[, .(game_pk, fold)]
  folds[, game_pk := as.character(game_pk)]
  numeric_fold <- suppressWarnings(as.numeric(folds$fold))
  integer_fold <- suppressWarnings(as.integer(numeric_fold))
  if (
    !nrow(folds) || anyNA(folds) || any(!nzchar(folds$game_pk)) ||
      any(!is.finite(numeric_fold)) || any(numeric_fold != integer_fold) ||
      any(integer_fold < 1L) || anyDuplicated(folds$game_pk)
  ) {
    stop(
      "Shared fold_assignment must assign each game once to a positive integer fold",
      call. = FALSE
    )
  }
  folds[, fold := integer_fold]
  fold_ids <- sort(unique(folds$fold))
  if (length(fold_ids) < 2L || !identical(fold_ids, seq_len(max(fold_ids)))) {
    stop("Shared fold_assignment must contain contiguous folds 1,...,K")
  }
  required_games <- sort(unique(as.character(required_games)))
  missing <- setdiff(required_games, folds$game_pk)
  if (length(missing)) {
    stop(
      "Shared fold_assignment omits eligible decision games: ",
      paste(utils::head(missing, 5L), collapse = ", "),
      call. = FALSE
    )
  }
  data.table::setorder(folds, game_pk)
  folds[]
}

# policy/fixed_clock_confirmation_1d.R

.fixed_clock_scalar_integer_1d <- function(
  value, label, minimum = 1L, maximum = .Machine$integer.max
) {
  numeric_value <- suppressWarnings(as.numeric(value))
  integer_value <- suppressWarnings(as.integer(numeric_value))
  if (length(numeric_value) != 1L || !is.finite(numeric_value) ||
      numeric_value != integer_value || integer_value < minimum ||
      integer_value > maximum) {
    stop(
      label, " must be one integer in [", minimum, ", ", maximum, "]",
      call. = FALSE
    )
  }
  integer_value
}

fixed_clock_bootstrap_seed_1d <- function(
  seed, replicate_id, source = "__replicate__"
) {
  seed <- .fixed_clock_scalar_integer_1d(seed, "seed", minimum = 1L)
  replicate_id <- .fixed_clock_scalar_integer_1d(
    replicate_id, "replicate_id", minimum = 1L, maximum = 100000000L
  )
  source <- as.character(source)
  if (length(source) != 1L || is.na(source) || !nzchar(source)) {
    stop("source must be one non-empty string", call. = FALSE)
  }
  code <- utf8ToInt(enc2utf8(source))
  source_offset <- if (length(code)) {
    sum(as.numeric(code) * seq_along(code))
  } else {
    0
  }
  modulus <- 2147483646
  value <- (
    as.numeric(seed) + as.numeric(replicate_id) * 1000003 +
      source_offset * 9176
  ) %% modulus
  as.integer(value + 1)
}

# policy/fixed_clock_direct_policy_1d.R

fixed_clock_direct_policy_roles_1d <- function() c("offense", "defense")

fixed_clock_direct_policy_key_columns_1d <- function() {
  c("game_pk", "team_id", "pitch_order")
}

.fixed_clock_direct_truth_columns_1d <- function() {
  inherited <- character()
  if (exists(
    "revealed_perception_profile_outcome_columns_1d",
    mode = "function", inherits = TRUE
  )) {
    inherited <- revealed_perception_profile_outcome_columns_1d()
  }
  unique(c(
    inherited,
    "role_margin_inches", "edge_distance_inches", "call_wrong",
    "actual_wrong", "geometry_wrong", "geometry_success",
    "official_success", "observed_success", "challenge_outcome",
    "is_overturned", "overturned", "abs_call", "final_call", "outcome"
  ))
}

.fixed_clock_direct_assert_truth_free_1d <- function(
  rows, label = "fixed-clock policy input"
) {
  columns <- if (is.character(rows)) rows else names(data.table::as.data.table(rows))
  leaked <- intersect(columns, .fixed_clock_direct_truth_columns_1d())
  if (length(leaked)) {
    stop(
      label, " contains confirmation truth/evaluation columns: ",
      paste(sort(leaked), collapse = ", "), call. = FALSE
    )
  }
  invisible(TRUE)
}

.fixed_clock_direct_named_roles_1d <- function(value, name, positive = FALSE) {
  roles <- fixed_clock_direct_policy_roles_1d()
  value <- unlist(value, use.names = TRUE)
  if (length(value) == 1L && is.null(names(value))) {
    value <- stats::setNames(rep(as.numeric(value), length(roles)), roles)
  }
  if (is.null(names(value)) || anyDuplicated(names(value)) ||
      !all(roles %in% names(value))) {
    stop(name, " must be scalar or named for offense and defense", call. = FALSE)
  }
  value <- as.numeric(value[roles])
  names(value) <- roles
  invalid <- if (isTRUE(positive)) value <= 0 else value < 0
  if (anyNA(value) || any(!is.finite(value)) || any(invalid)) {
    stop(
      name, " must contain finite ", if (positive) "positive" else "nonnegative",
      " role values", call. = FALSE
    )
  }
  value
}

.fixed_clock_direct_normalize_clock_1d <- function(rows) {
  .fixed_clock_direct_assert_truth_free_1d(rows, "fixed-clock opportunity clock")
  x <- data.table::copy(data.table::as.data.table(rows))
  required <- c(
    fixed_clock_direct_policy_key_columns_1d(),
    "inning", "stage", "role", "count_state", "stake_G"
  )
  stop_if_missing_columns(x, required, "fixed-clock opportunity clock")
  if (!"decision_mode" %in% names(x)) x[, decision_mode := "structural"]
  retained <- unique(c(required, "decision_mode"))
  x <- x[, ..retained]
  x[, `:=`(
    game_pk = as.character(game_pk),
    team_id = as.character(team_id),
    pitch_order = as.integer(pitch_order),
    inning = as.integer(inning),
    stage = collapse_mdp_stage(as.integer(stage)),
    role = as.character(role),
    count_state = as.character(count_state),
    stake_G = as.numeric(stake_G),
    decision_mode = as.character(decision_mode)
  )]
  x[, eligible := decision_mode == "structural"]
  if (!nrow(x) || anyNA(x[, .(
    game_pk, team_id, pitch_order, inning, stage, role, count_state,
    stake_G, decision_mode
  )]) || any(!nzchar(x$game_pk)) || any(!nzchar(x$team_id)) ||
      any(x$pitch_order < 1L) || any(x$inning < 1L) ||
      any(!x$role %in% fixed_clock_direct_policy_roles_1d()) ||
      any(!nzchar(x$count_state)) || any(!is.finite(x$stake_G)) ||
      anyDuplicated(x[, .(game_pk, team_id, pitch_order)])) {
    stop("Fixed-clock opportunity rows are invalid", call. = FALSE)
  }
  data.table::setorder(x, game_pk, team_id, pitch_order)
  chronology <- x[, any(diff(pitch_order) <= 0), by = .(game_pk, team_id)]
  if (any(chronology$V1)) {
    stop("Pitch order must increase within each team-game", call. = FALSE)
  }
  x[]
}

.fixed_clock_direct_canonical_scenarios_1d <- function() {
  if (exists(
    "revealed_perception_joint_scenarios_1d",
    mode = "function", inherits = TRUE
  )) {
    return(revealed_perception_joint_scenarios_1d())
  }
  grid <- c(0, 0.25, 0.5, 0.75, 1)
  out <- data.table::CJ(
    offense_kappa = grid, defense_kappa = grid, sorted = TRUE
  )
  out[, scenario_id := sprintf(
    "offense_kappa_%0.2f__defense_kappa_%0.2f",
    offense_kappa, defense_kappa
  )]
  data.table::setcolorder(out, c(
    "scenario_id", "offense_kappa", "defense_kappa"
  ))
  out[]
}

.fixed_clock_direct_find_column_1d <- function(rows, candidates) {
  match <- candidates[candidates %in% names(rows)]
  if (length(match)) match[[1L]] else NULL
}

.fixed_clock_direct_normalize_scenarios_1d <- function(
  scenarios = NULL, effective_width = NULL
) {
  x <- if (is.null(scenarios)) {
    .fixed_clock_direct_canonical_scenarios_1d()
  } else {
    data.table::copy(data.table::as.data.table(scenarios))
  }
  stop_if_missing_columns(x, "scenario_id", "fixed-clock perception scenarios")
  x[, scenario_id := as.character(scenario_id)]
  if (!nrow(x) || anyNA(x$scenario_id) || any(!nzchar(x$scenario_id)) ||
      anyDuplicated(x$scenario_id)) {
    stop("Scenario identifiers must be unique and non-missing", call. = FALSE)
  }

  roles <- fixed_clock_direct_policy_roles_1d()
  kappa_columns <- paste0(roles, "_kappa")
  if (all(kappa_columns %in% names(x))) {
    width <- .fixed_clock_direct_named_roles_1d(
      effective_width, "effective_width", positive = TRUE
    )
    for (role in roles) {
      kappa <- as.numeric(x[[paste0(role, "_kappa")]])
      if (anyNA(kappa) || any(!is.finite(kappa)) || any(kappa < 0 | kappa > 1)) {
        stop("Scenario kappas must lie in [0, 1]", call. = FALSE)
      }
      x[, (paste0(role, "_sensory_sigma_inches")) :=
        kappa * width[[role]]]
      x[, (paste0(role, "_action_sigma_inches")) :=
        width[[role]] * sqrt(pmax(0, 1 - kappa^2))]
      x[, (paste0(role, "_effective_sigma_inches")) := width[[role]]]
    }
  } else {
    for (role in roles) {
      sensory_column <- .fixed_clock_direct_find_column_1d(x, c(
        paste0(role, "_sensory_sigma_inches"),
        paste0(role, "_sensory_sigma"),
        paste0(role, "_sigma_inches"),
        paste0(role, "_sigma")
      ))
      if (is.null(sensory_column)) {
        stop(
          "Scenarios need role kappas plus effective_width, or explicit ",
          role, " sensory sigma", call. = FALSE
        )
      }
      sensory <- as.numeric(x[[sensory_column]])
      action_column <- .fixed_clock_direct_find_column_1d(x, c(
        paste0(role, "_action_sigma_inches"),
        paste0(role, "_action_sigma")
      ))
      action <- if (is.null(action_column)) rep(0, nrow(x)) else {
        as.numeric(x[[action_column]])
      }
      if (anyNA(sensory) || any(!is.finite(sensory)) || any(sensory < 0) ||
          anyNA(action) || any(!is.finite(action)) || any(action < 0)) {
        stop("Scenario sensory/action sigmas must be finite and nonnegative",
          call. = FALSE
        )
      }
      x[, (paste0(role, "_sensory_sigma_inches")) := sensory]
      x[, (paste0(role, "_action_sigma_inches")) := action]
      x[, (paste0(role, "_effective_sigma_inches")) :=
        sqrt(sensory^2 + action^2)]
    }
  }
  retained <- c(
    "scenario_id", intersect(kappa_columns, names(x)),
    as.vector(outer(
      roles,
      c(
        "sensory_sigma_inches", "action_sigma_inches",
        "effective_sigma_inches"
      ),
      paste, sep = "_"
    ))
  )
  x[, ..retained]
}

.fixed_clock_direct_lookup_threshold_masses_1d <- function(
  lookup, threshold, context
) {
  if (!inherits(lookup, "challenge_signal_lookup_1d")) {
    stop("action lookup must be a challenge_signal_lookup_1d", call. = FALSE)
  }
  size <- max(length(threshold), length(context))
  if (!size || any(c(length(threshold), length(context)) != 1L &
      c(length(threshold), length(context)) != size)) {
    stop("Threshold mass inputs must be scalar or aligned", call. = FALSE)
  }
  threshold <- rep_len(as.numeric(threshold), size)
  context <- rep_len(as.character(context), size)
  if (anyNA(threshold) || anyNA(context)) {
    stop("Threshold masses require non-missing inputs", call. = FALSE)
  }
  action <- success <- numeric(size)
  fallback <- logical(size)
  for (level in unique(context)) {
    index <- which(context == level)
    table <- .challenge_signal_lookup_table_1d(lookup, level)
    fallback[index] <- table$context_fallback || !level %in% names(lookup$tables)
    always <- index[threshold[index] == -Inf]
    never <- index[threshold[index] == Inf]
    finite <- setdiff(index[is.finite(threshold[index])], c(always, never))
    if (length(always)) {
      action[always] <- 1
      success[always] <- table$prior_ball_rate
    }
    if (length(finite)) {
      component_sd <- sqrt(
        lookup$prior_fit$sd^2 + lookup$perception_sigma^2
      )
      for (component in seq_along(table$component_weight)) {
        action[finite] <- action[finite] +
          table$component_weight[[component]] * stats::pnorm(
            threshold[finite],
            mean = lookup$prior_fit$mean[[component]],
            sd = component_sd[[component]],
            lower.tail = FALSE
          )
      }
      success[finite] <- stats::approx(
        table$signal, table$success_tail,
        xout = threshold[finite], rule = 2, ties = "ordered"
      )$y
      outside <- finite[
        threshold[finite] < min(table$signal) |
          threshold[finite] > max(table$signal)
      ]
      if (length(outside)) {
        success[outside] <- .challenge_signal_success_tail_exact_1d(
          lookup, threshold[outside], table$component_weight
        )
      }
    }
  }
  action <- pmin(1, pmax(0, action))
  success <- pmin(action, pmax(0, success))
  data.table::data.table(
    action_probability = action,
    success_and_action_probability = success,
    failure_and_action_probability = action - success,
    context_fallback = fallback
  )
}

# policy/fixed_clock_policy_analysis_1d.R

fixed_clock_policy_clock_1d <- function(
  opportunities,
  gain_column = "stake_G",
  structural_only = TRUE
) {
  x <- data.table::copy(data.table::as.data.table(opportunities))
  required <- c(
    fixed_clock_direct_policy_key_columns_1d(),
    "inning", "stage", "role", "count_state", "decision_mode", gain_column
  )
  stop_if_missing_columns(x, required, "fixed-clock source opportunities")
  if (isTRUE(structural_only)) x <- x[decision_mode == "structural"]
  out <- x[, .(
    game_pk = as.character(game_pk),
    team_id = as.character(team_id),
    pitch_order = as.integer(pitch_order),
    inning = as.integer(inning),
    stage = as.integer(stage),
    role = as.character(role),
    count_state = as.character(count_state),
    stake_G = as.numeric(get(gain_column)),
    decision_mode = as.character(decision_mode)
  )]
  .fixed_clock_direct_assert_truth_free_1d(out)
  .fixed_clock_direct_normalize_clock_1d(out)
}

fixed_clock_policy_truth_1d <- function(opportunities, structural_only = TRUE) {
  x <- data.table::copy(data.table::as.data.table(opportunities))
  stop_if_missing_columns(
    x,
    c(
      fixed_clock_direct_policy_key_columns_1d(), "role",
      "role_margin_inches", "decision_mode"
    ),
    "fixed-clock truth opportunities"
  )
  if (isTRUE(structural_only)) x <- x[decision_mode == "structural"]
  truth <- normalize_revealed_policy_truth_1d(x[, .(
    game_pk = as.character(game_pk),
    team_id = as.character(team_id),
    pitch_order = as.integer(pitch_order),
    role = as.character(role),
    role_margin_inches = as.numeric(role_margin_inches)
  )])
  truth[, .(game_pk, team_id, pitch_order, role, role_margin_inches)]
}

fixed_clock_policy_observed_actions_1d <- function(
  opportunities, structural_only = TRUE
) {
  x <- data.table::copy(data.table::as.data.table(opportunities))
  stop_if_missing_columns(
    x,
    c(
      fixed_clock_direct_policy_key_columns_1d(), "observed_team_challenge",
      "decision_mode"
    ),
    "fixed-clock observed actions"
  )
  if (isTRUE(structural_only)) x <- x[decision_mode == "structural"]
  observed <- x$observed_team_challenge
  if (anyNA(observed) || any(!observed %in% c(FALSE, TRUE, 0L, 1L))) {
    stop("Observed fixed-clock actions must be non-missing and binary",
      call. = FALSE
    )
  }
  out <- x[, .(
    game_pk = as.character(game_pk),
    team_id = as.character(team_id),
    pitch_order = as.integer(pitch_order),
    observed_challenge = as.integer(observed_team_challenge)
  )]
  if (anyDuplicated(out[, .(game_pk, team_id, pitch_order)])) {
    stop("Observed fixed-clock actions have duplicate keys", call. = FALSE)
  }
  out[]
}

.fixed_clock_evaluation_clock_1d <- function(
  clock_rows, evaluation_gain_rows = NULL
) {
  clock <- .fixed_clock_direct_normalize_clock_1d(clock_rows)
  if (is.null(evaluation_gain_rows)) return(clock[])
  keys <- fixed_clock_direct_policy_key_columns_1d()
  gain <- data.table::copy(data.table::as.data.table(evaluation_gain_rows))
  .fixed_clock_direct_assert_truth_free_1d(
    gain, "fixed-clock evaluation gain table"
  )
  stop_if_missing_columns(
    gain, c(keys, "G_evaluation"), "fixed-clock evaluation gain table"
  )
  gain <- gain[, .(
    game_pk = as.character(game_pk),
    team_id = as.character(team_id),
    pitch_order = as.integer(pitch_order),
    G_evaluation = as.numeric(G_evaluation)
  )]
  if (anyNA(gain) || any(!is.finite(gain$G_evaluation)) ||
      anyDuplicated(gain[, ..keys])) {
    stop("Fixed-clock evaluation gains are invalid", call. = FALSE)
  }
  out <- merge(clock, gain, by = keys, all.x = TRUE, sort = FALSE)
  if (anyNA(out$G_evaluation)) {
    stop("Fixed-clock evaluation gains do not cover every opportunity",
      call. = FALSE
    )
  }
  out[, stake_G := G_evaluation][, G_evaluation := NULL]
  out[]
}

evaluate_fixed_clock_comparators_1d <- function(
  clock_rows,
  truth_rows,
  observed_actions,
  fitted_probability_rows = NULL,
  evaluation_gain_rows = NULL,
  initial_inventory = 2L
) {
  decision_clock <- .fixed_clock_direct_normalize_clock_1d(clock_rows)
  clock <- .fixed_clock_evaluation_clock_1d(
    decision_clock, evaluation_gain_rows
  )
  truth <- normalize_revealed_policy_truth_1d(truth_rows)
  keys <- fixed_clock_direct_policy_key_columns_1d()
  observed <- data.table::copy(data.table::as.data.table(observed_actions))
  stop_if_missing_columns(
    observed, c(keys, "observed_challenge"), "fixed-clock observed actions"
  )
  observed <- observed[, .(
    game_pk = as.character(game_pk),
    team_id = as.character(team_id),
    pitch_order = as.integer(pitch_order),
    observed_challenge = as.integer(observed_challenge)
  )]
  if (anyNA(observed) || any(!observed$observed_challenge %in% 0:1) ||
      anyDuplicated(observed[, ..keys])) {
    stop("Fixed-clock observed actions are invalid", call. = FALSE)
  }
  base_key <- do.call(paste, c(clock[, ..keys], sep = "\r"))
  observed_key <- do.call(paste, c(observed[, ..keys], sep = "\r"))
  index <- match(base_key, observed_key)
  if (anyNA(index) || nrow(observed) != nrow(clock)) {
    stop("Observed actions do not cover the fixed clock", call. = FALSE)
  }
  observed <- observed[index]
  make_probability <- function(
    policy, family, k1, k2, truth_used = FALSE,
    geometry_integrated = FALSE
  ) {
    out <- clock[, ..keys]
    out[, `:=`(
      policy = policy,
      policy_family = family,
      probability_k1 = as.numeric(k1),
      probability_k2 = as.numeric(k2),
      truth_used_by_decision_rule = truth_used,
      geometry_used_for_signal_integration = geometry_integrated,
      truth_used_by_action_rule = truth_used
    )]
    out
  }
  probabilities <- list(make_probability(
    "observed", "observed",
    observed$observed_challenge, observed$observed_challenge
  ))
  if (!is.null(fitted_probability_rows)) {
    fitted <- data.table::copy(
      data.table::as.data.table(fitted_probability_rows)
    )
    stop_if_missing_columns(
      fitted,
      c(keys, "probability_k1", "probability_k2"),
      "fitted-human fixed-clock probabilities"
    )
    fitted[, `:=`(
      game_pk = as.character(game_pk),
      team_id = as.character(team_id),
      pitch_order = as.integer(pitch_order)
    )]
    fitted_key <- do.call(paste, c(fitted[, ..keys], sep = "\r"))
    fitted_index <- match(base_key, fitted_key)
    if (anyNA(fitted_index) || nrow(fitted) != nrow(clock)) {
      stop("Fitted-human probabilities do not cover the fixed clock",
        call. = FALSE
      )
    }
    fitted <- fitted[fitted_index]
    probabilities[[length(probabilities) + 1L]] <- make_probability(
      "fitted_human_selection",
      "fitted_human_selection",
      fitted$probability_k1,
      fitted$probability_k2,
      geometry_integrated = TRUE
    )
  }
  normalized_truth <- normalize_revealed_policy_truth_1d(
    truth[, c(keys, "role", "role_margin_inches"), with = FALSE]
  )
  truth_key <- do.call(paste, c(normalized_truth[, ..keys], sep = "\r"))
  truth_index <- match(base_key, truth_key)
  if (anyNA(truth_index) || nrow(normalized_truth) != nrow(clock)) {
    stop("Comparator truth does not cover the fixed clock", call. = FALSE)
  }
  normalized_truth <- normalized_truth[truth_index]
  oracle <- as.numeric(
    normalized_truth$geometry_success & clock$stake_G > 0
  )
  probabilities[[length(probabilities) + 1L]] <- make_probability(
    "exact_location_oracle", "exact_location_oracle",
    oracle, oracle, truth_used = TRUE
  )
  probability <- data.table::rbindlist(probabilities, use.names = TRUE)
  replay <- replay_revealed_policy_value_1d(
    clock,
    probability,
    truth[, c(keys, "role", "role_margin_inches"), with = FALSE],
    initial_inventory = initial_inventory
  )
  list(
    replay = replay[],
    game_role = .revealed_policy_game_role_summary_1d(replay),
    season = summarize_revealed_policy_value_1d(
      replay, bootstrap_reps = 0L
    )$season
  )
}

evaluate_fixed_clock_bellman_policies_1d <- function(
  bellman_policies,
  clock_rows,
  truth_rows,
  scenario_ids = NULL,
  evaluation_gain_rows = NULL,
  compliance = c("perfect", "noisy"),
  initial_inventory = 2L,
  require_game_separation = TRUE,
  return_level = c("full", "game_role")
) {
  if (!inherits(bellman_policies, "fixed_clock_bellman_policies_1d")) {
    stop("bellman_policies must be a fixed-clock Bellman comparison",
      call. = FALSE
    )
  }
  compliance <- match.arg(compliance)
  return_level <- match.arg(return_level)
  clock <- .fixed_clock_direct_normalize_clock_1d(clock_rows)
  if (isTRUE(require_game_separation) && length(intersect(
    unique(clock$game_pk), bellman_policies$training_games
  ))) {
    stop("Bellman confirmation clock overlaps training games", call. = FALSE)
  }
  truth <- normalize_revealed_policy_truth_1d(truth_rows)
  scenarios <- data.table::as.data.table(bellman_policies$scenarios)
  if (is.null(scenario_ids)) scenario_ids <- scenarios$scenario_id
  scenario_ids <- unique(as.character(scenario_ids))
  if (any(!scenario_ids %in% scenarios$scenario_id)) {
    stop("Unknown Bellman evaluation scenario", call. = FALSE)
  }
  keys <- fixed_clock_direct_policy_key_columns_1d()
  base_key <- do.call(paste, c(clock[, ..keys], sep = "\r"))
  truth_key <- do.call(paste, c(truth[, ..keys], sep = "\r"))
  truth <- truth[match(base_key, truth_key)]
  if (anyNA(truth$role_margin_inches)) {
    stop("Bellman truth does not cover the fixed clock", call. = FALSE)
  }
  evaluation_clock <- .fixed_clock_evaluation_clock_1d(
    clock, evaluation_gain_rows
  )
  probability_parts <- action_parts <- game_parts <-
    vector("list", length(scenario_ids))
  for (index in seq_along(scenario_ids)) {
    scenario_id <- scenario_ids[[index]]
    scenario_value <- scenario_id
    scenario <- scenarios[get("scenario_id") == scenario_value]
    fit <- bellman_policies$fits[[scenario_id]]
    action <- data.table::copy(clock)
    active_index <- which(action$eligible & action$stake_G > 0)
    for (inventory in 1:2) {
      threshold <- rep(Inf, nrow(action))
      q_star <- loss <- rep(NA_real_, nrow(action))
      if (length(active_index)) {
        decision <- joint_challenge_signal_mdp_action_1d(
          fit,
          stage = clock$stage[active_index],
          role = clock$role[active_index],
          inventory = inventory,
          gain = clock$stake_G[active_index],
          context = clock$count_state[active_index],
          true_margin = NULL
        )
        threshold[active_index] <- decision$signal_threshold_inches
        q_star[active_index] <- decision$q_threshold
        loss[active_index] <- decision$marginal_inventory_re
      }
      action[, (paste0("signal_threshold_k", inventory, "_inches")) :=
        threshold]
      action[, (paste0("q_star_k", inventory)) := q_star]
      action[, (paste0("inventory_loss_k", inventory)) := loss]
    }
    action[, `:=`(
      G_decision = stake_G,
      evaluation_scenario_id = scenario_id,
      truth_used_by_decision_rule = FALSE,
      geometry_used_for_signal_integration = FALSE
    )]
    sensory <- ifelse(
      action$role == "offense",
      scenario$offense_sensory_sigma_inches,
      scenario$defense_sensory_sigma_inches
    )
    action_noise <- ifelse(
      action$role == "offense",
      scenario$offense_action_sigma_inches,
      scenario$defense_action_sigma_inches
    )
    sigma <- if (compliance == "perfect") sensory else {
      sqrt(sensory^2 + action_noise^2)
    }
    active <- action$eligible & action$G_decision > 0
    probability <- action[, ..keys]
    probability[, `:=`(
      policy = paste0("bellman__", scenario_id),
      policy_family = "fixed_clock_bellman_comparison_1d",
      probability_k1 = revealed_policy_signal_integration_probability_1d(
        truth$role_margin_inches,
        action$signal_threshold_k1_inches,
        sigma
      ) * as.numeric(active),
      probability_k2 = revealed_policy_signal_integration_probability_1d(
        truth$role_margin_inches,
        action$signal_threshold_k2_inches,
        sigma
      ) * as.numeric(active),
      truth_used_by_decision_rule = FALSE,
      geometry_used_for_signal_integration = TRUE,
      truth_used_by_action_rule = FALSE
    )]
    if (return_level == "game_role") {
      scenario_replay <- replay_revealed_policy_value_1d(
        evaluation_clock,
        probability,
        truth[, c(keys, "role", "role_margin_inches"), with = FALSE],
        initial_inventory = initial_inventory
      )
      scenario_replay[, evaluation_scenario_id := scenario_id]
      game_parts[[index]] <- .revealed_policy_game_role_summary_1d(
        scenario_replay
      )
    } else {
      action_parts[[index]] <- action
      probability_parts[[index]] <- probability
    }
  }
  if (return_level == "game_role") {
    return(list(
      policy_actions = data.table::data.table(),
      replay = data.table::data.table(),
      game_role = data.table::rbindlist(game_parts, use.names = TRUE),
      detail_retained = FALSE
    ))
  }
  replay <- replay_revealed_policy_value_1d(
    evaluation_clock,
    data.table::rbindlist(probability_parts, use.names = TRUE),
    truth[, c(keys, "role", "role_margin_inches"), with = FALSE],
    initial_inventory = initial_inventory
  )
  replay[, evaluation_scenario_id := sub("^bellman__", "", policy)]
  list(
    policy_actions = data.table::rbindlist(action_parts, use.names = TRUE),
    replay = replay[],
    game_role = .revealed_policy_game_role_summary_1d(replay),
    detail_retained = TRUE
  )
}

# policy/fixed_clock_re_sensitivity_1d.R

.fixed_clock_re_table_1d <- function(re_model, label = "run-expectancy model") {
  table <- if (is.list(re_model) && !is.null(re_model$table)) {
    re_model$table
  } else {
    re_model
  }
  table <- data.table::copy(data.table::as.data.table(table))
  stop_if_missing_columns(
    table, c("outs", "base_state", "balls", "strikes", "re"), label
  )
  table[, `:=`(
    outs = as.integer(outs),
    base_state = as.character(base_state),
    balls = as.integer(balls),
    strikes = as.integer(strikes),
    re = as.numeric(re)
  )]
  if (nrow(table) != 288L || anyNA(table[, .(
    outs, base_state, balls, strikes, re
  )]) || any(!is.finite(table$re)) ||
      anyDuplicated(table[, .(outs, base_state, balls, strikes)])) {
    stop(label, " must contain one finite value for every RE288 state",
      call. = FALSE
    )
  }
  data.table::setorder(table, outs, base_state, balls, strikes)
  table[]
}

fixed_clock_re288_hash_1d <- function(re_model) {
  if (!requireNamespace("digest", quietly = TRUE)) {
    stop("digest is required to hash the RE288 table", call. = FALSE)
  }
  table <- .fixed_clock_re_table_1d(re_model)
  digest::digest(data.table::setDF(table), algo = "sha256", serialize = TRUE)
}

fixed_clock_re288_weighted_table_1d <- function(
  observations, game_weights = NULL, shrinkage = 20
) {
  x <- data.table::copy(data.table::as.data.table(observations))
  stop_if_missing_columns(
    x,
    c(
      "game_pk", "outs", "base_state", "balls", "strikes",
      "runs_to_end"
    ),
    "weighted RE288 observations"
  )
  shrinkage <- as.numeric(shrinkage)
  if (length(shrinkage) != 1L || !is.finite(shrinkage) || shrinkage < 0) {
    stop("shrinkage must be one finite non-negative number", call. = FALSE)
  }
  x[, game_pk := as.character(game_pk)]
  if (is.null(game_weights)) {
    x[, re_weight__ := 1]
  } else {
    weights <- data.table::copy(data.table::as.data.table(game_weights))
    weight_column <- intersect(
      c("bootstrap_weight", "weight", "game_weight"), names(weights)
    )
    if (!"game_pk" %in% names(weights) || length(weight_column) != 1L) {
      stop(
        "game_weights needs game_pk and one bootstrap_weight/weight/game_weight column",
        call. = FALSE
      )
    }
    weights <- weights[, .(
      game_pk = as.character(game_pk),
      re_weight__ = as.numeric(get(weight_column))
    )]
    if (anyNA(weights) || any(!nzchar(weights$game_pk)) ||
        any(!is.finite(weights$re_weight__)) ||
        any(weights$re_weight__ < 0) || anyDuplicated(weights$game_pk)) {
      stop("game_weights are invalid", call. = FALSE)
    }
    x <- weights[x, on = "game_pk", nomatch = 0L]
  }
  if (!nrow(x) || sum(x$re_weight__) <= 0) {
    stop("The weighted RE288 sample is empty", call. = FALSE)
  }
  re24 <- x[, .(
    re24 = stats::weighted.mean(runs_to_end, re_weight__),
    n_re24 = sum(re_weight__)
  ), by = .(outs, base_state)]
  re288 <- x[, .(
    sum_runs = sum(runs_to_end * re_weight__),
    n = sum(re_weight__)
  ), by = .(outs, base_state, balls, strikes)]
  grid <- data.table::CJ(
    outs = 0:2,
    base_state = c("000", "001", "010", "011", "100", "101", "110", "111"),
    balls = 0:3,
    strikes = 0:2,
    sorted = TRUE
  )
  table <- merge(grid, re24, by = c("outs", "base_state"), all.x = TRUE)
  table <- merge(
    table, re288,
    by = c("outs", "base_state", "balls", "strikes"), all.x = TRUE
  )
  overall <- stats::weighted.mean(x$runs_to_end, x$re_weight__)
  table[is.na(re24), `:=`(re24 = overall, n_re24 = 0)]
  table[is.na(n), `:=`(n = 0, sum_runs = 0)]
  table[, re := data.table::fifelse(
    n + shrinkage > 0,
    (sum_runs + shrinkage * re24) / (n + shrinkage),
    re24
  )]
  data.table::setkey(table, outs, base_state, balls, strikes)
  .fixed_clock_re_table_1d(table)
}

# policy/revealed_challenge_margin_distribution_1d.R

revealed_challenge_margin_outcome_columns_1d <- function() {
  unique(c(
    "abs_call", "final_call", "description", "is_overturned",
    "challenge_outcome", "official_abs_call", "official_outcome",
    "official_success", "geometry_success", "geometry_wrong",
    "actual_wrong", "observed_success", "overturned",
    "challenge_success", "outcome"
  ))
}

assert_revealed_challenge_propensity_outcome_free_1d <- function(
  rows_or_columns, label = "revealed challenge propensity input"
) {
  columns <- if (is.character(rows_or_columns)) {
    as.character(rows_or_columns)
  } else {
    names(data.table::as.data.table(rows_or_columns))
  }
  leaked <- intersect(columns, revealed_challenge_margin_outcome_columns_1d())
  if (length(leaked)) {
    stop(
      label, " contains evaluation-only outcome columns: ",
      paste(sort(leaked), collapse = ", "),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

revealed_challenge_geometry_success_1d <- function(role, margin_inches) {
  role <- as.character(role)
  margin <- suppressWarnings(as.numeric(margin_inches))
  if (length(role) != length(margin) || anyNA(role) ||
      any(!role %in% c("offense", "defense")) || anyNA(margin) ||
      any(!is.finite(margin))) {
    stop("Role and signed margin must be finite, aligned offense/defense rows",
      call. = FALSE
    )
  }
  # The rounded ABS boundary belongs to the strike region.  Therefore a called
  # strike at M=0 is correct for offense, while a called ball at M=0 is wrong
  # for defense.  The distinction has zero mass in a continuous model but is
  # retained for exact-geometry tests and official reconciliation.
  ifelse(role == "offense", margin > 0, margin >= 0)
}

# policy/revealed_challenge_policy_workflow_1d.R

prepare_revealed_challenge_policy_opportunities_1d <- function(
  pitch_ledger, re_model
) {
  clean_ledger <- data.table::copy(data.table::as.data.table(pitch_ledger))
  # Fail closed before delegating to the legacy joint-clock constructor: the
  # primary workflow cannot use an official disposition even transiently.
  if ("challenge_outcome" %in% names(clean_ledger)) {
    clean_ledger[, challenge_outcome := NA_character_]
  }
  x <- prepare_joint_challenge_signal_mdp_opportunities_1d(
    clean_ledger, re_model, include_passive_rows = TRUE
  )
  if (!"pitch_family" %in% names(x)) {
    x[, pitch_family := if ("pitch_type" %in% names(x)) {
      revealed_challenge_selection_pitch_family_1d(pitch_type)
    } else {
      "other"
    }]
  }
  x[, `:=`(
    raw_count_state = as.character(count_state),
    pitch_family_coarse = data.table::fcoalesce(
      as.character(pitch_family), "other"
    )
  )]
  x[, prior_context := paste(
    raw_count_state, pitch_family_coarse, sep = "__"
  )]
  # Existing Bellman code names its prior-context column count_state.  Preserve
  # the baseball count explicitly and route the composite context through that
  # internal interface.
  x[, count_state := prior_context]
  # Official dispositions are a quarantined evaluation leaf. Structural
  # geometry truth remains available for held-out replay, but the Bellman and
  # prior interfaces cannot even see official challenge results.
  official_columns <- intersect(
    c(
      "challenge_outcome", "official_success", "truth_source",
      "official_geometry_mismatch"
    ),
    names(x)
  )
  if (length(official_columns)) x[, (official_columns) := NULL]
  data.table::setorder(x, game_pk, team_id, pitch_order)
  if (anyDuplicated(x[, .(game_pk, pitch_order)])) {
    stop("Revealed-policy opportunities contain duplicate pitches")
  }
  data.table::setattr(x, "information_regime", list(
    true_margin = "evaluation and signal integration only",
    decision_context = "count x coarse pitch family adverse-call prior",
    inventory = "one shared chronological offense/defense team inventory",
    official_outcomes = "absent; joined only after all policies are frozen"
  ))
  x[]
}

revealed_perception_joint_scenarios_1d <- function(
  kappa_grid = revealed_perception_kappa_grid_1d()
) {
  kappa <- validate_revealed_perception_kappa_grid_1d(kappa_grid)
  out <- data.table::CJ(
    offense_kappa = kappa,
    defense_kappa = kappa,
    sorted = TRUE
  )
  out[, scenario_id := .revealed_perception_scenario_id_1d(
    offense_kappa, defense_kappa
  )]
  data.table::setcolorder(
    out, c("scenario_id", "offense_kappa", "defense_kappa")
  )
  out[]
}

# policy/revealed_challenge_prior_1d.R

revealed_challenge_prior_1d_roles <- function() c("offense", "defense")

revealed_challenge_prior_1d_forbidden_columns <- function() unique(c(
  "challenge_occurred", "challenged", "challenger_role", "challenger_team_id",
  "bat_team_challenges_before", "fld_team_challenges_before",
  "adverse_challenges_before", "inventory_before", "abs_call", "final_call",
  "challenge_outcome", "is_overturned", "overturned", "challenge_success",
  "official_success", "official_outcome", "actual_wpa_gain", "actual_re_gain",
  "delta_home_win_exp", "delta_run_exp", "outcome"
))

revealed_challenge_prior_1d_source_allowlist <- function() c(
  "game_pk", "pitch_order", "at_bat_number", "pitch_number", "initial_call",
  "tracking_available", "abs_eligible", "edge_distance_inches",
  "balls_before", "strikes_before", "pitch_type"
)

assert_revealed_challenge_prior_1d_clean <- function(rows, label = "prior rows") {
  leaked <- intersect(names(data.table::as.data.table(rows)),
                      revealed_challenge_prior_1d_forbidden_columns())
  if (length(leaked)) stop(
    label, " contains forbidden action/outcome columns: ",
    paste(sort(leaked), collapse = ", "), call. = FALSE
  )
  invisible(TRUE)
}

.revealed_prior_pitch_family_1d <- function(pitch_type) {
  value <- as.character(pitch_type)
  data.table::fcase(
    value %in% c("FF", "FA", "SI", "FC"), "fastball",
    value %in% c("SL", "ST", "SV", "CU", "KC", "CS"), "breaking",
    value %in% c("CH", "FS", "FO", "SC"), "offspeed",
    default = "other"
  )
}

build_revealed_challenge_prior_role_1d <- function(pitch_ledger, role) {
  role <- match.arg(role, revealed_challenge_prior_1d_roles())
  source <- data.table::as.data.table(pitch_ledger)
  required <- c("game_pk", "pitch_order", "initial_call", "tracking_available",
                "edge_distance_inches", "balls_before", "strikes_before")
  stop_if_missing_columns(source, required, paste(role, "revealed-prior source"))
  retained <- intersect(revealed_challenge_prior_1d_source_allowlist(), names(source))
  x <- data.table::copy(source[, ..retained])
  assert_revealed_challenge_prior_1d_clean(x)
  adverse_call <- if (role == "offense") "called_strike" else "ball"
  x <- x[
    !is.na(game_pk) & tracking_available %in% TRUE &
      initial_call == adverse_call & is.finite(edge_distance_inches)
  ]
  balls <- suppressWarnings(as.integer(x$balls_before))
  strikes <- suppressWarnings(as.integer(x$strikes_before))
  valid_count <- balls %in% 0:3 & strikes %in% 0:2
  x[, `:=`(
    game_pk = as.character(game_pk),
    role = role,
    physical_edge_distance_inches = as.numeric(edge_distance_inches),
    edge_distance_inches = if (role == "offense") {
      as.numeric(edge_distance_inches)
    } else {
      -as.numeric(edge_distance_inches)
    },
    count_state_original = data.table::fifelse(
      valid_count, paste0(balls, "-", strikes), "unknown"
    ),
    pitch_family_coarse = .revealed_prior_pitch_family_1d(pitch_type)
  )]
  x[, context_count_family := paste(
    count_state_original, pitch_family_coarse, sep = "__"
  )]
  data.table::setorder(x, game_pk, pitch_order)
  if (anyDuplicated(x[, .(game_pk, pitch_order)])) stop(
    "Revealed-prior rows contain duplicate pitch keys", call. = FALSE
  )
  assert_revealed_challenge_prior_1d_clean(x)
  x[]
}

build_revealed_challenge_prior_1d <- function(pitch_ledger) {
  data.table::rbindlist(lapply(
    revealed_challenge_prior_1d_roles(),
    function(role) build_revealed_challenge_prior_role_1d(pitch_ledger, role)
  ), use.names = TRUE, fill = TRUE)
}

.revealed_prior_adapter_1d <- function(rows, context_column) {
  x <- data.table::copy(data.table::as.data.table(rows))
  assert_revealed_challenge_prior_1d_clean(x)
  stop_if_missing_columns(
    x, c("game_pk", "pitch_order", "edge_distance_inches", context_column),
    "revealed-prior fitting rows"
  )
  out <- x[, .(
    game_pk = as.character(game_pk), pitch_order,
    initial_call = "called_strike", tracking_available = TRUE,
    edge_distance_inches = as.numeric(edge_distance_inches),
    count_state = as.character(get(context_column))
  )]
  out[is.na(count_state) | !nzchar(count_state), count_state := "unknown"]
  out[]
}

# policy/revealed_perception_profile_1d.R

revealed_perception_profile_outcome_columns_1d <- function() {
  unique(c(
    challenge_discrimination_1d_outcome_columns(),
    defense_challenge_discrimination_1d_outcome_columns(),
    "actual_wrong", "geometry_wrong", "observed_success", "official_success",
    "expected_policy_success", "expected_policy_failure",
    "expected_captured_re", "challenge_outcome"
  ))
}

validate_revealed_perception_kappa_grid_1d <- function(
  kappa_grid = revealed_perception_kappa_grid_1d()
) {
  kappa <- sort(unique(as.numeric(kappa_grid)))
  if (!length(kappa) || anyNA(kappa) || any(!is.finite(kappa)) ||
      any(kappa < 0 | kappa > 1)) {
    stop("kappa_grid must contain unique finite values in [0, 1]")
  }
  kappa
}

.revealed_perception_scenario_id_1d <- function(offense_kappa, defense_kappa) {
  sprintf(
    "offense_kappa_%.2f__defense_kappa_%.2f",
    offense_kappa, defense_kappa
  )
}
