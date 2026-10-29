# Shared configuration and input preparation for the current manuscript.
suppressPackageStartupMessages({library(data.table); library(arrow); library(jsonlite); library(digest)})
Sys.setenv(OMP_NUM_THREADS = "2", OPENBLAS_NUM_THREADS = "2",
           VECLIB_MAXIMUM_THREADS = "2", MKL_NUM_THREADS = "2")
setDTthreads(2L)
current_root <- function() rprojroot::find_root(rprojroot::has_file("DESCRIPTION"))
current_input <- function() Sys.getenv("ABS_ANALYSIS_INPUT", file.path(current_root(), "data/analysis"))
current_output <- function() Sys.getenv("ABS_ANALYSIS_OUTPUT", file.path(current_root(), "output/current_analysis"))
source(file.path(current_root(), "scripts/load_functions.R"))
load_abs_functions(current_root())
source(file.path(current_root(), "scripts/current_analysis/fast_bellman.R"))
current_grid <- c(0, 1, 3, 10, 30, 100, 300, 1000, 3000, 10000)
current_spec <- list(re_weight = 100, alpha = c(offense = 30, defense = 10),
  future_weight = 0, bin_width_inches = 0.01, local_margin_limit_inches = 3,
  seed = 20260826L, bootstrap_seed = 20260904L, bootstrap_reps = 5000L,
  threads = 2L, tolerance = 1e-7, requested_lookup_step = 0.02,
  realized_lookup_step = 0.005, initial_inventory = 2L)
current_measures <- c("captured_re", "attempts", "successes", "failures",
  "exhausted_opportunity_mass", "opportunity_exposure")
current_hash <- function(path) digest(file = path, algo = "sha256")
current_json <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temporary <- paste0(path, ".", Sys.getpid(), ".tmp")
  write_json(x, temporary, auto_unbox = TRUE, pretty = TRUE, digits = 16)
  stopifnot(file.rename(temporary, path))
}
current_rds <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temporary <- paste0(path, ".", Sys.getpid(), ".tmp")
  saveRDS(x, temporary, compress = FALSE)
  stopifnot(file.rename(temporary, path))
}
current_identity <- function() {
  input_names <- c("pitch_ledger.parquet", "history_re_inputs.parquet", "split_games.csv",
                   "development_folds.csv", "game_exclusions.csv")
  input_paths <- file.path(current_input(), input_names)
  if (!all(file.exists(input_paths))) stop("Missing current inputs: ",
    paste(input_paths[!file.exists(input_paths)], collapse = ", "))
  scripts <- c(file.path(current_root(), "scripts/load_functions.R"),
    abs_function_files(current_root()), sort(list.files(
      file.path(current_root(), "scripts/current_analysis"), "[.]R$", full.names = TRUE)))
  list(inputs = setNames(vapply(input_paths, current_hash, ""), input_names),
       sources = setNames(vapply(scripts, current_hash, ""),
                          substring(scripts, nchar(current_root()) + 2L)),
       settings = current_spec)
}
current_data <- function() {
  ledger <- as.data.table(read_parquet(file.path(current_input(), "pitch_ledger.parquet")))
  ledger[, game_pk := as.character(game_pk)]
  excluded <- fread(file.path(current_input(), "game_exclusions.csv"),
                    colClasses = c(game_pk = "character"))
  ledger <- ledger[!game_pk %chin% excluded$game_pk]
  split <- fread(file.path(current_input(), "split_games.csv"),
                 colClasses = c(game_pk = "character"))
  folds <- fread(file.path(current_input(), "development_folds.csv"),
                 colClasses = c(game_pk = "character"))
  stopifnot(!anyDuplicated(split$game_pk), !anyDuplicated(folds$game_pk),
    setequal(split$partition, c("development", "confirmation")),
    setequal(ledger$game_pk, split$game_pk), setequal(folds$fold, 1:5))
  development <- ledger[game_pk %chin% split[partition == "development", game_pk]]
  evaluation <- ledger[game_pk %chin% split[partition == "confirmation", game_pk]]
  stopifnot(nrow(development) == 212420L, nrow(evaluation) == 143672L,
    uniqueN(development$game_pk) == 1442L, uniqueN(evaluation$game_pk) == 983L,
    !any(development$game_pk %chin% evaluation$game_pk),
    setequal(folds$game_pk, development$game_pk),
    min(as.Date(development$game_date)) == as.Date("2026-03-25"),
    max(as.Date(development$game_date)) == as.Date("2026-07-12"),
    min(as.Date(evaluation$game_date)) == as.Date("2026-07-16"),
    max(as.Date(evaluation$game_date)) == as.Date("2026-09-27"),
    sum(development$abs_eligible %in% TRUE) == 211596L,
    sum(evaluation$abs_eligible %in% TRUE) == 143126L)
  list(development = development, evaluation = evaluation, folds = folds, split = split)
}
current_history <- function() {
  history <- as.data.table(read_parquet(file.path(current_input(), "history_re_inputs.parquet")))
  stopifnot(all(is.na(history$game_type) | history$game_type == "R"),
    all(!is.na(history$game_type) | history$game_year == 2025L),
    !anyDuplicated(history[, .(game_pk, at_bat_number, pitch_number)]))
  observations <- prepare_re_observations(history)
  observations[, `:=`(game_pk = as.character(game_pk),
    year = as.integer(format(game_date, "%Y")))]
  stopifnot(setequal(observations$year, 2023:2025),
    all(is.finite(observations$runs_to_end)), all(observations$runs_to_end >= 0))
  observations
}
current_re <- function(observations, weight) {
  table <- fixed_clock_re288_weighted_table_1d(observations, shrinkage = weight)
  list(table = table, shrinkage = weight,
    table_sha256 = fixed_clock_re288_hash_1d(table), training_years = 2023:2025,
    training_games = uniqueN(observations$game_pk), training_pitches = nrow(observations))
}
current_opportunities <- function(ledger, re_model) {
  route_revealed_empirical_count_context_1d(
    prepare_revealed_challenge_policy_opportunities_1d(ledger, re_model))
}
current_priors <- function(ledger, alpha = current_spec$alpha, fold_id = "pre_all_star_2026") {
  rows <- build_revealed_empirical_margin_prior_rows_1d(ledger, require_abs_eligible = TRUE)
  assert_revealed_challenge_prior_1d_clean(rows)
  priors <- fit_revealed_empirical_margin_priors_1d(rows, alpha = alpha,
    bin_width_inches = current_spec$bin_width_inches, fold_id = fold_id)
  invisible(lapply(priors, validate_empirical_challenge_margin_prior_1d))
  priors
}
# Same probit GAM specification and bam options used for the adopted fit.
current_widths <- function(ledger, re_model, fold = 1L) {
  selection <- build_revealed_challenge_selection_1d(ledger, re_model,
    require_positive_inventory = TRUE)
  assert_revealed_challenge_selection_1d_outcome_free(selection, "width inputs")
  set.seed(fixed_clock_bootstrap_seed_1d(current_spec$seed, fold, "fit_effective_widths"))
  roles <- revealed_challenge_selection_1d_roles()
  fitted <- setNames(lapply(roles, function(role_value) {
    local <- selection[role == role_value & abs(role_margin_inches) <= 3]
    stopifnot(nrow(local) >= 100L, sum(local$challenged) >= 5L,
      sum(1L - local$challenged) >= 5L)
    specification <- .revealed_selection_training_spec_1d(local, FALSE)
    formula <- .revealed_selection_formula_1d(specification)
    warnings <- character()
    model <- withCallingHandlers(mgcv::bam(formula$formula, data = specification$data,
      family = stats::binomial(link = "probit"), method = "fREML",
      discrete = TRUE, nthreads = 2L, gc.level = 1L), warning = function(condition) {
        warnings <<- unique(c(warnings, conditionMessage(condition)))
        invokeRestart("muffleWarning")
      })
    slope <- unname(coef(model)[["role_margin_inches"]])
    stopifnot(isTRUE(model$converged), is.finite(slope), slope > 0,
              all(is.finite(coef(model))))
    list(estimates = data.table(role = role_value, sigma_inches = 1 / slope,
      margin_probit_slope = slope, rows = nrow(local), challenges = sum(local$challenged),
      converged = isTRUE(model$converged), iterations = model$iter,
      formula = formula$formula_text, warnings = paste(warnings, collapse = " | ")),
      coefficients = coef(model), smoothing_parameters = model$sp,
      outer_info = model$outer.info, rank = model$rank,
      training_game_ids = sort(unique(as.character(local$game_pk))),
      data_sha256 = digest(specification$data, algo = "sha256"))
  }), roles)
  estimates <- rbindlist(lapply(fitted, `[[`, "estimates"))
  list(estimates = estimates, fits = fitted,
       effective_width = setNames(estimates$sigma_inches, estimates$role))
}
current_aggregate <- function(game_role) {
  team <- .revealed_policy_add_combined_1d(game_role,
    c("game_pk", "team_id", "policy", "policy_family"))
  stopifnot(all(team[, uniqueN(team_id), by = .(game_pk, policy, role)]$V1 == 2L))
  result <- team[, lapply(.SD, sum), by = .(game_pk, policy, role), .SDcols = current_measures]
  result[startsWith(policy, "bellman__"), policy := "bellman_optimal"]
  result[policy == "exact_location_oracle", policy := "oracle"]
  result[, game_pk := as.character(game_pk)]
  result[]
}
current_replay <- function(bellman, opportunities) {
  clock <- fixed_clock_policy_clock_1d(opportunities)
  truth <- fixed_clock_policy_truth_1d(opportunities)
  observed <- fixed_clock_policy_observed_actions_1d(opportunities)
  replay <- evaluate_fixed_clock_bellman_policies_1d(bellman, clock, truth,
    compliance = "perfect", initial_inventory = 2L,
    require_game_separation = TRUE, return_level = "full")
  x <- replay$replay
  stopifnot(max(abs(x$inventory_probability_0 + x$inventory_probability_1 +
    x$inventory_probability_2 - 1)) < 1e-9,
    max(abs(x$expected_challenges - x$expected_successes - x$expected_failures)) < 1e-9,
    !any(replay$policy_actions$truth_used_by_decision_rule))
  comparators <- current_aggregate(evaluate_fixed_clock_comparators_1d(clock, truth, observed)$game_role)
  list(result = replay, clock = clock, comparators = comparators,
       game_values = rbindlist(list(current_aggregate(replay$game_role), comparators)))
}
current_cases <- function(sensitivity = FALSE) {
  cases <- data.table(case_id = "primary", re_weight = 100, alpha_offense = 30,
                      alpha_defense = 10, future_weight = 0)
  if (sensitivity) cases <- rbindlist(list(cases, data.table(
    case_id = c("re_30", "re_300", "offense_10", "offense_100", "defense_3", "defense_30",
                "future_1", "future_3"),
    re_weight = c(30, 300, rep(100, 6)),
    alpha_offense = c(30, 30, 10, 100, 30, 30, 30, 30),
    alpha_defense = c(10, 10, 10, 10, 3, 30, 10, 10),
    future_weight = c(rep(0, 6), 1, 3))))
  cases
}
