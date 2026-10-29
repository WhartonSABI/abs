#!/usr/bin/env Rscript
# Run from the repository root. No output is written to data/, results/, or paper/.
args <- commandArgs(trailingOnly = TRUE)
command <- if (length(args)) args[[1L]] else "all"
if (command %in% c("help", "--help", "-h")) {
  cat(paste0("Current paper analysis\n",
    "  Rscript scripts/current_analysis/run.R check       # validate inputs only\n",
    "  Rscript scripts/current_analysis/run.R prepare     # RE, priors, calibration\n",
    "  Rscript scripts/current_analysis/run.R primary     # fit and evaluate adopted policy\n",
    "  Rscript scripts/current_analysis/run.R replay      # evaluate results/bellman_policy.rds\n",
    "  Rscript scripts/current_analysis/run.R sensitivity # primary plus fixed nearby cases\n",
    "  Rscript scripts/current_analysis/run.R summarize   # paired whole-game intervals\n",
    "  Rscript scripts/current_analysis/run.R all         # prepare, primary, summarize\n",
    "Optional case IDs may follow sensitivity. Inputs: ABS_ANALYSIS_INPUT; outputs: ABS_ANALYSIS_OUTPUT.\n"))
  quit(status = 0L)
}
stopifnot(command %in% c("check", "prepare", "primary", "replay", "sensitivity", "summarize", "all"))
source("scripts/current_analysis/common.R")
out <- current_output()
if (command == "summarize") {
  source("scripts/current_analysis/summarize.R")
  quit(status = 0L)
}
identity <- current_identity()
identity_hash <- digest(identity, algo = "sha256")
data <- current_data()
audit <- list(status = "passed", input_identity = identity_hash, inputs = identity$inputs,
  sources = identity$sources, specification = current_spec,
  development_games = uniqueN(data$development$game_pk), evaluation_games = uniqueN(data$evaluation$game_pk),
  development_rows = nrow(data$development), evaluation_rows = nrow(data$evaluation),
  disjoint_game_split = TRUE, strict_eligible_information = TRUE,
  R = as.character(getRversion()), packages = lapply(c("arrow", "data.table", "digest", "jsonlite", "mgcv", "mvtnorm", "rprojroot"),
    function(p) list(package = p, version = as.character(packageVersion(p)))))
current_json(audit, file.path(out, "input_audit.json"))
if (command == "check") {
  message("Current inputs validated: 1442 development games, 983 evaluation games.")
  quit(status = 0L)
}
historical <- NULL
input_cache <- new.env(parent = emptyenv())
get_inputs <- function(weight) {
  key <- as.character(weight)
  if (exists(key, input_cache, inherits = FALSE)) return(get(key, input_cache))
  path <- file.path(out, "inputs", paste0("re", weight, ".rds"))
  if (file.exists(path)) {
    value <- readRDS(path)
    if (!identical(value$input_identity, identity_hash))
      stop("Cached inputs differ from current source/data. Use a new ABS_ANALYSIS_OUTPUT directory: ", path)
  } else {
    if (is.null(historical)) historical <<- current_history()
    re_model <- current_re(historical, weight)
    message("Fitting development-only probit calibration for RE", weight)
    calibration <- current_widths(data$development, re_model)
    value <- list(input_identity = identity_hash, weight = weight, re_model = re_model,
      calibration = calibration, effective_width = calibration$effective_width,
      development_opportunities = current_opportunities(data$development, re_model),
      test_opportunities = current_opportunities(data$evaluation, re_model))
    current_rds(value, path)
    fwrite(calibration$estimates, file.path(out, "inputs", paste0("re", weight, "_calibration.csv")))
  }
  assign(key, value, input_cache)
  value
}
if (command == "prepare") {
  x <- get_inputs(100)
  current_rds(current_priors(data$development), file.path(out, "inputs", "priors.rds"))
  current_rds(x$re_model, file.path(out, "inputs", "re288_model.rds"))
  message("Prepared current RE100, role priors30/10, and probit calibrations.")
  quit(status = 0L)
}
cases <- current_cases(command == "sensitivity")
if (length(args) > 1L) {
  stopifnot(command == "sensitivity", all(args[-1L] %in% cases$case_id))
  requested <- unique(args[-1L])
} else requested <- cases$case_id
dir.create(file.path(out, "policy"), recursive = TRUE, showWarnings = FALSE)
case_path <- file.path(out, "policy", "cases.csv")
# Preserve completed sensitivity cases if a later invocation requests only primary.
if (file.exists(case_path)) {
  previous <- fread(case_path)
  allowed <- current_cases(TRUE)
  stopifnot(all(previous$case_id %in% allowed$case_id),
    isTRUE(all.equal(previous, allowed[match(previous$case_id, case_id)], check.attributes = FALSE)))
  if (nrow(previous) > nrow(cases)) cases <- previous
}
fwrite(cases, case_path)
if (command == "replay") {
  model_path <- file.path(current_root(), "results", "bellman_policy.rds")
  re_path <- file.path(current_root(), "results", "re288_model.rds")
  stopifnot(file.exists(model_path), file.exists(re_path))
  primary_re <- readRDS(re_path)
  stopifnot(primary_re$shrinkage == 100)
  common_opportunities <- current_opportunities(data$evaluation, primary_re)
} else {
  primary_inputs <- get_inputs(100)
  common_opportunities <- primary_inputs$test_opportunities
}
common_clock <- fixed_clock_policy_clock_1d(common_opportunities)
common_truth <- fixed_clock_policy_truth_1d(common_opportunities)
common_observed <- fixed_clock_policy_observed_actions_1d(common_opportunities)
stopifnot(uniqueN(common_clock$game_pk) == 983L, sum(common_observed$observed_challenge) == 4516L)
common_comparators <- current_aggregate(evaluate_fixed_clock_comparators_1d(
  common_clock, common_truth, common_observed)$game_role)
keys <- fixed_clock_direct_policy_key_columns_1d()
common_keys <- do.call(paste, c(common_clock[, ..keys], sep = "\r"))
for (id in requested) {
  specification <- cases[case_id == id]
  case_dir <- file.path(out, "policy", "cases", id)
  dir.create(case_dir, recursive = TRUE, showWarnings = FALSE)
  completion <- file.path(case_dir, "complete.json")
  spec_hash <- digest(specification, algo = "sha256")
  if (file.exists(completion)) {
    saved <- fromJSON(completion)
    stopifnot(saved$input_identity == identity_hash, saved$specification_sha256 == spec_hash)
    if (command != "replay" && saved$fit_origin != "refitted")
      stop("This output contains a frozen-model replay. Use a separate ABS_ANALYSIS_OUTPUT to refit.")
    if (command == "replay") {
      stopifnot(saved$fit_origin == "released fitted model replay",
        saved$fitted_model_sha256 == current_hash(model_path),
        saved$released_RE_sha256 == current_hash(re_path))
    }
    message("Already complete: ", id)
    next
  }
  started <- proc.time()[["elapsed"]]
  if (command == "replay") {
    bellman <- readRDS(model_path)
    opportunities <- common_opportunities
    effective_width <- bellman$fits[[1L]]$perception_sigma
    fit_origin <- "released fitted model replay"
  } else {
    x <- get_inputs(specification$re_weight)
    priors <- current_priors(data$development,
      c(offense = specification$alpha_offense, defense = specification$alpha_defense))
    message("Fitting Bellman policy: ", id)
    bellman <- fit_pooling_bellman(x$development_opportunities, priors, x$effective_width,
      transition_n = specification$future_weight, profile_n = specification$future_weight,
      tol = current_spec$tolerance, lookup_grid_step = current_spec$requested_lookup_step,
      verify_operator = TRUE)
    opportunities <- x$test_opportunities
    effective_width <- x$effective_width
    fit_origin <- "refitted"
    current_rds(bellman, file.path(case_dir, "bellman.rds"))
  }
  fit <- bellman$fits[[1L]]
  stopifnot(is.finite(fit$residual), fit$residual <= 1e-7,
    fit$transition_n == specification$future_weight, fit$profile_n == specification$future_weight,
    fit$prior_fits$offense$context_prior_strength == specification$alpha_offense,
    fit$prior_fits$defense$context_prior_strength == specification$alpha_defense,
    setequal(fit$training_games, data$development$game_pk),
    all(vapply(fit$lookups, function(v) abs(v$grid_step - 0.005) < 1e-12, TRUE)))
  replay <- current_replay(bellman, opportunities)
  own <- copy(replay$game_values)[, valuation := "own"]
  revised <- copy(replay$result$replay)
  matches <- match(do.call(paste, c(revised[, ..keys], sep = "\r")), common_keys)
  stopifnot(!anyNA(matches))
  revised[, expected_captured_re := expected_successes * common_clock$stake_G[matches]]
  common <- rbindlist(list(current_aggregate(.revealed_policy_game_role_summary_1d(revised)),
                           common_comparators))[, valuation := "common"]
  games <- rbindlist(list(own, common))
  stopifnot(all(games[, uniqueN(game_pk), by = .(policy, role, valuation)]$V1 == 983L))
  fwrite(games, file.path(case_dir, "game_values.csv"))
  fwrite(fit$state_values, file.path(case_dir, "state_values.csv"))
  fwrite(specification, file.path(case_dir, "specification.csv"))
  if (id == "primary") write_parquet(replay$result$policy_actions, file.path(case_dir, "policy_actions.parquet"))
  current_json(list(status = "complete", case_id = id, input_identity = identity_hash,
    specification_sha256 = spec_hash, fit_origin = fit_origin,
    fitted_model_sha256 = if (command == "replay") current_hash(model_path) else current_hash(file.path(case_dir, "bellman.rds")),
    released_RE_sha256 = if (command == "replay") current_hash(re_path) else NULL,
    games = 983L, development_games = 1442L, effective_width = effective_width,
    residual = fit$residual, iterations = fit$iterations,
    common_valuation_RE_weight = 100, realized_lookup_grid_step = 0.005,
    truth_used_by_decision_rule = FALSE, fast_fit_audit = fit$fast_fit_audit,
    elapsed_seconds = proc.time()[["elapsed"]] - started), completion)
  message("Completed ", id, " in ", round(proc.time()[["elapsed"]] - started, 1), " seconds")
  rm(bellman, fit, replay, revised); gc(verbose = FALSE)
}
stopifnot(identical(identity, current_identity()))
if (command %in% c("all", "replay")) source("scripts/current_analysis/summarize.R")
