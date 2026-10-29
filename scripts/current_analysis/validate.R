#!/usr/bin/env Rscript
# Optional reconstruction of the manuscript's conditional selection procedure.
# Historical RE validation precedes margin validation on development games;
# future pooling is then scored by replay on held-out development games.
args <- commandArgs(trailingOnly = TRUE)
command <- if (length(args)) args[[1L]] else "help"
if (command %in% c("help", "--help", "-h")) {
  cat(paste0("Run from the repository root, in order:\n",
    "  Rscript scripts/current_analysis/validate.R upstream\n",
    "  Rscript scripts/current_analysis/validate.R folds\n",
    "  Rscript scripts/current_analysis/validate.R future [fold numbers]\n",
    "  Rscript scripts/current_analysis/validate.R summarize\n",
    "The future stage fits 10 candidates in each of 5 folds. It never selects on evaluation games.\n"))
  quit(status = 0L)
}
stopifnot(command %in% c("upstream", "folds", "future", "summarize"))
source("scripts/current_analysis/common.R")
out <- file.path(current_output(), "validation")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
identity <- current_identity()
identity_hash <- digest(identity, algo = "sha256")
protocol <- list(input_identity = identity_hash, grid = current_grid,
  RE_loss = "Pooled held-out per-pitch MSE: train 2023, score 2024; train 2023-24, score 2025",
  margin_loss = "Pitch-average CRPS in five fixed development-game folds",
  future_score = "Mean correction runs across held-out development games, both teams and roles",
  tie_rule = "Largest pooling strength attaining the exact optimum",
  upstream_specification = list(RE = 100, alpha_offense = 30, alpha_defense = 10),
  future_selection_conditional_on_upstream = TRUE, evaluation_outcomes_used = FALSE)
protocol_path <- file.path(out, "protocol.json")
if (file.exists(protocol_path)) {
  stopifnot(fromJSON(protocol_path)$input_identity == identity_hash)
} else current_json(protocol, protocol_path)
ratio_stats <- function(loss_sum, n) {
  G <- length(n); N <- sum(n); mu <- sum(loss_sum) / N
  se <- sqrt(G / (G - 1) * sum((loss_sum - mu * n)^2)) / N
  list(games = G, pitches = N, mse = mu, game_cluster_se = se)
}
if (command == "upstream") {
  observations <- current_history()
  scores <- list(); i <- 0L
  state_cols <- c("outs", "base_state", "balls", "strikes")
  for (year_value in 2024:2025) {
    train <- observations[year < year_value]
    validation <- observations[year == year_value]
    stopifnot(max(train$game_date) < min(validation$game_date),
      !any(train$game_pk %chin% validation$game_pk))
    stats <- validation[, .(n = .N, sum_y = sum(runs_to_end), sum_y2 = sum(runs_to_end^2)),
                         by = c("game_pk", state_cols)]
    for (weight in current_grid) {
      table <- fixed_clock_re288_weighted_table_1d(train, shrinkage = weight)
      predicted <- merge(stats, table[, c(state_cols, "re"), with = FALSE],
                         by = state_cols, all.x = TRUE, sort = FALSE)
      stopifnot(nrow(predicted) == nrow(stats), !anyNA(predicted$re))
      predicted[, squared_error_sum := sum_y2 - 2 * re * sum_y + n * re^2]
      score <- predicted[, .(pitches = sum(n), squared_error_sum = sum(squared_error_sum)), by = game_pk]
      score[, `:=`(weight = weight, validation_year = year_value)]
      i <- i + 1L; scores[[i]] <- score
    }
  }
  re_games <- rbindlist(scores)
  re_metrics <- re_games[, ratio_stats(squared_error_sum, pitches), by = weight]
  setorder(re_metrics, weight)
  selected_re <- max(re_metrics[mse == min(mse), weight])
  fwrite(re_games, file.path(out, "re_game_scores.csv"))
  fwrite(re_metrics, file.path(out, "re_metrics.csv"))
  data <- current_data()
  rows <- build_revealed_empirical_margin_prior_rows_1d(data$development, require_abs_eligible = TRUE)
  assert_revealed_challenge_prior_1d_clean(rows)
  margin <- select_revealed_empirical_margin_alpha_1d(rows, fold_assignment = data$folds,
    folds = 5L, seed = current_spec$seed, alpha_grid = current_grid, bin_width_inches = 0.01)
  metrics <- copy(margin$metrics)
  metrics[, mean_crps_inches := -mean_score]
  # The shared helper also reports its generic one-SE rule. The paper selects
  # the mean-score optimum; retain one-SE diagnostics separately and label them.
  if ("selected" %in% names(metrics)) setnames(metrics, "selected", "one_se_selected")
  metrics[, selected := alpha == max(alpha[mean_crps_inches == min(mean_crps_inches)]), by = role]
  selected_alpha <- setNames(metrics[selected == TRUE, alpha], metrics[selected == TRUE, role])
  fwrite(metrics, file.path(out, "margin_metrics.csv"))
  fwrite(margin$game_scores, file.path(out, "margin_game_scores.csv"))
  selection <- list(input_identity = identity_hash, RE = selected_re,
    alpha_offense = unname(selected_alpha[["offense"]]), alpha_defense = unname(selected_alpha[["defense"]]),
    evaluation_outcomes_used = FALSE, selection_rule = "Optimum mean loss, exact ties prefer greater pooling")
  current_json(selection, file.path(out, "upstream_selection.json"))
  stopifnot(selected_re == 100, selected_alpha[["offense"]] == 30, selected_alpha[["defense"]] == 10)
  message("Upstream selection reproduced: RE100, offensive prior30, defensive prior10.")
}
if (command == "folds") {
  selection <- fromJSON(file.path(out, "upstream_selection.json"))
  stopifnot(selection$input_identity == identity_hash, selection$RE == 100,
    selection$alpha_offense == 30, selection$alpha_defense == 10)
  data <- current_data()
  re_model <- current_re(current_history(), 100)
  for (fold_id in 1:5) {
    path <- file.path(out, "folds", paste0("fold_", fold_id, ".rds"))
    if (file.exists(path)) {
      stopifnot(readRDS(path)$input_identity == identity_hash)
      message("Already prepared fold ", fold_id); next
    }
    train_ids <- sort(data$folds[fold != fold_id, game_pk])
    validation_ids <- sort(data$folds[fold == fold_id, game_pk])
    train <- data$development[game_pk %chin% train_ids]
    validation <- data$development[game_pk %chin% validation_ids]
    priors <- current_priors(train, fold_id = paste0("future_value_fold_", fold_id))
    calibration <- current_widths(train, re_model, fold = fold_id)
    stopifnot(!any(train_ids %chin% validation_ids),
      all(vapply(priors, function(p) all(p$training_games %in% train_ids), TRUE)),
      all(vapply(calibration$fits, function(p) all(p$training_game_ids %in% train_ids), TRUE)))
    current_rds(list(input_identity = identity_hash, fold_id = fold_id,
      train_game_ids = train_ids, validation_game_ids = validation_ids,
      train_opportunities = current_opportunities(train, re_model),
      validation_opportunities = current_opportunities(validation, re_model),
      priors = priors, effective_width = calibration$effective_width, calibration = calibration), path)
    message("Prepared training-only nuisance models for fold ", fold_id)
  }
}
if (command == "future") {
  fold_ids <- if (length(args) > 1L) as.integer(args[-1L]) else 1:5
  stopifnot(!anyNA(fold_ids), all(fold_ids %in% 1:5), !anyDuplicated(fold_ids))
  for (fold_id in fold_ids) {
    input_path <- file.path(out, "folds", paste0("fold_", fold_id, ".rds"))
    x <- readRDS(input_path)
    stopifnot(x$input_identity == identity_hash)
    input_hash <- current_hash(input_path)
    for (weight in current_grid) {
      directory <- file.path(out, "cv", paste0("fold_", fold_id), paste0("lambda_", weight))
      completion <- file.path(directory, "complete.json")
      if (file.exists(completion)) {
        saved <- fromJSON(completion)
        stopifnot(saved$input_identity == identity_hash, saved$fold_input_sha256 == input_hash)
        message("Already complete fold ", fold_id, " lambda ", weight); next
      }
      started <- proc.time()[["elapsed"]]
      bellman <- fit_pooling_bellman(x$train_opportunities, x$priors, x$effective_width,
        transition_n = weight, profile_n = weight, tol = 1e-7, lookup_grid_step = 0.02,
        verify_operator = weight %in% range(current_grid))
      fit <- bellman$fits[[1L]]
      stopifnot(fit$residual <= 1e-7, setequal(fit$training_games, x$train_game_ids),
        !any(fit$training_games %in% x$validation_game_ids),
        all(vapply(fit$lookups, function(v) abs(v$grid_step - 0.005) < 1e-12, TRUE)))
      result <- current_replay(bellman, x$validation_opportunities)
      games <- result$game_values[policy == "bellman_optimal"]
      games[, `:=`(fold = fold_id, lambda_F = weight)]
      stopifnot(all(games[, uniqueN(game_pk), by = role]$V1 == length(x$validation_game_ids)))
      dir.create(directory, recursive = TRUE, showWarnings = FALSE)
      fwrite(games, file.path(directory, "game_values.csv"))
      current_rds(list(arrival = fit$arrival, continuation = fit$continuation,
        state_values = fit$state_values, training_games = fit$training_games,
        lambda_F = weight, effective_width = x$effective_width), file.path(directory, "solution.rds"))
      current_json(list(status = "complete", input_identity = identity_hash,
        fold_input_sha256 = input_hash, fold = fold_id, lambda_F = weight,
        residual = fit$residual, iterations = fit$iterations, truth_used_by_decision_rule = FALSE,
        fast_fit_audit = fit$fast_fit_audit, elapsed_seconds = proc.time()[["elapsed"]] - started), completion)
      rm(bellman, fit, result); gc(verbose = FALSE)
    }
  }
}
if (command == "summarize") {
  combinations <- CJ(fold = 1:5, lambda_F = current_grid)
  pieces <- lapply(seq_len(nrow(combinations)), function(i) {
    row <- combinations[i]
    directory <- file.path(out, "cv", paste0("fold_", row$fold), paste0("lambda_", row$lambda_F))
    audit <- fromJSON(file.path(directory, "complete.json"))
    stopifnot(audit$status == "complete", audit$input_identity == identity_hash,
      audit$fold_input_sha256 == current_hash(file.path(out, "folds", paste0("fold_", row$fold, ".rds"))))
    fread(file.path(directory, "game_values.csv"), colClasses = c(game_pk = "character"))
  })
  games <- rbindlist(pieces)
  stopifnot(!anyDuplicated(games[, .(game_pk, role, lambda_F)]),
    all(games[, uniqueN(game_pk), by = .(lambda_F, role)]$V1 == 1442L),
    all(games[, uniqueN(fold), by = game_pk]$V1 == 1L))
  metrics <- games[role == "combined", .(games = .N, mean_runs = mean(captured_re),
    se_runs = sd(captured_re) / sqrt(.N), total_runs = sum(captured_re)), by = lambda_F]
  selected <- max(metrics[mean_runs == max(mean_runs), lambda_F])
  metrics[, selected := lambda_F == selected]
  fwrite(games, file.path(out, "future_game_values.csv"))
  fwrite(metrics, file.path(out, "future_metrics.csv"))
  current_json(list(status = "complete", input_identity = identity_hash,
    RE = 100, alpha_offense = 30, alpha_defense = 10, selected_lambda_F = selected,
    development_games = 1442L, heldout_games_equal_weight = TRUE,
    evaluation_outcomes_used = FALSE, conditional_on_upstream_parameters = TRUE),
    file.path(out, "selection.json"))
  stopifnot(selected == 0)
  message("Future selection reproduced: lambda_F = 0.")
}
