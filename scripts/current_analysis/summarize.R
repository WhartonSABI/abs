#!/usr/bin/env Rscript
# Current fixed-fit policy summaries; paired whole-game bootstrap for all cases.
# Run only after every cases/<case_id>/game_values.csv is ready.
suppressPackageStartupMessages({library(data.table); library(jsonlite); library(digest)})
setDTthreads(2L)
Sys.setenv(OMP_NUM_THREADS="2", OPENBLAS_NUM_THREADS="2",
           VECLIB_MAXIMUM_THREADS="2", MKL_NUM_THREADS="2")
source("scripts/current_analysis/common.R")
out <- file.path(current_output(), "policy")
case_path <- file.path(out, "cases.csv")
cases <- fread(case_path)
stopifnot("case_id" %in% names(cases), !anyNA(cases$case_id), !anyDuplicated(cases$case_id))
primary_case <- "primary"
stopifnot(primary_case %in% cases$case_id)
paths <- file.path(out, "cases", cases$case_id, "game_values.csv")
if (!all(file.exists(paths))) stop("Case files are not all ready: ",
  paste(cases$case_id[!file.exists(paths)], collapse = ", "))
hash_file <- function(p) digest(file = p, algo = "sha256")
input_hashes <- data.table(path = c(case_path, paths), sha256 = vapply(c(case_path, paths), hash_file, ""))
pieces <- lapply(seq_along(paths), function(j) {
  z <- fread(paths[j], colClasses = c(game_pk = "character"))
  z[, case_id := cases$case_id[j]]; z
})
x <- rbindlist(pieces, use.names = TRUE)
keys <- c("case_id", "game_pk", "policy", "role", "valuation")
measures <- c("captured_re", "attempts", "successes", "failures")
stopifnot(all(c(keys, measures) %in% names(x)), !anyNA(x[, c(keys, measures), with = FALSE]),
          !anyDuplicated(x[, ..keys]), all(is.finite(as.matrix(x[, ..measures]))),
          setequal(x$policy, c("bellman_optimal", "observed", "oracle")),
          setequal(x$role, c("offense", "defense", "combined")),
          setequal(x$valuation, c("own", "common")))
setorderv(x, keys)
ids <- sort(unique(x[case_id == primary_case, game_pk]))
stopifnot(length(ids) == 983L)
grid_check <- x[, .(rows = .N, games = uniqueN(game_pk),
                    correct_games = setequal(game_pk, ids)),
                by = .(case_id, policy, role, valuation)]
stopifnot(nrow(grid_check) == nrow(cases) * 18L,
          all(grid_check$rows == 983L), all(grid_check$games == 983L),
          all(grid_check$correct_games))

checks <- list()
add_check <- function(name, value, discrepancy = NA_real_) {
  checks[[length(checks) + 1L]] <<- list(check = name, passed = isTRUE(value), maximum_discrepancy = discrepancy)
  if (!isTRUE(value)) stop("Validation failed: ", name)
}
mass_error <- max(abs(x$attempts - x$successes - x$failures))
add_check("challenge mass closes", mass_error < 1e-8, mass_error)
add_check("attempts successes and failures nonnegative", min(as.matrix(x[, .(attempts, successes, failures)])) >= -1e-10)
role_sum <- x[role != "combined", lapply(.SD, sum),
              by = .(case_id, game_pk, policy, valuation), .SDcols = measures]
combined <- x[role == "combined", c("case_id", "game_pk", "policy", "valuation", measures), with = FALSE]
role_check <- merge(role_sum, combined, by = c("case_id", "game_pk", "policy", "valuation"), suffixes = c(".sum", ".combined"))
role_error <- max(vapply(measures, function(m) max(abs(role_check[[paste0(m, ".sum")]] - role_check[[paste0(m, ".combined")]])), 0))
add_check("combined values equal offense plus defense", role_error < 1e-8, role_error)
oracle_ref <- x[policy == "oracle", .(case_id, game_pk, role, valuation, oracle_re = captured_re)]
bound <- merge(x, oracle_ref, by = c("case_id", "game_pk", "role", "valuation"))
bound_error <- max(bound$captured_re - bound$oracle_re)
add_check("each policy bounded by matching oracle", bound_error < 1e-8, bound_error)
add_check("oracle never fails", max(abs(x[policy == "oracle", failures])) < 1e-10)
own <- x[valuation == "own" & policy != "oracle"]
common <- x[valuation == "common" & policy != "oracle"]
invariance <- merge(own, common, by = c("case_id", "game_pk", "policy", "role"), suffixes = c(".own", ".common"))
action_error <- max(vapply(c("attempts", "successes", "failures"), function(m)
  max(abs(invariance[[paste0(m, ".own")]] - invariance[[paste0(m, ".common")]])), 0))
add_check("reward valuation leaves nonoracle actions unchanged", action_error < 1e-8, action_error)
common_ref <- x[case_id == primary_case & valuation == "common" & policy != "bellman_optimal",
                c("game_pk", "policy", "role", measures), with = FALSE]
common_all <- x[valuation == "common" & policy != "bellman_optimal"]
common_check <- merge(common_all, common_ref, by = c("game_pk", "policy", "role"), suffixes = c(".case", ".baseline"))
common_error <- max(vapply(measures, function(m)
  max(abs(common_check[[paste0(m, ".case")]] - common_check[[paste0(m, ".baseline")]])), 0))
add_check("common observed and oracle values invariant across cases", common_error < 1e-8, common_error)
base_own <- x[case_id == primary_case & valuation == "own"]
base_common <- x[case_id == primary_case & valuation == "common"]
base_check <- merge(base_own, base_common, by = c("game_pk", "policy", "role"), suffixes = c(".own", ".common"))
baseline_valuation_error <- max(vapply(measures, function(m)
  max(abs(base_check[[paste0(m, ".own")]] - base_check[[paste0(m, ".common")]])), 0))
add_check("baseline own and common valuation coincide", baseline_valuation_error < 1e-8, baseline_valuation_error)

seed <- 20260904L; reps <- 5000L; n <- length(ids)
weight_path <- file.path(out, "bootstrap_weights.rds")
if (file.exists(weight_path)) {
  saved <- readRDS(weight_path)
  stopifnot(identical(saved$game_ids, ids), identical(saved$seed, seed), identical(saved$reps, reps))
  weights <- saved$weights
} else {
  set.seed(seed)
  weights <- rmultinom(reps, n, rep(1 / n, n))
  saveRDS(list(game_ids = ids, seed = seed, reps = reps, weights = weights), weight_path, compress = FALSE)
}
add_check("each bootstrap draws exactly 983 whole games", identical(dim(weights), c(n, reps)) && all(colSums(weights) == n))
weights_hash <- digest(weights, algo = "sha256")
groups <- c("case_id", "policy", "role", "valuation")
x[, group_id := .GRP, by = groups]
metadata <- unique(x[, c("group_id", groups), with = FALSE]); setorder(metadata, group_id)
vector_list <- list(); vector_hashes <- character(); mapping <- list(); map_i <- 0L
for (gi in metadata$group_id) {
  z <- x[group_id == gi][match(ids, game_pk)]
  for (m in c("captured_re", "attempts", "successes")) {
    v <- as.numeric(z[[m]]); h <- digest(v, algo = "sha256")
    vi <- match(h, vector_hashes)
    if (is.na(vi)) {
      vi <- length(vector_hashes) + 1L; vector_hashes[vi] <- h; vector_list[[vi]] <- v
    } else stopifnot(identical(v, vector_list[[vi]]))
    map_i <- map_i + 1L
    mapping[[map_i]] <- data.table(group_id = gi, metric = m, vector_id = vi)
  }
}
mapping <- rbindlist(mapping)
values <- do.call(cbind, vector_list)
draws_path <- file.path(out, "bootstrap_vector_cache.rds")
cached <- if (file.exists(draws_path)) readRDS(draws_path) else NULL
boot <- matrix(NA_real_, nrow = reps, ncol = length(vector_hashes))
if (!is.null(cached) && identical(cached$weights_hash, weights_hash)) {
  ii <- match(vector_hashes, cached$vector_hashes); known <- which(!is.na(ii))
  if (length(known)) boot[, known] <- cached$draws[, ii[known], drop = FALSE]
}
missing <- which(!is.finite(boot[1, ]))
message("Bootstrapping ", length(missing), " distinct measure vectors (", length(vector_hashes), " total)")
for (chunk in split(missing, ceiling(seq_along(missing) / 64L))) {
  boot[, chunk] <- crossprod(weights, values[, chunk, drop = FALSE])
}
saveRDS(list(weights_hash = weights_hash, vector_hashes = vector_hashes, draws = boot), draws_path, compress = FALSE)
add_check("bootstrap totals finite", all(is.finite(boot)))
# Independent direct sums for deterministic sample/vector pairs.
test_reps <- c(1L, 17L, 101L, 1001L, 5000L)
test_cols <- unique(round(seq(1, ncol(values), length.out = min(7, ncol(values)))))
brute_error <- max(vapply(test_reps, function(b) max(vapply(test_cols,
  function(j) abs(sum(rep(values[, j], weights[, b])) - boot[b, j]), 0)), 0))
add_check("matrix bootstrap matches direct replicated-game sums", brute_error < 1e-8, brute_error)

get_vals <- function(gi, bootstrap = FALSE) {
  map <- mapping[group_id == gi]
  vv <- setNames(lapply(c("captured_re", "attempts", "successes"), function(m) {
    vi <- map[metric == m, vector_id]
    if (bootstrap) boot[, vi] else sum(values[, vi])
  }), c("captured_re", "attempts", "successes"))
  vv$failures <- vv$attempts - vv$successes; vv
}
find_group <- function(case, pol, rr, val) {
  zz <- metadata[case_id == case & policy == pol & role == rr & valuation == val, group_id]
  stopifnot(length(zz) == 1L); zz
}
divide <- function(a, b) ifelse(abs(b) > 1e-12, a / b, NA_real_)
metrics_from <- function(v, obs, oracle) {
  gain <- v$captured_re - obs$captured_re
  c(v, list(captured_re_per_game = v$captured_re / n,
            captured_re_per_team_game = v$captured_re / (2 * n),
            attempts_per_game = v$attempts / n,
            success_rate = divide(v$successes, v$attempts),
            observed_re = obs$captured_re, oracle_re = oracle$captured_re,
            gain_over_observed_re = gain,
            gain_over_observed_re_per_game = gain / n,
            share_of_oracle = divide(v$captured_re, oracle$captured_re),
            fraction_observed_to_oracle_gap_closed = divide(gain, oracle$captured_re - obs$captured_re)))
}
interval <- function(v) {
  if (!any(is.finite(v))) return(c(lower95 = NA_real_, upper95 = NA_real_))
  setNames(as.numeric(quantile(v[is.finite(v)], c(.025, .975), type = 7)), c("lower95", "upper95"))
}
summary_rows <- vector("list", nrow(metadata))
pair_rows <- list(); pair_i <- 0L
paired_metrics <- c("captured_re", "attempts", "successes", "failures", "captured_re_per_game", "attempts_per_game", "success_rate", "share_of_oracle")
for (j in seq_len(nrow(metadata))) {
  mm <- metadata[j]; gi <- mm$group_id
  obs_gi <- find_group(mm$case_id, "observed", mm$role, mm$valuation)
  oracle_gi <- find_group(mm$case_id, "oracle", mm$role, mm$valuation)
  vv <- get_vals(gi); bb <- get_vals(gi, TRUE)
  obs <- get_vals(obs_gi); obs_b <- get_vals(obs_gi, TRUE)
  oracle <- get_vals(oracle_gi); oracle_b <- get_vals(oracle_gi, TRUE)
  point <- metrics_from(vv, obs, oracle); draws <- metrics_from(bb, obs_b, oracle_b)
  row <- as.list(mm[, ..groups]); row$games <- n; row$team_games <- 2 * n
  for (m in names(point)) {
    row[[m]] <- point[[m]]; ci <- interval(draws[[m]])
    row[[paste0(m, "_lower95")]] <- ci[1]; row[[paste0(m, "_upper95")]] <- ci[2]
  }
  summary_rows[[j]] <- as.data.table(row)
  if (mm$policy != "bellman_optimal") next
  for (comparison in c("observed", "primary_policy")) {
    if (comparison == "observed") {
      comparator_point <- metrics_from(obs, obs, oracle)
      comparator_draws <- metrics_from(obs_b, obs_b, oracle_b)
      ref_case <- mm$case_id; ref_policy <- "observed"
    } else {
      ref_case <- primary_case; ref_policy <- "bellman_optimal"
      ref <- find_group(primary_case, ref_policy, mm$role, mm$valuation)
      ref_obs <- find_group(primary_case, "observed", mm$role, mm$valuation)
      ref_oracle <- find_group(primary_case, "oracle", mm$role, mm$valuation)
      comparator_point <- metrics_from(get_vals(ref), get_vals(ref_obs), get_vals(ref_oracle))
      comparator_draws <- metrics_from(get_vals(ref, TRUE), get_vals(ref_obs, TRUE), get_vals(ref_oracle, TRUE))
    }
    for (m in paired_metrics) {
      dd <- draws[[m]] - comparator_draws[[m]]; ci <- interval(dd)
      pair_i <- pair_i + 1L
      pair_rows[[pair_i]] <- data.table(case_id = mm$case_id, role = mm$role,
        valuation = mm$valuation, comparison = comparison, reference_case_id = ref_case,
        reference_policy = ref_policy, metric = m,
        estimate = point[[m]] - comparator_point[[m]], lower95 = ci[1], upper95 = ci[2],
        bootstrap_se = sd(dd), bootstrap_replicates = reps, games = n,
        interpretation = if (comparison == "primary_policy" && mm$valuation == "own")
          "Includes both decision changes and any change in RE valuation" else
          "Both policies scored under the same RE valuation")
    }
  }
}
summary <- rbindlist(summary_rows)
paired <- rbindlist(pair_rows)
zero <- paired[case_id == primary_case & comparison == "primary_policy"]
add_check("baseline paired with itself gives exact zero and zero interval",
          all(as.matrix(zero[, .(estimate, lower95, upper95, bootstrap_se)]) == 0))
own_common_pair <- paired[metric %in% c("attempts", "successes", "failures", "attempts_per_game", "success_rate")]
same <- merge(own_common_pair[valuation == "own"], own_common_pair[valuation == "common"],
              by = c("case_id", "role", "comparison", "metric"), suffixes = c(".own", ".common"))
same_error <- max(vapply(c("estimate", "lower95", "upper95", "bootstrap_se"), function(m)
  max(abs(same[[paste0(m, ".own")]] - same[[paste0(m, ".common")]]), na.rm = TRUE), 0))
add_check("own/common action differences and bootstrap intervals coincide", same_error < 1e-8, same_error)
setorder(summary, case_id, valuation, policy, role)
setorder(paired, case_id, valuation, role, comparison, metric)
fwrite(summary, file.path(out, "summary.csv"))
fwrite(paired, file.path(out, "paired_differences.csv"))
fwrite(input_hashes, file.path(out, "summary_input_hashes.csv"))
audit <- list(status = "complete", generated_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
  case_count = nrow(cases), games = n, primary_case_id = primary_case,
  bootstrap = list(replicates = reps, seed = seed, resampling = "983 whole games with replacement, same multinomial draws across all cases, roles, policies and valuation scales",
                   fitted_inputs = "fixed", interval = "pointwise 95 percent percentile, R quantile type 7",
                   weights_sha256 = weights_hash, distinct_measure_vectors = ncol(values),
                   raw_measure_vectors = nrow(mapping), cached_weight_file = weight_path),
  interpretation = list(estimand = "Modeled correction runs on the recorded pitch sequence, not changes to actual game scores",
    common_valuation = "All case policies evaluated on primary RE100 signed correction gains; isolates decision changes",
    own_valuation = "Each policy and its observed/oracle comparators evaluated with its own RE; across-case differences can include a valuation change",
    oracle = "Defined anew for each valuation as all positive-gain correctable calls",
    uncertainty = "Conditional on fitted nuisance models and policies; excludes development-weight selection uncertainty; intervals are not simultaneous across sensitivity cases"),
  checks = checks,
  source_sha256 = hash_file(file.path(current_root(), "scripts/current_analysis/summarize.R")),
  input_manifest_sha256 = hash_file(file.path(out, "summary_input_hashes.csv")),
  summary_rows = nrow(summary), paired_difference_rows = nrow(paired))
write_json(audit, file.path(out, "audit.json"), auto_unbox = TRUE, pretty = TRUE, digits = 16)
message("Wrote summaries for ", nrow(cases), " cases; all audits passed")
