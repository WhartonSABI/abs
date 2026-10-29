# Current paper analysis

Run these commands from the repository root. This workflow uses the manuscript's selected specification: RE pooling 100, offensive and defensive margin-prior pooling 30 and 10, and future-opportunity pooling 0. It fits on the 1,442 development games through July 12 and evaluates on the 983 games from July 16 onward. Tracked, ABS-eligible calls supply the information model; mandatory passes remain on the recorded opportunity clock.

## Inputs and outputs

The required local inputs are `data/analysis/pitch_ledger.parquet`, `history_re_inputs.parquet`, `split_games.csv`, `development_folds.csv`, and `game_exclusions.csv`. RE is refitted from the 2023–2025 historical observations. The margin priors and probit calibration are fitted only on development games. No earlier fitted model or analysis directory is needed for a new fit.

R packages: `arrow`, `data.table`, `digest`, `jsonlite`, `mgcv`, `mvtnorm`, and `rprojroot`. The scripts use two threads where supported. Set `ABS_ANALYSIS_INPUT` to use another input directory or `ABS_ANALYSIS_OUTPUT` to choose a new output directory. Outputs default to `output/current_analysis/`; these scripts do not update the manuscript or replace the released `results/` files.

Input and source hashes guard cached inputs and completed cases. After changing inputs or model code, use a new output directory; a mismatched cache is rejected. Commands executed concurrently must use disjoint future-validation folds or sensitivity case IDs.

## Selected model

```sh
# Validate the current cohort and split without fitting.
Rscript scripts/current_analysis/run.R check

# Rebuild RE, priors, calibration, Bellman policy, held-out values, and intervals.
Rscript scripts/current_analysis/run.R all
```

The full selected-model run typically takes a few minutes on the development machine, including the two probit fits. Timing depends on hardware and R libraries. The stages can also be run separately with `prepare`, `primary`, and `summarize`.

For an independent replay of the released selected fit, without refitting:

```sh
ABS_ANALYSIS_OUTPUT=output/replay Rscript scripts/current_analysis/run.R replay
```

Replay reads `results/bellman_policy.rds` and `results/re288_model.rds`, rebuilds the evaluation opportunity clock from the current ledger, and regenerates policy values, comparators, and intervals. Keep its output separate from a refit so provenance clearly identifies which operation produced the values.

The main outputs are `policy/cases/primary/game_values.csv`, `policy/cases/primary/state_values.csv`, `policy/cases/primary/policy_actions.parquet`, `policy/summary.csv`, and `policy/paired_differences.csv`. A refit additionally writes `policy/cases/primary/bellman.rds`. The primary `own` and `common` valuations coincide because both use RE100. Reported uncertainty uses 5,000 paired whole-game multinomial resamples, seed 20260904, sorted character game IDs, and pointwise percentile intervals (`quantile` type 7), conditional on the fitted models and policy.

## Fixed sensitivity analysis

```sh
Rscript scripts/current_analysis/run.R sensitivity
Rscript scripts/current_analysis/run.R summarize
```

This runs the primary model and eight prespecified nearby changes. Nearby cases change RE to 30/300, offensive prior to 10/100, defensive prior to 3/30, or future pooling to 1/3. They do not retune the primary model. Use the `common` RE100 valuation for the appendix comparison; `own` values also remain available. Optional case IDs after `sensitivity` restrict the fitting work, for example `sensitivity re_30 future_1`. Summarization requires all cases in `policy/cases.csv` to be complete.

## Selection validation

The following optional sequence reconstructs the selection procedure over the grid `0,1,3,10,30,100,300,1000,3000,10000`:

```sh
Rscript scripts/current_analysis/validate.R upstream
Rscript scripts/current_analysis/validate.R folds
Rscript scripts/current_analysis/validate.R future
Rscript scripts/current_analysis/validate.R summarize
```

Historical RE validation minimizes pooled per-pitch squared prediction error across 2024 and 2025 temporal folds. Margin validation minimizes held-out mean CRPS in the five saved development-game folds. Exact ties select the greater pooling strength. The fold stage then refits priors and probit widths using each training fold. Future pooling maximizes equal-game mean correction runs on the held-out development games, conditional on the upstream selections. It is scored by replay, not by fitted Bellman values. The scripts verify that the reconstructed selections equal the adopted specification; they do not silently change the final paper's model.

This is substantially more expensive than the selected-model run: five pairs of probit fits and 50 Bellman fits. `future 1 2` restricts work to folds 1 and 2, so disjoint folds can run separately. No evaluation-game outcomes enter selection. Validation outputs and manifests are saved under `validation/`.

## Scientific checks

The accelerated solver preserves the original Bellman update and verifies it against the reference operator. Fits must converge below residual `1e-7` and use the realized `0.005`-inch lookup grid. Replay checks inventory-probability and challenge-outcome mass, disjoint training/evaluation games, and that the decision rule does not read truth. The summary checks offense-plus-defense totals, oracle bounds, paired bootstrap sums, and the invariance of actions to the choice of reward valuation.
