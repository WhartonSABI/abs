# Challenge or Pass? A Dynamic Policy for MLB’s Automated Ball-Strike System

This repository accompanies the paper by Jonathan Pipping-Gamón, Zach Sissman,
Lila Dodson, and Abraham J. Wyner. It contains the manuscript, analysis inputs,
policy implementation, and results for a strategy that weighs the expected run
value of correcting a call against the future cost of losing a challenge.

The model represents players’ imperfect impressions of pitch location,
calibrates uncertainty from historical challenge decisions, and uses dynamic
programming to allocate challenges across offense and defense. The policy is
developed on 1,442 games before the 2026 All-Star break and evaluated without
refitting on 983 games afterward.

Across both teams, the policy recovers **0.536 modeled correction runs per
game**, compared with **0.452** under observed decisions: a gain of **0.084**
(95% conditional bootstrap interval **[0.065, 0.103]**), or **18.5%**.
Evaluation follows the recorded sequence of pitches and game states; these
quantities do not estimate changes in final scores.

## Read and build the paper

[Read the paper (PDF)](paper/main.pdf).

The source is [`paper/main.tex`](paper/main.tex), with its bibliography in
[`paper/references.bib`](paper/references.bib). Figures are embedded in the
LaTeX source. To build `paper/main.pdf`:

```sh
make paper
```

This requires a TeX installation with `latexmk`, PGFPlots, and `xurl`, but no R
installation or analysis outputs. `make paper-clean` removes local build
products. Analysis commands write separate outputs and do not rewrite the
manuscript or the committed results.

## Inputs and results

[`data/analysis/`](data/analysis/README.md) contains the full-season called-pitch
ledger, historical inputs for estimating run expectancy, and the fixed game
split and development folds. [`results/`](results/README.md) contains the
selected fitted policy, run-expectancy model, per-game results, illustration
values, and validation and sensitivity summaries. Each bundle includes checksums.

The selected pooling weights are **100** for run expectancy, **30** and **10**
for offensive and defensive margin priors, and **0** for future opportunities.
Historical run-expectancy validation uses 2023–2025 data. Margin-prior and
future-policy selection use the prebreak development games. Uncertainty is
summarized by 5,000 paired whole-game bootstrap draws with fitted inputs fixed.

## Run the analysis

`renv.lock` records the R dependency environment used for the analysis
(R 4.6.0). Restore it from the repository root:

```sh
cp .Renviron.example .Renviron
make install
```

The analysis entry point is [`scripts/current_analysis/run.R`](scripts/current_analysis/run.R).
Start by checking the input cohort and reproducing evaluation with the released
fitted policy:

```sh
make analysis-check
make analysis-replay
```

The replay writes to `output/replay/`. It evaluates the fitted policy on the
983 recorded games and recalculates the paired bootstrap summaries. It does
not refit the perception model or the policy.

To refit the selected specification from the analysis inputs:

```sh
make analysis
```

This writes to `output/current_analysis/`. The fit estimates run expectancy,
role-specific margin priors and probit calibration widths, solves the Bellman
policy, and evaluates it on the later games. Cached stages are checked against
input and code identities. Use `ABS_ANALYSIS_OUTPUT` to choose a separate output
directory for a new run.

To rerun the pooling selection or the nearby sensitivity analysis:

```sh
make analysis-selection
make analysis-sensitivity
```

Selection includes five-fold future-policy validation over ten candidate
weights, so it is substantially more expensive than replay. Sensitivity changes
one selected weight at a time and values every policy under the same RE100
table. See [`scripts/current_analysis/README.md`](scripts/current_analysis/README.md)
for the computational details and individual commands. Run the unit and
workflow checks with `make test`.

## Repository layout

```text
paper/                     Manuscript and bibliography
scripts/current_analysis/  Fitting, validation, evaluation, and reporting
scripts/functions/         Shared statistical and baseball calculations
data/analysis/             Analysis inputs, split, folds, and checksums
results/                   Fitted policy and reported results
tests/testthat/             Unit and workflow tests
renv.lock                  Recorded R dependency environment
Makefile                   Build and analysis commands
```

Generated outputs, local caches, and working files are excluded from Git.

Released under the [MIT License](LICENSE).
