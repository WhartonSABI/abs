# Current paper results

This bundle records the selected Bellman analysis in `paper/main.tex`.
Run-expectancy pooling is 100, offensive and defensive margin-prior pooling
are 30 and 10, and future-opportunity pooling is zero. The model is fitted
using 1,442 development games and evaluated on 983 post-All-Star games.

Across both teams, the policy captures 0.536318 modeled correction runs per
game versus 0.452447 under observed decisions. The gain is 0.083871, with a
95% paired whole-game bootstrap interval of [0.065335, 0.102717]. These are
correction values along recorded opportunities, with subsequent play held
fixed. The 5,000 bootstrap draws hold all fitted inputs and the policy fixed.

| File | Contents |
|---|---|
| `summary.csv` | Policy, observed-decision, and oracle results by offense, defense, and combined, including conditional bootstrap intervals |
| `game_values.csv` | Per-game values, challenge counts, and inventory summaries for the same three policies and roles |
| `policy_actions.parquet` | Action thresholds/probabilities for 143,126 eligible evaluation opportunities |
| `state_values.csv` | Fitted Bellman state and inventory values |
| `bellman_policy.rds` | Exact selected Bellman object, losslessly compressed for replay |
| `re288_model.rds` | Selected RE100 model estimated from 2023–2025 data |
| `effective_widths.csv` | Role-specific behavioral calibration, fitted widths, and convergence information |
| `selected_parameters.json` | Selected weights, candidate grid, and validation criteria |
| `illustrations/` | Full-precision inputs for the main results table, Marte/Lowe examples, and the posterior/inventory figures |
| `validation/` | Historical and development validation scores, and the eight nearby-pooling comparisons reported in the appendix |
| `run_manifest.json` | Analysis scope, model provenance, bootstrap convention, headline values, and artifact hashes |
| `SHA256SUMS` | Checksums for every other file in this bundle |

`summary.csv` and `game_values.csv` contain only the selected analysis.
Their retained `valuation=own` field means all policy, observed, and oracle
values use the selected RE100 table; `case_id=primary` identifies this fit.
Rows with `role=combined` already sum offense and defense, so they must not
be added to those component rows. Per-game values sum both teams.

The nearby-pooling table changes one weight at a time to its neighboring
grid values. Every comparison is scored using the same RE100 table. These
comparisons assess local sensitivity and do not select another policy.

Player impressions are unobserved. The posterior figure uses an illustrative
impression at Marte's tracked margin; the case challenge probabilities
average over modeled impressions. See the [root README](../README.md) for
commands to reproduce or verify the results.

From this directory, check the bundle with:

```sh
shasum -a 256 -c SHA256SUMS
```
