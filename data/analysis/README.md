# Current analysis inputs

These inputs support `paper/main.tex`: the selected Bellman policy uses
1,442 ABS-enabled development games through July 12, 2026, and is evaluated
on 983 games from July 16 through September 27. The ledger retains the four
games without ABS infrastructure; `game_exclusions.csv` identifies them,
and `split_games.csv` contains only the 2,425 included games.

| File | Contents |
|---|---|
| `pitch_ledger.parquet` | 356,690 called-pitch records, 111 fields: tracking, original calls, geometry, game state, inventory, and challenge indicators |
| `history_re_inputs.parquet` | 2,139,983 historical pitch records, 22 fields, from 2023–2025 for run-expectancy estimation |
| `challenge_events.parquet` | 10,558 parsed challenge-event records, 138 fields |
| `savant_challenges.parquet` | 10,557 Baseball Savant challenge records, 66 fields |
| `split_games.csv` | Frozen development/evaluation assignment; the evaluation partition is named `confirmation` in the data |
| `development_folds.csv` | Frozen five-fold assignment of the 1,442 development games |
| `game_exclusions.csv` | Four games without ABS infrastructure and the recorded reasons |
| `schedule_games.csv`, `game_metadata.csv` | Schedule and game-level metadata used to check coverage |
| `sample_summary.csv` | Included games, called/tracked/eligible pitches, and observed challenges by partition |
| `provenance.json` | Input scope, sources, and selected-analysis conventions |
| `SHA256SUMS` | Checksums for every other file in this directory |

The eligible tracked samples contain 211,596 development opportunities and
143,126 evaluation opportunities, including 6,042 and 4,516 observed
challenges, respectively. The full ledger also retains ineligible and
untracked calls for accounting.

The current workflow computes correction values from the 2023–2025 inputs
with pooling weight 100. The selected fitted table is saved in
`results/re288_model.rds`.

From this directory, verify the saved inputs with:

```sh
shasum -a 256 -c SHA256SUMS
```

See the [root README](../../README.md) for fitting, replay, and manuscript
commands. Regenerated acquisition caches and analysis outputs stay outside
this input bundle.
