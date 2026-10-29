# Data

The `analysis/` bundle contains the inputs for the current 2026 Bellman
analysis: 1,442 development games and 983 evaluation games separated by the
All-Star break. See its [data dictionary](analysis/README.md) and the
[root README](../README.md) for the analysis workflow.

The analysis bundle includes the game exclusions and coverage records used
for this sample. Source acquisition caches are excluded from Git; analysis
commands read the supplied inputs and write to the ignored `output/` folder.
