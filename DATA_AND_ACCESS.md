# Data and access

All reported manuscript results are based on synthetic data. No linked NHANES mortality outcomes or participant-level protected outcomes are included in this release.

## Outcome-free aggregate inputs not redistributed

Three outcome-free aggregate profile inputs used in constructing the exact synthetic finite population are intentionally omitted because redistribution status has not been cleared:

- `domain_psu_support_zero_restored.csv`
- `full_design_psu_roster_aggregate.csv`
- `full_design_stratum_roster_aggregate.csv`

These files determine parts of the survey-design/domain scaffold. Their omission prevents exact external reconstruction of the historical finite population. No preserved public derivation script for these three inputs was found in the controlling CPU material, so this release does not invent a regeneration route.

Public-safe derived configuration, synthetic scaffold summaries, deterministic truths, operating-characteristic summaries, and manuscript/supplement tables are included.

## Reproducibility boundary

The release supports source inspection, result tracing, and table-level verification. It does not claim a self-contained external rerun of the complete 66,000-task historical experiment.
