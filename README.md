# Evidence-Qualified Calibration of Survival Predictions in Complex Surveys

This repository is the public reproducibility companion for the manuscript:

**Survey-weighted versus unweighted mean calibration of survival predictions: paired uncertainty and reportability trade-offs in a prespecified simulation study**

Author: **Dwaipayan Mukhopadhyay, PhD**  
Affiliation: Department of Epidemiology and Biostatistics, School of Public Health, University of Nevada, Las Vegas  
ORCID: **0009-0000-3103-4164**

## What the study evaluates

The study compares survey-weighted and equal-record 60-month mean calibration error for survival predictions and their paired difference. It evaluates same-record covariance and the trade-off between interval reportability and conditional operating characteristics under prespecified support masks.

The original experiment comprised **22 scenarios × 3,000 repetitions = 66,000 tasks**. The primary qualification family contained 21 assumption-compatible scenarios, nine ordinary domains, three evaluated quantities, and four operating characteristics, yielding 2,268 comparisons per mask. **No S0–S3 mask qualified.**

A later post hoc descriptive analysis used only completed outputs to summarize pairing and subset-selection behavior. It did not generate new simulated datasets or change masks, targets, classifications, truths, or the original development decision.

## Repository scope

This release supports:

1. inspection of the frozen scientific source;
2. tracing manuscript claims to public-safe configuration, truth, and result summaries;
3. inspection of the final cross-run reconciliation/collection pathway;
4. reproduction of manuscript and supplement tables from the released machine-readable tables where no omitted input is required.

This release **does not claim** that it is a self-contained environment for exact regeneration of the historical synthetic finite population or a certified external rerun of all 66,000 tasks.

See `DATA_AND_ACCESS.md` and `REPRODUCIBILITY.md`.

## Key directories

- `src/frozen/` — frozen G3 source used by the completed experiment.
- `provenance/FINAL_PUBLICATION_PATHWAY.md` — public-safe identity record for the later cross-run reconciliation/collection pathway used for the final publication evidence.
- `config/` — public-safe study, scenario, support, seed, quota, and derived scaffold configuration.
- `truth/` — deterministic scenario-domain truth ledger.
- `results/original/` — preserved original operating-characteristic summaries from the canonical CPU.
- `results/manuscript_tables/` — machine-readable copies of manuscript Tables 1–4.
- `results/supplement_tables/` — machine-readable copies of the current supplementary tables.
- `figures/` — current main-manuscript figures.
- `supplement/` — current technical supplement.
- `provenance/` — publication-pathway and prespecification identity records.

## Software environment

Preserved environment:

- R 4.6.1
- survival 3.8-12
- digest 0.6.39
- RNG: L'Ecuyer-CMRG / Inversion / Rejection

The historical project did not depend on the R `survey` package.

## Release status

This is **v1.0.1**, a rendering-only patch release supporting the manuscript. The scientific payload is frozen. Version 1.0.1 corrects the layout of Figure 1 so that the direct-variance and covariance-identity expressions are clearly separated; no scientific source, results, estimands, classifications, or conclusions changed. Licensing and redistribution review has been completed.

Three outcome-free aggregate profile inputs remain intentionally omitted; exact finite-population reconstruction is therefore not supported.

Archived releases are available through Zenodo at **https://doi.org/10.5281/zenodo.25169192** (all versions).

The canonical internal CPU remains authoritative and is not part of this repository.
