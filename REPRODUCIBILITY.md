# Reproducibility

## Frozen scientific state

- 22 scenarios
- 3,000 repetitions per scenario
- 66,000 completed tasks
- master RNG seed: `2026092901`
- RNG family: L'Ecuyer-CMRG
- scientific masks/targets/classifications unchanged by this release

## Environment

See `environment/R_ENVIRONMENT.csv`. The preserved environment records R 4.6.1, survival 3.8-12, and digest 0.6.39.

## Source layers

`src/frozen/` preserves the prospective G3 source architecture. The later authorized cross-run reconciliation/collection pathway used for the completed publication evidence is identified by hash in `provenance/FINAL_PUBLICATION_PATHWAY.md`; its raw internal execution source is retained in the canonical CPU rather than published because it contains private execution paths and internal authorization routing. These roles are intentionally distinguished.

## What can be checked directly

- scenario and support configuration;
- deterministic truth ledger;
- original mask adjudication and operating-characteristic summaries;
- manuscript Tables 1–4 and supplementary tables as CSV;
- current manuscript figures and technical supplement;
- code identity and publication-pathway provenance.

## What is not claimed

Exact finite-population regeneration is not supported because three outcome-free aggregate inputs are omitted pending redistribution clearance. The historical run also depended on parent objects and directory conventions that are not packaged here. Accordingly, this repository does not claim independent end-to-end reproduction of all 66,000 tasks.

No new simulation or scientific analysis was performed to build this public candidate.
