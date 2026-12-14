# Release lineage

Authoritative internal parent CPU:
- size: 1,610,886,836 bytes
- SHA-256: `e88c677bc8d1d8d30eabd01fc11c413bbedf3811568740ff81425dbb7d3ad715`
- independently reassembled from seven uploaded parts for the release build; ZIP integrity passed.

Previously independently verified public candidate:
- logical version: v1.0.0-rc3
- SHA-256: `cc27ff0fce18a6a1f6c5d4cb74f6a52eb294a3f397155e9a6ef945f35316a8aa`
- recorded checks: ZIP integrity PASS; public view sanitized; manifest/checksum reconciliation passed.

Audited publication release candidate:
- logical version: v1.0.0-rc4
- ZIP SHA-256: `ab140716cc968b8bd6ba2432c64b757a7409c9cc2c4d5c4f40fbe46652e24160`
- purpose: synchronized the public view to the finalized publication-facing manuscript/supplement state without changing scientific results.
- the GitHub tree was independently confirmed byte-identical to rc4 at the file level before final release-metadata promotion.

Final public-release descendant:
- logical version: v1.0.0
- repository: `https://github.com/dwai1990/evidence-qualified-calibration`
- final metadata/licensing promotion date: 2026-12-13
- changes from rc4 are limited to release metadata, licensing, authorization/checklist status, and release-lineage bookkeeping.
- all scientific source, configuration, truths, results, figures, supplement artifacts, and reproducibility materials remain byte-identical to rc4.
- GitHub tag `v1.0.0` was subsequently published as an immutable release at commit `637da7b`.
- Zenodo version DOI: `10.5281/zenodo.25169193`; all-versions DOI: `10.5281/zenodo.25169192`.


Rendering-only patch descendant:
- logical version: v1.0.1
- date prepared: 2026-12-13
- purpose: correct Figure 1 layout so the direct paired-variance expression and covariance identity are clearly separated.
- scientific source, configuration, truths, results, estimands, masks, targets, classifications, technical supplement, and conclusions are unchanged from v1.0.0.
- the patch requires fresh manifest/checksum/static validation before tagging and Zenodo archival.
