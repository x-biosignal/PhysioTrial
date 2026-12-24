# Changelog

## PhysioTrial 0.6.0

- Sample-size functions inflate recruitment separately for each arm and
  report `enrolled_by_arm`. Cluster counts include planned dropout.
  Invalid cluster settings, missing design inputs and fractional visit
  counts now raise errors. The continuous design uses a bracketed
  search.

- [`aeSummary()`](https://x-biosignal.github.io/PhysioTrial/reference/aeSummary.md)
  reports distinct participants with serious events and participant
  risks for each observed term, using the full arm allocation. Ambiguous
  event and allocation columns and invalid end dates are rejected.

- [`powerBinary()`](https://x-biosignal.github.io/PhysioTrial/reference/powerBinary.md)
  uses the pooled null variance for the critical value and includes both
  rejection tails for a two-sided test, including under the null.
  Pooling failures separately protects near-certain outcomes from
  rounding. Continuous and binary power and sample-size calculations use
  upper-tail quantiles to retain very small significance levels.

- [`endpointANCOVA()`](https://x-biosignal.github.io/PhysioTrial/reference/endpointANCOVA.md)
  uses active-minus-control coefficients independently of session
  contrast settings. Incomplete observations can no longer change the
  reference arm or remove an entire comparison without an error.

- [`endpointMMRM()`](https://x-biosignal.github.io/PhysioTrial/reference/endpointMMRM.md)
  uses the same within-visit adjustment for intervals and p-values,
  respects numeric visit order and treatment codes, and excludes
  observations missing model covariates from descriptive effect sizes.
  Both endpoints pass the requested confidence level to `cohensD()`.

- [`analysisData()`](https://x-biosignal.github.io/PhysioTrial/reference/analysisData.md)
  checks every multiple-imputation result for changes to observed
  entries in `value_cols`. A callback that overwrites or removes
  recorded values now raises an error even if it preserves the row keys.
  It also rejects changes to other input columns such as treatment
  assignments, incomplete draws and infinite numeric imputations. It
  warns if any participant in the analysis set has no outcome rows to
  impute.

- [`perProtocol()`](https://x-biosignal.github.io/PhysioTrial/reference/perProtocol.md)
  matches major deviations to participant rows once, preserving the
  source order and the ordering of exclusion reasons. Analysis-set
  accessors validate the combined membership in one pass.

## PhysioTrial 0.5.1

### Documentation

- A vignette carries one task end to end on synthetic or bundled data,
  offline, and is built and run by `R CMD check`.
- Runnable `@examples` added or corrected across 1 help pages. Each runs
  offline in seconds, writes nothing outside
  [`tempdir()`](https://rdrr.io/r/base/tempfile.html), and is executed
  by `R CMD check`; anything needing a device, a download or an optional
  backend is fenced with the reason stated.

## PhysioTrial 0.5.0

Power and sample-size for rehabilitation trial designs (`R/power.R`) —
the package could previously run and report a trial but not size or
power one.

- [`sampleSizeContinuous()`](https://x-biosignal.github.io/PhysioTrial/reference/sampleSizeContinuous.md)
  /
  [`powerContinuous()`](https://x-biosignal.github.io/PhysioTrial/reference/powerContinuous.md)
  — two-arm continuous endpoint, cross-validated against base
  [`stats::power.t.test`](https://rdrr.io/r/stats/power.t.test.html);
  adds unequal allocation, one/two-sided, dropout inflation, and cluster
  design effect.
- [`sampleSizeANCOVA()`](https://x-biosignal.github.io/PhysioTrial/reference/sampleSizeANCOVA.md)
  — the recommended pre-post analysis, baseline-adjusted (variance x
  (1 - rho^2));
  [`sampleSizeChangeScore()`](https://x-biosignal.github.io/PhysioTrial/reference/sampleSizeChangeScore.md)
  — change-from-baseline (SD x sqrt(2(1 - rho)));
  [`sampleSizeRepeatedMeasures()`](https://x-biosignal.github.io/PhysioTrial/reference/sampleSizeRepeatedMeasures.md)
  — mean of repeated post-baseline visits under compound symmetry
  (Frison & Pocock).
- [`sampleSizeBinary()`](https://x-biosignal.github.io/PhysioTrial/reference/sampleSizeBinary.md)
  /
  [`powerBinary()`](https://x-biosignal.github.io/PhysioTrial/reference/powerBinary.md)
  — two-proportion / responder endpoint, matching
  [`stats::power.prop.test`](https://rdrr.io/r/stats/power.prop.test.html).
- [`powerCurve()`](https://x-biosignal.github.io/PhysioTrial/reference/powerCurve.md)
  for planning;
  [`estimateBaselineCorrelation()`](https://x-biosignal.github.io/PhysioTrial/reference/estimateBaselineCorrelation.md)
  estimates rho for ANCOVA planning from pilot vectors, a data frame, or
  a `PhysioCohort`.
- All share cluster (ICC design effect) and dropout modifiers and return
  a printable `trial_power` object.

## PhysioTrial 0.4.0

- Adds deterministic, linked SDTM-shaped DM, AE, VS, EG, and
  sponsor-defined XP exports plus validated passthrough domains.
- Adds ADaM-shaped ADSL and generic BDS exports preserving explicit
  analysis-set membership and exclusion metadata.
- Adds structural validation and deterministic define.xml metadata stubs
  without claiming formal regulatory conformance.

## PhysioTrial 0.3.0

- Adds explicit ITT and per-protocol analysis sets with deterministic
  exclusion reasons.
- Adds source-order-preserving outcome filtering, LOCF sensitivity
  handling, and explicit multiple-imputation callbacks.
- Adds ANCOVA, delegated MMRM, and delegated MDC/MCID responder
  summaries.

## PhysioTrial 0.2.0

- Adds reconciled CONSORT participant-flow counts and optional
  DiagrammeR rendering.
- Adds SPIRIT schedule-of-events tables and a SPIRIT 2013 checklist
  helper.
- Adds typed adverse-event capture and AE/SAE summaries by arm,
  severity, and term.

## PhysioTrial 0.1.0

- Adds S4 models for trial arms, participants, randomized trials,
  concealed randomization sequences, and blinding management.
- Supports simple, permuted-block, stratified-block, and Pocock-Simon
  minimization allocation with captured seeds and deterministic
  fingerprints.
- Adds treatment-code management, append-only unblinding logs, and Bang
  blinding-index estimates.
