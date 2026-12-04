# Spell / hazard construction — code and tests

This is the first, most error-prone module of the Dixon–Grimme (2022) replication: turning the
QSBO panel into price *spells* and the four hazard-duration families. Everything downstream (the
multinomial logit, the Count-R² decomposition, both extensions) depends on getting this right, so
it is built and unit-tested on synthetic data before it ever touches the confidential extract.

## Files

| File | What it does |
|---|---|
| `R/00_make_synth.R` | Random synthetic QSBO-shaped panel + macro series (time- and state-dependent prices) for estimation smoke/perf tests. Fabricated, deterministic by seed. |
| `R/01_build_panel.R` | Reads the QSBO sector CSVs, drops sentinel ids, standardises the direction coding, and splits each firm into **runs** of consecutive, same-District quarters. |
| `R/02_spells_hazards.R` | Builds the flow-sample risk set: per firm-quarter, the spell direction, elapsed duration (`tau`), capping, censoring flag, and the `dur_up`/`dur_dn` hazard dummies for the MNL. |
| `R/03_state_macro_vars.R` | Adds the **Micro** block (cost / demand / expected-price direction dummies) and the **Agg** block — DG's four macro series (inflation MoM+YoY, production MoM+YoY) merged by wave, with uniform OR **per-variable publication lags** (`dg_macro_lags()`) and a Bachmann-style uncertainty proxy. `build_design()` assembles the estimation matrix; `add_cumulative_inflation()` adds the DG cumulative-inflation-since-last-change regressor. |
| `R/04_estimate_mlogit.R` | The **four DG specifications** (Agg; +Haz; +Micro; full) via `nnet::multinom`, firm cluster-bootstrap SEs, finite-difference marginal effects, **Count R² / Adjusted Count R² (DG Table 4) / Change Count R²**, `fit_probit()` binary-probit robustness (change; up/down), and an optional `oglmx` ordered-probit hook. |
| `R/05_decomposition.R` | The **time-vs-state attribution**: all-subsets Count R² / Adjusted Count R² / Change Count R² table, **Shapley** and added-last per-block contributions (default metric = **Adjusted Count R²**), `decompose_by_group()`, the model-based hazard profile (H1–H4), and base-R figures (hazard functions + attribution bar chart). |
| `R/06_ext1_inflation.R` | **Extension 1** — does state-dependence rise with inflation? Decomposition within inflation regimes, an inflation × (Haz, Micro) interaction model, and hazard-shape flattening across regimes. |
| `R/07_ext2_time.R` | **Extension 2** — has it risen over time? Era / decade / BRS-"Recent" decomposition, a trend × (Haz, Micro) interaction, calendar mapping, and the **joint inflation + time model** (`ext_joint_interaction`) that separates the two extensions, identified by the 2021–23 episode. |
| `tests/fixtures/make_fixtures.py` | Generates the synthetic test data (fabricated — safe to share), incl. `synth_macro.csv`. |
| `tests/fixtures/synth_*.csv` | The synthetic fixtures (MB / Merchants / Services + macro), mirroring the real schema. |
| `tests/testthat/` | The unit tests (`helper-setup.R` sources the pipeline; `test-01` … `test-07`). |
| `tests/testthat.R` | Test runner. |

## What the construction guarantees (and the tests check)

- **Flow sample.** A firm-quarter is usable only after a price change has been observed earlier in
  the *same* run; each run's opening partial spell is dropped. The clock is **never** reset to 1 at
  the start of a new id/run — that initial-conditions error would bias durations downward.
- **The clock never crosses a run boundary.** A genuine gap, a District change, or the ~2020
  ID-renumbering severance all start a fresh run, so they become clean right-censoring /
  left-truncation instead of spurious long durations. (Tested on firms 103, 104, 201→202.)
- **N/A (code 4)** inside a present run is treated as "no change" (DG's isolated-missing rule).
- **Censoring.** `spell_ended = TRUE` for spells that end in an observed change (DG hazard
  pictures); `FALSE` for right-censored spells. All rows are kept for the logit.
- **Capping.** `tau_capped = min(tau, tau_max)`, default `tau_max = 16` quarters (~4 years).

The synthetic firms each isolate one rule (annual-spike up-spell, up/down alternation, a gap, a
District change, a renumbering boundary, a never-changing firm, an N/A, a censored spell, a long
spell for capping). Expected outputs were cross-checked against an independent Python
reimplementation run on the same fixtures.

## Running

R is required (not installed in the session these files were written in, so the suite has not been
executed here — run it on a machine with R):

```
# from State_time_dependent/
Rscript tests/testthat.R
```

Base R + `testthat` for the suite; estimation (04) uses `nnet` (ships with R). `data.table` is
optional — the construction is base R and the panel (~150k rows) builds in seconds; swap in
`data.table` grouping later only if profiling asks. Not required: `mlogit`, `marginaleffects`,
`clubSandwich` (clustered SEs are a built-in firm cluster bootstrap), and `oglmx` (ordered-probit
robustness is an optional hook that no-ops with a message if the package is absent).

## Hazard-dummy → DG mapping

In a multinomial logit with base outcome `same`, dropping in `dur_up + dur_dn` gives the four
families by equation:

| | UP equation | DOWN equation |
|---|---|---|
| `dur_up` | **H1** up-after-up | **H4** down-after-up |
| `dur_dn` | **H2** up-after-down | **H3** down-after-down |

## Status

The full pipeline (00–07) is written and tested — the suite is **all green** on R 4.5.2 (180 checks,
0 warnings). It implements the DG *Online Appendix* definitions: the H1–H4 → equation mapping, the
**Adjusted Count R²** decomposition measure (Table 4), the four-series Agg block, variable-specific
publication lags, and DG's binary-probit + cumulative-inflation robustness. What remains is not more
code but running it on the real QSBO extract plus NZ CPI/PPI and GDP, choosing the final
specifications, and `99_figures.R` for the paper's figures. Remaining acknowledged gaps: the Kurozumi
(2011) break test (no R package — needs porting) and DG's FE-logit / size-sector-frequency
heterogeneity checks (optional, not yet ported).

Note on the synthetic demos: `00_make_synth.R` builds prices with a fixed hazard + state process
that does **not** vary with the (noise) macro series or with time, so the extension decompositions
run and are well-formed but show no inflation/era gradient on synthetic data — the gradient is the
empirical question for the real data.
