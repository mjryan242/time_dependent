# State- vs time-dependent pricing — NZ QSBO replication of Dixon & Grimme (2022)

A standalone **R** re-implementation of the Dixon & Grimme (2022, *European Economic Review* 150,
104319) decomposition of price-change predictability into a **time-dependence** (hazard) component
and a **state-dependence** (macro + firm-state) component, applied to the NZIER **Quarterly Survey
of Business Opinion (QSBO)**, plus two extensions:

1. **Does state-dependence rise with inflation?**
2. **Has state-dependence risen over time?**

Both are posed in the DG hazard-vs-state decomposition sense (not reduced-form responsiveness).

> ⚠️ **Confidential data is NOT in this repository.** The real analysis runs on confidential NZIER
> QSBO firm-level microdata (`data/MB_2026.csv`, `Merchants_2026.csv`, `Services_2026.csv`), which is
> deliberately `.gitignore`d and must never be committed or made public. Everything here runs instead
> on **synthetic, fabricated fixtures** (`tests/fixtures/synth_*.csv`) that mirror the real schema.

## Pipeline

| File | Purpose |
|---|---|
| `R/00_make_synth.R` | Random synthetic QSBO-shaped panel + macro series (deterministic by seed) for smoke/perf tests. |
| `R/01_build_panel.R` | Reads the sector CSVs, drops sentinel ids, standardises direction coding, splits each firm into **runs** of consecutive same-District quarters. |
| `R/02_spells_hazards.R` | The flow-sample risk set: spell direction, elapsed duration `tau`, capping, censoring flag, and the `dur_up`/`dur_dn` hazard dummies. **The most error-prone module.** |
| `R/03_state_macro_vars.R` | Micro block (cost/demand/expected-price dummies) + Agg block — DG's four macro series (inflation MoM+YoY, production MoM+YoY) with uniform or per-variable lags + Bachmann-style uncertainty proxy; `build_design()` assembles the matrix; `add_cumulative_inflation()` adds the DG cumulative-inflation regressor. |
| `R/04_estimate_mlogit.R` | The four DG specifications (Agg; +Haz; +Micro; Full) via `nnet::multinom`, firm cluster-bootstrap SEs, finite-difference marginal effects, Count R² / **Adjusted Count R²** / Change Count R², `fit_probit()` binary-probit robustness, optional `oglmx` ordered-probit hook. |
| `R/05_decomposition.R` | Time-vs-state attribution: all-subsets table, **Shapley** and added-last per-block contributions (default metric **Adjusted Count R²**), `decompose_by_group()`, the model-based H1–H4 hazard profile, base-R figures. |
| `R/06_ext1_inflation.R` | **Extension 1** — decomposition within inflation regimes, an inflation × (Haz, Micro) interaction model, hazard-shape flattening across regimes. |
| `R/07_ext2_time.R` | **Extension 2** — era/decade/"Recent"-break decomposition, a trend × (Haz, Micro) interaction, calendar mapping, and the **joint inflation + time model** (`ext_joint_interaction`). |
| `tests/fixtures/make_fixtures.py` | Generates the synthetic fixtures (fabricated — safe to share). |
| `tests/testthat/` | Unit tests (`helper-setup.R` sources the pipeline; `test-01` … `test-07`). |

See `R/README.md` for the construction guarantees and the hazard-dummy → DG H1–H4 mapping.

## Running the tests

R 4.5.x with `testthat`. From the repo root:

```r
Rscript tests/testthat.R
```

Estimation (`04`) uses `nnet` (ships with R). Not required: `mlogit`, `marginaleffects`,
`clubSandwich` (clustered SEs are a built-in firm cluster bootstrap), `oglmx` (an optional
ordered-probit hook that no-ops if absent).

Current status: suite **all green** on R 4.5.2 (180 checks). Implements the DG online-appendix
definitions (H1–H4 mapping, Adjusted Count R², four-series Agg block, per-variable lags, binary-probit
+ cumulative-inflation robustness). Remaining work (not core code): run on the real QSBO extract + NZ
CPI/PPI/GDP, choose final specifications, write `99_figures.R`, port the Kurozumi (2011) break test
(no R package), and optionally the DG FE-logit / heterogeneity checks.

## For reviewers

See **`CODEX_REVIEW_PROMPT.md`** for a structured review brief (papers to read, the method, the
specific correctness and econometric risks to scrutinise, and the files to focus on).
