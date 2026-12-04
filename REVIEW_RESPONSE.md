# Response to the Codex review (`nz-replication-reviews`)

Codex reviewed commit `5c13463` (before the DG-appendix fixes). Its findings were assessed against
current `main` and the valid ones addressed below. Suite after changes: **all green on R 4.5.2 (198
checks, 0 warnings)**. A model-matrix rank check confirms the key fix: the benchmark full model is now
**rank 33/33** (was 33/34 under the old `dur_up`+`dur_dn` coding).

## Code review — findings and resolution

| # | Sev | Finding | Resolution |
|---|-----|---------|------------|
| 1 | Critical | Hazard dummies exactly collinear with the intercept (`dur_up`+`dur_dn` exhaust the rows), so individual hazard/interaction coefficients are unidentified | **Fixed.** `make_hazard_dummies()` now also builds `haz_dur`, a single direction-by-duration factor with a populated reference cell; the Haz block and all interactions use it. Baseline now full rank; predictions (Count R²/Shapley/figures) unchanged. `dur_up`/`dur_dn` kept only for the empirical hazard table. |
| 2 | High | Missing prices over-applied as "no change" (consecutive/edge code-4), and a literal `NA` could throw | **Fixed.** `.process_run()` applies DG's isolated-missing rule *only* to a single N/A bounded by present responses; consecutive or run-edge N/As break the clock (no bridging); a literal `NA` is coerced to the N/A code first. |
| 3 | High | Block coalitions scored on different samples (NA macro lags drop rows only for Agg-containing subsets) → biased Shapley | **Fixed.** New `dg_eligible()` defines one common complete-case sample; `block_subsets_table`, `shapley_decomposition`, `added_last_decomposition` and `decompose_by_group` all fit/score on it (and `min_n` now applies to eligible rows). |
| 4 | High | Non-converged / binary-regime fits reach inference; `count_r2` assumed a probability matrix | **Fixed.** `fit_mlogit()` records `attr(,"converged")`; `count_r2()` and `hazard_profile()` rebuild a named matrix when `multinom` returns a binary-outcome vector. |
| 5 | High | Macro join could multiply rows on duplicate wave keys; panel could carry duplicate firm-waves | **Fixed.** `read_macro()`/`add_macro_vars()` reject duplicate `Survey` keys and assert row-count invariance; `assign_runs()` rejects duplicate firm-wave records. |
| 6 | High | Bootstrap clustered on `CompanyID` (collides across sectors) with the `sample()` single-value trap | **Fixed.** New `firm` key (sector:CompanyID); `fit_mlogit()` clusters on `firm` by default; `cluster_bootstrap_se()` uses `sample.int()` and guards <2 clusters. |
| 7 | Medium | AME set impossible states and failed on factor regressors | **Fixed.** `avg_marginal_effect()` holds the opposite-direction dummy at 0 (feasible 0→1 from "no change") and errors on categorical variables, pointing to `hazard_profile()`. |
| 8 | Medium | Hazard figures used unsupported cells / arbitrary reference | **Partly fixed.** `hazard_profile()` is dimension-stable and handles absent classes. Per-regime support still varies across groups — documented as a descriptive comparison. |
| 9 | Medium | Regime cut closure (3 fell in "low"); multi-lag `dg_var_blocks` crash | **Fixed.** `add_inflation_regime()` uses `right = FALSE` (3 → "mid"), computes terciles on distinct waves, and rejects non-distinct cuts. Multi-lag already handled by the earlier appendix fix. |
| 10 | Medium | Missing Micro responses read as reported "no change" | **Fixed.** `.is_up`/`.is_dn` return `NA` for N/A or invalid codes, so a non-response is dropped (when the Micro block is used) rather than coded as "same". |
| 11 | Minor | `count_r2` hard-coded the response; cap mismatch could map durations to missing | **Fixed.** `count_r2()` reads the fitted response; `make_hazard_dummies()` re-caps `tau_capped` to its `tau_max`. Argmax tie rule (→ first/"same") documented. |
| 12 | Minor | Figure functions opened a stray `Rplots.pdf` | **Fixed.** Device cleanup restores `par` *then* closes the device in one `on.exit()`. |

## Econometric concerns (noted, for the real-data run — not code bugs)
- The joint inflation×time model's separate identification needs within-cell moderator support; after the
  rank fix the synthetic joint model is near-full-rank, with the small residual deficiency coming from
  sparse duration cells. Check condition numbers and leave-2021–23-out on the real sample.
- Argmax Count accuracy is coarse; report it alongside the Adjusted Count R² and probability-scale
  contrasts; interaction signs in log-odds are not probability-scale effects.
- Quarter-level common shocks / serial dependence are not addressed by firm clustering alone.

## Replication-fidelity items (deliberate modelling choices — left for the author to decide)
- Benchmark on **completed (uncensored) spells** vs keeping right-censored rows; the **>0.5** threshold
  vs argmax; **two-set (H1/H3)** vs four-set hazards; **sector/season/event controls** in every model;
  firm-level forecast-error **uncertainty** vs the cross-sectional dispersion proxy. These change the
  estimand and belong to specification choices, not bug fixes.
