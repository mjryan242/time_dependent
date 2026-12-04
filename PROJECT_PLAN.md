# Project plan: State- versus time-dependent pricing in New Zealand

**A QSBO replication and extension of Dixon & Grimme (2022)**

Proposed authors: Robert A. Buckle, Michael Ryan, Zhongchen Song
Date: 2026-12-04
Status: proposal / scoping

---

## 1. The idea

Dixon & Grimme (2022, *European Economic Review* 150, 104319) ask how much of firms'
price-setting is **time-dependent** (firms review and reset prices on a schedule, regardless of
current conditions) versus **state-dependent** (firms change price in response to their own cost
and demand conditions). They use a monthly German business survey (Ifo, ~3,500 manufacturing
firms, 1980–2017) and a multinomial logit over three outcomes: price up, no change, price down.

Their key device is a set of **hazard dummies**. For each firm they track the number of periods
since its last price *increase* and since its last price *decrease*, and let the probability of a
change depend on that elapsed time. Zero hazard effects would mean pure Calvo (time plays no role);
non-zero hazard effects measure time dependence. They then measure how much of the variation in
actual price changes each block of variables explains:

- **Hazard block** (time dependence): the duration-since-last-change dummies.
- **State block**: macro conditions (inflation, output growth) and firm-specific conditions
  (expected prices, orders, business situation, business expectations, input costs, uncertainty).

Their headline results are that time and state dependence are both important, that price increases
and price decreases behave completely differently (increases show regular annual spikes; decreases
decline smoothly with duration), and that macro variables matter much less than firm-specific and
time effects.

We propose to do a version of this for New Zealand using the NZIER Quarterly Survey of Business
Opinion (QSBO), and to extend it in two directions the German paper does not pursue.

## 2. Research questions

1. **Replication.** Can the time-versus-state decomposition be estimated for New Zealand, and does
   it show the same patterns (time dependence dominant for price cuts; time and state together
   needed for price rises)?
2. **Extension 1 — inflation.** When inflation rises, do firms shift toward state-dependent pricing?
   That is, does the hazard (time) block lose explanatory weight while the state block gains, and do
   the regular time spikes in the hazard flatten?
3. **Extension 2 — time.** Has there been a shift toward state-dependent pricing over the decades?

Both extensions are framed in Dixon & Grimme's hazard-versus-state terms, not just as reduced-form
responsiveness. The German paper includes inflation as a regressor but never asks whether the
balance between time and state dependence itself moves with inflation or over time.

## 3. Relationship to the Buckle–Ryan–Song (BRS) paper

This is a **standalone project**, not a section of the existing paper. BRS documents that NZ firms'
propensity to change prices became more correlated with inflation, that price adjustment became more
asymmetric, and that services and merchants drove the change, and interprets this through lower
adjustment costs and consumer inattention. This project asks a different question — whether the
*mechanism* of price-setting has shifted from time-based to state-based — using a different method
(hazard-based multinomial logit). It can reuse the QSBO data assembly and the macro series from BRS.

## 4. Data

Three confidential QSBO sector extracts (manufacturers/builders, merchants, services), roughly
150,800 firm-quarter records in total, covering **261 quarterly survey waves from about 1961Q2 to
2026Q2**. The data are **confidential and must never be made public**; all work stays local and only
aggregate results are reported.

- **Price direction**: `Ave_price_exper`, a qualitative up / same / down / not-applicable response
  (apparent coding 1 = up, 2 = same, 3 = down, 4 = N/A; to be confirmed against the codebook). This
  categorical structure matches the German survey exactly.
- **Firm-specific state variables**: cost direction (`Ave_cost_exper`), demand/orders/volume (sector
  specific), profit, plus expectations variables (BRS note these exist but were not used — they map
  onto Dixon & Grimme's expected-price and business-expectation variables) and a Bachmann-style
  uncertainty proxy built from expectation-versus-outcome dispersion.
- **Macro variables**: NZ CPI and/or PPI inflation, real GDP / production growth, lagged for
  publication timing.
- **Identifiers and controls**: `CompanyID` (firm), `Survey` (quarter), `District`, `Region`,
  `Employees` (size band), sector/sub-industry type.

The span is a genuine advantage: it is far longer than the German survey and almost every micro-price
study, and it includes the 2021–23 inflation surge, which lets us compare a recent high-inflation
period against the 1970s and 1980s.

## 5. Method

- **Core model**: multinomial logit over price up / no change / down, with the four hazard dummies
  (up-after-up, up-after-down, down-after-down, down-after-up), the firm-specific state variables,
  the macro variables, and sector, seasonal, and event controls. Estimated in the four blocks Dixon
  & Grimme use (macro only; plus hazards; plus firm-specific without hazards; full).
- **Relative importance**: the Count R² / Change Count R² measure (share of actual price increases
  and decreases each block predicts correctly). This is the tool both extensions rely on.
- **Extension 1**: interact inflation with the hazard and state blocks; re-estimate the Change Count
  R² decomposition within inflation regimes (e.g. low / medium / high); test whether the annual
  hazard spikes flatten at high inflation.
- **Extension 2**: estimate the decomposition in rolling windows / by era; interact a trend or era
  dummies (including the 2011Q4 break from BRS) with the hazard and state blocks; test whether the
  hazard spikes weaken over time.
- **Joint estimation**: because inflation and era are correlated (high inflation is concentrated
  early), Extensions 1 and 2 should be estimated together so each is identified holding the other
  constant. The 2021–23 episode — high inflation in a recent period — is what makes this possible.
- **Robustness**: ordered probit (ties directly to the BRS specification), one-versus-four hazard
  sets, output gap versus growth.

**Software.** Everything can be done in R. Multinomial logit (`nnet::multinom` or `mlogit`),
heteroskedastic ordered probit to match the BRS Stata work (`oglmx`), marginal effects with the
delta method (`marginaleffects`), structural breaks (`strucchange`), and the spell/hazard
construction (`data.table`). The one gap is the Kurozumi (2011) break test, which has no R package
and would need to be coded or run in Stata.

## 6. Data issues and risks (flagged)

These were checked directly against the data. They are manageable but must be handled explicitly.

### 6.1 Firm ID reuse (manageable)
The old (small-integer) IDs get **reused**: a firm exits and its ID is later reassigned to a
different firm. Across the whole life of an ID, District is constant only about 54–88% of the time
and sub-industry type only about 44–76%. However, **within a stretch of consecutive quarters** —
which is all the hazard spells use — District is constant 85–97% of the time and type 58–86%. So the
runs we actually build spells from are largely clean.
*Mitigation*: split any consecutive run at the point where District changes (this affects only a
small share of runs and removes the within-run reuse cases). Treat merchants most cautiously; it is
the weakest sector on every consistency measure.

### 6.2 ID renumbering / scheme changes (the main issue)
The ID system was renumbered more than once. From roughly 1961 to 2005 there is a single
small-integer scheme. A 5–6 digit scheme is introduced around **2006**. Around **2020** there is a
large reshuffle (in one quarter, hundreds of IDs end and a similar number of new ones begin — far
more than normal firm turnover), together with the start of a 7-digit scheme, which then takes over
around **2023–24**. A firm can therefore appear under more than one ID across its life.

Looking at quarter-to-quarter linkage directly (the share of firms that reappear the next quarter
under the same ID), the break is a short window in mid-2020, not a wall at a single boundary. By our
calendar dating (anchoring the last wave to 2026Q2), same-ID retention is in the normal range across
2019Q4 to 2020Q1 (about 59%), then falls to about 29% and then 14% across 2020Q2 to 2020Q4, before
recovering. Even at the worst boundary about 14% of firms keep the same ID, so the severing is partial
and staggered rather than total, but a single continuous same-ID thread through the whole mid-2020
window survives for only a few per cent of firms. Note that even normal boundaries retain only about
55 to 70 per cent, because the QSBO is a rotating panel with non-response, so most non-retention is
ordinary survey gaps, not renumbering. The exact calendar placement depends on confirming the
survey-wave-to-quarter mapping, which is not held in the data files.

We attempted to build an automatic crosswalk to link old and new IDs and it does **not** work
reliably:
- There is **no double-reporting**: a firm is never recorded under two IDs in the same quarter, so
  there is no overlap to match on.
- Matching old IDs that end near a transition to new IDs that start then, on District + Region +
  size + type, recovers only about **7–20% as confident one-to-one links**, with most terminating
  IDs having no adjacent candidate at all. The firm characteristics are not distinctive enough
  (unique only ~51–64% of the time).

*Consequence*: we cannot reliably link a firm's behaviour across the renumbering boundaries.
*Mitigation*: (a) the renumbering mostly costs cross-era firm linkage, **not** the short price-spell
information the hazards need, because runs are short (median longest run 2–3 quarters) and the
boundaries are years apart, so very few spells straddle a boundary; the post-2020 firms also have
continuous runs *through* the 2021–23 surge. (b) Build spells within consecutive runs and treat each
boundary as a truncation point, which Dixon & Grimme already do for truncated spells. (c) **Ask
NZIER whether an official concordance exists** between the old and new IDs — that would remove the
problem and is needed if we want individual-firm continuity across decades (e.g. firm fixed effects).

### 6.3 Quarterly frequency (methodological cost)
The German data are monthly; QSBO is quarterly, so hazards are coarser (annual spikes would appear at
4 and 8 quarters rather than 12 and 24 months), and **multiple price changes within a quarter are
not observed**. The second point matters because it can understate flexibility exactly when inflation
is high, which works against finding Extension 1. To be stated plainly and discussed.

### 6.4 Qualitative data
No price magnitudes, so no size-of-change analysis. The core decomposition does not need magnitudes.

### 6.5 Selection and coverage over time
The hazard sample is firms that stay in the panel consecutively, which may favour larger or more
regular responders (Dixon & Grimme face the same truncation). Coverage is also heavier in recent
decades, so the 1970s–80s high-inflation period is thinner, especially for services. Check robustness
by comparing price-change frequencies in the run subsample against the full sample.

### 6.6 Inflation / era collinearity
Extensions 1 and 2 are entangled because high inflation is concentrated in early eras. Handle by
estimating them jointly; the recent high-inflation episode is the key source of separation.

### 6.7 Era differences in achievable run length (matters for Extension 2)
Because scheme changes and the growing sample affect how long a firm can be followed, achievable run
lengths differ by era. Comparisons of hazard shape over time must guard against this (restrict to
comparable run-length windows and/or model truncation) so that era shifts are not truncation
artifacts. In particular, because long spells cannot be linked across the mid-2020 boundary, recent
spells are mechanically younger: a spell that began before mid-2020 cannot yet be observed under one
ID. A naive cross-era comparison would then show the recent period tilted toward short durations from
this differential truncation rather than from any behavioural change. Restrict cross-era comparisons
to durations that are observable in every era, and model the truncation, so that the Extension 2
result is not an artifact of how long firms can be followed.

### 6.8 Sector composition drift
The sample shifts toward services over time (as in BRS). Use sector dummies and, as a robustness
check, re-weight to CPI expenditure weights (the BRS approach).

### 6.9 Statistical treatment of the severing in the hazard estimation
Statistically the severing is just extra right-censoring (an old ID ends at the boundary) and
left-truncation (a new ID appears mid-life, with the time since its last price change unobserved).
This is the same censoring and truncation that already occur at every firm's normal entry to and exit
from the panel; the renumbering only adds more of it, concentrated in mid-2020. Three points follow.

1. **Pooling does not fix this.** Pooling lowers the variance of the estimates but does nothing about
   bias. The risk is a systematic error in how durations are assigned, so adding more firms bakes it
   in rather than averaging it out. What removes it is correct spell construction, not sample size.
2. **Build spells as a flow sample (uncensored spells), as Dixon & Grimme do.** Start a firm's
   duration clock only at a price change actually observed within one continuous same-ID run, and end
   it at the next observed change. Every duration used is then correct by construction, and the
   boundary is handled as ordinary right-censoring. The error to avoid is resetting the clock to the
   first period at each new ID and treating that first observation as a fresh spell. That is the
   classic initial-conditions error: it over-populates short durations and under-populates long ones,
   distorting exactly the annual spikes (for increases) and the smooth decline (for decreases) we are
   trying to measure. The cost of doing it correctly is discarding each new ID's initial partial
   spell, a small share of spells concentrated in mid-2020.
3. **Censoring is plausibly non-informative**, because an administrative renumbering is unrelated to a
   firm's pricing. The caveat is that the break sits inside COVID, and some severings may be genuine
   firm exits with distinctive pricing, which would make the censoring mildly informative. Control for
   2020 with the event dummies already in the model, and check whether pricing just before a severing
   differs from normal pre-exit behaviour.

Practical check: report how many spells are left-truncated by the severing, and estimate the hazard
with and without the post-boundary partial spells to confirm the shape is unchanged.

## 7. Usable sample for the hazards

Pooled across the three sectors, on cleaned IDs (about 10,650 distinct firms):

| Longest consecutive run | Firms | Firm-quarter observations in such runs |
|---|---|---|
| ≥ 4 quarters | ~4,080 | ~94,900 |
| ≥ 8 quarters | ~2,285 | ~61,800 |
| ≥ 12 quarters | ~1,426 | ~43,200 |

This is smaller than the German sample (~1.1m firm-months) but is ample for the model. Because price
changes are frequent, even an 8-quarter run yields several complete short spells, so the hazards are
estimable out to roughly 12–20 quarters with precision falling at longer durations.

## 8. Work plan

1. **Data construction** (R): clean IDs; build the firm × quarter panel; construct consecutive runs
   and the four hazard clocks, building spells as a flow sample of uncensored spells with the
   district-change split rule and the severing handled as right-censoring and left-truncation
   (Section 6.9); build the firm-specific state variables, the uncertainty proxy, and the lagged macro
   series. Unit-test the spell construction on hand-built cases (including entry, exit, gaps, and a
   renumbering boundary) before using real data.
2. **Core estimation**: the four-block multinomial logit; hazard-shape figures; the Change Count R²
   decomposition; ordered-probit robustness.
3. **Extensions**: inflation-interacted and era-interacted models; within-regime decompositions;
   the joint model.
4. **Validation**: check aggregate price-change frequencies against the BRS series and the Stats NZ
   CPI item-frequency series; confirm the R ordered probit matches the BRS Stata output on a common
   specification.
5. **Write-up**: target a field journal; position clearly against Dixon & Grimme and against BRS.

**Open item to resolve early**: whether NZIER holds an official old-to-new ID concordance.

## 9. Confidentiality

The QSBO microdata are confidential. They stay on local machines, are never uploaded or published,
and only aggregate results appear in any output. Diagnostic scripts contain no data and may be
shared.
