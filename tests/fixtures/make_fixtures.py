"""
Generate SYNTHETIC QSBO-shaped fixtures for the Dixon-Grimme spell/hazard pipeline.

These files are 100% fabricated. They contain NO real QSBO records and are safe to
commit and share. They exist so the R spell/hazard construction code can be unit-tested
without ever touching the confidential microdata in ../../data/.

The data model mirrors the real extract:
  Survey          integer wave number (quarter), higher = later
  CompanyID       firm id
  Weight          survey weight (not used by the spell logic; carried through)
  Ave_price_exper realised average selling-price direction this quarter:
                    1 = up, 2 = same/no change, 3 = down, 4 = N/A (item non-response)
  Ave_cost_exper  realised input-cost direction (same coding) -- filler here
  Dom_sales_exper realised domestic-demand direction (same coding) -- filler here
  District        sub-region code (used by the district-change split rule)
  Region          region code
  Employees       size band 1-6
  <type>          sub-industry: Man_type (MB) / Merc_type_wholesale (Merchants) / Serv_type (Services)

Each firm below is engineered to exercise one construction rule. See EXPECTATIONS at the
bottom and tests/testthat/test-02-spells-hazards.R for the asserted outputs.

Run:  python make_fixtures.py        (writes synth_MB.csv, synth_Merchants.csv, synth_Services.csv here)
"""
import csv, os

UP, SAME, DOWN, NA = 1, 2, 3, 4
HERE = os.path.dirname(os.path.abspath(__file__))

# A firm spec is (firm_id, list_of_(wave, price, district)). Other columns are filled constant.
# ---- MB (manufacturers & builders) file ----------------------------------------------------
MB = [
    # Firm A (101): clean up-spell, a price rise every 4 quarters -> H1 (up-after-up) spike at tau=4.
    (101, [(w, UP if (w - 1) % 4 == 0 else SAME, 5) for w in range(1, 14)]),

    # Firm B (102): alternating up/down every 2 quarters -> H4 (down-after-up) and H2 (up-after-down) at tau=2.
    (102, [(1, UP, 5), (2, SAME, 5), (3, DOWN, 5), (4, SAME, 5),
           (5, UP, 5), (6, SAME, 5), (7, DOWN, 5)]),

    # Firm C (103): a true gap (waves 4,5 absent) -> two runs; the clock must NOT bridge the gap.
    (103, [(1, UP, 5), (2, SAME, 5), (3, SAME, 5), (6, UP, 5), (7, SAME, 5), (8, SAME, 5)]),

    # Firm F (105): no change ever -> left-censored throughout -> contributes ZERO risk-set rows.
    (105, [(w, SAME, 5) for w in range(1, 7)]),

    # Firm H (107): one uncensored up-spell (ends at a down) then one right-censored down-spell.
    (107, [(1, UP, 5), (2, SAME, 5), (3, DOWN, 5), (4, SAME, 5),
           (5, SAME, 5), (6, SAME, 5), (7, SAME, 5)]),

    # Firm I (108): long no-change spell -> tests duration capping at tau_max (default 16).
    (108, [(1, UP, 5)] + [(w, SAME, 5) for w in range(2, 21)]),
]

# ---- Merchants file -------------------------------------------------------------------------
MERCH = [
    # Firm D (104): consecutive waves but District changes at w4 -> split rule forces two runs.
    (104, [(1, UP, 5), (2, SAME, 5), (3, SAME, 5), (4, UP, 9), (5, SAME, 9), (6, SAME, 9)]),

    # Firm G (106): isolated N/A (code 4) inside a present run -> treated as "same" (DG rule), run not broken.
    (106, [(1, UP, 5), (2, SAME, 5), (3, NA, 5), (4, SAME, 5), (5, DOWN, 5), (6, SAME, 5)]),
]

# ---- Services file --------------------------------------------------------------------------
# Firm E: the renumbering boundary. The SAME economic firm appears as id 201 up to wave 235
# (~2019Q4) and as id 202 from wave 238 (~2020Q2). They are distinct ids with a gap between,
# so the pipeline must treat them as two independent runs: pre-boundary spell right-censored,
# post-boundary run left-truncated (its opening partial spell dropped). No clock may bridge them.
SERV = [
    (201, [(233, UP, 7), (234, SAME, 7), (235, SAME, 7)]),
    (202, [(238, DOWN, 7), (239, SAME, 7), (240, SAME, 7)]),
]

TYPE_COL = {"synth_MB.csv": "Man_type",
            "synth_Merchants.csv": "Merc_type_wholesale",
            "synth_Services.csv": "Serv_type"}

def write_file(fname, firms, add_sentinel=False):
    type_col = TYPE_COL[fname]
    cols = ["Survey", "CompanyID", "Weight", "Ave_price_exper", "Ave_price_expect",
            "Ave_cost_exper", "Dom_sales_exper", "District", "Region", "Employees", type_col]
    rows = []
    for fid, obs in firms:
        emp = 3 + (fid % 3)          # arbitrary but constant per firm
        typ = 10 + (fid % 4)         # arbitrary sub-industry, constant per firm
        for (wave, price, district) in obs:
            region = 1 if district < 8 else 2
            # State vars carry deterministic variation so 03 can be unit-tested. The spell logic
            # (01/02) reads ONLY Ave_price_exper, so these do not affect the spell-construction tests.
            cost = price                              # input-cost direction mirrors price here
            dsales = DOWN if fid == 102 else SAME      # firm 102 reports falling demand throughout
            pexp = price                               # expected selling price = realised (simple)
            rows.append({
                "Survey": wave, "CompanyID": fid, "Weight": 1.0,
                "Ave_price_exper": price, "Ave_price_expect": pexp,
                "Ave_cost_exper": cost, "Dom_sales_exper": dsales,
                "District": district, "Region": region, "Employees": emp, type_col: typ,
            })
    if add_sentinel:  # a sentinel id that the reader must drop
        rows.append({"Survey": 5, "CompanyID": 9999, "Weight": 1.0,
                     "Ave_price_exper": UP, "Ave_price_expect": UP, "Ave_cost_exper": SAME,
                     "Dom_sales_exper": SAME, "District": 5, "Region": 1,
                     "Employees": 3, type_col: 11})
    rows.sort(key=lambda r: (r["Survey"], r["CompanyID"]))
    path = os.path.join(HERE, fname)
    with open(path, "w", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=cols)
        w.writeheader()
        w.writerows(rows)
    print(f"wrote {path}  ({len(rows)} rows)")

def macro_value(kind, w):
    """Deterministic synthetic macro series, keyed by Survey wave. Reproduced exactly in the
    R tests, so keep these formulas stable."""
    if kind == "cpi_yoy":      return round(2.0 + (w % 12) * 0.5, 1)   # 'annual inflation'
    if kind == "cpi_qoq_ann":  return round((w % 8) * 0.25, 2)         # 'quarterly, annualised'
    if kind == "gdp_qoq_ann":  return round((w % 5) - 2.0, 1)          # 'output growth, annualised'
    if kind == "gdp_yoy":      return round((w % 6) - 2.5, 1)          # 'output growth, year-on-year'
    raise ValueError(kind)

def write_macro(fname="synth_macro.csv", max_wave=261):
    # DG use four aggregate series: inflation MoM + YoY, production MoM + YoY. Mirror that here.
    cols = ["Survey", "cpi_yoy", "cpi_qoq_ann", "gdp_qoq_ann", "gdp_yoy"]
    path = os.path.join(HERE, fname)
    with open(path, "w", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=cols)
        w.writeheader()
        for wave in range(1, max_wave + 1):
            w.writerow({"Survey": wave,
                        "cpi_yoy": macro_value("cpi_yoy", wave),
                        "cpi_qoq_ann": macro_value("cpi_qoq_ann", wave),
                        "gdp_qoq_ann": macro_value("gdp_qoq_ann", wave),
                        "gdp_yoy": macro_value("gdp_yoy", wave)})
    print(f"wrote {path}  (waves 1..{max_wave})")

if __name__ == "__main__":
    write_file("synth_MB.csv", MB, add_sentinel=True)
    write_file("synth_Merchants.csv", MERCH)
    write_file("synth_Services.csv", SERV)
    write_macro()
    print("done.")
