"""Manuscript tables for one analysis variant, built only from pipeline outputs.

Usage (from the project root, shared venv):
  python src/08_manuscript_tables.py --variant all_samples

Writes output/<variant>/manuscript/tables/:
  table_01_cohort_characteristics.docx / .xlsx  (also in tables_all.*)
  table_02_primary_performance.docx (landscape, includes difference vs MC)
  supp_table_S1..S10_*.docx
  tables_all.docx, tables_all.xlsx
  legends.docx

Every number is read from output/<variant>/tables, output/tables, output/logs
or data/processed/<variant>/. Nothing is typed in by hand.
"""
import argparse
import re
from pathlib import Path

from manuscript_common import (
    ROOT, MODEL_LABELS, PRIMARY_MODEL, EN_DASH,
    read_csv, num, by, filter_rows, variant_dirs, other_variant, load_tables, ROWS_DISTINCT,
    fmt, fmt_range, fmt_est_ci, fmt_row_ci, fmt_int, pct, model_label, sort_levels,
    fix_dash, build_table_doc, append_table_to_doc, new_manuscript_document, add_title,
    add_footnote, add_three_line_table, write_workbook, set_landscape, start_section,
)

ABBR_DEFS = {
    "BA": "Bland-Altman method comparison",
    "CI": "confidence interval",
    "LoA": "limits of agreement (mean difference \u00b1 1.96 standard deviations)",
    "MAB": "minimum allowable bias (\u00b124.17%, based on the biological variation of urine osmolality, Cheuvront et al.)",
    "MAE": "mean absolute error",
    "MC": "manufacturer calculation (34.294 \u00d7 conductivity)",
    "NPV": "negative predictive value",
    "PB": "Passing-Bablok regression",
    "pp": "percentage points",
    "PPV": "positive predictive value",
    "RMSE": "root mean square error",
    "SD": "standard deviation",
    "SG": "specific gravity",
    "SMD": "standardized mean difference",
}

CI_METHOD_NOTE = ("95% confidence intervals are obtained by bootstrap (2000 resamples, percentile), "
                   "except the Passing-Bablok confidence interval, which is analytical.")
PCT_DIFF_NOTE = ("Percent difference is (reference \u2212 prediction) divided by the mean of "
                  "reference and prediction, multiplied by 100.")

VARIANT_WORDS = {"all_samples": ("all eligible samples (each from a different patient)" if ROWS_DISTINCT
                                  else "all samples (repeated samples from the same patient kept)"),
                  "one_per_patient": "one sample per patient"}


def abbr_note(*keys):
    """Footnote abbreviation list, restricted to the keys actually used in that table."""
    return "Abbreviations: " + " ".join(f"{k}, {ABBR_DEFS[k]}." for k in keys)


def humanize_set(text):
    """Replace internal set names (S_all, S_cc) with plain words for display
    in the manuscript. Never applied to numbers, only to descriptive text."""
    if text is None:
        return text
    out = str(text)
    out = out.replace("S_all minus S_cc", "excluded from the common set")
    out = out.replace("S_all (own complete-input rows)", "all eligible samples")
    out = out.replace("S_cc (common set)", "common set")
    out = out.replace("S_all", "all eligible samples")
    out = out.replace("S_cc", "common set")
    return out


def humanize_check(text):
    return {"dev_test": "Development test set", "legacy_206": "Legacy 206-sample set"}.get(text, text)


# Old (builder) names, compared before renumbering.
LANDSCAPE_TABLES = {"table_02_primary_performance", "supp_table_S10_dev_vs_external",
                    "supp_table_S5_sensitivity_limits_ph", "supp_table_S8_oyaert_2019",
                    "supp_table_S6_recalibration"}

MODEL_ROWS_ABCD_MC = ["A", "B", "C", "D", "MC"]

# Supplementary table numbers (2026-12-27). The journal wants supplementary
# tables numbered in the order of first citation in the text. The builder
# functions below keep their old names and old numbers (s01 ... s10). This map
# turns the old number into the printed one, in file names, titles, footnotes
# and legends. To renumber again, change only this map.
SUPP_NEW_NUMBER = {9: 1, 1: 2, 2: 3, 6: 4, 3: 5, 4: 6, 8: 7, 10: 8, 7: 9, 5: 10}
assert sorted(SUPP_NEW_NUMBER) == sorted(SUPP_NEW_NUMBER.values()) == list(range(1, 11))


def renumber_supp(text):
    """Old supplementary table number to printed number, one pass.
    Touches 'Supplementary Table S<n>' and 'supp_table_S<n>_' only."""
    if text is None:
        return text
    text = re.sub(r"(Supplementary Table S)(\d{1,2})(?![0-9a-z])",
                  lambda m: m.group(1) + str(SUPP_NEW_NUMBER[int(m.group(2))]), str(text))
    return re.sub(r"(supp_table_S)(\d{1,2})(_)",
                  lambda m: m.group(1) + str(SUPP_NEW_NUMBER[int(m.group(2))]) + m.group(3), text)


def supp_order(name):
    m = re.match(r"supp_table_S(\d+)_", name)
    return (1, int(m.group(1))) if m else (0, 0)


def n_of(row):
    return fmt_int(row["n"]) if row else "NA"


# ---------------------------------------------------------------------------
# Table 1: cohort characteristics
# ---------------------------------------------------------------------------
def table_01(T):
    cohort = T["cohort"]
    rows_wide = {}
    pops = []
    for r in sort_levels(cohort):
        if r["population"] not in pops:
            pops.append(r["population"])
        key = (r["variable"], r["level"])
        rows_wide.setdefault(key, {})[r["population"]] = r["statistic"]
    # One data column only (2026-12-26): the common set is the same samples as
    # all eligible samples. Verify that before dropping it, never assume.
    p_all = [p for p in pops if p.startswith("S_all (")]
    p_cc = [p for p in pops if p.startswith("S_cc (")]
    if len(p_all) != 1 or len(p_cc) != 1:
        raise SystemExit(f"Table 1: expected one S_all and one S_cc population, found {pops}.")
    p_all, p_cc = p_all[0], p_cc[0]
    n_label = lambda p: p.split("(", 1)[1]
    differ = [f"{var} {lev}".strip() for (var, lev), d in rows_wide.items() if d.get(p_all) != d.get(p_cc)]
    if n_label(p_all) != n_label(p_cc) or differ:
        raise SystemExit(f"Table 1: {p_all} and {p_cc} differ, so the common-set column is needed again "
                         f"({differ[:20]}).")
    headers = ["Variable", "Level", "All eligible samples (" + n_label(p_all)]
    rows = []
    last_var = None
    for (var, lev), d in rows_wide.items():
        rows.append([var if var != last_var else "", lev or "", fix_dash(d.get(p_all, ""))])
        last_var = var
    title = "Table 1. Cohort characteristics"
    footnote = (
        "Continuous variables are median [interquartile range]. Categorical variables are n (%), "
        "percentages of samples with that variable present. All eligible samples: every sample "
        "meeting the eligibility criteria. "
        "Strip categories are values after mapping to the training levels (Supplementary Table S1)."
    )
    return "table_01_cohort_characteristics", title, headers, rows, footnote


# ---------------------------------------------------------------------------
# Table 2: primary analysis, every model on its own complete-input set,
# plus MC and Oyaert 2019.
# ---------------------------------------------------------------------------
def perf_headers():
    return ["Model", "n", "Within MAB \u00b124.17%, % (95% CI)", "BA mean % difference (95% CI)",
            "95% LoA, %", "PB slope (95% CI)", "PB intercept (95% CI)", "R\u00b2 (95% CI)",
            "MAE, mOsm/kg (95% CI)", "RMSE, mOsm/kg (95% CI)", "Calibration slope (95% CI)",
            "Calibration-in-the-large (95% CI)"]


def perf_row(model_label_str, r):
    return [
        model_label_str, n_of(r),
        fmt_row_ci(r, "within_mab_pct", 1), fmt_row_ci(r, "ba_mean_pct_diff", 1),
        fmt_range(r["ba_loa_lower"], r["ba_loa_upper"], 1),
        fmt_row_ci(r, "pb_slope", 2), fmt_row_ci(r, "pb_intercept", 1),
        fmt_row_ci(r, "r2", 3), fmt_row_ci(r, "mae", 1), fmt_row_ci(r, "rmse", 1),
        fmt_row_ci(r, "cal_slope", 2), fmt_row_ci(r, "cal_in_the_large", 1),
    ]


def table_02(T):
    prim = T["performance_primary"]
    oy = T["oyaert"]
    vsmc = T["vs_mc"]
    headers = perf_headers() + ["Difference vs MC in within MAB, pp (95% CI)",
                                "Difference vs MC in MAE, mOsm/kg (95% CI)"]
    rows = []
    for m in MODEL_ROWS_ABCD_MC:
        r = by(prim, model=m)
        if not r:
            continue
        if m == "MC":
            diffs = ["Reference", "Reference"]
        else:
            d = by(vsmc, model=m)
            diffs = ([fmt_row_ci(d, "diff_within_mab_pct", 1), fmt_row_ci(d, "diff_mae", 1)]
                     if d else ["NA", "NA"])
        rows.append(perf_row(model_label(m), r) + diffs)
    oy_all = by(oy, set="S_all (own complete-input rows)") if oy else None
    if oy_all:
        rows.append(perf_row(model_label("Oyaert 2019"), oy_all) + ["NA", "NA"])
    # Every model, MC and the formula must share the same samples. Read n from
    # the data and verify, never assume.
    ns = {fmt_int(by(prim, model=m)["n"]) for m in MODEL_ROWS_ABCD_MC if by(prim, model=m)}
    if oy_all:
        ns.add(fmt_int(oy_all["n"]))
    if len(ns) != 1:
        raise SystemExit("Table 2: models, MC and the Oyaert formula do not share the same n "
                         f"({sorted(ns)}). The footnote and the dropped common-set table must be revisited.")
    n_same = ns.pop()
    title = "Table 2. Primary performance of every model and comparator, with difference from MC"
    footnote = (
        f"Every model, MC and the Oyaert 2019 formula were evaluated on the same samples (n = {n_same}), "
        "because every eligible sample had all model inputs. "
        "Model C, defined before the results were seen, is the primary model. The last two columns "
        "give the difference from MC, calculated as model minus MC, with a paired bootstrap 95% "
        "confidence interval (2000 resamples, percentile). A positive "
        "within-MAB difference and a negative MAE difference favor the model. NA, not applicable. "
        + CI_METHOD_NOTE + " " + PCT_DIFF_NOTE + " "
        + abbr_note("MAB", "BA", "LoA", "PB", "MAE", "RMSE", "CI", "MC", "pp")
    )
    return "table_02_primary_performance", title, headers, rows, footnote


# Table 3 (clinical thresholds, Model C and MC) left the main text on
# 2026-12-05 (target journal CCLM, max 6 main display items). Every number it
# held is in Supplementary Table S3 (all models), so no separate file is built.


# ---------------------------------------------------------------------------
# Supplementary tables
# ---------------------------------------------------------------------------
def s01_category_mapping(T):
    catmap = T["category_mapping"] or []
    changed = [r for r in catmap if r["raw"] != r["mapped"]]
    headers = ["Variable", "Raw value", "Mapped to", "n"]
    rows = [[r["variable"], r["raw"], r["mapped"] if r["mapped"] not in ("", "NA") else "missing", r["n"]]
            for r in changed]
    title = "Supplementary Table S1. Category mapping (changed or missing values only)"
    footnote = ("Strip results were mapped to the levels used to train the models. Values not shown "
                "here were mapped unchanged. Counts refer to all received rows, before the eligibility "
                "rules were applied (n = " + fmt_int(sum(num(r["n"]) or 0 for r in changed)) + " changed values).")
    return "supp_table_S1_category_mapping", title, headers, rows, footnote


def s02_casemix(T):
    casemix = T["casemix"] or []
    headers = ["Variable", "Level", "Development (train)", "External", "SMD"]
    rows = []
    last = None
    for r in sort_levels(casemix):
        show = r["variable"] != last
        rows.append([r["variable"] if show else "", r["level"] or "", fix_dash(r["dev_summary"]), fix_dash(r["ext_summary"]),
                     fmt(r["smd"], 2) if num(r["smd"]) is not None else "NA"])
        last = r["variable"]
    title = "Supplementary Table S2. Case-mix, development training set versus external set"
    footnote = ("Development is the training set used to build the models. External is the set "
                "of all eligible samples of this study. Continuous variables are median "
                "[interquartile range], categorical variables are n (%). For a categorical variable, "
                "one standardized difference is calculated over all its levels and repeated in "
                "each row. A standardized difference below 0.1 is usually regarded as negligible "
                "(Austin 2009). " + abbr_note("SMD"))
    return "supp_table_S2_casemix", title, headers, rows, footnote


def s03_thresholds_all(T):
    thr = T["thresholds"] or []
    headers = ["Threshold", "Model", "n positive / negative (reference)", "Sensitivity, %",
               "Specificity, %", "PPV, %", "NPV, %", "Kappa"]
    rows = []
    for r in thr:
        label = "Dilute, reference <300 mOsm/kg" if r["threshold"].startswith("dilute") else "Concentrated, reference >800 mOsm/kg"
        rows.append([label, model_label(r["model"]), f"{fmt_int(r['n_positive_ref'])} / {fmt_int(r['n_negative_ref'])}",
                     fmt(r["sensitivity_pct"], 1), fmt(r["specificity_pct"], 1),
                     fmt(r["ppv_pct"], 1), fmt(r["npv_pct"], 1), fmt(r["kappa"], 2)])
    title = "Supplementary Table S3. Clinical thresholds, all models"
    footnote = ("The reference (Knauer osmometer) is the classification standard. Kappa is Cohen's "
                "kappa, a measure of agreement beyond chance. "
                + abbr_note("PPV", "NPV", "MC"))
    return "supp_table_S3_clinical_thresholds", title, headers, rows, footnote


def s04_subgroups(T):
    sub = T["subgroups"] or []
    names = {"age_group": "Age", "glucosuria": "Glucosuria", "osmo_band": "Reference osmolality",
             "proteinuria": "Proteinuria", "sex": "Sex", "Overall": "Overall"}
    headers = ["Subgroup", "Level", "Model", "n", "Within MAB \u00b124.17%, % (95% CI)", "MAE, mOsm/kg (95% CI)"]
    rows = []
    for r in sub:
        n = num(r["n"])
        if n is not None and n < 10:
            val_mab, val_mae = "n < 10, counts only", "n < 10, counts only"
        else:
            val_mab, val_mae = fmt_row_ci(r, "within_mab_pct", 1), fmt_row_ci(r, "mae", 1)
        rows.append([names.get(r["subgroup_variable"], r["subgroup_variable"]), r["subgroup_value"],
                     model_label(r["model"]), n_of(r), val_mab, val_mae])
    title = "Supplementary Table S4. Subgroups, all models"
    footnote = ("Subgroups with fewer than 10 samples are reported as counts only. " + CI_METHOD_NOTE
                + " " + abbr_note("MAB", "MAE", "CI", "MC"))
    return "supp_table_S4_subgroups", title, headers, rows, footnote


def s05_sensitivity(T, variant):
    """Only used when ROWS_ARE_DISTINCT_PATIENTS = FALSE (sensitivity 1 and the
    other-analysis row exist then). Pediatric part removed 2026-12-17."""
    prim, common = T["performance_primary"], T["performance_common"]
    s1 = T["sens1"]
    other = other_variant(variant)
    other_prim = T["other_performance_primary"]
    headers = ["Analysis"] + [model_label(m) for m in MODEL_ROWS_ABCD_MC]
    rows = []
    sets = [
        ("Primary (own complete-input set)", prim),
        ("Common set (all seven model inputs present)", common),
        ("Sensitivity 1: one sample per patient", s1),
        (f"Other analysis ({VARIANT_WORDS[other]}), primary", other_prim),
    ]
    for label, rset in sets:
        if not rset:
            continue
        row = [label]
        for m in MODEL_ROWS_ABCD_MC:
            r = by(rset, model=m)
            row.append(fmt_row_ci(r, "within_mab_pct", 1) if r else "NA")
        rows.append(row)
    title = "Supplementary Table S5a. Sensitivity analyses, within-MAB by model"
    footnote = (
        f"This table reports the {VARIANT_WORDS[variant]} analysis. The 'other analysis' row repeats "
        f"Table 2's headline within-MAB (own complete-input set) for the {VARIANT_WORDS[other]} "
        "analysis, for direct comparison. " + CI_METHOD_NOTE + " "
        + abbr_note("MAB", "CI", "MC")
    )
    return "supp_table_S5a_sensitivity_analyses", title, headers, rows, footnote


def s05_limits_ph(T, label="S5"):
    """Post hoc sensitivity analyses 5 (stricter allowable-bias limits) and 6
    (strip pH category), added 2026-12-17. Replaces the pediatric table."""
    s5, s5d, s6 = T["sens5"] or [], T["sens5_c_vs_mc"] or [], T["sens6"] or []
    headers = ["Analysis", "Category", "n"] + [model_label(m) for m in MODEL_ROWS_ABCD_MC] + [
        "Model C minus MC, pp (95% CI)"]
    rows = []
    limit_labels = {}
    for r in s5:
        limit_labels.setdefault(r["limit_pct"], r["limit_name"])
    first = True
    for lim in sorted({num(r["limit_pct"]) for r in s5}, reverse=True):
        sub = [r for r in s5 if num(r["limit_pct"]) == lim]
        name = sub[0]["limit_name"]
        kind = name.split(" ")[0]
        cat = f"\u00b1{fmt(lim, 2)}% ({kind})"
        ns = {n_of(r) for r in sub}
        n_txt = ns.pop() if len(ns) == 1 else "/".join(n_of(by(sub, model=m)) for m in MODEL_ROWS_ABCD_MC)
        d = next((x for x in s5d if num(x["limit_pct"]) == lim), None)
        rows.append(["Allowable-bias limit" if first else "", cat, n_txt]
                    + [fmt_row_ci(by(sub, model=m), "within_mab_pct", 1) if by(sub, model=m) else "NA"
                       for m in MODEL_ROWS_ABCD_MC]
                    + [fmt_row_ci(d, "diff_within_mab_pct", 1) if d else ""])
        first = False

    def ph_key(v):
        return num(v) if num(v) is not None else 99
    cats = sorted({r["ph_category"] for r in s6}, key=ph_key)
    first = True
    for c in cats:
        sub = [r for r in s6 if r["ph_category"] == c]
        ns = {n_of(r) for r in sub}
        n_txt = ns.pop() if len(ns) == 1 else "/".join(n_of(by(sub, model=m)) for m in MODEL_ROWS_ABCD_MC)
        cells = []
        for m in MODEL_ROWS_ABCD_MC:
            r = by(sub, model=m)
            if not r:
                cells.append("NA")
            elif num(r["n"]) is not None and num(r["n"]) < 10:
                cells.append("n < 10, counts only")
            else:
                cells.append(fmt_row_ci(r, "within_mab_pct", 1))
        label_c = "\u22657.5" if num(c) == 7.5 else fmt(c, 1) if num(c) % 1 else fmt(c, 0)
        rows.append(["Strip pH category" if first else "", label_c, n_txt] + cells + [""])
        first = False
    title = f"Supplementary Table {label}. Sensitivity analyses: stricter allowable-bias limits and strip pH category"
    footnote = (
        "Both analyses are post hoc. They were added during manuscript revision, after the external results were known. "
        "Cells are the percentage of samples within the limit (95% CI). "
        "All models are on the primary set (all eligible samples, the same for every model). "
        "The allowable-bias limits are the primary \u00b124.17% (0.375 \u00d7 sqrt(28.3\u00b2 + 57.9\u00b2)), "
        "the desirable \u00b116.11% (factor 0.25) and the optimum \u00b18.06% (factor 0.125) of the same expression. "
        "The difference Model C minus MC was calculated for the limit rows only, on the same samples (paired bootstrap). "
        "Strip pH category is the category after mapping to the training levels. The category \u22657.5 means 7.5 and above. "
        "pH rows use the primary \u00b124.17% limit. Categories with fewer than 10 samples are reported as counts only. "
        + CI_METHOD_NOTE + " " + abbr_note("CI", "MC", "pp")
    )
    return "supp_table_S5_sensitivity_limits_ph", title, headers, rows, footnote


def s06_recalibration(T):
    recal = T["recal_summary"] or []
    prim = T["performance_primary"]
    headers = ["Model", "n repeats completed", "Mean n", "Within MAB, unmodified, %",
               "Within MAB, recalibrated (CV mean \u00b1 SD), %", "R\u00b2, recalibrated (mean)",
               "MAE, recalibrated (mean), mOsm/kg",
               "Intercept, mOsm/kg (95% CI)", "Slope (95% CI)"]
    coef = T.get("recal_coef") or []
    if not coef:
        raise SystemExit("recalibration_coefficients.csv is missing. Run src/05b_recalibration_coefficients.py first.")
    rows = []
    for r in recal:
        p = by(prim, model=r["model"])
        c = by(coef, model=r["model"])
        rows.append([
            model_label(r["model"]), fmt_int(r["n_repeats_completed"]), fmt(r["mean_n"], 0),
            fmt(p["within_mab_pct"], 1) if p else "NA",
            f"{fmt(r['within_mab_pct_mean'], 1)} \u00b1 {fmt(r['within_mab_pct_sd'], 2)}",
            fmt(r["r2_mean"], 3), fmt(r["mae_mean"], 1),
            f"{fmt(c['intercept'], 1)} ({fmt(c['intercept_lower'], 1)} to {fmt(c['intercept_upper'], 1)})".replace("-", "\u2212"),
            f"{fmt(c['slope'], 3)} ({fmt(c['slope_lower'], 3)} to {fmt(c['slope_upper'], 3)})",
        ])
    title = "Supplementary Table S6. Linear recalibration (10-fold cross-validation x 20 repeats)"
    footnote = ("Local intercept and slope update, 10-fold cross-validated, repeated 20 times. "
                "This is a secondary analysis. The unmodified model is the primary result. "
                "Intercept and slope are from one linear fit of reference osmolality on the model "
                "estimate in all samples (recalibrated estimate = intercept + slope \u00d7 estimate). "
                + abbr_note("MAB", "SD", "MC"))
    return "supp_table_S6_recalibration", title, headers, rows, footnote


def s07_mechanism(T):
    mech = T["mechanism"] or []
    headers = ["Outcome", "Subset", "Term", "Estimate, mOsm/kg per mmol/L (95% CI)", "n"]
    rows = [[r["outcome"], r.get("subset", "all"), r["term"], fmt_est_ci(r["estimate"], r.get("ci_lo"), r.get("ci_hi"), 2), r.get("n", "NA")]
            for r in mech]
    title = "Supplementary Table S7. Mechanism: uncharged osmoles (urea, glucose) regression"
    footnote = ("Linear regression of the error (reference \u2212 prediction) of MC and of Model C on "
                "central-laboratory urine urea and glucose (mmol/L), using all eligible samples (subset \"all\") and, as a post hoc sensitivity analysis added after seeing the first result, only samples with central-laboratory glucose of 1000 mg/dL or less. "
                "Coefficients near 1 mOsm/kg per mmol/L are consistent with the theoretical osmotic "
                "contribution. " + abbr_note("CI", "MC"))
    return "supp_table_S7_mechanism", title, headers, rows, footnote


def s08_oyaert(T):
    oy = T["oyaert"] or []
    oy_other = T["oyaert_other"] or []
    headers = ["Set", "n", "Within MAB \u00b124.17%, % (95% CI)", "BA mean % difference (95% CI)",
               "95% LoA, %", "PB slope (95% CI)", "R\u00b2 (95% CI)", "MAE, mOsm/kg (95% CI)"]

    def line(label, r):
        return [label, n_of(r), fmt_row_ci(r, "within_mab_pct", 1), fmt_row_ci(r, "ba_mean_pct_diff", 1),
                fmt_range(r["ba_loa_lower"], r["ba_loa_upper"], 1), fmt_row_ci(r, "pb_slope", 2),
                fmt_row_ci(r, "r2", 3), fmt_row_ci(r, "mae", 1)]

    # The common-set row is left out (2026-12-26) only while it repeats the
    # all-eligible-samples row exactly.
    oy_all = by(oy, set="S_all (own complete-input rows)")
    oy_cc = by(oy, set="S_cc (common set)")
    if oy and (len(oy) != 2 or not oy_all or not oy_cc
               or any(oy_all[k] != oy_cc.get(k) for k in oy_all if k != "set")):
        raise SystemExit("Supplementary Table S8: the Oyaert 2019 results on all eligible samples and on "
                         "the common set differ, so the common-set row is needed again.")
    rows = [line(humanize_set(oy_all["set"]), oy_all)] if oy_all else []
    for r in oy_other:
        rows.append(line("Other reading, not used: SG as 1.0xx, intercept \u221215.061 (all eligible samples)", r))
    scale = T["oyaert_scale_check"] or []
    scale_lines = ", ".join(
        f"{r['reading']}: mean prediction {fmt(r['mean_prediction'],1)} vs mean reference {fmt(r['mean_reference'],1)} mOsm/kg (n={fmt_int(r['n'])})"
        for r in scale)
    title = "Supplementary Table S8. Oyaert 2019 formula performance and scale check"
    footnote = (
        "Equation (Oyaert, Speeckaert, Delanghe, Clin Chem Lab Med 2019;57:1169-76): predicted "
        "osmolality (mOsm/kg) = 12.977 \u00d7 conductivity + 7468.5 \u00d7 (1 / creatinine reflectance "
        "%) + 14.954 \u00d7 SG (\u00d71000 scale) \u2212 15061. The scale was fixed before the results were seen. "
        "The last row shows the other reading of the published equation (SG written as 1.0xx with intercept \u221215.061) for "
        "reference only. It was not used. "
        "The scale check uses the primary set and shows the mean estimates for both readings: " + (scale_lines or "not available") + ". "
        + abbr_note("MAB", "BA", "LoA", "PB", "MAE", "CI", "SG")
    )
    return "supp_table_S8_oyaert_2019", title, headers, rows, footnote


def s09_integrity(T):
    integ = T["integrity_check"] or []
    headers = ["Check", "Model", "Metric", "Computed", "Reference", "Difference"]
    rows = [[humanize_check(r["check"]), r["model"], r["metric"], fmt(r["computed"], 4), fmt(r["reference"], 4),
             fmt(r["diff"], 6)] for r in integ]
    title = "Supplementary Table S9. Model integrity checks"
    footnote = ("The development test set check reproduces the stored 2021 predictions exactly. The "
                "legacy 206-sample check reproduces the first submission's predictions within "
                "0.5 mOsm/kg (integer rounding tolerance).")
    return "supp_table_S9_integrity_checks", title, headers, rows, footnote


def dev_patient_type_note(T):
    """Patient-type counts of the development test set, read from the scored predictions csv."""
    rows = [r for r in (T["dev_predictions"] or []) if r["model"] == "MC"]
    n = len(rows)
    single = {"normal": "normal", "glukoz": "glucose", "protein": "protein", "RBC": "red blood cells"}
    counts = {}
    for r in rows:
        v = (r.get("patient_type") or "").strip()
        k = "unclassified" if v in ("", "NA") else single.get(v, "combined or other")
        counts[k] = counts.get(k, 0) + 1
    order = ["normal", "glucose", "protein", "red blood cells", "combined or other", "unclassified"]
    parts = [f"{k} {counts[k]}" for k in order if k in counts]
    return n, counts.get("normal", 0), ", ".join(parts)


def s10_dev_vs_external(T):
    dev, dev_vs = T["dev_performance"], T["dev_vs_mc"]
    ext, ext_vs = T["performance_primary"], T["vs_mc"]
    headers = ["Model", "Set", "Within MAB ±24.17%, % (95% CI)",
               "Difference vs MC in within MAB, pp (95% CI)",
               "BA mean % difference (95% LoA)", "PB slope (95% CI)",
               "Calibration slope", "R²", "MAE, mOsm/kg"]

    def line(label, r, d):
        return [
            label,
            fmt_row_ci(r, "within_mab_pct", 1),
            fmt_row_ci(d, "diff_within_mab_pct", 1) if d else "",
            fmt_est_ci(r["ba_mean_pct_diff"], r["ba_loa_lower"], r["ba_loa_upper"], 1),
            fmt_row_ci(r, "pb_slope", 2),
            fmt(r["cal_slope"], 2), fmt(r["r2"], 3), fmt(r["mae"], 1),
        ]

    rows = []
    for m in MODEL_ROWS_ABCD_MC:
        rd, re_ = by(dev, model=m), by(ext, model=m)
        if not rd or not re_:
            continue
        dd = by(dev_vs, model=m) if m != "MC" else None
        de = by(ext_vs, model=m) if m != "MC" else None
        l1 = line(model_label(m), rd, dd)
        l2 = line("", re_, de)
        rows.append([l1[0], f"Development test set (n = {fmt_int(rd['n'])})"] + l1[1:])
        rows.append([l2[0], f"External set (n = {fmt_int(re_['n'])})"] + l2[1:])
    n_dev, n_norm, pt_text = dev_patient_type_note(T)
    title = "Supplementary Table S10. Development test set versus external set"
    footnote = (
        "The development test set is the internal test set of the development study (Topcu 2022). "
        "Its samples were selected to cover a wide range of osmolality, conductivity, glucose, SG, protein and pH, "
        "and the train and test split was stratified by reference osmolality (Topcu 2022). "
        f"Patient type recorded in the development data (n = {n_dev}): {pt_text}. "
        "The external set is the primary set of this study (all eligible samples, the same for every model). "
        "MC on the development set is 34.294 × measured conductivity. "
        "MC on the external set is the analyzer-reported osmolality. "
        "Difference vs MC is model minus MC on the same samples of that set. "
        "The external difference is the one reported in Table 2. "
        "Bootstrap confidence intervals use 2000 resamples (percentile). "
        "The Passing-Bablok confidence interval is analytical. "
        + abbr_note("MAB", "BA", "LoA", "PB", "MAE", "CI", "MC", "SG", "pp")
    )
    return "supp_table_S10_dev_vs_external", title, headers, rows, footnote


def check_common_equals_primary(T):
    """Old Supplementary Table S3 (all metrics on the common set) was dropped on
    2026-12-17 because it equals Table 2. Stop if the two sets ever differ."""
    prim, common = T["performance_primary"], T["performance_common"]
    skip = {"set", "set_definition"}
    problems = []
    for m in MODEL_ROWS_ABCD_MC:
        rp, rc = by(prim, model=m), by(common, model=m)
        if (rp is None) != (rc is None):
            problems.append(f"{m}: present in only one file")
            continue
        if rp is None:
            continue
        for k in rp:
            if k in skip:
                continue
            vp, vc = rp[k], rc.get(k)
            a, b = num(vp), num(vc)
            same = (abs(a - b) <= 1e-9 * max(1.0, abs(a))) if (a is not None and b is not None) else (vp == vc)
            if not same:
                problems.append(f"{m}.{k}: primary {vp} vs common {vc}")
    if problems:
        raise SystemExit("performance_primary_set.csv and performance_sensitivity_other_set.csv differ, "
                         "so the dropped common-set table (old S3) would be needed again:\n  "
                         + "\n  ".join(problems[:20]))


# ---------------------------------------------------------------------------
# Legends
# ---------------------------------------------------------------------------
def build_legends(T, variant, out_dir):
    doc = new_manuscript_document()
    add_title(doc, f"Table and figure legends ({VARIANT_WORDS[variant]})")

    C = by(T["performance_primary"], model=PRIMARY_MODEL)
    other = other_variant(variant)

    def flow_n(substr):
        if not T["flow"]:
            return "NA"
        matches = [r for r in T["flow"] if substr in r["label"]]
        return matches[0]["n_remaining"] if matches else "NA"

    Sall_n = flow_n("S_all")
    Scc_n = flow_n("S_cc")

    entries = [
        ("Table 1", "Cohort characteristics.", f"All eligible samples (n = {Sall_n})."),
        ("Table 2", "Primary performance.", f"Every model, MC and the Oyaert 2019 formula on the same samples (n = {n_of(C)}), with the difference from MC (model minus MC, paired bootstrap 95% CI, 2000 resamples). Model C is the primary model."),
        ("Supplementary Table S1", "Category mapping.", "Strip result values changed or set to missing when mapped to training levels."),
        ("Supplementary Table S2", "Case-mix.", "Development training set versus external set, standardized differences."),
        ("Supplementary Table S3", "Clinical thresholds, all models.", f"Dilute (<300) and concentrated (>800 mOsm/kg) classification against the reference (n = {Scc_n})."),
        ("Supplementary Table S4", "Subgroups, all models.", "Age, sex, glucosuria, proteinuria, reference osmolality band. Fewer than 10 samples reported as counts only."),
        ("Supplementary Table S5", "Sensitivity analyses: stricter allowable-bias limits and strip pH category.", "Post hoc analyses added during manuscript revision. Within-limit percentage for Models A-D and MC at the primary, desirable and optimum limits (difference Model C minus MC for the limit rows) and by strip pH category.")
        if ROWS_DISTINCT else
        ("Supplementary Table S5", "Sensitivity analyses.", f"Stricter allowable-bias limits and strip pH category (post hoc), and in a separate table (S5a) one sample per patient and the headline result for the {VARIANT_WORDS[other]} analysis."),
        ("Supplementary Table S6", "Linear recalibration.", "10-fold cross-validation repeated 20 times."),
        ("Supplementary Table S7", "Mechanism regression.", "Error of MC and of Model C regressed on central-laboratory urea and glucose."),
        ("Supplementary Table S8", "Oyaert 2019 formula.", "Performance (with MAE), the other reading of the equation (not used) and a scale sanity check on the primary set, shown for reference only."),
        ("Supplementary Table S9", "Model integrity checks.", "Development test set and legacy 206-sample reproduction."),
        ("Supplementary Table S10", "Development test set versus external set.", "Performance of Models A-D and MC on the development test set (internal test set of the development study) next to the external set, with the difference from MC on each set."),
        ("Figure 1", "Participant flow diagram.", f"Flow from the raw file to all eligible samples (n = {Sall_n}) and the common set (n = {Scc_n}), with exclusion counts and reasons and, for the one-sample-per-patient analysis, the per-patient collapsing step.") if not ROWS_DISTINCT else
        ("Figure 1", "Participant flow diagram.", f"Flow from the raw file to all eligible samples (n = {Sall_n}), with exclusion counts and reasons."),
        ("Figure 2", "Passing-Bablok scatter plots.", "Each model and MC, PB line and its analytical 95% CI from the performance tables, identity line."),
        ("Figure 3", "Bland-Altman percent difference plots.", "Reference minus model, divided by the mean, times 100, against the mean. Panels A-D, MC, Oyaert 2019. Mean difference (solid), 95% limits of agreement (dashed, grey), \u00b124.17% MAB band (light shading)."),
        ("Figure 4", "Subgroup forest plot.", f"Within-MAB proportion with 95% CI, Model C and MC, all eligible samples (n = {Scc_n}). Reference line at the overall Model C value."),
        ("Supplementary Figure S1", "Calibration plots.", "Predicted versus reference osmolality, identity line, LOWESS curve with a 500-resample bootstrap percentile band. Panels A-D and MC."),
        *([] if ROWS_DISTINCT else [("Supplementary Figure S2", "Within-MAB by model, both analyses.", "Dot and 95% CI whiskers, the all-samples and one-sample-per-patient analyses side by side.")]),
    ]
    headers = ["Item", "Title", "Details (n and definitions from the data)"]
    entries = [(renumber_supp(a), b, renumber_supp(c)) for a, b, c in entries]
    entries.sort(key=lambda e: (1, int(e[0].rsplit("S", 1)[1])) if e[0].startswith("Supplementary Table S")
                 else ((0, 0) if e[0].startswith("Table") else (2, 0)))
    rows = [[a, b, c] for a, b, c in entries]
    add_three_line_table(doc, headers, rows)
    add_footnote(doc, CI_METHOD_NOTE + " " + PCT_DIFF_NOTE + " "
                 + abbr_note("MAB", "BA", "LoA", "PB", "MAE", "RMSE", "CI", "SG", "MC", "PPV", "NPV", "SD", "SMD"))
    doc.save(out_dir / "legends.docx")


# ---------------------------------------------------------------------------
# Driver
# ---------------------------------------------------------------------------
def main(variant):
    T = load_tables(variant)
    dirs = variant_dirs(variant)
    out_dir = dirs["manuscript_tables"]
    out_dir.mkdir(parents=True, exist_ok=True)

    check_common_equals_primary(T)
    specs = [table_01(T), table_02(T),
             s01_category_mapping(T), s02_casemix(T),
             s03_thresholds_all(T), s04_subgroups(T)]
    specs.append(s05_limits_ph(T))
    if not ROWS_DISTINCT:
        specs.append(s05_sensitivity(T, variant))
    specs.extend([s06_recalibration(T), s07_mechanism(T),
                  s08_oyaert(T), s09_integrity(T), s10_dev_vs_external(T)])

    combined_doc = new_manuscript_document()
    xlsx_specs = []
    first = True
    in_landscape = False
    # printed numbers and printed order (see SUPP_NEW_NUMBER)
    specs = [(renumber_supp(name), renumber_supp(title), headers,
              [[renumber_supp(c) if isinstance(c, str) else c for c in row] for row in rows],
              renumber_supp(footnote), name in LANDSCAPE_TABLES)
             for name, title, headers, rows, footnote in specs]
    specs.sort(key=lambda s: supp_order(s[0]))
    for name, title, headers, rows, footnote, land in specs:
        doc = build_table_doc(title, headers, rows, footnote, landscape=land)
        doc.save(out_dir / f"{name}.docx")
        if first:
            if land:
                set_landscape(combined_doc.sections[0], True)
                in_landscape = True
        elif land != in_landscape:
            start_section(combined_doc, land)
            in_landscape = land
        else:
            combined_doc.add_page_break()
        append_table_to_doc(combined_doc, title, headers, rows, footnote, new_page=False)
        first = False
        xlsx_specs.append((name.replace("supp_table_", "").replace("table_", ""), headers, rows))

    combined_doc.save(out_dir / "tables_all.docx")
    write_workbook(xlsx_specs, out_dir / "tables_all.xlsx")
    build_legends(T, variant, out_dir)

    print(f"[08_manuscript_tables] variant={variant}: {len(xlsx_specs)} tables written to {out_dir}")


if __name__ == "__main__":
    ap = argparse.ArgumentParser()
    ap.add_argument("--variant", choices=["all_samples"] if ROWS_DISTINCT else ["all_samples", "one_per_patient"], required=True)
    a = ap.parse_args()
    main(a.variant)
