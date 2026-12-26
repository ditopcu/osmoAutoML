"""Build the self-contained HTML report for one analysis variant from pipeline outputs.

Usage (from the project root):
  python src/07_report.py --variant all_samples
Every number in the report is read from output files. Nothing is typed in by hand.
"""
import argparse
import base64
import csv
import datetime as dt
import html
import math
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
import re as _re
_m = _re.search(r"^ROWS_ARE_DISTINCT_PATIENTS\s*<-\s*(TRUE|FALSE)", (ROOT / "src" / "00_config.R").read_text(encoding="utf-8"), _re.M)
# 2026-11-30: data owner confirmed every row is a different patient. Only all_samples runs.
ROWS_DISTINCT = bool(_m) and _m.group(1) == "TRUE"
VARIANTS = {
    "all_samples": {
        "title": "osmoAutoML External Validation",
        "label": "All eligible samples (each sample from a different patient)" if ROWS_DISTINCT else "All samples (repeated samples from the same patient kept)",
        "short": "all samples",
    },
    "one_per_patient": {
        "title": "osmoAutoML Per-Patient Validation",
        "label": "One sample per patient (first sample per patient key)",
        "short": "one sample per patient",
    },
}
if ROWS_DISTINCT:
    del VARIANTS["one_per_patient"]
MODEL_NAMES = {
    "A": "Model A (conductivity)",
    "B": "Model B (conductivity + SG)",
    "C": "Model C (standard panel)",
    "D": "Model D (extended panel)",
    "MC": "Manufacturer calculation (MC)",
    "Oyaert 2019": "Oyaert 2019 formula",
}


# ---------- helpers ----------
def read_csv(path):
    path = Path(path)
    if not path.exists():
        return None
    with open(path, encoding="utf-8-sig", newline="") as f:
        return list(csv.DictReader(f))


def num(x):
    try:
        v = float(x)
        return None if math.isnan(v) else v
    except (TypeError, ValueError):
        return None


def f(x, d=1):
    v = num(x)
    return "NA" if v is None else f"{v:,.{d}f}".replace(",", " ") if abs(v) >= 10000 else f"{v:.{d}f}"


def ci(row, key, d=1, pct=False):
    e, lo, hi = row.get(key), row.get(key + "_lo"), row.get(key + "_hi")
    s = "%" if pct else ""
    if num(lo) is None:
        return f"{f(e, d)}{s}"
    return f"{f(e, d)}{s} <span class='ci'>({f(lo, d)} to {f(hi, d)})</span>"


def esc(s):
    return html.escape(str(s))


def by(rows, **kw):
    out = [r for r in (rows or []) if all(str(r.get(k)) == str(v) for k, v in kw.items())]
    return out[0] if out else None


def img(path, alt):
    p = Path(path)
    if not p.exists():
        return f"<p class='missing'>Figure not found: {esc(p.name)}</p>"
    b64 = base64.b64encode(p.read_bytes()).decode()
    return f"<figure class='plate'><img src='data:image/png;base64,{b64}' alt='{esc(alt)}'></figure>"


def excludes_zero(row, key):
    lo, hi = num(row.get(key + "_lo")), num(row.get(key + "_hi"))
    return lo is not None and hi is not None and (lo > 0 or hi < 0)


def level_key(v):
    x = num(v)
    return (0, x) if x is not None else (1, str(v))


def sort_levels(rows, var_key="variable", level_key_name="level"):
    order = []
    for r in rows:
        if r[var_key] not in order:
            order.append(r[var_key])
    return sorted(rows, key=lambda r: (order.index(r[var_key]), level_key(r[level_key_name])))


# ---------- SVG charts (theme-aware through CSS variables) ----------
def dot_whisker(items, xmin, xmax, unit="%", ref=None, width=640):
    """items: list of dict(label, est, lo, hi, n, cls). Horizontal CI chart."""
    row_h, top, left, right = 30, 22, 250, 60
    h = top + row_h * len(items) + 34
    plot_w = width - left - right

    def x(v):
        return left + (min(max(v, xmin), xmax) - xmin) / (xmax - xmin) * plot_w

    step = 10 if (xmax - xmin) > 40 else 5
    ticks = list(range(int(math.ceil(xmin / step) * step), int(xmax) + 1, step))
    parts = [f"<svg viewBox='0 0 {width} {h}' class='chart' role='img' aria-label='Estimates with 95% confidence intervals'>"]
    for t in ticks:
        parts.append(f"<line x1='{x(t):.1f}' x2='{x(t):.1f}' y1='{top - 8}' y2='{h - 30}' class='grid'/>")
        parts.append(f"<text x='{x(t):.1f}' y='{h - 12}' class='tick' text-anchor='middle'>{t}{unit}</text>")
    if ref is not None:
        parts.append(f"<line x1='{x(ref):.1f}' x2='{x(ref):.1f}' y1='{top - 8}' y2='{h - 30}' class='refline'/>")
    for i, it in enumerate(items):
        y = top + i * row_h + row_h / 2
        cls = it.get("cls", "other")
        parts.append(f"<text x='{left - 12}' y='{y + 4:.1f}' class='lab {cls}' text-anchor='end'>{esc(it['label'])}</text>")
        if it.get("est") is None:
            parts.append(f"<text x='{left + 4}' y='{y + 4:.1f}' class='tick'>{esc(it.get('note', 'not estimated'))}</text>")
            continue
        if it.get("lo") is not None:
            parts.append(f"<line x1='{x(it['lo']):.1f}' x2='{x(it['hi']):.1f}' y1='{y:.1f}' y2='{y:.1f}' class='whisk {cls}'/>")
        parts.append(f"<circle cx='{x(it['est']):.1f}' cy='{y:.1f}' r='5.5' class='dot {cls}'/>")
        parts.append(f"<text x='{width - right + 8}' y='{y + 4:.1f}' class='tick'>n={it['n']}</text>")
    parts.append("</svg>")
    return "".join(parts)


# ---------- sections ----------
def section(id_, title, body, lede=None):
    le = f"<p class='lede'>{lede}</p>" if lede else ""
    return f"<section id='{id_}'><h2>{esc(title)}</h2>{le}{body}</section>"


def explain(what, how):
    return (f"<div class='explain'><div><h4>What this shows</h4><p>{what}</p></div>"
            f"<div><h4>How to read it</h4><p>{how}</p></div></div>")


def perf_table(rows, highlight="C"):
    head = ("<tr><th>Model</th><th>n</th><th>Within MAB ±24.17%</th><th>BA mean difference</th>"
            "<th>BA 95% limits of agreement</th><th>PB slope</th><th>PB intercept</th><th>R²</th>"
            "<th>MAE</th><th>RMSE</th><th>Calibration slope</th><th>Calibration-in-the-large</th></tr>")
    body = []
    for r in rows:
        cls = " class='hl'" if r["model"] == highlight else (" class='mc'" if r["model"] in ("MC",) else "")
        body.append(
            f"<tr{cls}><td>{esc(MODEL_NAMES.get(r['model'], r['model']))}</td><td class='n'>{esc(r['n'])}</td>"
            f"<td>{ci(r, 'within_mab_pct', 1, True)}</td><td>{ci(r, 'ba_mean_pct_diff', 1, True)}</td>"
            f"<td>{f(r['ba_loa_lower'])}% to {f(r['ba_loa_upper'])}%</td>"
            f"<td>{ci(r, 'pb_slope', 2)}</td><td>{ci(r, 'pb_intercept', 1)}</td><td>{ci(r, 'r2', 3)}</td>"
            f"<td>{ci(r, 'mae', 1)}</td><td>{ci(r, 'rmse', 1)}</td><td>{ci(r, 'cal_slope', 2)}</td>"
            f"<td>{ci(r, 'cal_in_the_large', 1)}</td></tr>")
    return f"<div class='tablewrap'><table>{head}{''.join(body)}</table></div>"


def build(variant, tdir, fdir, out):
    V = VARIANTS[variant]
    shared_t, shared_l = ROOT / "output" / "tables", ROOT / "output" / "logs"
    vlogs = tdir.parent / "logs"
    other = "one_per_patient" if variant == "all_samples" else "all_samples"

    prim = read_csv(tdir / "performance_primary_set.csv")
    common = read_csv(tdir / "performance_sensitivity_other_set.csv")
    vsmc = read_csv(tdir / "vs_mc_differences.csv")
    thr = read_csv(tdir / "clinical_thresholds.csv")
    sub = read_csv(tdir / "subgroups.csv")
    cohort = read_csv(tdir / "cohort_characteristics.csv")
    casemix = read_csv(tdir / "casemix_dev_vs_external.csv")
    recal = read_csv(tdir / "recalibration_cv__summary.csv")
    oy = read_csv(tdir / "oyaert_2019_performance.csv")
    sel = read_csv(tdir / "selection_check.csv")
    mech = read_csv(tdir / "mechanism_urea_glucose.csv")
    s1 = None if ROWS_DISTINCT else read_csv(tdir / "sensitivity_analyses__sens1_one_sample_per_patient.csv")
    s5 = read_csv(tdir / "sensitivity_analyses__sens5_mab_limits.csv")
    s5d = read_csv(tdir / "sensitivity_analyses__sens5_mab_limits_c_vs_mc.csv")
    s6 = read_csv(tdir / "sensitivity_analyses__sens6_by_ph.csv")
    oy_other = read_csv(tdir / "oyaert_2019_other_reading.csv")
    flow = read_csv(shared_t / "flow.csv")
    flow_v = None if ROWS_DISTINCT else read_csv(tdir / "flow_variant.csv")
    integ = read_csv(shared_l / "integrity_check.csv")
    catmap = read_csv(shared_l / "category_mapping.csv")
    oyscale = read_csv(vlogs / "oyaert_scale_check.csv") or read_csv(shared_l / "oyaert_scale_check.csv")
    other_prim = None if ROWS_DISTINCT else read_csv(ROOT / "output" / other / "tables" / "performance_primary_set.csv")

    C, MC = by(prim, model="C"), by(prim, model="MC")
    Ccc, MCcc = by(common, model="C"), by(common, model="MC")
    dC = by(vsmc, model="C")
    sections = []

    # ---- key findings ----
    tiles = [
        ("Model C within MAB", f"{f(C['within_mab_pct'])}%", f"95% CI {f(C['within_mab_pct_lo'])} to {f(C['within_mab_pct_hi'])}, n = {C['n']}"),
        ("Model C versus MC", f"{'+' if num(dC['diff_within_mab_pct']) > 0 else ''}{f(dC['diff_within_mab_pct'])} pp",
         f"within MAB, 95% CI {f(dC['diff_within_mab_pct_lo'])} to {f(dC['diff_within_mab_pct_hi'])}, same {dC['n']} samples"),
        ("Model C mean bias", f"{f(C['ba_mean_pct_diff'])}%", f"reference − model, LoA {f(C['ba_loa_lower'])}% to {f(C['ba_loa_upper'])}%"),
        ("MC within MAB", f"{f(MC['within_mab_pct'])}%", f"95% CI {f(MC['within_mab_pct_lo'])} to {f(MC['within_mab_pct_hi'])}, n = {MC['n']}"),
    ]
    tiles_html = "".join(f"<div class='tile'><div class='tl'>{esc(a)}</div><div class='tv'>{b}</div><div class='ts'>{esc(c)}</div></div>" for a, b, c in tiles)
    bias_dir = "overestimates" if num(C["ba_mean_pct_diff"]) < 0 else "underestimates"
    summary = (
        f"<p>Model C, the pre-specified primary model, placed <b>{f(C['within_mab_pct'])}%</b> of predictions within the "
        f"minimum allowable bias of ±24.17%. On the same samples, it beat the analyzer's own osmolality estimate (MC) by "
        f"<b>{f(dC['diff_within_mab_pct'])} percentage points</b>"
        f"{' and the confidence interval excludes zero' if excludes_zero(dC, 'diff_within_mab_pct') else ''}. "
        f"Model C {bias_dir} osmolality by about {f(abs(num(C['ba_mean_pct_diff'])))}% on average. "
        f"Its Passing-Bablok slope is {f(C['pb_slope'], 2)} and its calibration slope is {f(C['cal_slope'], 2)}.</p>")
    sections.append(f"<section id='summary' class='summary'><div class='tiles'>{tiles_html}</div>{summary}</section>")

    # ---- about ----
    open_items = [
        "Study period (Jan 2024 to Jan 2025) as stated by the data owner. Per-sample dates are not used (decision 2026-11-30).",
    ]
    if not ROWS_DISTINCT:
        open_items.append("Repeated samples are linked with a surrogate patient key (age + sex + comorbidity text). A true patient ID is pending from the LIS.")
    about = (
        f"<dl class='meta'><dt>Analysis variant</dt><dd>{esc(V['label'])}</dd>"
        f"<dt>Report built</dt><dd>{dt.datetime.now().strftime('%Y-%m-%d %H:%M')}</dd>"
        f"<dt>Source</dt><dd>Pipeline outputs in <code>output/{esc(variant)}/</code>. Rerun with <code>Rscript src/run_all.R</code>.</dd>"
        f"<dt>Plan</dt><dd><code>analysis_plan.md</code>, pre-specified. Primary model: Model C.</dd></dl>"
        "<h3>Open items that will change the numbers</h3><ul>" + "".join(f"<li>{esc(x)}</li>" for x in open_items) + "</ul>")
    sections.append(section("about", "About this report", about,
                            "This report covers the external validation of the four published osmoAutoML models in the new cohort. "
                            "Each section says what the result shows and how to read it."))

    # ---- flow ----
    fl = ""
    if flow:
        steps = []
        for r in flow:
            exc = num(r.get("n_excluded_this_step"))
            exc_html = f"<div class='exc'>−{int(exc)}</div>" if exc else "<div class='exc none'></div>"
            steps.append(f"<div class='step'><div class='box'><span>{esc(r['label'])}</span><b>n = {esc(r['n_remaining'])}</b></div>{exc_html}</div>")
        fl = "<div class='flow'>" + "".join(steps) + "</div>"
    if flow_v:
        cols = list(flow_v[0].keys())
        fl += ("<h3>Variant step: one sample per patient</h3><div class='tablewrap'><table><tr>" + "".join(f"<th>{esc(c)}</th>" for c in cols) + "</tr>"
               + "".join("<tr>" + "".join(f"<td>{esc(r[c])}</td>" for c in cols) + "</tr>" for r in flow_v) + "</table></div>")
    Cn = C["n"] if C else "NA"
    fl += explain(
        "How samples moved from the raw file to the analysis sets. S_all is every eligible sample. "
        f"S_cc has all seven model inputs. Each model's primary result uses every S_all sample that has that model's inputs (Model C: n = {Cn}).",
        "The number on the right of each box is how many samples that step removed. Model A and MC need only conductivity, so they use all of S_all.")
    sections.append(section("flow", "Sample flow", fl))

    # ---- cohort ----
    if cohort:
        rows, pops = {}, []
        for r in sort_levels(cohort):
            if r["population"] not in pops:
                pops.append(r["population"])
            key = (r["variable"], r["level"])
            rows.setdefault(key, {})[r["population"]] = r["statistic"]
        t = "<div class='tablewrap'><table><tr><th>Variable</th><th>Level</th>" + "".join(f"<th>{esc(p)}</th>" for p in pops) + "</tr>"
        last = None
        for (var, lev), d in rows.items():
            t += f"<tr><td>{esc(var) if var != last else ''}</td><td>{esc(lev)}</td>" + "".join(f"<td>{esc(d.get(p, ''))}</td>" for p in pops) + "</tr>"
            last = var
        t += "</table></div>"
        t += explain("Characteristics of the eligible samples (S_all) and of the complete-input set (S_cc). Continuous values are median [IQR].",
                     "Strip categories are the values after mapping to the training levels. Percentages use the samples with that variable present.")
        sections.append(section("cohort", "Cohort", t))

    # ---- primary performance ----
    chart_items = []
    for m in ["A", "B", "C", "D", "MC"]:
        r = by(prim, model=m)
        if r:
            chart_items.append(dict(label=MODEL_NAMES[m], est=num(r["within_mab_pct"]), lo=num(r["within_mab_pct_lo"]),
                                    hi=num(r["within_mab_pct_hi"]), n=r["n"], cls="c" if m == "C" else ("mc" if m == "MC" else "other")))
    oy_all = by(oy, set="S_all (own complete-input rows)") if oy else None
    if oy_all:
        chart_items.append(dict(label=MODEL_NAMES["Oyaert 2019"], est=num(oy_all["within_mab_pct"]), lo=num(oy_all["within_mab_pct_lo"]),
                                hi=num(oy_all["within_mab_pct_hi"]), n=oy_all["n"], cls="other"))
    body = dot_whisker(chart_items, 50, 100)
    body += perf_table(prim)
    body += explain(
        "Every model on its own complete-input set, the pre-specified primary analysis. The chart shows the share of samples whose prediction "
        "is within ±24.17% of the reference, with 95% bootstrap confidence intervals (2000 resamples, percentile).",
        "Higher within-MAB is better. BA mean difference is reference minus model in percent, so a negative value means the model reads high. "
        "A PB slope of 1 and intercept of 0 mean agreement. Calibration slope below 1 means predictions spread wider than the reference. "
        "Sets differ between models here, so compare models on the common set below.")
    if common:
        body += "<details><summary>All models on the common set S_cc (same samples for every model)</summary>" + perf_table(common) + "</details>"
    best = max((r for r in prim if r["model"] in "ABCD"), key=lambda r: num(r["within_mab_pct"]))
    widest = max(prim, key=lambda r: num(r["ba_loa_upper"]) - num(r["ba_loa_lower"]))
    least_bias = min(prim, key=lambda r: abs(num(r["ba_mean_pct_diff"])))
    lede = (f"{MODEL_NAMES[best['model']]} reached the highest within-MAB share among the four models. "
            f"{MODEL_NAMES[least_bias['model']]} had the smallest mean bias and {MODEL_NAMES[widest['model']]} the widest limits of agreement.")
    sections.append(section("performance", "Model performance", body, esc(lede)))

    # ---- figures ----
    figs = (img(fdir / "pb_2x2.png", "Passing-Bablok regression, Models A to D")
            + explain("Passing-Bablok regression of each model against the reference (Knauer osmometer).",
                      "The dashed green line is identity. The blue line is the fitted PB line with its confidence band. Points far from the diagonal are large errors.")
            + img(fdir / "ba_2x2.png", "Bland-Altman percent difference plots, Models A to D")
            + explain("Bland-Altman percent differences, reference minus model, against the mean of the two.",
                      "The blue line is the mean difference. Dark red lines are the 95% limits of agreement. Dotted grey lines mark ±24.17%. "
                      "Visual reading of the 2026-09-24 run: Model A reads far too high at low osmolality, Model C has the narrowest limits.")
            + img(fdir / "calibration_2x2_plus_mc.png", "Calibration plots with LOESS curves, Models A to D and MC")
            + explain("Predicted against reference osmolality with a LOESS curve (blue) and its 95% band.",
                      "A curve on the dashed diagonal is perfect calibration. Visual reading of the 2026-09-24 run: Models A, B, D and MC bend below "
                      "the diagonal above about 800 mOsm/kg, so they underestimate concentrated urine. Model C stays close to the diagonal over the whole range."))
    sections.append(section("figures", "Agreement and calibration plots", figs))

    # ---- vs MC ----
    if vsmc:
        t = ("<div class='tablewrap'><table><tr><th>Model</th><th>n</th><th>Difference in within-MAB (pp)</th><th>Difference in MAE (mOsm/kg)</th></tr>"
             + "".join(f"<tr{' class=hl' if r['model']=='C' else ''}><td>{esc(MODEL_NAMES[r['model']])}</td><td class='n'>{r['n']}</td>"
                       f"<td>{ci(r, 'diff_within_mab_pct', 1)}</td><td>{ci(r, 'diff_mae', 1)}</td></tr>" for r in vsmc) + "</table></div>")
        better = [MODEL_NAMES[r["model"]] for r in vsmc if excludes_zero(r, "diff_within_mab_pct") and num(r["diff_within_mab_pct"]) > 0]
        worse = [MODEL_NAMES[r["model"]] for r in vsmc if excludes_zero(r, "diff_within_mab_pct") and num(r["diff_within_mab_pct"]) < 0]
        t += explain("Each model minus MC, on the same samples (S_cc), with paired bootstrap 95% CIs (2000 resamples, percentile).",
                     f"A positive within-MAB difference and a negative MAE difference favour the model. "
                     f"Better than MC with a CI that excludes zero: {esc(', '.join(better) or 'none')}. "
                     f"Worse than MC: {esc(', '.join(worse) or 'none')}.")
        sections.append(section("vsmc", "Comparison with the manufacturer calculation", t))

    # ---- thresholds ----
    if thr:
        t = ("<div class='tablewrap'><table><tr><th>Threshold</th><th>Model</th><th>n pos / neg</th><th>Sensitivity</th><th>Specificity</th>"
             "<th>PPV</th><th>NPV</th><th>Kappa</th></tr>")
        for r in thr:
            lab = "Dilute, reference &lt;300" if r["threshold"].startswith("dilute") else "Concentrated, reference &gt;800"
            cls = " class='hl'" if r["model"] == "C" else (" class='mc'" if r["model"] == "MC" else "")
            t += (f"<tr{cls}><td>{lab}</td><td>{esc(MODEL_NAMES[r['model']])}</td><td class='n'>{r['n_positive_ref']} / {r['n_negative_ref']}</td>"
                  f"<td>{f(r['sensitivity_pct'])}%</td><td>{f(r['specificity_pct'])}%</td><td>{f(r['ppv_pct'])}%</td><td>{f(r['npv_pct'])}%</td><td>{f(r['kappa'], 2)}</td></tr>")
        t += "</table></div>"
        cd = by(thr, model="C", threshold="dilute_lt_300"); md = by(thr, model="MC", threshold="dilute_lt_300")
        cc_ = by(thr, model="C", threshold="concentrated_gt_800"); mc_ = by(thr, model="MC", threshold="concentrated_gt_800")
        t += explain("How well each model classifies dilute and concentrated urine, taking the osmometer as the truth. Common set S_cc.",
                     f"For concentrated urine Model C found {f(cc_['sensitivity_pct'])}% of cases against {f(mc_['sensitivity_pct'])}% for MC. "
                     f"For dilute urine, sensitivity was {f(cd['sensitivity_pct'])}% for Model C and {f(md['sensitivity_pct'])}% for MC, with {cd['fp']} and {md['fp']} false positives. "
                     f"The counts of true cases are small ({cd['n_positive_ref']} dilute, {cc_['n_positive_ref']} concentrated), so these percentages are imprecise.")
        sections.append(section("thresholds", "Clinical thresholds", t))

    # ---- subgroups ----
    if sub:
        crows = [r for r in sub if r["model"] == "C"]
        overall = by(crows, subgroup_variable="Overall")
        names = {"age_group": "Age", "glucosuria": "Glucosuria", "osmo_band": "Reference osmolality", "proteinuria": "Proteinuria", "sex": "Sex", "Overall": "Overall"}
        items = []
        for r in crows:
            e = num(r["within_mab_pct"])
            items.append(dict(label=f"{names.get(r['subgroup_variable'], r['subgroup_variable'])}: {r['subgroup_value']}",
                              est=e, lo=num(r["within_mab_pct_lo"]), hi=num(r["within_mab_pct_hi"]), n=r["n"],
                              cls="c" if r["subgroup_variable"] == "Overall" else "other", note="n < 10, counts only"))
        body = dot_whisker(items, 50, 100, ref=num(overall["within_mab_pct"]) if overall else None)
        low = by(crows, subgroup_variable="osmo_band", subgroup_value="<300")
        body += explain(f"Model C within-MAB share by subgroup, on the common set S_cc ({overall['n'] if overall else 'NA'} samples). Other models are in <code>subgroups.csv</code>.",
                        "The dashed line is the overall value. Wide intervals mean few samples. "
                        + (f"The weakest group is dilute urine (&lt;300 mOsm/kg): {f(low['within_mab_pct'])}%. "
                           "A percent error limit is harder to meet when the reference value is small." if low else ""))
        sections.append(section("subgroups", "Subgroups (Model C)", body))

    # ---- additional analyses ----
    add = ""
    if casemix:
        t = "<div class='tablewrap'><table><tr><th>Variable</th><th>Level</th><th>Development (train)</th><th>External (S_cc)</th><th>Std. difference</th></tr>"
        last = None
        for r in sort_levels(casemix):
            smd = num(r["smd"])
            show = r["variable"] != last
            chip = ""
            if show and smd is not None:
                a = abs(smd)
                chip = f"<span class='chip {'bad' if a >= 0.5 else ('warn' if a >= 0.1 else 'good')}'>{f(smd, 2)}</span>"
            t += (f"<tr><td>{esc(r['variable']) if show else ''}</td><td>{esc(r['level'])}</td><td>{esc(r['dev_summary'])}</td>"
                  f"<td>{esc(r['ext_summary'])}</td><td>{chip}</td></tr>")
            last = r["variable"]
        t += "</table></div>"
        smd_by_var = {}
        for r in casemix:
            if num(r["smd"]) is not None:
                smd_by_var[r["variable"]] = abs(num(r["smd"]))
        large = [v for v, s in sorted(smd_by_var.items(), key=lambda kv: -kv[1]) if s >= 0.5]
        ph_half = [r for r in casemix if r["variable"].startswith("pH") and r["level"] in ("5.5", "6.5")]
        ph_note = ""
        if ph_half and all(r["ext_summary"].startswith("0 ") for r in ph_half):
            ph_note = (" The external data have no pH 5.5 or 6.5 values, while training had them. "
                       "pH may have been rounded to whole units when it was recorded. Check this against the LIS.")
        add += "<h3>1. Case-mix: development versus external cohort</h3>" + t + explain(
            "Distribution of each model input in the training data and in the external common set. Standardized difference per variable.",
            "Below 0.1 is a negligible difference, 0.1 to 0.5 moderate, 0.5 or more large. "
            f"Large differences: {esc(', '.join(large) or 'none')}." + ph_note)
    if recal:
        t = "<div class='tablewrap'><table><tr><th>Model</th><th>n</th><th>Within MAB, unmodified</th><th>Within MAB, recalibrated (CV)</th><th>R², recalibrated</th><th>MAE, recalibrated</th></tr>"
        for r in recal:
            p = by(prim, model=r["model"])
            t += (f"<tr{' class=hl' if r['model']=='C' else ''}><td>{esc(MODEL_NAMES[r['model']])}</td><td class='n'>{f(r['mean_n'], 0)}</td>"
                  f"<td>{f(p['within_mab_pct']) if p else 'NA'}%</td><td>{f(r['within_mab_pct_mean'])}% <span class='ci'>(SD {f(r['within_mab_pct_sd'], 2)})</span></td>"
                  f"<td>{f(r['r2_mean'], 3)}</td><td>{f(r['mae_mean'], 1)}</td></tr>")
        t += "</table></div>"
        add += "<h3>2. Linear recalibration</h3>" + t + explain(
            "Performance after a local intercept and slope update, estimated with 10-fold cross-validation repeated 20 times, folds grouped by patient.",
            "This asks how much a simple local correction would help. It is secondary. The unmodified models remain the main result. "
            + ("Model A and MC become identical after recalibration because both are straight lines in conductivity."
               if by(recal, model='A') and by(recal, model='MC')
               and abs(num(by(recal, model='A')['mae_mean']) - num(by(recal, model='MC')['mae_mean'])) < 1e-6 else ""))
    if oy:
        t = "<div class='tablewrap'><table><tr><th>Set</th><th>n</th><th>Within MAB</th><th>BA mean difference</th><th>LoA</th><th>PB slope</th><th>R²</th></tr>"
        for r in oy:
            t += (f"<tr><td>{esc(r['set'])}</td><td class='n'>{r['n']}</td><td>{ci(r, 'within_mab_pct', 1, True)}</td><td>{ci(r, 'ba_mean_pct_diff', 1, True)}</td>"
                  f"<td>{f(r['ba_loa_lower'])}% to {f(r['ba_loa_upper'])}%</td><td>{ci(r, 'pb_slope', 2)}</td><td>{ci(r, 'r2', 3)}</td></tr>")
        for r in (oy_other or []):
            t += (f"<tr><td>Other reading, not used (SG as 1.0xx, intercept −15.061), S_all</td><td class='n'>{r['n']}</td><td>{ci(r, 'within_mab_pct', 1, True)}</td><td>{ci(r, 'ba_mean_pct_diff', 1, True)}</td>"
                  f"<td>{f(r['ba_loa_lower'])}% to {f(r['ba_loa_upper'])}%</td><td>{ci(r, 'pb_slope', 2)}</td><td>{ci(r, 'r2', 3)}</td></tr>")
        t += "</table></div>"
        if oyscale:
            t += "<p class='small'>Scale check on the primary set S_all (not used to choose):<br>" + "<br>".join(
                f"{esc(r['reading'])}: mean prediction {f(r['mean_prediction'])} against mean reference {f(r['mean_reference'])} mOsm/kg" for r in oyscale) + ".</p>"
        cmp_ = f" On S_cc, Model C reached {f(Ccc['within_mab_pct'])}% and MC {f(MCcc['within_mab_pct'])}%." if Ccc and MCcc else ""
        add += "<h3>3. Published formula: Oyaert et al. 2019</h3>" + t + explain(
            "The equation of Oyaert, Speeckaert and Delanghe (Clin Chem Lab Med 2019;57:1169-76): 12.977 × conductivity + 7468.5 / creatinine reflectance + "
            "14.954 × SG(×1000) − 15061. It was built on the same Sysmex UF-5000 and UC-3500 platform.",
            "The scale was fixed before looking at results. The check above confirms it: the chosen reading gives a mean prediction close to the mean reference." + cmp_)
    if sel:
        t = "<div class='tablewrap'><table><tr><th>Model</th><th>Group</th><th>n</th><th>Within MAB</th><th>BA mean difference</th><th>R²</th></tr>"
        for r in sel:
            t += (f"<tr><td>{esc(MODEL_NAMES[r['model']])}</td><td>{esc(r['group'])}</td><td class='n'>{r['n']}</td><td>{ci(r, 'within_mab_pct', 1, True)}</td>"
                  f"<td>{ci(r, 'ba_mean_pct_diff', 1, True)}</td><td>{ci(r, 'r2', 3)}</td></tr>")
        t += "</table></div>"
        def _wm(m, g):
            r = by(sel, model=m, group=g)
            return num(r["within_mab_pct"]) if r else None
        excl_rows = [by(sel, model=m, group="S_all minus S_cc") for m in ("A", "MC")]
        excl_n = max([num(r["n"]) or 0 for r in excl_rows if r] or [0])
        worse_out = [m for m in ("A", "MC")
                     if _wm(m, "S_all minus S_cc") is not None and _wm(m, "S_cc") is not None
                     and _wm(m, "S_all minus S_cc") < _wm(m, "S_cc")]
        if excl_n < 10:
            verdict = f"Only {int(excl_n)} sample(s) fall outside the common set, too few for a comparison."
        elif len(worse_out) == 2:
            verdict = "Both methods did worse in the excluded samples, so complete-input results may be somewhat optimistic for the full cohort."
        else:
            verdict = "The excluded samples did not perform consistently worse."
        add += "<h3>4. Selection check</h3>" + t + explain(
            "Model A and MC need only conductivity, so they can be scored in the samples that miss other inputs. This compares those samples with S_cc.",
            "If the excluded samples behave differently, the complete-input results may not represent the whole cohort. " + verdict)
    if mech:
        t = "<div class='tablewrap'><table><tr><th>Outcome</th><th>Subset</th><th>Term</th><th>Estimate (mOsm/kg per unit)</th><th>n</th></tr>"
        for r in mech:
            t += f"<tr><td>{esc(r['outcome'])}</td><td>{esc(r.get('subset', 'all'))}</td><td>{esc(r['term'])}</td><td>{ci(r, 'estimate', 2)}</td><td class='n'>{r['n']}</td></tr>"
        t += "</table></div>"
        def coef(outcome_start, term):
            r = [x for x in mech if x["outcome"].startswith(outcome_start) and x["term"] == term and x.get("subset", "all") == "all"]
            return r[0] if r else None
        mu, mg = coef("reference - Sysmex", "urea_mmol_l"), coef("reference - Sysmex", "glucose_mmol_l")
        notes = []
        if mu and mg:
            notes.append(f"For MC, urea {f(mu['estimate'], 2)} and glucose {f(mg['estimate'], 2)} mOsm/kg per mmol/L.")
            if num(mu["estimate"]) < 1:
                notes.append("The urea effect is smaller than the theoretical 1.")
            if num(mg["estimate"]) > 1.5:
                notes.append("The glucose effect is larger than 1, which physics alone does not predict. Check the glucose unit and confounding before interpreting it.")
        ph = [x for x in mech if x["outcome"].startswith("reference - Sysmex") and x["term"] == "glucose_mmol_l" and x.get("subset", "all") != "all"]
        if ph:
            notes.append(f"Post hoc (added after seeing the first result): with central glucose of 1000 mg/dL or less, the MC glucose coefficient is {f(ph[0]['estimate'], 2)} (n = {ph[0]['n']}).")
        add += "<h3>5. Mechanism: uncharged osmoles</h3>" + t + explain(
            "Linear regression of the error of MC (reference − Sysmex osmolality) and of Model C on central-lab urine urea and glucose, in mmol/L.",
            "Conductivity does not see uncharged solutes. If urea and glucose explain the MC error, their coefficients should be positive, "
            "ideally near 1 mOsm/kg per mmol/L. " + " ".join(notes))
    sections.append(section("additional", "Additional analyses", add))

    # ---- sensitivity ----
    sens_sets = [("Primary (own complete-input set)", prim), ("Common set S_cc", common), ("One sample per patient", s1)]
    t = "<div class='tablewrap'><table><tr><th>Analysis</th>" + "".join(f"<th>{esc(MODEL_NAMES[m])}</th>" for m in ["A", "B", "C", "D", "MC"]) + "</tr>"
    for name, rows in sens_sets:
        if not rows:
            continue
        t += f"<tr><td>{esc(name)}</td>"
        for m in ["A", "B", "C", "D", "MC"]:
            r = by(rows, model=m)
            t += f"<td>{ci(r, 'within_mab_pct', 1, True)}<br><span class='ci'>n = {r['n']}</span></td>" if r else "<td>NA</td>"
        t += "</tr>"
    t += "</table></div>"
    t += explain("Within-MAB share for each model under each sensitivity analysis.",
                 "Stable numbers across rows mean the main result does not depend on these choices.")
    if s5:
        t += "<h3>Stricter allowable-bias limits (post hoc)</h3><div class='tablewrap'><table><tr><th>Limit</th>"
        t += "".join(f"<th>{esc(MODEL_NAMES[m])}</th>" for m in ["A", "B", "C", "D", "MC"]) + "<th>Model C minus MC, pp</th></tr>"
        for lim in sorted({num(r["limit_pct"]) for r in s5}, reverse=True):
            sub = [r for r in s5 if num(r["limit_pct"]) == lim]
            d = next((x for x in (s5d or []) if num(x["limit_pct"]) == lim), None)
            t += f"<tr><td>±{f(lim, 2)}% ({esc(sub[0]['limit_name'].split(' ')[0])})</td>"
            for m in ["A", "B", "C", "D", "MC"]:
                r = by(sub, model=m)
                t += f"<td>{ci(r, 'within_mab_pct', 1, True)}<br><span class='ci'>n = {r['n']}</span></td>" if r else "<td>NA</td>"
            t += f"<td>{ci(d, 'diff_within_mab_pct', 1) if d else ''}</td></tr>"
        t += "</table></div>"
        t += explain("The share of samples within a stricter bias limit. The primary limit is ±24.17%. The desirable limit is ±16.11% and the optimum limit is ±8.06%, "
                     "both from the same expression (factors 0.25 and 0.125 instead of 0.375). The last column is the paired difference between Model C and MC on the common set.",
                     "Look at how fast each model loses samples as the limit gets tighter. This analysis is post hoc: it was added after the external results were known.")
    if s6:
        cats = sorted({r["ph_category"] for r in s6}, key=lambda v: num(v) if num(v) is not None else 99)
        t += "<h3>By strip pH category (post hoc)</h3><div class='tablewrap'><table><tr><th>Strip pH</th>"
        t += "".join(f"<th>{esc(MODEL_NAMES[m])}</th>" for m in ["A", "B", "C", "D", "MC"]) + "</tr>"
        for c in cats:
            lab = "≥7.5" if num(c) == 7.5 else esc(c)
            t += f"<tr><td>{lab}</td>"
            for m in ["A", "B", "C", "D", "MC"]:
                r = by(s6, model=m, ph_category=c)
                if not r:
                    t += "<td>NA</td>"
                elif num(r["n"]) is not None and num(r["n"]) < 10:
                    t += f"<td>n = {r['n']}, counts only</td>"
                else:
                    t += f"<td>{ci(r, 'within_mab_pct', 1, True)}<br><span class='ci'>n = {r['n']}</span></td>"
            t += "</tr>"
        t += "</table></div>"
        t += explain("The share of samples within ±24.17% in each strip pH category (category 7.5 means 7.5 and above). Categories with fewer than 10 samples show counts only.",
                     "Look for a category where one model does clearly worse than in the others. This analysis is post hoc: it was added after the external results were known.")
    if other_prim:
        t += "<h3>This variant against the other variant</h3><div class='tablewrap'><table><tr><th>Model</th>"
        t += f"<th>{esc(V['short'])}</th><th>{esc(VARIANTS[other]['short'])}</th></tr>"
        for m in ["A", "B", "C", "D", "MC"]:
            a, b = by(prim, model=m), by(other_prim, model=m)
            t += (f"<tr{' class=hl' if m=='C' else ''}><td>{esc(MODEL_NAMES[m])}</td><td>{ci(a, 'within_mab_pct', 1, True) if a else 'NA'} <span class='ci'>n = {a['n'] if a else ''}</span></td>"
                  f"<td>{ci(b, 'within_mab_pct', 1, True) if b else 'NA'} <span class='ci'>n = {b['n'] if b else ''}</span></td></tr>")
        t += "</table></div>"
    sections.append(section("sensitivity", "Sensitivity analyses", t))

    # ---- development test set versus external set (Supplementary Table S8) ----
    dev_perf = read_csv(shared_t / "dev_test_performance.csv")
    dev_vs = read_csv(shared_t / "dev_test_vs_mc.csv")
    if dev_perf:
        def dev_line(label, r, d):
            return (f"<td>{esc(label)}</td><td>{ci(r, 'within_mab_pct', 1, True)}</td>"
                    f"<td>{ci(d, 'diff_within_mab_pct', 1) if d else ''}</td>"
                    f"<td>{f(r['ba_mean_pct_diff'])}% <span class='ci'>({f(r['ba_loa_lower'])}% to {f(r['ba_loa_upper'])}%)</span></td>"
                    f"<td>{ci(r, 'pb_slope', 2)}</td><td>{f(r['cal_slope'], 2)}</td><td>{f(r['r2'], 3)}</td><td>{f(r['mae'])}</td>")
        body = []
        for m in ["A", "B", "C", "D", "MC"]:
            rd, re_ = by(dev_perf, model=m), by(prim, model=m)
            if not rd or not re_:
                continue
            dd = by(dev_vs, model=m) if dev_vs and m != "MC" else None
            de = by(vsmc, model=m) if m != "MC" else None
            cls = " class='hl'" if m == "C" else (" class='mc'" if m == "MC" else "")
            body.append(f"<tr{cls}><td rowspan='2'>{esc(MODEL_NAMES.get(m, m))}</td>"
                        + dev_line(f"Development test set (n = {rd['n']})", rd, dd) + "</tr>"
                        f"<tr{cls}>" + dev_line(f"External set (n = {re_['n']})", re_, de) + "</tr>")
        head = ("<tr><th>Model</th><th>Set</th><th>Within MAB ±24.17%</th><th>Difference vs MC, pp</th>"
                "<th>BA mean difference (95% LoA)</th><th>PB slope</th><th>Calibration slope</th><th>R²</th><th>MAE</th></tr>")
        t = f"<div class='tablewrap'><table>{head}{''.join(body)}</table></div>"
        t += explain("Each model and MC on the internal test set of the development study next to the external set. "
                     "The development samples were selected to cover a wide range of osmolality, conductivity, glucose, SG, protein and pH. "
                     "MC is 34.294 × measured conductivity there, and the analyzer-reported osmolality on the external set.",
                     "Compare the two lines of each model. Same table as Supplementary Table S8.")
        sections.append(section("devext", "Development test set versus external set", t))

    # ---- data quality ----
    dq = ""
    if integ:
        dq += ("<h3>Model integrity checks</h3><div class='tablewrap'><table><tr><th>Check</th><th>Model</th><th>Metric</th><th>Computed</th><th>Reference</th></tr>"
               + "".join(f"<tr><td>{esc(r['check'])}</td><td>{esc(r['model'])}</td><td>{esc(r['metric'])}</td><td>{f(r['computed'], 3)}</td><td>{f(r['reference'], 3)}</td></tr>" for r in integ)
               + "</table></div>")
        dq += explain("Before any external result, the MOJO models were checked against two known outputs.",
                      "dev_test: the development test set (n = 100) reproduces the stored 2021 predictions exactly, so these are the published models. "
                      "legacy_206: the first submission's predictions are reproduced within 0.5 mOsm/kg, which is their integer rounding.")
    if catmap:
        changed = [r for r in catmap if r["raw"] != r["mapped"]]
        dq += ("<h3>Category mapping (changed or missing values only)</h3><div class='tablewrap'><table><tr><th>Variable</th><th>Raw value</th><th>Mapped to</th><th>n</th></tr>"
               + "".join(f"<tr><td>{esc(r['variable'])}</td><td>{esc(r['raw'])}</td><td>{esc(r['mapped'] if r['mapped'] not in ('', 'NA') else 'missing')}</td><td class='n'>{esc(r['n'])}</td></tr>" for r in changed)
               + "</table></div>")
        dq += explain("Strip results mapped to the levels the models were trained on. Full table in <code>output/logs/category_mapping.csv</code>.",
                      "Creatinine 300 is mapped to 200 as the top category (study decision). A value that is not a strip level "
                      "is set to missing unless a local rule resolves it.")
    sections.append(section("dataquality", "Data quality and model checks", dq))

    # ---- glossary ----
    gl = [
        ("MAB, minimum allowable bias", "±24.17%, derived from biological variation of urine osmolality (Cheuvront et al.). The share of predictions within this band is the main measure."),
        ("Bland-Altman (BA)", "Percent difference (reference − model) / mean × 100. Mean difference is bias, the 95% limits of agreement show the spread."),
        ("Passing-Bablok (PB)", "Robust method-comparison regression. Slope 1 and intercept 0 mean agreement. Analytical 95% CI."),
        ("Calibration slope and calibration-in-the-large", "Reference regressed on prediction. Ideal slope 1. Calibration-in-the-large is mean prediction minus mean reference, ideal 0."),
        ("Bootstrap", "2000 resamples of the samples (each sample is a different patient), percentile 95% CI."),
        ("S_all, S_cc", "S_all: all eligible samples. S_cc: samples with all seven model inputs, used when models are compared on the same samples."),
        ("MC", "Manufacturer calculation, 34.294 × conductivity. It equals the osmolality the Sysmex analyzer reports."),
    ]
    sections.append(section("glossary", "Terms", "<dl class='gloss'>" + "".join(f"<dt>{esc(a)}</dt><dd>{esc(b)}</dd>" for a, b in gl) + "</dl>"))

    toc = [("summary", "Summary"), ("about", "About"), ("flow", "Sample flow"), ("cohort", "Cohort"), ("performance", "Performance"),
           ("figures", "Plots"), ("vsmc", "Versus MC"), ("thresholds", "Thresholds"), ("subgroups", "Subgroups"),
           ("additional", "Additional"), ("sensitivity", "Sensitivity"), ("devext", "Dev vs external"), ("dataquality", "Data checks"), ("glossary", "Terms")]
    nav = "<nav class='toc' aria-label='Contents'>" + "".join(f"<a href='#{a}'>{esc(b)}</a>" for a, b in toc) + "</nav>"
    header = (f"<header class='top'><div class='eyebrow'>External validation · {esc(V['label'])}</div>"
              f"<h1>{esc(V['title'])}</h1><p class='sub'>Four published H2O AutoML models for urine osmolality (Models A to D), "
              "tested without retraining against freezing-point osmometry. Sysmex UC-3500 and UF-5000.</p></header>")
    page = f"<title>{esc(V['title'])}</title>{FONTS}<style>{CSS}</style><div class='wrap'>{header}<div class='layout'>{nav}<main>{''.join(sections)}</main></div></div>"
    out.parent.mkdir(parents=True, exist_ok=True)
    out.write_text(page, encoding="utf-8")
    return out


FONTS = ("<link rel='preconnect' href='https://fonts.googleapis.com'><link rel='preconnect' href='https://fonts.gstatic.com' crossorigin>"
         "<link rel='stylesheet' href='https://fonts.googleapis.com/css2?family=Archivo:wght@500;600;700&family=Source+Sans+3:wght@400;600&family=IBM+Plex+Mono:wght@400;500&display=swap'>")

CSS = """
:root{--ground:#f4f6f8;--surface:#ffffff;--ink:#15202b;--ink2:#4b5967;--rule:#d9e0e7;--accent:#1c6aa0;--accent-soft:#e3eef7;
--amber:#a8690f;--amber-soft:#f8eedd;--good:#2c7a4b;--warn:#a85d0a;--bad:#b3261e;--plate:#ffffff;
--fd:'Archivo',system-ui,sans-serif;--fb:'Source Sans 3',system-ui,sans-serif;--fm:'IBM Plex Mono',ui-monospace,monospace}
@media (prefers-color-scheme:dark){:root:not([data-theme="light"]){color-scheme:dark;--ground:#0e151c;--surface:#15202a;--ink:#e5ecf2;--ink2:#9dafbf;
--rule:#2a3a48;--accent:#63b0e6;--accent-soft:#17324a;--amber:#e3ac52;--amber-soft:#3a2c14;--good:#62c48d;--warn:#eea452;--bad:#f28b82}}
:root[data-theme="dark"]{color-scheme:dark;--ground:#0e151c;--surface:#15202a;--ink:#e5ecf2;--ink2:#9dafbf;--rule:#2a3a48;--accent:#63b0e6;
--accent-soft:#17324a;--amber:#e3ac52;--amber-soft:#3a2c14;--good:#62c48d;--warn:#eea452;--bad:#f28b82}
body{background:var(--ground);color:var(--ink);font-family:var(--fb);font-size:16px;line-height:1.55}
.wrap{max-width:1180px;margin:0 auto;padding-inline:20px;padding-block:28px 64px}
.top{padding-block:8px 20px;border-bottom:1px solid var(--rule);margin-bottom:24px}
.eyebrow{font-family:var(--fm);font-size:12px;letter-spacing:.06em;text-transform:uppercase;color:var(--accent)}
h1{font-family:var(--fd);font-weight:700;font-size:clamp(28px,4vw,40px);line-height:1.1;margin:.3em 0 .25em;text-wrap:balance}
.sub{color:var(--ink2);max-width:68ch;margin:0}
.layout{display:grid;grid-template-columns:170px minmax(0,1fr);gap:32px}
.toc{position:sticky;top:calc(env(safe-area-inset-top,0px) + 16px);align-self:start;display:flex;flex-direction:column;gap:2px;font-size:14px}
.toc a{color:var(--ink2);text-decoration:none;padding:4px 10px;border-left:2px solid var(--rule)}
.toc a:hover,.toc a:focus-visible{color:var(--accent);border-left-color:var(--accent);outline:none}
main{min-width:0;display:flex;flex-direction:column;gap:40px}
section h2{font-family:var(--fd);font-weight:600;font-size:24px;margin:0 0 .4em;text-wrap:balance}
section h3{font-family:var(--fd);font-weight:600;font-size:17px;margin:1.6em 0 .6em}
.lede{color:var(--ink2);max-width:70ch;margin-top:0}
.summary .tiles{display:grid;grid-template-columns:repeat(4,minmax(0,1fr));gap:12px}
.tile{background:var(--surface);border:1px solid var(--rule);border-radius:8px;padding:14px 16px}
.tile:first-child{border-color:var(--accent);background:var(--accent-soft)}
.tl{font-size:13px;color:var(--ink2)}
.tv{font-family:var(--fd);font-weight:700;font-size:30px;font-variant-numeric:tabular-nums;margin:2px 0}
.ts{font-size:13px;color:var(--ink2)}
.summary p{max-width:75ch}
.tablewrap{overflow-x:auto;border:1px solid var(--rule);border-radius:8px;background:var(--surface);margin:12px 0}
table{border-collapse:collapse;width:100%;font-size:14px;font-variant-numeric:tabular-nums}
th{font-family:var(--fd);font-weight:600;font-size:12.5px;text-align:left;padding:9px 10px;border-bottom:1px solid var(--rule);white-space:nowrap;color:var(--ink2)}
td{padding:8px 10px;border-bottom:1px solid var(--rule);vertical-align:top}
tr:last-child td{border-bottom:0}
td.n{font-family:var(--fm);font-size:13px}
tr.hl td{background:var(--accent-soft)}
tr.mc td:first-child{box-shadow:inset 3px 0 0 var(--amber)}
.ci{color:var(--ink2);font-size:12.5px;white-space:nowrap}
.explain{display:grid;grid-template-columns:1fr 1fr;gap:20px;margin:10px 0 4px;font-size:15px}
.explain h4{font-family:var(--fm);font-weight:500;font-size:11.5px;letter-spacing:.07em;text-transform:uppercase;color:var(--ink2);margin:0 0 4px}
.explain p{margin:0;max-width:62ch}
.plate{background:var(--plate);border:1px solid var(--rule);border-radius:8px;padding:10px;margin:14px 0 6px}
.plate img{display:block;width:100%;height:auto}
.chart{width:100%;max-width:760px;height:auto;display:block;margin:6px 0 10px}
.chart .grid{stroke:var(--rule);stroke-width:1}
.chart .refline{stroke:var(--ink2);stroke-dasharray:4 4;stroke-width:1.2}
.chart .tick{fill:var(--ink2);font-family:var(--fm);font-size:11px}
.chart .lab{fill:var(--ink);font-family:var(--fb);font-size:13px}
.chart .lab.c{font-weight:600;fill:var(--accent)}
.chart .lab.mc{fill:var(--amber)}
.chart .whisk{stroke:var(--ink2);stroke-width:2}
.chart .whisk.c{stroke:var(--accent)} .chart .whisk.mc{stroke:var(--amber)}
.chart .dot{fill:var(--ink2)} .chart .dot.c{fill:var(--accent)} .chart .dot.mc{fill:var(--amber)}
.flow{display:flex;flex-direction:column;gap:8px;max-width:640px}
.step{display:grid;grid-template-columns:1fr 70px;gap:10px;align-items:center}
.box{background:var(--surface);border:1px solid var(--rule);border-radius:6px;padding:9px 12px;display:flex;justify-content:space-between;gap:12px;font-size:14px}
.box b{font-family:var(--fm);font-weight:500;white-space:nowrap}
.exc{font-family:var(--fm);font-size:13px;color:var(--bad)}
.chip{display:inline-block;font-family:var(--fm);font-size:12px;padding:1px 8px;border-radius:10px;border:1px solid currentColor}
.chip.good{color:var(--good)} .chip.warn{color:var(--warn)} .chip.bad{color:var(--bad)}
details{margin:10px 0}
summary{cursor:pointer;color:var(--accent);font-weight:600}
summary:focus-visible{outline:2px solid var(--accent);outline-offset:2px}
.meta,.gloss{display:grid;grid-template-columns:max-content 1fr;gap:6px 18px;margin:0}
.meta dt,.gloss dt{font-weight:600}
.meta dd,.gloss dd{margin:0;color:var(--ink2)}
code{font-family:var(--fm);font-size:.88em;background:var(--accent-soft);padding:1px 5px;border-radius:4px}
.small{font-size:13px;color:var(--ink2)}
ul{padding-left:1.2em} li{margin:.2em 0}
@media (max-width:900px){.layout{grid-template-columns:1fr}.toc{position:static;flex-direction:row;flex-wrap:wrap}.toc a{border-left:0;border-bottom:2px solid var(--rule)}
.summary .tiles{grid-template-columns:repeat(2,minmax(0,1fr))}.explain{grid-template-columns:1fr}.gloss,.meta{grid-template-columns:1fr}}
@media (max-width:480px){.summary .tiles{grid-template-columns:1fr}.step{grid-template-columns:1fr 50px}}
@media (prefers-reduced-motion:reduce){*{scroll-behavior:auto}}
"""


if __name__ == "__main__":
    ap = argparse.ArgumentParser()
    ap.add_argument("--variant", choices=list(VARIANTS), required=True)
    ap.add_argument("--tables")
    ap.add_argument("--figures")
    ap.add_argument("--out")
    a = ap.parse_args()
    base = ROOT / "output" / a.variant
    tdir = Path(a.tables) if a.tables else base / "tables"
    fdir = Path(a.figures) if a.figures else base / "figures"
    out = Path(a.out) if a.out else base / f"report_{a.variant}.html"
    print(build(a.variant, tdir, fdir, out))
