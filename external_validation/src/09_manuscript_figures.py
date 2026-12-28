"""Manuscript figures for one analysis variant, built only from pipeline outputs.

Usage (from the project root):
  python src/09_manuscript_figures.py --variant all_samples

Reads row-level predictions from data/processed/<variant>/predictions.csv (+
predictions_oyaert.csv) and the performance tables in output/<variant>/tables/
(see src/manuscript_common.py, same reading conventions as src/07_report.py).
Bland-Altman means/LoA are taken from the csv tables and the plotted points
are asserted to reproduce them (tolerance 1e-6). Nothing is recomputed for
display only; the pipeline's own numbers are the single source of truth.

Style: the figure_style package (not part of this repository). Style 'box',
academic palette. Role mapping for this paper (CLAUDE.md), fixed:
  highlight = Model C (primary model)
  base1     = MC, manufacturer calculation (main existing estimate)
  base2     = Models A, B, D (secondary models)
  accent2   = Oyaert 2019 formula
  ci_grey   = confidence intervals, limits of agreement
  text      = identity lines, zero lines, text
"""
import argparse
import sys
import warnings

import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
import matplotlib.patches as mpatches
from statsmodels.nonparametric.smoothers_lowess import lowess

from figure_style import set_style, get_palette, COL_SINGLE, COL_DOUBLE, save_figure

from manuscript_common import (
    ROOT, MODEL_LABELS, PRIMARY_MODEL, EN_DASH,
    read_csv, num, by, filter_rows, variant_dirs, other_variant, load_tables, ROWS_DISTINCT,
)

# Display-item layout (2026-12-05, target journal CCLM, max 6 main items):
# Figure 1 flow, Figure 2 Passing-Bablok (was Supp Figure S1), Figure 3
# Bland-Altman (was Figure 2), Figure 4 subgroup forest plot (was Figure 3).
# Calibration is Supplementary Figure S1 (was S2). The both-variants figure
# (only when two analyses exist) stays Supplementary Figure S2.
CAL_FIG_NAME = "supp_figure_S1_calibration"

MAB_PCT = 24.17
SEED = 20260923
N_BOOT_CURVE = 500

MODEL_ROLE = {"A": "base2", "B": "base2", "C": "highlight", "D": "base2",
              "MC": "base1", "Oyaert 2019": "accent2"}
BA_MODELS = ["A", "B", "C", "D", "MC", "Oyaert 2019"]
CAL_MODELS = ["A", "B", "C", "D", "MC"]
PB_MODELS = ["A", "B", "C", "D", "MC"]

# Multi-panel figures (2, 3, S1) are split into small (~2.3 in) panels;
# single-panel figures (4, S2) use the full column width. set_style()'s
# base_size drives axis-title/tick sizing (sekil standard: titles bold at
# base size, tick labels one step smaller) -- set once per figure, right
# before that figure is built, and never override label/tick fontsize
# manually afterwards (that was double-scaling the fonts).
PANEL_BASE_SIZE = 7
SINGLE_BASE_SIZE = 8


def line_color(p, m):
    """Model role colour for a solid line/curve. base2 (Models A, B, D) is
    too pale to read as a line in print, so those draw in ci_grey instead."""
    role = MODEL_ROLE[m]
    return p["ci_grey"] if role == "base2" else p[role]


def point_style(p, m):
    """Scatter point face colour + edge. base2 points get a thin ci_grey
    edge so they stay legible in print; other roles are dark enough already."""
    role = MODEL_ROLE[m]
    if role == "base2":
        return dict(color=p[role], edgecolor=p["ci_grey"], linewidth=0.3)
    return dict(color=p[role], edgecolor="none")


# ---------------------------------------------------------------------------
# Data loading
# ---------------------------------------------------------------------------
def load_predictions(variant):
    d = ROOT / "data" / "processed" / variant
    df = pd.read_csv(d / "predictions.csv")
    oy_path = d / "predictions_oyaert.csv"
    if oy_path.exists():
        oy = pd.read_csv(oy_path)
        df = pd.concat([df, oy], ignore_index=True, sort=False)
    return df


def assert_close(computed, expected, label, tol=1e-6):
    if expected is None or (isinstance(expected, float) and np.isnan(expected)):
        return
    diff = abs(computed - expected)
    if diff > tol and diff > tol * max(1.0, abs(expected)):
        raise AssertionError(f"{label}: plotted value {computed} does not reproduce table value {expected} (diff {diff})")


# ---------------------------------------------------------------------------
# Figure 1: participant flow diagram (TRIPOD style)
# ---------------------------------------------------------------------------
def _flow_breakdown(variant):
    """Exclusion-reason counts for Figure 1, computed from
    data/processed/<variant>/analysis_data.csv (row-level flags), never typed
    in by hand. Dedup/age numbers are variant-independent (collapsing to one
    sample per patient happens after them); the missing-inputs breakdown is
    variant-specific (it depends on which rows survive the collapse)."""
    ad = pd.read_csv(ROOT / "data" / "processed" / variant / "analysis_data.csv")

    step1 = ad[ad["elig_numeric_sample_no"] == True]  # noqa: E712
    step2 = step1[step1["elig_dedup"] == True]  # noqa: E712
    ident = ad[ad["dup_status"] == "identical"]
    disc = ad[ad["dup_status"] == "discrepant"]
    n_identical_removed = int(len(ident) - ident["sample_no"].nunique()) if len(ident) else 0
    # Rows actually removed at the dedup step (per DUPLICATE_RULES in 00_config.R:
    # "exclude" removes every row of the sample number, keep_* removes the others).
    n_discrepant_excluded = int((disc["elig_dedup"] != True).sum())  # noqa: E712
    n_discrepant_ids = int(disc["sample_no"].nunique())

    # Copy-error exclusion (2026-12-05): rows sharing an identical central-lab block
    # with another sample (elig_copy_block, copy_block_group in analysis_data).
    step3 = step2[step2["elig_copy_block"] == True]  # noqa: E712
    n_copy_excluded = int(len(step2) - len(step3))
    n_copy_groups = int(step2.loc[step2["elig_copy_block"] != True, "copy_block_group"].nunique())  # noqa: E712

    age = step3["age_years"]
    n_age_missing = int(age.isna().sum())
    n_age_under18 = int((age < 18).sum())

    # Eligible pool BEFORE any one-per-patient collapse (in_s_all is already
    # collapsed in the one_per_patient variant, so it cannot be used here).
    pool = step3[(step3["elig_age"] == True) & (step3["elig_ref_sysmex"] == True)  # noqa: E712
                 & (step3["elig_study_period"] == True)]  # noqa: E712
    sall = ad[ad["in_s_all"] == True]  # noqa: E712
    scc = sall[sall["in_s_cc"] == True]  # noqa: E712
    excl_cc = sall[sall["in_s_cc"] == False]  # noqa: E712
    input_cols = [("sys_dansite_quant", "SG"), ("sys_ph_semi", "pH"),
                  ("sys_glukoz_semi", "glucose"), ("sys_protein_semi", "protein"),
                  ("sys_albumin_semi", "albumin"), ("sys_kreatinin_semi", "creatinine")]
    miss = {label: int(excl_cc[col].isna().sum()) for col, label in input_cols}

    return dict(n_raw=len(ad), n_after_dedup=len(step2), n_after_copy=len(step3),
                n_copy_excluded=n_copy_excluded, n_copy_groups=n_copy_groups,
                n_identical_removed=n_identical_removed, n_discrepant_excluded=n_discrepant_excluded,
                n_discrepant_ids=n_discrepant_ids, n_pool=len(pool),
                n_age_missing=n_age_missing, n_age_under18=n_age_under18,
                n_s_all=len(sall), n_s_cc=len(scc), n_excl_cc=len(excl_cc), miss=miss)


def figure_01_flow(variant, T, outdir):
    import textwrap
    set_style("box", base_size=SINGLE_BASE_SIZE, palette="academic")
    p = get_palette("academic")
    flow_v = T["flow_variant"] or []
    prim = T["performance_primary"]
    bd = _flow_breakdown(variant)

    # --- main chain: only steps that exclude someone or change the set ------
    main_chain = []  # each: (box_label, n, incoming_exclusion_lines or None)
    main_chain.append(("Raw rows read", bd["n_raw"], None))
    dedup_lines = [f"Duplicate sample numbers, n = {bd['n_discrepant_ids']}",
                   f"Rows removed, n = {bd['n_discrepant_excluded']}"]
    if bd["n_identical_removed"]:
        dedup_lines.append(f"Identical duplicate rows removed, n = {bd['n_identical_removed']}")
    main_chain.append(("Duplicate sample numbers resolved", bd["n_after_dedup"], dedup_lines))
    if bd["n_copy_excluded"]:
        copy_lines = [f"Identical central-laboratory block under different sample numbers (data-entry copies, all rows of each group excluded), n = {bd['n_copy_excluded']}",
                      f"Groups, n = {bd['n_copy_groups']}"]
        main_chain.append(("Data-entry copies excluded", bd["n_after_copy"], copy_lines))
    age_lines = [f"Age <18 years, n = {bd['n_age_under18']}"]
    if bd["n_age_missing"]:
        age_lines.append(f"Age missing, n = {bd['n_age_missing']}")
    main_chain.append(("Eligible samples (age ≥18 years)", bd["n_pool"], age_lines))
    # Study period comes from the data owner's statement (decision 2026-11-30),
    # so no note under the analysis box.
    pool_note = ""

    if variant == "one_per_patient" and flow_v:
        s_all_row = by(flow_v, set="S_all")
        if s_all_row and num(s_all_row["n_dropped"]):
            collapse_lines = [f"Multiple samples per patient key, n = {int(num(s_all_row['n_dropped']))} extra rows dropped"]
            main_chain.append(("Eligible sample pool, one sample per patient\n(lowest sample number kept)",
                                int(num(s_all_row["n_after"])), collapse_lines))

    final_n_all = main_chain[-1][1]

    model_sets = []
    for m in ["A", "B", "C", "D", "MC"]:
        r = by(prim, model=m)
        if r:
            model_sets.append((m, int(num(r["n"]))))

    # Simple layout: every model set equals the final pool and nothing is
    # dropped for a missing input, so one final box replaces the branch row.
    oy_row = by(T["oyaert"], set="S_all (own complete-input rows)") if T.get("oyaert") else None
    oy_n = int(num(oy_row["n"])) if oy_row else None
    simple = (bool(model_sets) and bd["n_excl_cc"] == 0
              and all(n == final_n_all for _, n in model_sets)
              and (oy_n is None or oy_n == final_n_all))
    final_box_text = ("Analysis set: Models A-D, manufacturer calculation"
                      + (" and Oyaert 2019 formula" if oy_n is not None else "")
                      + " (Model C primary)")

    miss = bd["miss"]
    input_excl_lines = [f"Missing SG or pH, n = {max(miss['SG'], miss['pH'])}",
                         f"Missing glucose category, n = {miss['glucose']}",
                         f"Missing protein/albumin/creatinine category, n = {miss['protein'] + miss['albumin'] + miss['creatinine']}",
                         "(reasons may overlap within a sample)"]
    if bd["n_excl_cc"] == 0:
        input_excl_lines = ["No sample excluded for a missing model input"]

    # --- geometry -------------------------------------------------------
    # xlim is fixed once, after both the main chain (needs a box + a
    # right-hand exclusion column) and the branch row (needs 5 narrow model
    # columns + one wider common-set column) declare how much width they
    # need; whichever is wider sets the canvas so nothing is ever clipped.
    cx = 2.9              # main-chain column centre
    box_w = 4.6
    excl_w = 4.1
    excl_gap = 0.5
    excl_cx = cx + box_w / 2 + excl_gap + excl_w / 2
    main_required_xlim = excl_cx + excl_w / 2 + 0.4
    node_gap = 0.35        # vertical arrow length between chain nodes

    n_models = len(model_sets)
    branch_w = 1.55         # model-box width
    col_pitch = 1.85        # spacing between model-column centres
    scc_w = 3.0             # wider box for the common-set sub-chain
    branch_left = 0.9 + branch_w / 2
    model_xs = [branch_left + i * col_pitch for i in range(n_models)]
    scc_x = (model_xs[-1] if model_xs else branch_left) + col_pitch / 2 + 0.4 + scc_w / 2
    branch_required_xlim = scc_x + scc_w / 2 + 0.4

    xlim = main_required_xlim if simple else max(main_required_xlim, branch_required_xlim)

    # Text is wrapped to the box's real printed width at its font size (not a
    # fixed character count), and every box is then sized from the wrapped
    # line count, so no box is either too narrow (overflowing text) or too
    # tall (empty space) for what it holds.
    inches_per_unit = COL_DOUBLE / xlim
    LEADING = 1.35        # line height as a multiple of font size
    INNER_PAD_IN = 0.10   # horizontal text margin inside a box, each side
    BOX_PAD_IN = 0.055    # vertical margin inside a box, top and bottom

    def chars_for_width(width_units, fontsize_pt, char_w=0.52):
        width_in = max(0.3, width_units * inches_per_unit - 2 * INNER_PAD_IN)
        avg_char_in = fontsize_pt * char_w / 72.0
        return max(8, int(width_in / avg_char_in))

    def wrap_fact_list(lines, width_units, fontsize_pt):
        """Wrap each logical line (fact) to the box width; a long fact may
        span several printed lines, but distinct facts never merge."""
        width_chars = chars_for_width(width_units, fontsize_pt)
        out = []
        for line in lines:
            out.extend(textwrap.wrap(str(line), width=width_chars) or [str(line)])
        return out

    def box_height_for(n_printed_lines, fontsize_pt):
        # Heights are accumulated straight into fig_h (inches) and ylim
        # (data units) with no separate scale factor between them (see
        # below), so a Y data unit is already an inch here -- unlike box
        # widths, which live on the X axis and do need inches_per_unit.
        line_h_in = fontsize_pt * LEADING / 72.0
        return n_printed_lines * line_h_in + 2 * BOX_PAD_IN

    def draw_box(bx, by_, w, h, text, edgecolor, facecolor="white", lw=1.1, fontsize=6.8, style=None):
        rect = mpatches.FancyBboxPatch((bx - w / 2, by_ - h / 2), w, h,
                                        boxstyle="round,pad=0.02,rounding_size=0.04",
                                        linewidth=lw, edgecolor=edgecolor, facecolor=facecolor, zorder=3)
        ax.add_patch(rect)
        ax.text(bx, by_, text, ha="center", va="center", fontsize=fontsize, zorder=4,
                linespacing=LEADING, style=style)

    NODE_FS, EXCL_FS, SCC_EXCL_FS = 6.8, 6.3, 6.0

    # --- pass 1: wrap every box's text to its own width, then size it -------
    node_lines = [wrap_fact_list(lbl.split("\n"), box_w, NODE_FS) + [f"n = {n}"] for lbl, n, _ in main_chain]
    node_texts = ["\n".join(ls) for ls in node_lines]
    node_heights = [box_height_for(len(ls), NODE_FS) for ls in node_lines]

    excl_line_lists = [wrap_fact_list(lines, excl_w, EXCL_FS) if lines else None for _, _, lines in main_chain]
    excl_texts = ["\n".join(ls) if ls else None for ls in excl_line_lists]
    excl_heights = [box_height_for(len(ls), EXCL_FS) if ls else 0 for ls in excl_line_lists]

    top_margin, bottom_margin = 0.3, 0.3
    chain_height = sum(node_heights) + node_gap * (len(main_chain) - 1)

    branch_box_h = box_height_for(2, NODE_FS)
    scc_excl_lines = wrap_fact_list(input_excl_lines, scc_w, SCC_EXCL_FS)
    scc_excl_text = "\n".join(scc_excl_lines)
    scc_excl_h = box_height_for(len(scc_excl_lines), SCC_EXCL_FS)
    final_lines = wrap_fact_list([final_box_text], box_w, NODE_FS) + [f"n = {final_n_all}"]
    final_text = "\n".join(final_lines)
    final_h = box_height_for(len(final_lines), NODE_FS)
    branch_area_h = 0.5 + branch_box_h + 0.3 + scc_excl_h + 0.3 + branch_box_h  # caption gap + row + Scc subchain

    note_h = 0.25
    if simple:
        fig_h = top_margin + chain_height + node_gap + final_h + note_h + bottom_margin
    else:
        fig_h = top_margin + chain_height + 0.45 + branch_area_h + note_h + bottom_margin
    fig_h = min(fig_h, 9.0)
    fig, ax = plt.subplots(figsize=(COL_DOUBLE, fig_h))
    ax.set_xlim(0, xlim)
    ax.axis("off")

    # --- pass 2: draw main chain, top to bottom -----------------------------
    y = top_margin + chain_height - node_heights[0] / 2
    node_centers = []
    prev_bottom = None
    for i, ((label, n, excl_lines), text, h) in enumerate(zip(main_chain, node_texts, node_heights)):
        draw_box(cx, y, box_w, h, text, p["text"])
        node_centers.append((y, h))
        if prev_bottom is not None:
            top_here = y + h / 2
            ax.annotate("", xy=(cx, top_here), xytext=(cx, prev_bottom),
                        arrowprops=dict(arrowstyle="->", color=p["text"], lw=1))
            if excl_texts[i]:
                mid_y = (prev_bottom + top_here) / 2
                eh = excl_heights[i]
                draw_box(excl_cx, mid_y, excl_w, eh, excl_texts[i], p["accent2"],
                         facecolor="#fdf3ea", fontsize=6.3)
                ax.annotate("", xy=(excl_cx - excl_w / 2, mid_y), xytext=(cx, mid_y),
                            arrowprops=dict(arrowstyle="->", color=p["accent2"], lw=0.9))
        prev_bottom = y - h / 2
        y -= h / 2 + node_gap + (node_heights[i + 1] / 2 if i + 1 < len(node_heights) else 0)

    final_bottom = prev_bottom

    if simple:
        fy = final_bottom - node_gap - final_h / 2
        ax.annotate("", xy=(cx, fy + final_h / 2), xytext=(cx, final_bottom),
                    arrowprops=dict(arrowstyle="->", color=p["text"], lw=1))
        draw_box(cx, fy, box_w, final_h, final_text, p[MODEL_ROLE.get("C", "highlight")])
        note_y = fy - final_h / 2 - 0.12
        ax.text(cx, note_y, pool_note, ha="center", va="top", fontsize=6.0,
                style="italic", color=p["text"])
        ax.set_xlim(0, xlim)
        ax.set_ylim(note_y - 0.2 - bottom_margin, top_margin + chain_height + 0.15)
        fig.tight_layout()
        save_figure(fig, "figure_01_participant_flow", outdir=str(outdir))
        plt.close(fig)
        return

    # --- branch row: per-model sets + common comparison set, from S_all -----
    bus_y = final_bottom - 0.55
    ax.annotate("", xy=(cx, bus_y), xytext=(cx, final_bottom),
                arrowprops=dict(arrowstyle="-", color=p["text"], lw=1))

    ax.plot([model_xs[0], scc_x], [bus_y, bus_y], color=p["text"], lw=1, zorder=2)

    # caption: placed level with the bus line but clear of both the trunk
    # (a single vertical line at x = cx) and the bus (y = bus_y is its own
    # row; the caption starts to the right of the trunk and sits above the
    # bus row, so it never crosses either line).
    ax.text(cx + 0.35, bus_y + 0.22, "Analysis sets, from the eligible sample pool above:",
            ha="left", va="bottom", fontsize=6.6, style="italic", color=p["text"])

    box_row_y = bus_y - 0.45 - branch_box_h / 2
    for (m, n), bx in zip(model_sets, model_xs):
        color = p[MODEL_ROLE.get(m, "base2")]
        ax.annotate("", xy=(bx, box_row_y + branch_box_h / 2), xytext=(bx, bus_y),
                    arrowprops=dict(arrowstyle="-", color=p["text"], lw=0.8, alpha=0.7))
        draw_box(bx, box_row_y, branch_w, branch_box_h, f"{m}\nn = {n}", color, fontsize=6.8)

    # common comparison set (S_cc): its own short sub-chain with the
    # missing-input exclusion reason, ending lower than the model boxes.
    excl_y = bus_y - 0.45 - scc_excl_h / 2
    ax.annotate("", xy=(scc_x, excl_y + scc_excl_h / 2), xytext=(scc_x, bus_y),
                arrowprops=dict(arrowstyle="->", color=p["accent2"], lw=0.9))
    draw_box(scc_x, excl_y, scc_w, scc_excl_h, scc_excl_text,
             p["accent2"], facecolor="#fdf3ea", fontsize=6.0)
    scc_y = excl_y - scc_excl_h / 2 - 0.35 - branch_box_h / 2
    ax.annotate("", xy=(scc_x, scc_y + branch_box_h / 2), xytext=(scc_x, excl_y - scc_excl_h / 2),
                arrowprops=dict(arrowstyle="->", color=p["text"], lw=0.9))
    draw_box(scc_x, scc_y, scc_w, branch_box_h,
             f"Common comparison set\nn = {bd['n_s_cc']}", p["text"], fontsize=6.8)

    bottom_y = min(scc_y - branch_box_h / 2, box_row_y - branch_box_h / 2)
    ax.text(cx, bottom_y - 0.15, pool_note, ha="center", va="top", fontsize=6.0,
            style="italic", color=p["text"])
    bottom_y -= 0.3
    ax.set_xlim(0, xlim)
    ax.set_ylim(bottom_y - bottom_margin, top_margin + chain_height + 0.15)
    fig.tight_layout()
    save_figure(fig, "figure_01_participant_flow", outdir=str(outdir))
    plt.close(fig)


# ---------------------------------------------------------------------------
# Figure 3: Bland-Altman percent difference, panels A-D, MC, Oyaert 2019
# ---------------------------------------------------------------------------
def pct_diff(reference, prediction):
    return (reference - prediction) / ((reference + prediction) / 2) * 100


def figure_03_bland_altman(variant, T, preds, outdir):
    set_style("box", base_size=PANEL_BASE_SIZE, palette="academic")
    p = get_palette("academic")
    prim = T["performance_primary"]
    oy = T["oyaert"]

    panel_data = {}
    for m in BA_MODELS:
        d = preds[(preds["model"] == m) & (preds["in_s_all"] == True)].copy()  # noqa: E712
        d = d[np.isfinite(d["reference"]) & np.isfinite(d["prediction"])]
        d["mean_val"] = (d["reference"] + d["prediction"]) / 2
        d["pct_diff"] = pct_diff(d["reference"], d["prediction"])
        if m == "Oyaert 2019":
            row = by(oy, set="S_all (own complete-input rows)")
        else:
            row = by(prim, model=m)
        panel_data[m] = (d, row)

        mean_diff = d["pct_diff"].mean()
        sd_diff = d["pct_diff"].std(ddof=1)
        loa_lo, loa_hi = mean_diff - 1.96 * sd_diff, mean_diff + 1.96 * sd_diff
        assert_close(mean_diff, num(row["ba_mean_pct_diff"]), f"{m} BA mean")
        assert_close(loa_lo, num(row["ba_loa_lower"]), f"{m} BA LoA lower")
        assert_close(loa_hi, num(row["ba_loa_upper"]), f"{m} BA LoA upper")

    all_y = []
    for m, (d, row) in panel_data.items():
        all_y += [num(row["ba_loa_lower"]), num(row["ba_loa_upper"]), MAB_PCT, -MAB_PCT]
        all_y += list(d["pct_diff"])
    y_pad = 0.08 * (max(all_y) - min(all_y))
    y_lim = (min(all_y) - y_pad, max(all_y) + y_pad)

    fig, axes = plt.subplots(2, 3, figsize=(COL_DOUBLE, COL_DOUBLE * 0.62), sharey=True)
    for ax, m, letter in zip(axes.flat, BA_MODELS, "ABCDEF"):
        d, row = panel_data[m]
        mean_diff, lo, hi = num(row["ba_mean_pct_diff"]), num(row["ba_loa_lower"]), num(row["ba_loa_upper"])
        ax.axhspan(-MAB_PCT, MAB_PCT, color=p["base2"], alpha=0.18, zorder=0)
        ax.axhline(0, color=p["text"], lw=0.8, ls=":", alpha=0.6)
        ax.axhline(mean_diff, color=line_color(p, m), lw=1.3)
        ax.axhline(lo, color=p["ci_grey"], lw=1, ls="--")
        ax.axhline(hi, color=p["ci_grey"], lw=1, ls="--")
        ax.scatter(d["mean_val"], d["pct_diff"], s=10, alpha=0.55, **point_style(p, m))
        ax.set_ylim(*y_lim)
        ax.set_xlim(left=0)
        ax.text(0.02, 0.96, letter, transform=ax.transAxes, fontweight="bold", va="top",
                fontsize=PANEL_BASE_SIZE + 4)
        ax.set_title(MODEL_LABELS[m], pad=3)
    for ax in axes[-1, :]:
        ax.set_xlabel("Mean of reference and prediction (mOsm/kg)")
    for ax in axes[:, 0]:
        ax.set_ylabel("(Reference \u2212 prediction) / mean \u00d7 100 (%)")
    fig.tight_layout()
    save_figure(fig, "figure_03_bland_altman", outdir=str(outdir))
    plt.close(fig)


# ---------------------------------------------------------------------------
# Supplementary Figure S1: calibration, panels A-D, MC.
# LOWESS + bootstrap band (resampling by patient_key, which is one key per row
# when ROWS_ARE_DISTINCT_PATIENTS, i.e. an ordinary bootstrap).
# ---------------------------------------------------------------------------
def lowess_band(x, y, patient_key, xgrid, n_boot=N_BOOT_CURVE, seed=SEED, frac=0.66):
    fit_full = lowess(y, x, frac=frac, return_sorted=True)
    xf, yf = fit_full[:, 0], fit_full[:, 1]
    xf_u, idx_u = np.unique(xf, return_index=True)
    y_grid = np.interp(xgrid, xf_u, yf[idx_u])

    rng = np.random.default_rng(seed)
    keys = np.unique(patient_key)
    key_to_idx = {k: np.where(patient_key == k)[0] for k in keys}
    boot = np.full((n_boot, len(xgrid)), np.nan)
    for b in range(n_boot):
        samp_keys = rng.choice(keys, size=len(keys), replace=True)
        idx = np.concatenate([key_to_idx[k] for k in samp_keys])
        xs, ys = x[idx], y[idx]
        try:
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                fit_b = lowess(ys, xs, frac=frac, return_sorted=True)
            xb, xb_idx = np.unique(fit_b[:, 0], return_index=True)
            yb = fit_b[:, 1][xb_idx]
            if len(xb) < 2:
                continue
            boot[b] = np.interp(xgrid, xb, yb, left=np.nan, right=np.nan)
        except Exception:
            continue
    lo = np.nanpercentile(boot, 2.5, axis=0)
    hi = np.nanpercentile(boot, 97.5, axis=0)
    return y_grid, lo, hi


def supp_figure_S1_calibration(variant, T, preds, outdir):
    set_style("box", base_size=PANEL_BASE_SIZE, palette="academic")
    p = get_palette("academic")
    fig, axes = plt.subplots(2, 3, figsize=(COL_DOUBLE, COL_DOUBLE * 0.62))
    for ax, m, letter in zip(axes.flat, CAL_MODELS, "ABCDE"):
        d = preds[(preds["model"] == m) & (preds["in_s_all"] == True)].copy()  # noqa: E712
        d = d[np.isfinite(d["reference"]) & np.isfinite(d["prediction"])].reset_index(drop=True)
        x = d["reference"].to_numpy(dtype=float)
        y = d["prediction"].to_numpy(dtype=float)
        pk = d["patient_key"].to_numpy()
        lim_max = max(x.max(), y.max()) * 1.03
        xgrid = np.linspace(x.min(), x.max(), 100)
        y_grid, lo, hi = lowess_band(x, y, pk, xgrid)
        band_color = p[MODEL_ROLE[m]]
        curve_color = line_color(p, m)
        ax.plot([0, lim_max], [0, lim_max], ls="--", color=p["text"], lw=1)
        ax.fill_between(xgrid, lo, hi, color=band_color, alpha=0.18, lw=0)
        ax.plot(xgrid, y_grid, color=curve_color, lw=1.4)
        ax.scatter(x, y, s=9, alpha=0.45, **point_style(p, m))
        ax.set_xlim(0, lim_max)
        ax.set_ylim(0, lim_max)
        ax.set_aspect("equal", adjustable="box")
        ax.text(0.02, 0.97, letter, transform=ax.transAxes, fontweight="bold", va="top",
                fontsize=PANEL_BASE_SIZE + 4)
        ax.set_title(MODEL_LABELS[m], pad=3)
        ax.set_xlabel("Reference osmolality (mOsm/kg)")
        ax.set_ylabel("Predicted osmolality (mOsm/kg)")
    for ax in axes.flat:
        if not ax.has_data():
            ax.axis("off")
    fig.tight_layout()
    save_figure(fig, CAL_FIG_NAME, outdir=str(outdir))
    plt.close(fig)


# ---------------------------------------------------------------------------
# Figure 4: subgroup forest plot, Model C and MC
# ---------------------------------------------------------------------------
def figure_04_subgroup_forest(variant, T, outdir):
    set_style("box", base_size=SINGLE_BASE_SIZE, palette="academic")
    p = get_palette("academic")
    sub = T["subgroups"] or []
    names = {"age_group": "Age", "glucosuria": "Glucosuria", "osmo_band": "Reference osmolality",
             "proteinuria": "Proteinuria", "sex": "Sex"}
    order = ["Overall", "age_group", "sex", "osmo_band", "glucosuria", "proteinuria"]
    osmo_order = {"<300": 0, "300-700": 1, ">700": 2}

    def level_sort_key(var, value):
        return osmo_order.get(value, 0) if var == "osmo_band" else value

    rows = []
    for var in order:
        vrows = [r for r in sub if r["subgroup_variable"] == var and r["model"] == "C"]
        for r in sorted(vrows, key=lambda r: level_sort_key(var, r["subgroup_value"])):
            label = "Overall" if var == "Overall" else f"{names[var]}: {r['subgroup_value']}"
            c = r
            mc = by(sub, subgroup_variable=var, subgroup_value=r["subgroup_value"], model="MC")
            rows.append((label, c, mc))

    overall_c = by(sub, subgroup_variable="Overall", model="C")
    ref_val = num(overall_c["within_mab_pct"]) if overall_c else None

    # data-driven x lower limit, floored to a multiple of 10; upper fixed at 100
    all_los = [num(r["within_mab_pct_lo"]) for _, c, mc in rows for r in (c, mc)
               if r is not None and num(r.get("within_mab_pct")) is not None and num(r["within_mab_pct_lo"]) is not None]
    xmin = max(0, int(np.floor(min(all_los) / 10.0) * 10)) if all_los else 0

    n_rows = len(rows)
    fig, ax = plt.subplots(figsize=(COL_DOUBLE, 0.42 * n_rows + 1.0))
    y_positions = np.arange(n_rows)[::-1]
    if ref_val is not None:
        ax.axvline(ref_val, color=p["text"], lw=1, ls=":")

    label_trans = ax.get_yaxis_transform()  # x: axes fraction, y: data
    for y, (label, c, mc) in zip(y_positions, rows):
        any_estimate = False
        for offset, r, role in [(0.13, c, "highlight"), (-0.13, mc, "base1")]:
            if r is None:
                continue
            est, lo, hi = num(r["within_mab_pct"]), num(r["within_mab_pct_lo"]), num(r["within_mab_pct_hi"])
            n = num(r["n"])
            if est is None:
                ax.text(0.01, y + offset, f"n = {int(n) if n else 'NA'} (too few)", va="center",
                        transform=label_trans, fontsize=SINGLE_BASE_SIZE - 2, color=p["text"], clip_on=False)
                continue
            any_estimate = True
            ax.plot([lo, hi], [y + offset, y + offset], color=p[role], lw=1.4, solid_capstyle="round")
            ax.scatter([est], [y + offset], color=p[role], s=22, zorder=3)
        if not any_estimate:
            continue
        n_c, n_mc = (num(c["n"]) if c else None), (num(mc["n"]) if mc else None)
        if n_c is not None and n_mc is not None and n_c != n_mc:
            n_text = f"C n={int(n_c)}, MC n={int(n_mc)}"
        elif n_c is not None:
            n_text = f"n = {int(n_c)}"
        elif n_mc is not None:
            n_text = f"n = {int(n_mc)}"
        else:
            n_text = "n = NA"
        ax.text(1.02, y, n_text, va="center", ha="left", transform=label_trans,
                fontsize=SINGLE_BASE_SIZE - 1, color=p["text"], clip_on=False)

    ax.set_yticks(y_positions)
    ax.set_yticklabels([r[0] for r in rows])
    # Ticks end at 100, but the axis extends a bit further so a point or CI
    # cap sitting exactly at 100% is not sliced by the frame.
    ax.set_xticks(np.arange(xmin, 101, 10))
    ax.set_xlim(xmin, 101.5)
    ax.set_ylim(-0.7, n_rows - 0.3)
    ax.set_xlabel("Within MAB \u00b124.17% (%)")
    handles = [mpatches.Patch(color=p["highlight"], label="Model C"), mpatches.Patch(color=p["base1"], label="MC")]
    ax.legend(handles=handles, loc="upper left", bbox_to_anchor=(1.001, 1.08), frameon=False)
    fig.tight_layout()
    save_figure(fig, "figure_04_subgroup_forest_plot", outdir=str(outdir))
    plt.close(fig)


# ---------------------------------------------------------------------------
# Figure 2: Passing-Bablok scatter per model (was Supplementary Figure S1)
# ---------------------------------------------------------------------------
def figure_02_pb(variant, T, preds, outdir):
    set_style("box", base_size=PANEL_BASE_SIZE, palette="academic")
    p = get_palette("academic")
    prim = T["performance_primary"]
    fig, axes = plt.subplots(2, 3, figsize=(COL_DOUBLE, COL_DOUBLE * 0.62))
    for ax, m, letter in zip(axes.flat, PB_MODELS, "ABCDE"):
        d = preds[(preds["model"] == m) & (preds["in_s_all"] == True)].copy()  # noqa: E712
        d = d[np.isfinite(d["reference"]) & np.isfinite(d["prediction"])]
        row = by(prim, model=m)
        curve_color = line_color(p, m)
        x, y = d["reference"].to_numpy(dtype=float), d["prediction"].to_numpy(dtype=float)
        lim_max = max(x.max(), y.max()) * 1.03
        xs = np.array([0, lim_max])
        slope, intercept = num(row["pb_slope"]), num(row["pb_intercept"])
        slope_lo, slope_hi = num(row["pb_slope_lo"]), num(row["pb_slope_hi"])
        int_lo, int_hi = num(row["pb_intercept_lo"]), num(row["pb_intercept_hi"])
        ax.plot(xs, xs, ls="--", color=p["text"], lw=1)
        ax.scatter(x, y, s=9, alpha=0.45, **point_style(p, m))
        if slope is not None and intercept is not None:
            ax.plot(xs, intercept + slope * xs, color=curve_color, lw=1.5)
        if slope_lo is not None and int_lo is not None:
            ax.plot(xs, int_lo + slope_lo * xs, color=p["ci_grey"], lw=0.9, ls="-.")
        if slope_hi is not None and int_hi is not None:
            ax.plot(xs, int_hi + slope_hi * xs, color=p["ci_grey"], lw=0.9, ls="-.")
        ax.set_xlim(0, lim_max)
        ax.set_ylim(0, lim_max)
        ax.set_aspect("equal", adjustable="box")
        ax.text(0.02, 0.97, letter, transform=ax.transAxes, fontweight="bold", va="top",
                fontsize=PANEL_BASE_SIZE + 4)
        ax.set_title(MODEL_LABELS[m], pad=3)
        ax.set_xlabel("Reference osmolality (mOsm/kg)")
        ax.set_ylabel("Predicted osmolality (mOsm/kg)")
    for ax in axes.flat:
        if not ax.has_data():
            ax.axis("off")
    fig.tight_layout()
    save_figure(fig, "figure_02_passing_bablok", outdir=str(outdir))
    plt.close(fig)


# ---------------------------------------------------------------------------
# Supplementary Figure S2 (only when two analyses exist): within-MAB by model, both variants side by side
# ---------------------------------------------------------------------------
def figure_s2_both_variants(outdir):
    set_style("box", base_size=SINGLE_BASE_SIZE, palette="academic")
    p = get_palette("academic")
    variants = ["all_samples", "one_per_patient"]
    var_labels = {"all_samples": "All samples", "one_per_patient": "One per patient"}
    data = {}
    for v in variants:
        rows = read_csv(ROOT / "output" / v / "tables" / "performance_primary_set.csv")
        data[v] = rows

    models = ["A", "B", "C", "D", "MC"]
    fig, ax = plt.subplots(figsize=(COL_SINGLE * 1.6, 0.6 * len(models) + 1.0))
    y_base = np.arange(len(models))[::-1]
    offsets = {"all_samples": 0.12, "one_per_patient": -0.12}
    marker = {"all_samples": "o", "one_per_patient": "s"}
    for v in variants:
        for y, m in zip(y_base, models):
            r = by(data[v], model=m)
            if not r:
                continue
            est, lo, hi = num(r["within_mab_pct"]), num(r["within_mab_pct_lo"]), num(r["within_mab_pct_hi"])
            color = p[MODEL_ROLE[m]]
            yy = y + offsets[v]
            line_c = line_color(p, m)
            ax.plot([lo, hi], [yy, yy], color=line_c, lw=1.4)
            edge_c = p["ci_grey"] if MODEL_ROLE[m] == "base2" else (p["text"] if v == "one_per_patient" else "none")
            ax.scatter([est], [yy], color=color, s=26, marker=marker[v], zorder=3,
                       edgecolor=edge_c, linewidth=0.6)
    ax.set_yticks(y_base)
    ax.set_yticklabels([MODEL_LABELS[m] for m in models])
    ax.set_xlabel("Within MAB \u00b124.17% (%, 95% CI)")
    ax.set_xlim(0, 100)
    handles = [plt.Line2D([0], [0], marker="o", color=p["text"], linestyle="", label=var_labels["all_samples"]),
               plt.Line2D([0], [0], marker="s", color=p["text"], linestyle="", label=var_labels["one_per_patient"],
                          markerfacecolor="white")]
    ax.legend(handles=handles, loc="lower right", frameon=False)
    fig.tight_layout()
    save_figure(fig, "supp_figure_S2_within_mab_both_variants", outdir=str(outdir))
    plt.close(fig)


# ---------------------------------------------------------------------------
# Driver
# ---------------------------------------------------------------------------
def main(variant):
    T = load_tables(variant)
    dirs = variant_dirs(variant)
    outdir = dirs["manuscript_figures"]
    outdir.mkdir(parents=True, exist_ok=True)
    preds = load_predictions(variant)

    figure_01_flow(variant, T, outdir)
    figure_02_pb(variant, T, preds, outdir)
    figure_03_bland_altman(variant, T, preds, outdir)
    figure_04_subgroup_forest(variant, T, outdir)
    supp_figure_S1_calibration(variant, T, preds, outdir)
    if not ROWS_DISTINCT:
        figure_s2_both_variants(outdir)

    print(f"[09_manuscript_figures] variant={variant}: figures written to {outdir}")


if __name__ == "__main__":
    ap = argparse.ArgumentParser()
    ap.add_argument("--variant", choices=["all_samples"] if ROWS_DISTINCT else ["all_samples", "one_per_patient"], required=True)
    a = ap.parse_args()
    main(a.variant)
