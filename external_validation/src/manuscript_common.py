"""Shared helpers for src/08_manuscript_tables.py and src/09_manuscript_figures.py.

Reading logic mirrors src/07_report.py (same csv files, same conventions):
every value comes from output/<variant>/tables, output/tables, output/logs,
or data/processed/<variant>. Nothing is typed in by hand.

English only. En dash (–) inside numeric ranges only, never a hyphen-minus.
"""
import csv
import math
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]

import re


def _rows_are_distinct():
    """ROWS_ARE_DISTINCT_PATIENTS from src/00_config.R (single source of truth)."""
    txt = (ROOT / "src" / "00_config.R").read_text(encoding="utf-8")
    m = re.search(r"^ROWS_ARE_DISTINCT_PATIENTS\s*<-\s*(TRUE|FALSE)", txt, re.M)
    return bool(m) and m.group(1) == "TRUE"


# 2026-11-30: data owner confirmed every row is a different patient, so only
# the all_samples variant exists (one_per_patient and sens1 are redundant).
ROWS_DISTINCT = _rows_are_distinct()
VARIANTS = ["all_samples"] if ROWS_DISTINCT else ["all_samples", "one_per_patient"]

MODEL_ORDER = ["A", "B", "C", "D", "MC", "Oyaert 2019"]
MODEL_LABELS = {
    "A": "Model A (conductivity)",
    "B": "Model B (conductivity + SG)",
    "C": "Model C (standard panel)",
    "D": "Model D (extended panel)",
    "MC": "Manufacturer calculation (MC)",
    "Oyaert 2019": "Oyaert 2019 formula",
}
PRIMARY_MODEL = "C"

EN_DASH = "–"


# ---------------------------------------------------------------------------
# CSV reading (same helpers as 07_report.py)
# ---------------------------------------------------------------------------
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


def by(rows, **kw):
    out = [r for r in (rows or []) if all(str(r.get(k)) == str(v) for k, v in kw.items())]
    return out[0] if out else None


def filter_rows(rows, **kw):
    return [r for r in (rows or []) if all(str(r.get(k)) == str(v) for k, v in kw.items())]


def variant_dirs(variant):
    base = ROOT / "output" / variant
    return {
        "tables": base / "tables",
        "figures": base / "figures",
        "logs": base / "logs",
        "manuscript_tables": base / "manuscript" / "tables",
        "manuscript_figures": base / "manuscript" / "figures",
    }


def other_variant(variant):
    return "one_per_patient" if variant == "all_samples" else "all_samples"


def load_tables(variant):
    """Every table this project's manuscript scripts read, keyed by short name."""
    d = variant_dirs(variant)
    t, l = d["tables"], d["logs"]
    shared_t, shared_l = ROOT / "output" / "tables", ROOT / "output" / "logs"
    T = {
        "performance_primary": read_csv(t / "performance_primary_set.csv"),
        "performance_common": read_csv(t / "performance_sensitivity_other_set.csv"),
        "vs_mc": read_csv(t / "vs_mc_differences.csv"),
        "thresholds": read_csv(t / "clinical_thresholds.csv"),
        "subgroups": read_csv(t / "subgroups.csv"),
        "cohort": read_csv(t / "cohort_characteristics.csv"),
        "casemix": read_csv(t / "casemix_dev_vs_external.csv"),
        "recal_summary": read_csv(t / "recalibration_cv__summary.csv"),
        "recal_coef": read_csv(t / "recalibration_coefficients.csv"),
        "oyaert": read_csv(t / "oyaert_2019_performance.csv"),
        "oyaert_other": read_csv(t / "oyaert_2019_other_reading.csv"),
        "selection": read_csv(t / "selection_check.csv"),
        "mechanism": read_csv(t / "mechanism_urea_glucose.csv"),
        "sens1": None if ROWS_DISTINCT else read_csv(t / "sensitivity_analyses__sens1_one_sample_per_patient.csv"),
        "sens5": read_csv(t / "sensitivity_analyses__sens5_mab_limits.csv"),
        "sens5_c_vs_mc": read_csv(t / "sensitivity_analyses__sens5_mab_limits_c_vs_mc.csv"),
        "sens6": read_csv(t / "sensitivity_analyses__sens6_by_ph.csv"),
        "flow": read_csv(shared_t / "flow.csv"),
        "flow_variant": read_csv(t / "flow_variant.csv"),
        "category_mapping": read_csv(shared_l / "category_mapping.csv"),
        "integrity_check": read_csv(shared_l / "integrity_check.csv"),
        "dev_performance": read_csv(shared_t / "dev_test_performance.csv"),
        "dev_vs_mc": read_csv(shared_t / "dev_test_vs_mc.csv"),
        "dev_predictions": read_csv(ROOT / "data" / "processed" / "dev_test_predictions.csv"),
        "oyaert_scale_check": read_csv(l / "oyaert_scale_check.csv") or read_csv(shared_l / "oyaert_scale_check.csv"),
    }
    other = other_variant(variant)
    if ROWS_DISTINCT:
        T["other_performance_primary"] = None
        T["other_sens1"] = None
    else:
        T["other_performance_primary"] = read_csv(ROOT / "output" / other / "tables" / "performance_primary_set.csv")
        T["other_sens1"] = read_csv(ROOT / "output" / other / "tables" / "sensitivity_analyses__sens1_one_sample_per_patient.csv")
    return T


# ---------------------------------------------------------------------------
# Number formatting. Spec: values like "90.8 (86.4-94.8)", en dash inside
# numeric ranges, percentages 1 decimal, slopes 2 decimals, R2 3 decimals.
# Other continuous mOsm/kg quantities (MAE, RMSE, BA mean/LoA, PB intercept,
# calibration-in-the-large) use 1 decimal, matching the report script.
# ---------------------------------------------------------------------------
def fmt(x, d=1):
    v = num(x)
    if v is None:
        return "NA"
    return f"{v:.{d}f}"


def fmt_range(lo, hi, d=1):
    lo_v, hi_v = num(lo), num(hi)
    if lo_v is None or hi_v is None:
        return "NA"
    # A dash next to a minus sign is hard to read ("-16.8–-11.1"), so ranges
    # with a negative bound use " to " (2026-11-29).
    sep = " to " if (lo_v < 0 or hi_v < 0) else EN_DASH
    return f"{lo_v:.{d}f}{sep}{hi_v:.{d}f}"


def fmt_est_ci(est, lo, hi, d=1):
    """'90.8 (86.4-94.8)'. Falls back to a bare estimate if no CI."""
    e = fmt(est, d)
    if e == "NA":
        return "NA"
    if num(lo) is None or num(hi) is None:
        return e
    return f"{e} ({fmt_range(lo, hi, d)})"


def fmt_row_ci(row, key, d=1, lo_suffix="_lo", hi_suffix="_hi"):
    return fmt_est_ci(row.get(key), row.get(key + lo_suffix), row.get(key + hi_suffix), d)


def fmt_int(x):
    v = num(x)
    return "NA" if v is None else str(int(round(v)))


def pct(row, key, d=1):
    """Percentage with 1 decimal, no CI."""
    return fmt(row.get(key), d)


import re

_DASH_RANGE_RE = re.compile(r"(?<=\d)-(?=\d)")


def fix_dash(s):
    """Replace a hyphen-minus between two digits (numeric range, e.g. from an
    upstream R-formatted 'median [q1-q3]' string) with an en dash."""
    if s is None:
        return s
    return _DASH_RANGE_RE.sub(EN_DASH, str(s))


def model_label(m):
    return MODEL_LABELS.get(m, m)


def sort_levels(rows, var_key="variable", level_key_name="level"):
    order = []
    for r in rows:
        if r[var_key] not in order:
            order.append(r[var_key])

    def level_key(v):
        x = num(v)
        return (0, x) if x is not None else (1, str(v))

    return sorted(rows, key=lambda r: (order.index(r[var_key]), level_key(r[level_key_name])))


# ---------------------------------------------------------------------------
# docx three-line table style (top rule, header rule, bottom rule, no
# vertical lines). Arial 9-10 pt. Title above, footnote below.
# ---------------------------------------------------------------------------
from docx import Document
from docx.shared import Pt, Cm
from docx.enum.text import WD_ALIGN_PARAGRAPH
from docx.enum.section import WD_ORIENT, WD_SECTION
from docx.oxml.ns import qn
from docx.oxml import OxmlElement


def set_cell_border(cell, edge, sz=8, color="000000", val="single"):
    tc = cell._tc
    tcPr = tc.get_or_add_tcPr()
    tcBorders = tcPr.find(qn("w:tcBorders"))
    if tcBorders is None:
        tcBorders = OxmlElement("w:tcBorders")
        tcPr.append(tcBorders)
    tag = f"w:{edge}"
    element = tcBorders.find(qn(tag))
    if element is None:
        element = OxmlElement(tag)
        tcBorders.append(element)
    element.set(qn("w:val"), val)
    element.set(qn("w:sz"), str(sz))
    element.set(qn("w:space"), "0")
    element.set(qn("w:color"), color)


def clear_cell_borders(cell):
    for edge in ("top", "bottom", "left", "right", "insideH", "insideV"):
        set_cell_border(cell, edge, sz=0, val="nil")


def new_manuscript_document():
    doc = Document()
    style = doc.styles["Normal"]
    style.font.name = "Arial"
    style.font.size = Pt(9.5)
    for section in doc.sections:
        section.left_margin = Cm(2)
        section.right_margin = Cm(2)
    return doc


def add_title(doc, text):
    p = doc.add_paragraph()
    run = p.add_run(text)
    run.bold = True
    run.font.size = Pt(10)
    run.font.name = "Arial"
    return p


def add_footnote(doc, text):
    p = doc.add_paragraph()
    run = p.add_run(text)
    run.italic = True
    run.font.size = Pt(8)
    run.font.name = "Arial"
    return p


def add_three_line_table(doc, headers, rows):
    """rows: list of lists of strings, same length as headers."""
    table = doc.add_table(rows=1, cols=len(headers))
    table.autofit = True
    hdr_cells = table.rows[0].cells
    for i, h in enumerate(headers):
        hdr_cells[i].text = str(h)
        for p in hdr_cells[i].paragraphs:
            p.alignment = WD_ALIGN_PARAGRAPH.LEFT
            for r in p.runs:
                r.bold = True
                r.font.size = Pt(9)
                r.font.name = "Arial"
        clear_cell_borders(hdr_cells[i])
    for row in rows:
        cells = table.add_row().cells
        for i, v in enumerate(row):
            cells[i].text = "" if v is None else str(v)
            for p in cells[i].paragraphs:
                for r in p.runs:
                    r.font.size = Pt(9)
                    r.font.name = "Arial"
            clear_cell_borders(cells[i])
    # three-line borders: top rule above header, rule below header, rule below last row
    for cell in table.rows[0].cells:
        set_cell_border(cell, "top", sz=14)
        set_cell_border(cell, "bottom", sz=6)
    for cell in table.rows[-1].cells:
        set_cell_border(cell, "bottom", sz=14)
    return table


def set_landscape(section, landscape=True):
    w, h = section.page_width, section.page_height
    if (landscape and w < h) or (not landscape and w > h):
        section.page_width, section.page_height = h, w
    section.orientation = WD_ORIENT.LANDSCAPE if landscape else WD_ORIENT.PORTRAIT


def start_section(doc, landscape):
    """Start a new section (new page) with the given orientation."""
    sec = doc.add_section(WD_SECTION.NEW_PAGE)
    set_landscape(sec, landscape)
    sec.left_margin = Cm(2)
    sec.right_margin = Cm(2)
    return sec


def build_table_doc(title, headers, rows, footnote, landscape=False):
    doc = new_manuscript_document()
    if landscape:
        set_landscape(doc.sections[0], True)
    add_title(doc, title)
    add_three_line_table(doc, headers, rows)
    if footnote:
        add_footnote(doc, footnote)
    return doc


def append_table_to_doc(doc, title, headers, rows, footnote, new_page=True):
    if new_page and len(doc.paragraphs) > 0:
        doc.add_page_break()
    add_title(doc, title)
    add_three_line_table(doc, headers, rows)
    if footnote:
        add_footnote(doc, footnote)


# ---------------------------------------------------------------------------
# xlsx: one sheet per table.
# ---------------------------------------------------------------------------
from openpyxl import Workbook
from openpyxl.styles import Font


def _safe_sheet_name(name, used):
    base = name[:31]
    candidate = base
    i = 1
    while candidate in used:
        suffix = f"_{i}"
        candidate = base[: 31 - len(suffix)] + suffix
        i += 1
    used.add(candidate)
    return candidate


def write_workbook(spec_list, out_path):
    """spec_list: list of (sheet_name, headers, rows). rows are raw values
    (numbers preferred where possible) for spreadsheet usability."""
    wb = Workbook()
    wb.remove(wb.active)
    used = set()
    for name, headers, rows in spec_list:
        sheet_name = _safe_sheet_name(name, used)
        ws = wb.create_sheet(title=sheet_name)
        ws.append(list(headers))
        for c in ws[1]:
            c.font = Font(bold=True)
        for row in rows:
            ws.append(list(row))
    wb.save(out_path)
