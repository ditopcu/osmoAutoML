"""Recalibration coefficients on the full primary set.

src/05_additional.R estimates the performance of a linear recalibration
(reference ~ prediction) by cross-validation, but does not store the
coefficients. This step fits the same linear model once on all samples of the
primary set and writes intercept and slope with 95% confidence intervals.

Usage (from the project root):
  python src/05b_recalibration_coefficients.py --variant all_samples
Output: output/<variant>/tables/recalibration_coefficients.csv
"""
import argparse
from pathlib import Path

import pandas as pd
import statsmodels.api as sm

ROOT = Path(__file__).resolve().parents[1]


def main(variant):
    pred = pd.read_csv(ROOT / "data" / "processed" / variant / "predictions.csv")
    pred = pred[pred["in_s_all"].astype(str).str.upper() == "TRUE"]
    rows = []
    for model, d in pred.groupby("model", sort=True):
        d = d.dropna(subset=["reference", "prediction"])
        fit = sm.OLS(d["reference"], sm.add_constant(d["prediction"])).fit()
        ci = fit.conf_int(alpha=0.05)
        rows.append({
            "model": model, "n": len(d),
            "intercept": fit.params["const"], "intercept_lower": ci.loc["const", 0], "intercept_upper": ci.loc["const", 1],
            "slope": fit.params["prediction"], "slope_lower": ci.loc["prediction", 0], "slope_upper": ci.loc["prediction", 1],
            "note": "lm(reference ~ prediction) on all samples of the primary set",
        })
    out = ROOT / "output" / variant / "tables" / "recalibration_coefficients.csv"
    pd.DataFrame(rows).to_csv(out, index=False)
    print(pd.DataFrame(rows).drop(columns="note").round(3).to_string(index=False))
    print(f"written {out}")


if __name__ == "__main__":
    ap = argparse.ArgumentParser()
    ap.add_argument("--variant", required=True)
    main(ap.parse_args().variant)
