"""Supplementary Tables S5-S7, as one Word document and as CSV files.

S5  Composition of each resilience score
S6  Adjusted percentage of variance in adult outcomes explained by each score and benchmark model
S7  Sensitivity of the 2x2 classifications to the adversity threshold

Inputs   tables/composition.csv, adult_variance_explained.csv, adult_variance_summary.csv,
         adult_multivariate.csv, threshold_summary.csv, threshold_kappa.csv,
         threshold_four_group.csv, threshold_four_group_means.csv, threshold_conclusions.csv
Outputs  supplementary_tables/Supplementary_Tables_S5_S7.docx, TableS5.csv, TableS6.csv,
         TableS7A.csv, TableS7B.csv
Run      python python/tables_S5_S7.py
"""
import pandas as pd
from docx.enum.text import WD_ALIGN_PARAGRAPH

import tables_common as T
from paths import SUPPLEMENT_DIR, TABLE_DIR
from tables_common import ci, nolead, num, pval


def read(name):
    return pd.read_csv(TABLE_DIR / f"{name}.csv")


SUPPLEMENT_DIR.mkdir(parents=True, exist_ok=True)

# ------------------------------------------------------------------ Table S5
composition = read("composition").set_index("spec")
S5_ROWS = [("R1_resid", "Wave-1 residual"), ("R5_resid_cumulative", "Whole-childhood residual"),
           ("R3_resid_anchored", "Anchored residual"), ("R2_resid_bin", "Dichotomized wave-1 residual"),
           ("R4_resid_anchored_bin", "Dichotomized anchored residual"), ("A1_copeland", "Copeland classification"),
           ("A2_2x2_cum", "Whole-childhood 2×2"), ("A3_2x2_w1", "Wave-1 2×2"),
           ("N1_nodx_cum", "Whole-childhood no-diagnosis"), ("N2_nodx_w1", "Wave-1 no-diagnosis")]
s5 = pd.DataFrame([{"Score": label,
                    "Adversity, β [95% CI]": ci(r.w_adversity, r.adv_lo, r.adv_hi),
                    "Low symptom burden, β [95% CI]": ci(r.w_symptoms, r.sx_lo, r.sx_hi),
                    "R²": "1.000" if r.r2 > 0.9995 else nolead(r.r2, 3)}
                   for label, r in ((label, composition.loc[spec]) for spec, label in S5_ROWS)])
s5.to_csv(SUPPLEMENT_DIR / "TableS5.csv", index=False)
S5_NOTE = (
    "Note. Values are coefficients (95% CIs) from a weighted least-squares regression of each standardized score on "
    "standardized adversity and reverse-scored symptom burden, with no other covariates and with symptom burden "
    "measured over the window used to construct the score, together with the R² of that regression. Positive "
    "coefficients indicate that greater exposure or fewer symptoms, respectively, increased the resilience score. "
    "Confidence intervals for the two continuous in-sample residuals are degenerate because these scores are exact "
    "linear combinations of the two components. The Copeland classification was derived from a different adversity "
    "index and caseness criterion, so its composition values understate the extent to which it reflects symptoms. "
    "The anchored residual is not an exact linear combination of the two components because youth with no adversity "
    "were assigned a value of 0 (Supplementary Methods).")

# ------------------------------------------------------------------ Table S6
by_outcome = read("adult_variance_explained")
means = read("adult_variance_summary")
joint = read("adult_multivariate")
COLUMNS = [("Adversity + symptoms, separate", "Both"), ("Symptoms alone", "Symptoms"),
           ("R5_resid_cumulative", "Residual"), ("N1_nodx_cum", "No-dx"), ("A2_2x2_cum", "2×2"),
           ("A1_copeland", "Copeland"), ("Adversity alone", "Adversity")]
OUTCOME_ROWS = [("o_no_emo_sx", "Low emotional symptoms"), ("o_safety", "Safety and low risky behavior"),
                ("o_no_any_dx", "No psychiatric disorder"), ("o_health", "Physical health"),
                ("o_wealth", "Financial and educational attainment"), ("o_social", "Interpersonal functioning"),
                ("o_no_felony", "No felony charge"), ("o_no_subst_dx", "No substance use disorder")]


def cell(outcome, model, column):
    return by_outcome[(by_outcome.outcome == outcome) & (by_outcome.model == model)][column].iloc[0]


s6 = []
for outcome, label in OUTCOME_ROWS:
    row = {"Outcome": label, "n": f"{int(cell(outcome, 'Symptoms alone', 'n')):,}"}
    for model, short in COLUMNS:
        row[short] = num(cell(outcome, model, "adj_delta_r2"))
    s6.append(row)
row = {"Outcome": "Mean", "n": ""}
for model, short in COLUMNS:
    row[short] = num(means[means.model == model].mean_adj_delta_r2.iloc[0])
s6.append(row)
row = {"Outcome": "Pillai’s trace (partial)", "n": f"{int(joint.n.iloc[0]):,}"}
for model, short in COLUMNS:
    row[short] = nolead(joint[joint.model == model].pillai_partial.iloc[0], 3)
s6.append(row)
s6 = pd.DataFrame(s6)
s6.to_csv(SUPPLEMENT_DIR / "TableS6.csv", index=False)

wald_p = {model: joint[joint.model == model].p_joint_wald.iloc[0] for model, _ in COLUMNS}
assert all(p < .001 for model, p in wald_p.items() if model != "A2_2x2_cum")
n_felony_copeland = int(cell("o_no_felony", "A1_copeland", "n"))
S6_NOTE = (
    "Note. Values are weighted increments in adjusted R² (%) over a model including age and sex: the adjusted R² "
    "of the model that adds the score or benchmark predictors minus the adjusted R² of the model with age and sex "
    "alone, fit to the same participants. Adjusted R² penalizes each model for its number of predictors, so a "
    "negative value indicates that a score explained less variance than would be expected for a predictor unrelated "
    "to the outcome. Pillai’s trace is from a weighted multivariate analysis of variance controlling for age and "
    f"sex among participants with complete outcome data (n = {int(joint.n.iloc[0])}); for single-predictor models, it "
    "equals the squared canonical correlation. Both = adversity and symptom burden entered as separate predictors; "
    "No-dx = no-diagnosis classification. The residual, no-diagnosis, and 2×2 scores were computed from "
    "whole-childhood measures; the Copeland classification was taken as published (felony data available for "
    f"n = {n_felony_copeland}). Design-based joint Wald tests across the eight outcomes were significant at p < .001 "
    f"for all models except the whole-childhood 2×2 classification (p = {pval(wald_p['A2_2x2_cum'])}); because these "
    "tests are design-based and sensitive to associations concentrated in individual outcomes, their significance "
    "need not track the magnitude of Pillai’s trace (e.g., the Copeland and 2×2 classifications). Results for the "
    "remaining six scores are reported in Figure S3.")

# ------------------------------------------------------------------ Table S7
summary = read("threshold_summary")
kappa = read("threshold_kappa")
four_group = read("threshold_four_group")
group_means = read("threshold_four_group_means")
conclusions = read("threshold_conclusions")
WINDOWS = [("wave 1", "Wave-1 2×2"), ("whole childhood", "Whole-childhood 2×2")]
THRESHOLDS = [1, 2, 3, 4]
assert set(summary.wald_df1) == {8} and len(set(summary.wald_df2)) == 1
WALD_DF2 = int(summary.wald_df2.iloc[0])


def at(window, threshold):
    return summary[(summary.window == window) & (summary.threshold == threshold)].iloc[0]


def kappa_with(window, threshold, other):
    k = kappa[(kappa.window == window) & (kappa.threshold == threshold) & (kappa["with"] == other)].kappa.iloc[0]
    return nolead(k)


# Upper panel: each 2x2 classification at each threshold. Rows without a function are section rows.
ROWS_A = [
    ("Prevalence", None),
    ("Met the adversity threshold, %", lambda r, w, h: num(r.pct_exposed, 1)),
    ("Classified as resilient, % [95% CI]",
     lambda r, w, h: f"{num(r.pct_resilient, 1)} [{num(r.pct_lo, 1)}, {num(r.pct_hi, 1)}]"),
    ("Agreement with other classifications (κ)", None),
    ("Wave-1 no-diagnosis", lambda r, w, h: kappa_with(w, h, "N2_nodx_w1")),
    ("Whole-childhood no-diagnosis", lambda r, w, h: kappa_with(w, h, "N1_nodx_cum")),
    ("Dichotomized wave-1 residual", lambda r, w, h: kappa_with(w, h, "R2_resid_bin")),
    ("Dichotomized anchored residual", lambda r, w, h: kappa_with(w, h, "R4_resid_anchored_bin")),
    ("Copeland classification", lambda r, w, h: kappa_with(w, h, "A1_copeland")),
    ("Other 2×2 at the same threshold", lambda r, w, h: kappa_with(w, h, "other_2x2_same_threshold")),
    ("Composition", None),
    ("Adversity, β [95% CI]", lambda r, w, h: ci(r.w_adversity, r.adv_lo, r.adv_hi)),
    ("Low symptom burden, β [95% CI]", lambda r, w, h: ci(r.w_symptoms, r.sx_lo, r.sx_hi)),
    ("R²", lambda r, w, h: nolead(r.r2_composition, 3)),
    ("Childhood predictors", None),
    ("Significant predictors, of 10 (positive / negative)",
     lambda r, w, h: f"{int(r.n_pred_sig)} ({int(r.n_pred_sig_pos)} / {int(r.n_pred_sig_neg)})"),
    ("Household poverty, β [95% CI]", lambda r, w, h: ci(r.poverty_beta, r.poverty_lo, r.poverty_hi)),
    ("Household poverty, p", lambda r, w, h: pval(r.poverty_p)),
    ("Adult outcomes", None),
    ("Mean adjusted ΔR² across eight outcomes, %", lambda r, w, h: num(r.mean_adj_delta_r2)),
    ("Range of adjusted ΔR², %", lambda r, w, h: f"{num(r.min_adj_delta_r2)} to {num(r.max_adj_delta_r2)}"),
    ("Pillai’s trace (partial)", lambda r, w, h: nolead(r.pillai_partial, 3)),
    (f"Joint Wald F(8, {WALD_DF2})", lambda r, w, h: num(r.wald_F)),
    ("Joint Wald p", lambda r, w, h: pval(r.p_joint_wald)),
]
s7a_header = ["Result"] + [f"{label}, ≥{h}" for _, label in WINDOWS for h in THRESHOLDS]
s7a = [[label] + ["" if fn is None else fn(at(w, h), w, h) for w, _ in WINDOWS for h in THRESHOLDS]
       for label, fn in ROWS_A]
pd.DataFrame(s7a, columns=s7a_header).to_csv(SUPPLEMENT_DIR / "TableS7A.csv", index=False)

ABBREVIATION = {"Peer victimization": "PV", "Household poverty": "HP", "Single-parent household": "SP"}


def conclusion(h):
    return conclusions[conclusions.threshold == h].iloc[0]


def composite(h):
    return four_group[(four_group.threshold == h) & (four_group.outcome == "composite")].iloc[0]


def composite_mean(h, group):
    r = group_means[(group_means.threshold == h) & (group_means.group == group)].iloc[0]
    return ci(r["mean"], r["lo"], r["hi"])


composites = four_group[four_group.outcome == "composite"]
assert composites.df2.nunique() == 1 and (composites.p_four_vs_binary < .001).all()
COMPOSITE_DF2 = int(composites.df2.iloc[0])
COMPOSITE_N = int(composites.n.iloc[0])

# Lower panel: both 2x2 classifications at the same threshold.
ROWS_B = [
    ("Conclusions across the ten operationalizations", None),
    ("Predictors significant under all ten scores", lambda h: str(int(conclusion(h).n_pred_sig_all_ten))),
    ("Predictors significant in opposite directions",
     lambda h: f"{int(conclusion(h).n_pred_sig_both_directions)} ("
               + ", ".join(ABBREVIATION[x] for x in conclusion(h).reversing_predictors.split("; ")) + ")"),
    ("Four groups versus the binary classification (whole childhood)", None),
    ("n: low adversity, no diagnosis", lambda h: str(int(composite(h).n_low_nodx))),
    ("n: high adversity, no diagnosis (resilient)", lambda h: str(int(composite(h).n_high_nodx))),
    ("n: low adversity, diagnosis", lambda h: str(int(composite(h).n_low_dx))),
    ("n: high adversity, diagnosis", lambda h: str(int(composite(h).n_high_dx))),
    ("Composite functioning, classified resilient, M [95% CI]", lambda h: composite_mean(h, "Classified resilient")),
    ("Composite functioning, classified not resilient, M [95% CI]",
     lambda h: composite_mean(h, "Classified not resilient")),
    ("Mean adjusted ΔR², binary classification, %", lambda h: num(conclusion(h).mean_adj_dr2_binary)),
    ("Mean adjusted ΔR², four groups, %", lambda h: num(conclusion(h).mean_adj_dr2_four)),
    ("Gain from modeling four groups, percentage points", lambda h: num(conclusion(h).gain)),
    ("Outcomes improved by four groups (p < .05), of 8", lambda h: str(int(conclusion(h).n_outcomes_sig))),
    ("Wald F across the eight outcomes, range",
     lambda h: f"{num(conclusion(h).wald_F_min, 1)} to {num(conclusion(h).wald_F_max, 1)}"),
    ("Composite: adjusted ΔR², binary classification, %", lambda h: num(composite(h).adj_dr2_binary)),
    ("Composite: adjusted ΔR², four groups, %", lambda h: num(composite(h).adj_dr2_four)),
    (f"Composite: Wald F(2, {COMPOSITE_DF2}), four groups vs. binary",
     lambda h: num(composite(h).wald_F_four_vs_binary, 1)),
]
s7b_header = ["Result"] + [f"≥{h}" for h in THRESHOLDS]
s7b = [[label] + ["" if fn is None else fn(h) for h in THRESHOLDS] for label, fn in ROWS_B]
pd.DataFrame(s7b, columns=s7b_header).to_csv(SUPPLEMENT_DIR / "TableS7B.csv", index=False)

S7_NOTE = (
    "Note. The wave-1 and whole-childhood 2×2 classifications were recomputed with exposure defined as at least "
    "one, three, or four adversities; at least two is the threshold used in the main analyses (reference). All "
    "estimates are weighted and were obtained with the models used in the main analyses. Confidence intervals for "
    "prevalence are design-based and computed on the logit scale. κ = Cohen’s κ computed with the sampling "
    "weights. Composition values are coefficients from a weighted regression of the standardized classification on "
    "standardized adversity and reverse-scored symptom burden. Predictor associations are standardized coefficients "
    "adjusted for age and sex. Adjusted ΔR² is the increment in adjusted R² over a model including age and "
    "sex; Pillai’s trace and the design-based joint Wald test are from participants with complete outcome data "
    f"(n = {int(summary.n_multivariate.iloc[0])}). In the lower panel, both 2×2 classifications were moved to the same "
    "threshold and the other eight scores were unchanged; HP = household poverty; PV = peer victimization; "
    "SP = single-parent household. The four groups cross the adversity threshold with whole-childhood diagnosis; "
    "Wald tests (2 numerator df) compare the four-group model with the binary classification, and all composite "
    "tests were significant at p < .001. Composite functioning is the mean of the eight standardized outcomes among "
    f"participants with an adult interview (n = {COMPOSITE_N:,}). The Copeland classification has a fixed published "
    "definition and was not recomputed.")

# ---------------------------------------------------------------- Word ------
doc = T.new_document()
T.para(doc, "Supplementary Tables S5–S7", bold=True, align=WD_ALIGN_PARAGRAPH.CENTER, after=10)

T.heading(doc, "Table S5", "Composition of Each Resilience Score")
T.table(doc, list(s5.columns), s5.values.tolist(), [2.9, 2.1, 2.3, 0.9], size=9.5)
T.note(doc, S5_NOTE)
doc.add_page_break()

T.heading(doc, "Table S6",
          "Adjusted Percentage of Variance in Age-30 Outcomes Explained by Each Score and Benchmark Model")
T.table(doc, list(s6.columns), s6.values.tolist(), [2.9, 0.6] + [0.8] * 7, size=9.5)
T.note(doc, S6_NOTE)
doc.add_page_break()

T.heading(doc, "Table S7", "Sensitivity of the 2×2 Classifications to the Adversity Threshold")
threshold_header = [f"≥{h}" + (" (ref.)" if h == 2 else "") for h in THRESHOLDS]
tb = T.table(doc, ["Result"] + threshold_header * len(WINDOWS), s7a, [2.6] + [0.85] * 8, size=7.5)
T.spanning_header(tb, [(1, 4, WINDOWS[0][1]), (5, 8, WINDOWS[1][1])])
T.para(doc, "", after=2)
T.table(doc, ["Result, by threshold (both 2×2 classifications at the same threshold)"] + threshold_header, s7b,
        [4.4] + [1.25] * 4, size=7.5)
T.note(doc, S7_NOTE)

out = SUPPLEMENT_DIR / "Supplementary_Tables_S5_S7.docx"
doc.save(str(out))
print("Wrote", out)
