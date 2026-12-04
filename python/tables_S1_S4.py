"""Supplementary Tables S1-S4, as one Word document and as CSV files.

S1  Components of the adversity count
S2  Childhood predictors: definitions, prevalence, and overlap with the adversity count
S3  Comparison of participants with and without adult outcome data
S4  Agreement between linear and logistic models

Inputs   tables/tableS1_components.csv, tableS1_items.csv, tableS2_predictors.csv,
         tableS3_attrition.csv, tableS4_linear_logistic.csv
Outputs  supplementary_tables/Supplementary_Tables_S1_S4.docx, TableS1.csv ... TableS4.csv
Run      python python/tables_S1_S4.py
"""
import numpy as np
import pandas as pd
from docx.enum.text import WD_ALIGN_PARAGRAPH

import tables_common as T
from paths import SUPPLEMENT_DIR, TABLE_DIR
from tables_common import ci, nolead, num, pval


def read(name):
    return pd.read_csv(TABLE_DIR / f"{name}.csv")


def write_csv(header, rows, name):
    pd.DataFrame(rows, columns=header).to_csv(SUPPLEMENT_DIR / f"{name}.csv", index=False)


SUPPLEMENT_DIR.mkdir(parents=True, exist_ok=True)

# Definitions of the predictors, in the order of Figure 2a. Their names are read from the result tables.
PREDICTORS = [
    ("p_poverty", "Household income below the federal poverty level"),
    ("p_bullied",
     "Particular object of mockery, physical attacks, or threats by peers or siblings, at home, at school, or elsewhere"),
    ("p_lax_supervision", "Inadequate supervision or control by the resident parent(s)"),
    ("p_parent_no_hs", "One or both resident parents did not graduate from high school"),
    ("p_single_parent", "Lived with a single parent during the past 3 months"),
    ("p_deviant_peers",
     "Spends time with peers who are often in trouble, disruptive, or disrespectful to adults, or who drink or steal "
     "(top 20% within assessment and sex)"),
    ("p_amer_indian", "American Indian (vs. White or Black)"),
    ("p_harsh_discipline",
     "Harsh, restrictive, or physical parenting by either resident parent, leading to severe or inappropriate punishment"),
    ("p_no_confidant", "No best friend or peer confidant in the past year"),
    ("p_female", "Female"),
]
OUTCOMES = [("o_no_any_dx", "No psychiatric disorder"), ("o_no_subst_dx", "No substance use disorder"),
            ("o_no_felony", "No felony charge")]
SCORES = [("A3_2x2_w1", "Wave-1 2×2"), ("A2_2x2_cum", "Whole-childhood 2×2"),
          ("A1_copeland", "Copeland classification"), ("R4_resid_anchored_bin", "Dichotomized anchored residual"),
          ("R3_resid_anchored", "Anchored residual"), ("R5_resid_cumulative", "Whole-childhood residual"),
          ("R1_resid", "Wave-1 residual"), ("R2_resid_bin", "Dichotomized wave-1 residual"),
          ("N2_nodx_w1", "Wave-1 no-diagnosis"), ("N1_nodx_cum", "Whole-childhood no-diagnosis")]
DICHOTOMOUS = {"A3_2x2_w1", "A2_2x2_cum", "A1_copeland", "R4_resid_anchored_bin", "R2_resid_bin", "N2_nodx_w1",
               "N1_nodx_cum"}
COMPONENTS = ["threat", "dep", "loss", "unpredict", "other", "pov"]
COMPONENT_SHORT = {"threat": "Threat", "dep": "Deprivation", "loss": "Loss", "unpredict": "Unpredictability",
                   "other": "Other", "pov": "Poverty"}
NUMBER_WORD = {1: "One", 2: "Two", 3: "Three", 4: "Four", 5: "Five", 6: "Six", 7: "Seven", 8: "Eight", 9: "Nine"}

# ------------------------------------------------------------------ Table S1
components = read("tableS1_components")
items = read("tableS1_items")
total = components[components.variable == "totalsum"].iloc[0]
components = components[components.variable != "totalsum"]          # ordered by share of the mean count
assert abs(components.pct_of_total_mean.sum() - 100) < 1e-6

s1 = []
for _, c in components.iterrows():
    its = items[items.component == c.variable]
    k = len(its)
    s1.append([f"{c.component} ({k} item{'s' if k > 1 else ''}; observed range 0–{int(c.max_observed)})",
               num(c.pct_ge1, 1), f"{num(c.weighted_mean)} ({num(c.weighted_sd)})", num(c.pct_of_total_mean, 1)])
    for _, it in its.iterrows():
        s1.append(["      " + it.description, num(it.weighted_pct, 1), "", ""])
s1.append([f"Adversity count (sum of the six components; observed range 0–{int(total.max_observed)})",
           num(total.pct_ge1, 1), f"{num(total.weighted_mean)} ({num(total.weighted_sd)})", "100.0"])
S1_HEADER = ["Component and item", "Weighted %", "M (SD)", "Share of mean count, %"]
write_csv(S1_HEADER, s1, "TableS1")
n_never_endorsed = int((items.n_endorsed == 0).sum())
S1_NOTE = (
    f"Note. N = {int(total.n):,}. The adversity count is the sum of the six components at the first assessment, and each "
    "component is the number of its items endorsed (each item scored 0 or 1); item composition was verified against "
    "the component scores for every participant. For components, the weighted percentage is the percentage of youth "
    "with at least one item endorsed, M (SD) is the weighted mean and standard deviation of the component score, and "
    f"share is the component’s weighted mean as a percentage of the mean adversity count ({num(total.weighted_mean)}). "
    "For items, the weighted percentage is the percentage of youth for whom the item was endorsed. Items were assessed "
    "with the Child and Adolescent Psychiatric Assessment at the first assessment; reference periods differ by item "
    "(e.g., the preceding 3 months for most psychosocial risk factors and the youth’s lifetime for traumatic "
    "events). “Moved four or more times in the past 5 years” contributes to both the deprivation and the "
    "unpredictability components. The poverty component is a single indicator of low socioeconomic status; household "
    "income below the federal poverty level is also an item of the deprivation component. "
    f"{NUMBER_WORD[n_never_endorsed]} items were not endorsed by any participant at the first assessment (change in "
    "parent structure is defined relative to a previous assessment). SMFQ = Short Mood and Feelings Questionnaire.")

# ------------------------------------------------------------------ Table S2
overlap = read("tableS2_predictors").set_index("variable")
PREDICTOR_LABEL = overlap["predictor"].to_dict()
s2 = []
for v, definition in PREDICTORS:
    r = overlap.loc[v]
    s2.append([PREDICTOR_LABEL[v], definition, f"{int(r.n):,}", num(r.weighted_pct, 1), nolead(r.r_totalsum)]
              + [nolead(r[f"r_{c}"]) for c in COMPONENTS])
S2_HEADER = ["Predictor", "Definition", "n", "Weighted %", "Adversity count"] + [COMPONENT_SHORT[c] for c in COMPONENTS]
write_csv(S2_HEADER, s2, "TableS2")
other_eight = overlap.drop(index=["p_poverty", "p_parent_no_hs"])
largest_other_r = max(abs(other_eight[f"r_{c}"]).max() for c in COMPONENTS)
income_item = items[items.item == "apoverty"].iloc[0]
n_income_missing = int(total.n - overlap.loc["p_poverty", "n"])
S2_NOTE = (
    "Note. Predictors were coded as present (1) or absent (0) at the first assessment from the Child and Adolescent "
    "Psychiatric Assessment, combining parent and youth reports. Weighted % is the percentage of youth for whom the "
    "predictor was present. Values in the last seven columns are weighted Pearson correlations between the predictor "
    "and the adversity count or component score (Table S1). Household poverty is the same indicator as the "
    "household-income item of the deprivation component and, with parental education, is one of the three indicators "
    "that define the poverty (low socioeconomic status) component; for the other eight predictors, the largest "
    f"correlation with any component was r = {nolead(largest_other_r)}. n differs across predictors because of "
    f"missing data. The {n_income_missing} youth with missing household income were scored as not endorsing the "
    "household-income item of the adversity count and are excluded from the household poverty predictor, so its "
    f"prevalence differs between Table S1 ({num(income_item.weighted_pct, 1)}%) and this table "
    f"({num(overlap.loc['p_poverty', 'weighted_pct'], 1)}%).")

# ------------------------------------------------------------------ Table S3
attrition = read("tableS3_attrition").set_index("variable")
S3_ROWS = [("female", "Female, %"), ("p_poverty", "Household income below the federal poverty level, %"),
           ("jage", "Age at first assessment, years, M (SD)"), ("totalsum", "Adversity count, M (SD)"),
           ("mh_total", "Wave-1 symptom burden, M (SD)"), ("dx_w1", "Diagnosis at first assessment, %"),
           ("dx_child", "Diagnosis at any childhood assessment, %"),
           ("n_assessments", "Childhood assessments completed, M (SD)"),
           ("race3", "Race and ethnicity"), ("race3_0", "White, %"), ("race3_1", "Black, %"),
           ("race3_2", "American Indian, %")]
n_with, n_without = int(attrition.loc["female", "n_with"]), int(attrition.loc["female", "n_without"])
s3 = []
for v, label in S3_ROWS:
    r = attrition.loc[v]
    if v == "race3":
        s3.append([label, "", "", f"F = {num(r.stat)}", f"{num(r.df)}, {num(r.df2)}", pval(r.p)])
        continue
    if label.endswith("%"):
        with_, without_ = num(r.with_adult, 1), num(r.without_adult, 1)
    else:
        with_ = f"{num(r.with_adult)} ({num(r.sd_with)})"
        without_ = f"{num(r.without_adult)} ({num(r.sd_without)})"
    if v.startswith("race3_"):
        s3.append(["      " + label, with_, without_, "", "", ""])
    else:
        s3.append([label, with_, without_, f"t = {num(r.stat)}", str(int(r.df)), pval(r.p)])
S3_HEADER = ["Characteristic", f"With adult data (n = {n_with:,})", f"Without adult data (n = {n_without})",
             "Test statistic", "df", "p"]
write_csv(S3_HEADER, s3, "TableS3")
poverty = attrition.loc["p_poverty"]
S3_NOTE = (
    "Note. Values are weighted percentages or weighted means (standard deviations). Participants with adult data "
    "completed an adult interview; those without did not. Differences were tested with design-based t tests and, "
    "for race and ethnicity, a Rao–Scott design-adjusted F test; positive t values indicate higher values among "
    "participants with adult data. Household poverty was available for "
    f"{int(poverty.n_with):,} participants with adult data and {int(poverty.n_without)} without. Childhood "
    "assessments are those completed at ages 9 to 16 with a youth-reported symptom count. Diagnoses follow the rule "
    "used for the resilience scores (Methods).")

# ------------------------------------------------------------------ Table S4
models = read("tableS4_linear_logistic")
assert len(models) == 100


def s4_row(label, r):
    return ["      " + label, f"{int(r.n):,}", ci(r.beta, r.ci_lo, r.ci_hi), pval(r.p_linear),
            ci(r["or"], r.or_lo, r.or_hi), pval(r.p_logistic)]


s4 = [["A. Dichotomous resilience scores regressed on each childhood predictor", "", "", "", "", ""]]
panel_a = models[models.role == "resilience_outcome"].set_index(["spec", "var"])
for spec, score_label in SCORES:
    if spec not in DICHOTOMOUS:
        continue
    s4.append([score_label, " ", "", "", "", ""])
    for v, _ in PREDICTORS:
        s4.append(s4_row(PREDICTOR_LABEL[v], panel_a.loc[(spec, v)]))
s4.append(["B. Dichotomous adult outcomes regressed on each resilience score", "", "", "", "", ""])
panel_b = models[models.role == "resilience_predictor"].set_index(["var", "spec"])
for outcome, outcome_label in OUTCOMES:
    s4.append([outcome_label, " ", "", "", "", ""])
    for spec, score_label in SCORES:
        s4.append(s4_row(score_label, panel_b.loc[(outcome, spec)]))
assert sum(1 for r in s4 if r[1].strip()) == 100
S4_HEADER = ["Association", "n", "Linear β [95% CI]", "p", "Logistic OR [95% CI]", "p"]
write_csv(S4_HEADER, s4, "TableS4")

n_same_sign = int(models.same_sign.sum())
n_same_significance = int(models.same_significance.sum())
r_beta_log_or = float(np.corrcoef(models.beta, models.log_or)[0, 1])
disagreements = "; ".join(
    f"{PREDICTOR_LABEL.get(r['var'], dict(OUTCOMES).get(r['var']))} with the {dict(SCORES)[r.spec]}: "
    f"linear p = {pval(r.p_linear)}, logistic p = {pval(r.p_logistic)}"
    for _, r in models[~models.same_significance].iterrows())
S4_NOTE = (
    "Note. The table lists the 100 associations in which the dependent variable was dichotomous: seven dichotomous "
    "resilience scores with each of ten childhood predictors (Panel A) and three dichotomous adult outcomes with each "
    "of ten resilience scores (Panel B). Linear β is the standardized coefficient from the weighted linear model "
    "used in the main analyses, in which the dichotomous variable was entered as a standardized indicator. OR is the "
    "odds ratio from a weighted logistic model of the same dichotomous variable, per standard deviation of the other "
    "variable. Both models adjusted for age and sex (sex was omitted when it was the predictor), and confidence "
    "intervals and p values are design-based. Adult outcomes are scored so that higher values indicate better "
    f"functioning. The two models agreed in direction for {n_same_sign} of 100 associations and in statistical "
    f"significance (p < .05) for {n_same_significance} of 100 ({disagreements}); β and log OR correlated "
    f"r = {nolead(r_beta_log_or)}.")

# ---------------------------------------------------------------- Word ------
doc = T.new_document()
T.para(doc, "Supplementary Tables S1–S4", bold=True, align=WD_ALIGN_PARAGRAPH.CENTER, after=10)

T.heading(doc, "Table S1", "Components of the Adversity Count")
T.table(doc, S1_HEADER, s1, [5.6, 1.1, 1.3, 1.4], size=8.5, repeat_header=True)
T.note(doc, S1_NOTE)
doc.add_page_break()

T.heading(doc, "Table S2", "Childhood Predictors: Definitions, Prevalence, and Overlap With the Adversity Count")
tb = T.table(doc, S2_HEADER, s2, [1.75, 3.1, 0.5, 0.65, 0.7] + [0.45, 0.6, 0.4, 0.75, 0.4, 0.5], size=8,
             left_cols=(0, 1))
T.spanning_header(tb, [(4, 10, "Correlation (r) with")])
T.note(doc, S2_NOTE)
doc.add_page_break()

T.heading(doc, "Table S3", "Comparison of Participants With and Without Adult Outcome Data")
T.table(doc, S3_HEADER, s3, [3.6, 1.6, 1.6, 1.1, 0.9, 0.6], size=9)
T.note(doc, S3_NOTE)
doc.add_page_break()

T.heading(doc, "Table S4", "Agreement Between Linear and Logistic Models")
T.table(doc, S4_HEADER, s4, [3.6, 0.7, 1.8, 0.7, 1.8, 0.7], size=8.5, repeat_header=True)
T.note(doc, S4_NOTE)

out = SUPPLEMENT_DIR / "Supplementary_Tables_S1_S4.docx"
doc.save(str(out))
print("Wrote", out)
