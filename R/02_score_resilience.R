# ---------------------------------------------------------------------------
# 02_score_resilience.R
# Purpose  Compute the ten resilience scores from one set of childhood inputs:
#          adversity at the first assessment (totalsum), symptom burden
#          (mh_total at wave 1, mh_cum across childhood), and diagnosis
#          (dx_w1, dx_child).
# Inputs   `gsms` from 01_build_data.R.
# Outputs  Ten score columns added to `gsms`; SCORES (one row per score);
#          tables/anchored_residual.csv.
# Produces Table 1; Methods: Operationalizations of Resilience;
#          Supplementary Methods: Residual-Based Scores.
#
# Score codes
#   R1_resid               wave-1 residual
#   R2_resid_bin           dichotomized wave-1 residual
#   R3_resid_anchored      anchored residual
#   R4_resid_anchored_bin  dichotomized anchored residual
#   R5_resid_cumulative    whole-childhood residual
#   A1_copeland            Copeland classification
#   A2_2x2_cum             whole-childhood 2x2
#   A3_2x2_w1              wave-1 2x2
#   N1_nodx_cum            whole-childhood no-diagnosis
#   N2_nodx_w1             wave-1 no-diagnosis
# ---------------------------------------------------------------------------

ADVERSITY_THRESHOLD <- 2      # adversities required for "exposed" in the 2x2 classifications
EXTERNAL_D <- 1.04            # Gur et al. (2019), exposure to more than two traumatic events
EXTERNAL_R <- as.numeric(effectsize::d_to_r(EXTERNAL_D))

# Residual of symptoms regressed on adversity (weighted), sign-reversed so
# that higher values indicate fewer symptoms than expected.
residual_score <- function(df, symptoms, adversity = "totalsum") {
  -residuals(lm(reformulate(adversity, response = symptoms), data = df, weights = df$wt2))
}

# Residual from a line whose slope is fixed by the external correlation
# instead of fitted in this sample. Youth with no adversity are assigned 0.
anchored_slope <- function(df, symptoms, adversity = "totalsum") {
  EXTERNAL_R * (sd(df[[symptoms]]) / sd(df[[adversity]]))
}

residual_score_anchored <- function(df, symptoms, adversity = "totalsum") {
  x <- df[[adversity]]; y <- df[[symptoms]]
  b1 <- anchored_slope(df, symptoms, adversity)
  res <- y - ((mean(y) - b1 * mean(x)) + b1 * x)
  res[x == 0] <- 0
  -res
}

# Exposed to at least `threshold` adversities and no diagnosis.
rule_2x2 <- function(df, threshold, diagnosis, adversity = "totalsum") {
  as.integer(df[[adversity]] >= threshold & df[[diagnosis]] == 0)
}

# All ten scores. `adversity` names the adversity count, so the same rules
# can be applied to a recomputed count.
score_all <- function(df, adversity = "totalsum") {
  df$R1_resid              <- residual_score(df, "mh_total", adversity)
  df$R2_resid_bin          <- as.integer(df$R1_resid > 0)
  df$R3_resid_anchored     <- residual_score_anchored(df, "mh_total", adversity)
  df$R4_resid_anchored_bin <- as.integer(df$R3_resid_anchored > 0)
  df$R5_resid_cumulative   <- residual_score(df, "mh_cum", adversity)

  df$A1_copeland <- as.integer(df$res_group == 2)
  df$A2_2x2_cum  <- rule_2x2(df, ADVERSITY_THRESHOLD, "dx_child", adversity)
  df$A3_2x2_w1   <- rule_2x2(df, ADVERSITY_THRESHOLD, "dx_w1", adversity)

  df$N1_nodx_cum <- as.integer(df$dx_child == 0)
  df$N2_nodx_w1  <- as.integer(df$dx_w1 == 0)
  df
}

# `window` is the period over which symptoms and diagnoses are measured and
# selects the symptom variable used when a score's composition is estimated.
SCORES <- tribble(
  ~spec,                   ~label,                           ~family,                 ~window,           ~type,
  "R1_resid",              "wave-1 residual",                "Residual",              "wave 1",          "continuous",
  "R2_resid_bin",          "dichotomized wave-1 residual",   "Residual",              "wave 1",          "binary",
  "R3_resid_anchored",     "anchored residual",              "Residual",              "wave 1",          "continuous",
  "R4_resid_anchored_bin", "dichotomized anchored residual", "Residual",              "wave 1",          "binary",
  "R5_resid_cumulative",   "whole-childhood residual",       "Residual",              "whole childhood", "continuous",
  "A1_copeland",           "Copeland classification",        "Adversity x diagnosis", "whole childhood", "binary",
  "A2_2x2_cum",            "whole-childhood 2×2",       "Adversity x diagnosis", "whole childhood", "binary",
  "A3_2x2_w1",             "wave-1 2×2",                "Adversity x diagnosis", "wave 1",          "binary",
  "N1_nodx_cum",           "whole-childhood no-diagnosis",   "Absence of diagnosis",  "whole childhood", "binary",
  "N2_nodx_w1",            "wave-1 no-diagnosis",            "Absence of diagnosis",  "wave 1",          "binary"
)
SCORE_LABEL  <- setNames(SCORES$label, SCORES$spec)
BINARY_SCORES <- SCORES$spec[SCORES$type == "binary"]
symptom_var <- function(spec) {
  ifelse(SCORES$window[match(spec, SCORES$spec)] == "wave 1", "mh_total", "mh_cum")
}

gsms <- score_all(gsms)

# ---- The anchored residual and the in-sample line -----------------------------

anchored_residual <- tibble(
  external_d = EXTERNAL_D,
  external_r = EXTERNAL_R,
  slope_anchored = anchored_slope(gsms, "mh_total"),
  slope_in_sample = unname(coef(lm(mh_total ~ totalsum, data = gsms, weights = gsms$wt2))[2]),
  n_no_adversity = sum(gsms$totalsum == 0),
  pct_no_adversity = 100 * mean(gsms$totalsum == 0)
)
write_table(anchored_residual, "anchored_residual")
