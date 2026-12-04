# ---------------------------------------------------------------------------
# 10_assessment_count_sensitivity.R
# Purpose  Repeat every association involving the whole-childhood 2x2 and
#          no-diagnosis classifications (10 predictors and 8 adult outcomes
#          each) with the number of childhood assessments completed as an
#          additional covariate.
# Inputs   `gsms`, PREDICTORS, OUTCOMES.
# Outputs  tables/assessment_count_sensitivity.csv
#          tables/assessment_count_summary.csv
# Produces Supplementary Methods and Results: Adjustment for the Number of
#          Childhood Assessments.
# ---------------------------------------------------------------------------

WHOLE_CHILDHOOD_CLASSIFICATIONS <- c("A2_2x2_cum", "N1_nodx_cum")

fit_with_covariates <- function(spec, var, role, adjust) {
  covs <- if (var == "p_female") "jage" else c("jage", "female")
  if (adjust) covs <- c(covs, "n_assessments")
  yv <- if (role == "resilience_outcome") spec else var
  xv <- if (role == "resilience_outcome") var else spec
  d <- gsms[, c("wt2", covs, yv, xv)]
  d <- d[complete.cases(d) & d$wt2 > 0, ]
  d$.y <- zs(d[[yv]]); d$.x <- zs(d[[xv]])
  m <- svyglm(as.formula(paste("`.y` ~ `.x` +", paste(covs, collapse = " + "))),
              design = svydesign(ids = ~1, weights = ~wt2, data = d))
  cf <- summary(m)$coefficients
  tibble(spec = spec, var = var, role = role, adjusted = adjust, n = nrow(d),
         beta = cf[".x", "Estimate"], p = cf[".x", "Pr(>|t|)"])
}

grid <- bind_rows(
  expand_grid(spec = WHOLE_CHILDHOOD_CLASSIFICATIONS, var = names(PREDICTORS), role = "resilience_outcome"),
  expand_grid(spec = WHOLE_CHILDHOOD_CLASSIFICATIONS, var = names(OUTCOMES),   role = "resilience_predictor")
) %>% expand_grid(adjust = c(FALSE, TRUE))

assessment_count_sensitivity <- pmap_dfr(grid, fit_with_covariates) %>%
  pivot_wider(id_cols = c(spec, var, role, n), names_from = adjusted, values_from = c(beta, p)) %>%
  rename(beta_unadjusted = beta_FALSE, beta_adjusted = beta_TRUE,
         p_unadjusted = p_FALSE, p_adjusted = p_TRUE) %>%
  mutate(delta_beta = beta_adjusted - beta_unadjusted,
         sign_change = sign(beta_unadjusted) != sign(beta_adjusted),
         significance_change = (p_unadjusted < ALPHA) != (p_adjusted < ALPHA))
write_table(assessment_count_sensitivity, "assessment_count_sensitivity")

assessment_count_summary <- tibble(
  r_weighted_2x2  = wcor(gsms$n_assessments, gsms$A2_2x2_cum,  gsms$wt2),
  r_weighted_nodx = wcor(gsms$n_assessments, gsms$N1_nodx_cum, gsms$wt2),
  n_associations = nrow(assessment_count_sensitivity),
  n_sign_changes = sum(assessment_count_sensitivity$sign_change),
  n_significance_changes = sum(assessment_count_sensitivity$significance_change),
  max_abs_delta_beta = max(abs(assessment_count_sensitivity$delta_beta)))
write_table(assessment_count_summary, "assessment_count_summary")
