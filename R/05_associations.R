# ---------------------------------------------------------------------------
# 05_associations.R
# Purpose  Estimate the association of every resilience score with every
#          childhood predictor (100) and every adult outcome (80) using one
#          model, compare the linear and logistic estimates, and test whether
#          score composition accounts for the predictor associations.
# Inputs   `gsms`, SCORES, PREDICTORS, OUTCOMES, `composition_table` (04).
# Outputs  tables/associations.csv              tables/tableS4_linear_logistic.csv
#          tables/predictor_conclusions_by_predictor.csv
#          tables/predictor_conclusions_by_score.csv
#          tables/decomposition.csv             tables/decomposition_fit.csv
#          tables/poverty_exposure.csv
# Produces Figure 2a-b; Figure S2; Table S4; Results: Score Composition
#          Determined Which Childhood Factors Were Identified as Protective;
#          Supplementary Results: Agreement Between Linear and Logistic Models.
# ---------------------------------------------------------------------------

# ---- All associations ----------------------------------------------------------

fit_grid <- function(vars, role) {
  pmap_dfr(expand_grid(spec = SCORES$spec, var = vars), function(spec, var) {
    fit_assoc(gsms, spec, var, role, SCORES$type[match(spec, SCORES$spec)])
  })
}

associations <- bind_rows(
  fit_grid(names(PREDICTORS), "resilience_outcome")   %>% mutate(var_label = PREDICTORS[var]),
  fit_grid(names(OUTCOMES),   "resilience_predictor") %>% mutate(var_label = OUTCOMES[var])
) %>%
  left_join(SCORES %>% select(spec, label, family, window), by = "spec")
stopifnot(nrow(associations) == 180L)
write_table(associations, "associations")

predictor_assoc <- associations %>% filter(role == "resilience_outcome")

# ---- Conclusions about each predictor across the ten scores -------------------

by_predictor <- predictor_assoc %>%
  group_by(var, var_label) %>%
  summarize(n_sig = sum(p < ALPHA),
            n_sig_pos = sum(p < ALPHA & beta > 0),
            n_sig_neg = sum(p < ALPHA & beta < 0),
            sig_all_ten = all(p < ALPHA),
            sig_both_directions = n_sig_pos > 0 & n_sig_neg > 0,
            beta_min = min(beta), beta_max = max(beta), .groups = "drop")
write_table(by_predictor, "predictor_conclusions_by_predictor")

by_score <- predictor_assoc %>%
  group_by(spec, label) %>%
  summarize(n_sig = sum(p < ALPHA),
            n_sig_pos = sum(p < ALPHA & beta > 0),
            n_sig_neg = sum(p < ALPHA & beta < 0), .groups = "drop")
write_table(by_score, "predictor_conclusions_by_score")

# ---- Table S4: linear versus logistic models -----------------------------------
# The 100 associations in which the dependent variable is dichotomous.

linear_logistic <- associations %>%
  filter(!is.na(or)) %>%
  transmute(spec, var, role, n, beta, ci_lo, ci_hi, p_linear = p,
            or, or_lo, or_hi, log_or = log(or), p_logistic = or_p,
            same_sign = sign(beta) == sign(log_or),
            same_significance = (p_linear < ALPHA) == (p_logistic < ALPHA))
stopifnot(nrow(linear_logistic) == 100L)
write_table(linear_logistic, "tableS4_linear_logistic")

# ---- Predictor associations expected from score composition -------------------
# Each predictor's association with adversity and with low symptom burden at
# wave 1 is estimated with the same model, and each observed association is
# predicted as the composition-weighted sum of those two associations.

gsms$adversity_ref    <- gsms$totalsum
gsms$low_symptoms_ref <- -gsms$mh_total

component_assoc <- pmap_dfr(expand_grid(spec = c("adversity_ref", "low_symptoms_ref"),
                                        var = names(PREDICTORS)),
                            function(spec, var) fit_assoc(gsms, spec, var, "resilience_outcome", "continuous")) %>%
  select(spec, var, beta) %>%
  pivot_wider(names_from = spec, values_from = beta) %>%
  rename(b_adversity = adversity_ref, b_low_symptoms = low_symptoms_ref)

decomposition <- predictor_assoc %>%
  select(spec, label, family, type = spec_type, var, beta) %>%
  left_join(composition_table %>% select(spec, w_adversity, w_symptoms), by = "spec") %>%
  left_join(component_assoc, by = "var") %>%
  mutate(beta_predicted = w_adversity * b_adversity + w_symptoms * b_low_symptoms,
         resid = beta - beta_predicted)
write_table(decomposition, "decomposition")

prediction_r2 <- function(d) 1 - sum(d$resid^2) / sum((d$beta - mean(d$beta))^2)
decomposition_fit <- tibble(
  associations = c("All ten scores", "Dichotomous classifications"),
  n = c(nrow(decomposition), sum(decomposition$type == "binary")),
  r2 = c(prediction_r2(decomposition),
         prediction_r2(decomposition[decomposition$type == "binary", ])))
write_table(decomposition_fit, "decomposition_fit")

# ---- Poverty and the exposure criterion -----------------------------------------
# Percentage of youth in and not in poverty who meet the exposure criterion
# of the 2x2 classifications.

exposed <- gsms$totalsum >= ADVERSITY_THRESHOLD
poverty_exposure <- map_dfr(c(1, 0), function(v) {
  k <- gsms$p_poverty %in% v
  tibble(household_poverty = v, n = sum(k),
         pct_exposed_unweighted = 100 * mean(exposed[k]),
         pct_exposed_weighted = 100 * weighted.mean(exposed[k], gsms$wt2[k]))
})
write_table(poverty_exposure, "poverty_exposure")
