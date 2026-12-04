# ---------------------------------------------------------------------------
# 08_adult_outcomes.R
# Purpose  Variance in adult functioning explained by each resilience score
#          and by three benchmark models (symptom burden alone, adversity
#          alone, both as separate predictors); the multivariate effect of
#          adversity with symptom burden held constant; and the four
#          adversity-by-diagnosis groups compared with the binary 2x2.
# Inputs   `gsms`, SCORES, OUTCOMES.
# Outputs  tables/adult_variance_explained.csv   tables/adult_variance_summary.csv
#          tables/adult_multivariate.csv         tables/adversity_beyond_symptoms.csv
#          tables/four_group_vs_binary.csv       tables/four_group_means.csv
#          Objects reused by 11_threshold_sensitivity.R: `adult`, `mv`, `mv_Y`.
# Produces Figure 2c-d; Figure S3; Table S6; Results: No Resilience Score
#          Predicted Adult Functioning Better Than Adversity and Symptoms
#          Modeled Separately; Supplementary Methods: Multivariate Analyses of
#          Adult Outcomes; Four-Group and Binary Classifications.
# ---------------------------------------------------------------------------

adult <- gsms %>%
  filter(wt2 > 0, !is.na(totalsum), !is.na(mh_cum)) %>%
  mutate(sx_rev = -mh_cum, adv_rev = -totalsum)

# Benchmark models use whole-childhood symptom burden and the adversity count.
MODELS <- c(
  list("Symptoms alone"                 = "sx_rev",
       "Adversity alone"                = "adv_rev",
       "Adversity + symptoms, separate" = c("adv_rev", "sx_rev")),
  setNames(as.list(SCORES$spec), SCORES$spec)
)

# ---- Each outcome: increment in adjusted R-squared over age and sex -----------

variance_explained <- imap_dfr(MODELS, function(predictors, model) {
  map_dfr(names(OUTCOMES), function(o) adj_delta_r2(adult, o, predictors)) %>%
    mutate(model = model, n_terms = length(predictors), outcome_label = OUTCOMES[outcome], .before = 1)
})
write_table(variance_explained, "adult_variance_explained")

variance_summary <- variance_explained %>%
  group_by(model, n_terms) %>%
  summarize(mean_adj_delta_r2 = mean(adj_delta_r2),
            min_adj_delta_r2 = min(adj_delta_r2),
            max_adj_delta_r2 = max(adj_delta_r2), .groups = "drop")
write_table(variance_summary, "adult_variance_summary")

# ---- All eight outcomes jointly ---------------------------------------------------
# One sample for every model: participants with all eight outcomes and every
# score. Outcomes are centered and scaled with the sampling weights.

mv   <- adult[complete.cases(adult[, c(names(OUTCOMES), unlist(MODELS), "jage", "female")]), ]
mv_Y <- wscale(mv[, names(OUTCOMES)], mv$wt2)

multivariate <- imap_dfr(MODELS, function(predictors, model) {
  multivariate_test(mv, mv_Y, predictors) %>%
    mutate(model = model, n_terms = length(predictors), .before = 1)
})
write_table(multivariate, "adult_multivariate")

# ---- Adversity and symptom burden, each holding the other constant ------------
# Partial Pillai's trace for each component entered after the other (and age
# and sex), with a joint Wald test of its outcome-specific associations.

benchmark_terms <- as.data.frame(wscale(mv[, c("adv_rev", "sx_rev")], mv$wt2))
names(benchmark_terms) <- c("adv", "sx")
benchmark_data <- cbind(as.data.frame(mv_Y), benchmark_terms, jage = mv$jage, female = mv$female,
                        wt2 = mv$wt2, gsms_id = mv$gsms_id)

adversity_beyond_symptoms <- map_dfr(c("adv", "sx"), function(term) {
  other <- setdiff(c("adv", "sx"), term)
  f  <- as.formula(paste("cbind(", paste(names(OUTCOMES), collapse = ","),
                         ") ~ jage + female +", other, "+", term))
  fit <- manova(f, data = benchmark_data, weights = benchmark_data$wt2)
  jw  <- joint_wald(benchmark_data, c("adv", "sx"), test_terms = term)
  tibble(component = c(adv = "Adversity, controlling for symptom burden",
                       sx  = "Symptom burden, controlling for adversity")[[term]],
         n = nrow(mv), pillai_partial = partial_pillai(fit, term),
         wald_F = jw$F, wald_df1 = jw$df1, wald_df2 = jw$df2, wald_p = jw$p)
})
write_table(adversity_beyond_symptoms, "adversity_beyond_symptoms")

# ---- Four adversity-by-diagnosis groups versus the binary 2x2 ------------------

write_table(four_group_vs_binary(ADVERSITY_THRESHOLD), "four_group_vs_binary")
group_means <- four_group_means(ADVERSITY_THRESHOLD)
write_table(group_means, "four_group_means")
