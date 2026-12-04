# ---------------------------------------------------------------------------
# 04_prevalence_agreement_composition.R
# Purpose  Prevalence of resilience under each dichotomous classification,
#          agreement between classifications, and the composition of each
#          score (its weight on adversity and on low symptom burden).
# Inputs   `gsms`, SCORES from 01-02.
# Outputs  tables/prevalence.csv            tables/agreement_kappa.csv
#          tables/agreement_summary.csv     tables/classification_overlap.csv
#          tables/composition.csv           tables/residual_symptom_overlap.csv
# Produces Table 2 (classified as resilient); Table S5; Figure 1b-c;
#          Figure S1; Results: Operationalizations Disagreed About Which Youth
#          Were Resilient; Scores Differed in the Weighting of Exposure and
#          Symptoms.
# ---------------------------------------------------------------------------

# ---- Prevalence ---------------------------------------------------------------

prevalence <- map_dfr(BINARY_SCORES, function(sp) {
  pv <- prevalence_ci(gsms[[sp]], gsms$wt2)
  tibble(spec = sp, label = SCORE_LABEL[[sp]],
         family = SCORES$family[match(sp, SCORES$spec)],
         n = pv[["n"]], pct = pv[["pct"]], lo = pv[["lo"]], hi = pv[["hi"]])
}) %>% arrange(desc(pct))
write_table(prevalence, "prevalence")

# ---- Agreement (Cohen's kappa, weighted) ---------------------------------------

agreement <- expand_grid(spec_a = BINARY_SCORES, spec_b = BINARY_SCORES) %>%
  filter(spec_a != spec_b) %>%
  mutate(kappa = map2_dbl(spec_a, spec_b, ~ kappa_weighted(gsms[[.x]], gsms[[.y]], gsms$wt2)))
write_table(agreement, "agreement_kappa")

pairs <- agreement %>% filter(spec_a < spec_b)
write_table(tibble(n_pairs = nrow(pairs), kappa_min = min(pairs$kappa),
                   kappa_median = median(pairs$kappa), kappa_max = max(pairs$kappa)),
            "agreement_summary")

# Weighted percentage of youth classified as resilient by `spec_a` who are
# also classified as resilient by `spec_b`.
overlap_pct <- function(spec_a, spec_b) {
  k <- !is.na(gsms[[spec_a]]) & !is.na(gsms[[spec_b]]) & gsms$wt2 > 0 & gsms[[spec_a]] == 1
  100 * weighted.mean(gsms[[spec_b]][k] == 1, gsms$wt2[k])
}
classification_overlap <- expand_grid(spec_a = BINARY_SCORES, spec_b = BINARY_SCORES) %>%
  filter(spec_a != spec_b) %>%
  mutate(pct_of_a_also_b = map2_dbl(spec_a, spec_b, overlap_pct))
write_table(classification_overlap, "classification_overlap")

# ---- Composition of each score ---------------------------------------------------

composition_table <- map_dfr(SCORES$spec, function(sp) {
  as_tibble_row(c(composition(gsms[[sp]], symptom_var(sp)))) %>% mutate(spec = sp, .before = 1)
}) %>%
  left_join(SCORES %>% select(spec, label, family), by = "spec")
write_table(composition_table, "composition")

# Scores ordered from the most to the least weight on adversity.
score_order <- composition_table %>%
  arrange(desc(w_adversity)) %>%
  transmute(spec, label, family, order = row_number())

# ---- Overlap of the in-sample residuals with symptom burden --------------------
# Variance in symptom burden explained by adversity, and the correlation of
# each residual with (reverse-scored) symptom burden.

residual_symptom_overlap <- map_dfr(c("R1_resid", "R5_resid_cumulative"), function(sp) {
  sx <- symptom_var(sp)
  r2 <- summary(lm(reformulate("totalsum", response = sx), data = gsms, weights = gsms$wt2))$r.squared
  tibble(spec = sp, label = SCORE_LABEL[[sp]], n = nrow(gsms),
         r2_adversity_on_symptoms = 100 * r2,
         r_residual_low_symptoms = wcor(gsms[[sp]], -gsms[[sx]], gsms$wt2))
})
write_table(residual_symptom_overlap, "residual_symptom_overlap")
