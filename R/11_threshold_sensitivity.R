# ---------------------------------------------------------------------------
# 11_threshold_sensitivity.R
# Purpose  Recompute the wave-1 and whole-childhood 2x2 classifications with
#          exposure defined as at least 1, 2 (reference), 3, or 4 adversities
#          and repeat the prevalence, agreement, composition, predictor, and
#          adult-outcome analyses. All other scores are held fixed.
# Inputs   `gsms`, `associations` (05), `adult`, `mv`, `mv_Y` (08).
# Outputs  tables/threshold_summary.csv      tables/threshold_kappa.csv
#          tables/threshold_conclusions.csv  tables/threshold_four_group.csv
#          tables/threshold_four_group_means.csv
# Produces Table S7; Supplementary Methods and Results: Sensitivity to the
#          Adversity Threshold.
# ---------------------------------------------------------------------------

THRESHOLDS <- c(1, 2, 3, 4)
WINDOWS <- tribble(
  ~window,           ~diagnosis, ~symptoms,  ~ref_spec,
  "wave 1",          "dx_w1",    "mh_total", "A3_2x2_w1",
  "whole childhood", "dx_child", "mh_cum",   "A2_2x2_cum"
)

# The reference threshold reproduces the main scores.
stopifnot(identical(rule_2x2(gsms, ADVERSITY_THRESHOLD, "dx_w1"),    gsms$A3_2x2_w1),
          identical(rule_2x2(gsms, ADVERSITY_THRESHOLD, "dx_child"), gsms$A2_2x2_cum))

FIXED_CLASSIFICATIONS <- setdiff(BINARY_SCORES, WINDOWS$ref_spec)
fixed_associations <- associations %>%
  filter(role == "resilience_outcome", !spec %in% WINDOWS$ref_spec) %>%
  select(spec, var, beta, p)

# ---- Each 2x2 classification at each threshold -----------------------------------

summary_rows <- list(); kappa_rows <- list(); assoc_rows <- list()

for (i in seq_len(nrow(WINDOWS))) for (threshold in THRESHOLDS) {
  win  <- WINDOWS[i, ]
  spec <- sprintf("T%d_%s", threshold, win$ref_spec)
  gsms[[spec]]  <- rule_2x2(gsms, threshold, win$diagnosis)
  adult[[spec]] <- gsms[[spec]][match(adult$gsms_id, gsms$gsms_id)]
  mv[[spec]]    <- gsms[[spec]][match(mv$gsms_id, gsms$gsms_id)]
  y <- gsms[[spec]]

  prev <- prevalence_ci(y, gsms$wt2)
  comp <- composition(y, win$symptoms)

  # Agreement with the five classifications that do not change and with the
  # other 2x2 classification at the same threshold.
  other_dx <- setdiff(WINDOWS$diagnosis, win$diagnosis)
  kappa <- c(setNames(map_dbl(FIXED_CLASSIFICATIONS, ~ kappa_weighted(y, gsms[[.x]], gsms$wt2)),
                      FIXED_CLASSIFICATIONS),
             other_2x2_same_threshold = kappa_weighted(y, rule_2x2(gsms, threshold, other_dx), gsms$wt2))
  kappa_rows[[spec]] <- tibble(window = win$window, threshold = threshold,
                               with = names(kappa), kappa = unname(kappa))

  assoc <- map_dfr(names(PREDICTORS), ~ fit_assoc(gsms, spec, .x, "resilience_outcome", "binary", logistic = FALSE))
  assoc_rows[[spec]] <- tibble(threshold = threshold, spec = assoc$spec, var = assoc$var,
                               beta = assoc$beta, p = assoc$p)
  poverty <- assoc[assoc$var == "p_poverty", ]
  per_outcome <- map_dfr(names(OUTCOMES), ~ adj_delta_r2(adult, .x, spec))
  joint <- multivariate_test(mv, mv_Y, spec)

  summary_rows[[spec]] <- tibble(
    window = win$window, threshold = threshold, n = prev[["n"]],
    pct_exposed = 100 * weighted.mean(gsms$totalsum >= threshold, gsms$wt2),
    pct_resilient = prev[["pct"]], pct_lo = prev[["lo"]], pct_hi = prev[["hi"]],
    w_adversity = comp[["w_adversity"]], adv_lo = comp[["adv_lo"]], adv_hi = comp[["adv_hi"]],
    w_symptoms = comp[["w_symptoms"]], sx_lo = comp[["sx_lo"]], sx_hi = comp[["sx_hi"]],
    r2_composition = comp[["r2"]],
    n_pred_sig = sum(assoc$p < ALPHA),
    n_pred_sig_pos = sum(assoc$p < ALPHA & assoc$beta > 0),
    n_pred_sig_neg = sum(assoc$p < ALPHA & assoc$beta < 0),
    poverty_beta = poverty$beta, poverty_lo = poverty$ci_lo, poverty_hi = poverty$ci_hi,
    poverty_p = poverty$p,
    mean_adj_delta_r2 = mean(per_outcome$adj_delta_r2),
    min_adj_delta_r2 = min(per_outcome$adj_delta_r2),
    max_adj_delta_r2 = max(per_outcome$adj_delta_r2),
    pillai_partial = joint$pillai_partial, wald_F = joint$wald_F,
    wald_df1 = joint$wald_df1, wald_df2 = joint$wald_df2,
    p_joint_wald = joint$p_joint_wald, n_multivariate = joint$n)
}

threshold_summary <- bind_rows(summary_rows)
threshold_kappa   <- bind_rows(kappa_rows)
threshold_assoc   <- bind_rows(assoc_rows)
write_table(threshold_summary, "threshold_summary")
write_table(threshold_kappa,   "threshold_kappa")

# ---- Conclusions across the ten scores, both 2x2 classifications moved ---------

threshold_reversals <- map_dfr(THRESHOLDS, function(thr) {
  ten <- bind_rows(fixed_associations,
                   threshold_assoc %>% filter(threshold == thr) %>% select(spec, var, beta, p))
  stopifnot(nrow(ten) == 100L)
  ten %>%
    group_by(var) %>%
    summarize(sig_all_ten = all(p < ALPHA),
              sig_both_directions = any(p < ALPHA & beta > 0) & any(p < ALPHA & beta < 0),
              .groups = "drop") %>%
    mutate(threshold = thr, var_label = PREDICTORS[var])
})

# ---- Four groups versus the binary classification ---------------------------------

threshold_four_group <- map_dfr(THRESHOLDS, four_group_vs_binary)
write_table(threshold_four_group, "threshold_four_group")
write_table(map_dfr(THRESHOLDS, four_group_means), "threshold_four_group_means")

threshold_conclusions <- threshold_reversals %>%
  group_by(threshold) %>%
  summarize(n_pred_sig_all_ten = sum(sig_all_ten),
            n_pred_sig_both_directions = sum(sig_both_directions),
            reversing_predictors = paste(var_label[sig_both_directions], collapse = "; "),
            .groups = "drop") %>%
  left_join(threshold_four_group %>%
              filter(outcome != "composite") %>%
              group_by(threshold) %>%
              summarize(mean_adj_dr2_binary = mean(adj_dr2_binary),
                        mean_adj_dr2_four = mean(adj_dr2_four),
                        gain = mean_adj_dr2_four - mean_adj_dr2_binary,
                        wald_F_min = min(wald_F_four_vs_binary),
                        wald_F_max = max(wald_F_four_vs_binary),
                        n_outcomes_sig = sum(p_four_vs_binary < ALPHA), .groups = "drop"),
            by = "threshold")
write_table(threshold_conclusions, "threshold_conclusions")

# At the reference threshold the results equal those of the main analyses.
at_reference <- threshold_summary %>% filter(threshold == ADVERSITY_THRESHOLD)
stopifnot(
  all(abs(at_reference$mean_adj_delta_r2 -
            variance_summary$mean_adj_delta_r2[match(WINDOWS$ref_spec, variance_summary$model)]) < 1e-10),
  all(abs(at_reference$pillai_partial -
            multivariate$pillai_partial[match(WINDOWS$ref_spec, multivariate$model)]) < 1e-10))
