# ---------------------------------------------------------------------------
# 13_figure_inputs.R
# Purpose  Write one tidy file per figure panel. The Python figure scripts
#          read only these files, which hold aggregate values.
# Inputs   Results of 04, 05, and 08.
# Outputs  figure_inputs/score_order.csv, score_meta.csv,
#          fig1a_cells.csv, fig1a_guides.csv, fig1b_composition.csv,
#          fig1c_prevalence.csv, fig2a_associations.csv, fig2a_row_order.csv,
#          fig2b_decomposition.csv, fig2c_points.csv, fig2c_summary.csv,
#          fig2d_groups.csv, fig2d_contrast.csv, figS1_kappa.csv,
#          figS2_peer_victimization.csv
# Produces Inputs to Figures 1-2 and S1-S3.
# ---------------------------------------------------------------------------

write_figure_input(score_order, "score_order")
write_figure_input(SCORES %>% select(spec, label, family, type), "score_meta")

# ---- Figure 1a: youth at each combination of adversity and wave-1 symptoms -----
# Weighted number of youth in each cell and the weighted share of the cell
# classified as resilient by one classification from each approach.

fig1a_cells <- gsms %>%
  group_by(adversity = totalsum, symptoms = mh_total) %>%
  summarize(weight = sum(wt2),
            share_2x2      = sum(wt2 * A3_2x2_w1)    / sum(wt2),
            share_residual = sum(wt2 * R2_resid_bin) / sum(wt2),
            share_nodx     = sum(wt2 * N2_nodx_w1)   / sum(wt2),
            .groups = "drop") %>%
  arrange(adversity, symptoms)
write_figure_input(fig1a_cells, "fig1a_cells")

symptom_line <- coef(lm(mh_total ~ totalsum, data = gsms, weights = gsms$wt2))
write_figure_input(tibble(intercept = unname(symptom_line[1]), slope = unname(symptom_line[2]),
                          adversity_threshold = ADVERSITY_THRESHOLD),
                   "fig1a_guides")

# ---- Figure 1b-c ------------------------------------------------------------------

write_figure_input(composition_table %>% select(spec, family, w_adversity, w_symptoms),
                   "fig1b_composition")
write_figure_input(prevalence %>% select(spec, family, pct, lo, hi), "fig1c_prevalence")

# ---- Figure 2a-b and Figure S2 -----------------------------------------------------

fig2a <- predictor_assoc %>%
  transmute(spec, family, predictor = var, predictor_label = var_label,
            beta, ci_lo, ci_hi, sig = p < ALPHA)
write_figure_input(fig2a, "fig2a_associations")

# Predictors ordered by the range of their associations across scores.
write_figure_input(fig2a %>%
                     group_by(predictor_label) %>%
                     summarize(range = max(beta) - min(beta), .groups = "drop") %>%
                     arrange(desc(range)),
                   "fig2a_row_order")

write_figure_input(decomposition %>% transmute(spec, family, observed = beta, expected = beta_predicted),
                   "fig2b_decomposition")

write_figure_input(fig2a %>% filter(predictor == "p_bullied") %>% select(spec, family, beta, ci_lo, ci_hi),
                   "figS2_peer_victimization")

# ---- Figure 2c and Figure S3 --------------------------------------------------------
# `main` marks the models shown in Figure 2c: the benchmarks, the
# whole-childhood scores, and the Copeland classification.

BENCHMARK_LABEL <- c("Adversity + symptoms, separate" = "Adversity + symptoms",
                     "Symptoms alone" = "Symptoms alone", "Adversity alone" = "Adversity alone")
MODEL_LABEL <- c(BENCHMARK_LABEL, SCORE_LABEL)
MODEL_KIND  <- c(setNames(rep("benchmark", 3), names(BENCHMARK_LABEL)),
                 setNames(SCORES$family, SCORES$spec))
MAIN_MODELS <- c(names(BENCHMARK_LABEL), "R5_resid_cumulative", "A1_copeland", "A2_2x2_cum", "N1_nodx_cum")

write_figure_input(variance_explained %>%
                     transmute(model, outcome, adj_delta_r2, main = model %in% MAIN_MODELS),
                   "fig2c_points")
write_figure_input(multivariate %>%
                     transmute(model, label = MODEL_LABEL[model], kind = MODEL_KIND[model],
                               pillai_partial, main = model %in% MAIN_MODELS) %>%
                     left_join(variance_summary %>% select(-n_terms), by = "model"),
                   "fig2c_summary")

# ---- Figure 2d ------------------------------------------------------------------------

write_figure_input(group_means %>% filter(grouping == "four groups") %>%
                     select(cell = group, n, mean, lo, hi), "fig2d_groups")
write_figure_input(group_means %>% filter(grouping == "binary 2x2") %>%
                     select(group, n, mean, lo, hi), "fig2d_contrast")

# ---- Figure S1 ------------------------------------------------------------------------

write_figure_input(agreement, "figS1_kappa")
