# ---------------------------------------------------------------------------
# 06_difference_tests.R
# Purpose  Test whether a predictor's association differs between two
#          resilience scores, using Rao-Wu rescaled bootstrap replicate
#          weights (2,000 replicates; rep_diff_test() in functions.R).
# Inputs   `gsms`, PREDICTORS, SCORE_LABEL.
# Outputs  tables/difference_tests.csv
# Produces Results: the reported differences (delta beta) for single-parent
#          household, household poverty, and peer victimization; Figure S2
#          note; Supplementary Methods: Tests of Differences Between
#          Operationalizations.
# ---------------------------------------------------------------------------

# The two previously published scores, compared on every predictor, and the
# two further reversals highlighted in the Results. The difference is the
# association with `spec_a` minus the association with `spec_b`.
CONTRASTS <- bind_rows(
  tibble(var = names(PREDICTORS), spec_a = "A1_copeland", spec_b = "R1_resid"),
  tribble(
    ~var,              ~spec_a,      ~spec_b,
    "p_poverty",       "A2_2x2_cum", "N1_nodx_cum",
    "p_single_parent", "A2_2x2_cum", "N2_nodx_w1"
  )
)

difference_tests <- pmap_dfr(CONTRASTS, rep_diff_test) %>%
  mutate(predictor_label = PREDICTORS[var],
         score_a = SCORE_LABEL[spec_a], score_b = SCORE_LABEL[spec_b], .after = spec_b)
write_table(difference_tests, "difference_tests")
