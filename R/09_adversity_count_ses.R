# ---------------------------------------------------------------------------
# 09_adversity_count_ses.R
# Purpose  Describe the adversity count and its overlap with the predictors,
#          and repeat the predictor and moderation analyses with the
#          socioeconomic components (poverty and deprivation) removed from
#          the count.
# Inputs   `gsms`, `risk_factors`, ADVERSITY_COMPONENTS, PREDICTORS, SCORES.
# Outputs  tables/tableS1_components.csv   tables/tableS1_items.csv
#          tables/tableS2_predictors.csv
#          tables/ses_free_associations.csv   tables/ses_free_reversals.csv
#          tables/ses_free_moderation.csv
# Produces Tables S1-S2; Methods: Childhood Predictors; Supplementary Methods
#          and Results: Adversity Count and Its Overlap With the Predictors;
#          Socioeconomic Content of the Adversity Count.
# ---------------------------------------------------------------------------

# ---- Table S1: components and items of the adversity count ---------------------

component_summary <- function(label, x) {
  tibble(component = label, n = sum(!is.na(x)), max_observed = max(x),
         weighted_mean = wmean(x, gsms$wt2), weighted_sd = wsd(x, gsms$wt2),
         pct_ge1 = 100 * wmean(as.integer(x >= 1), gsms$wt2),
         pct_of_total_mean = 100 * wmean(x, gsms$wt2) / wmean(gsms$totalsum, gsms$wt2))
}

component_table <- bind_rows(
  imap_dfr(ADVERSITY_COMPONENTS, function(label, v) {
    component_summary(label, gsms[[v]]) %>% mutate(variable = v, .before = 1)
  }) %>% arrange(desc(pct_of_total_mean)),
  component_summary("Adversity count", gsms$totalsum) %>% mutate(variable = "totalsum", .before = 1)
)
write_table(component_table, "tableS1_components")

# Each component is the number of its items endorsed. "Moved four or more
# times in the past 5 years" belongs to two components.
ITEMS <- tribble(
  ~component,  ~item,        ~description,
  "threat",    "ajntra5",    "Violent death of a loved one",
  "threat",    "ajntra6",    "Violent death of a second loved one",
  "threat",    "ajntra7",    "Violent death of a sibling or peer",
  "threat",    "ajntra8",    "Violent death of a second sibling or peer",
  "threat",    "ajntra11",   "War or terrorism",
  "threat",    "ajntra12",   "Witnessed a traumatic event",
  "threat",    "ajntra16",   "Victim of physical violence (not abuse)",
  "threat",    "ajntra17",   "Physical abuse by a family member",
  "threat",    "ajntra18",   "Captivity",
  "threat",    "ajntra19",   "Sexual abuse",
  "threat",    "ajntra20",   "Rape",
  "threat",    "ajntra21",   "Coercion",
  "threat",    "adriske69",  "Chronically unsafe environment",
  "threat",    "adriske15",  "Physical violence between resident parents",
  "threat",    "adriske20b", "Physical violence between resident and nonresident parent",
  "dep",       "apoverty",   "Household income below the federal poverty level",
  "dep",       "ajbasic",    "Caregiver unable to meet the child's basic needs (interviewer rating)",
  "dep",       "anmanage",   "Family financial needs unmet",
  "dep",       "anoins",     "No public or private health insurance",
  "dep",       "anogmcov",   "No insurance coverage for general medical care",
  "dep",       "anomhcov",   "No insurance coverage for mental health or substance use care",
  "dep",       "adriske8",   "Moved four or more times in the past 5 years",
  "loss",      "ajnlos4",    "Death of a loved one",
  "loss",      "ajnlos5",    "Death of a second loved one",
  "loss",      "ajnlos6",    "Death of a sibling or peer",
  "loss",      "ajnlos7",    "Death of a second sibling or peer",
  "loss",      "ajnlos8",    "Parental separation",
  "loss",      "ajnlos9",    "Loss of best friend through a move",
  "loss",      "ajnlos10",   "Breakup with best friend",
  "loss",      "ajnlos11",   "Breakup with boyfriend or girlfriend",
  "loss",      "ajnlos3",    "Placement of own child",
  "loss",      "ajntra3",    "Stillbirth or perinatal death (own pregnancy)",
  "loss",      "ajntra4",    "Termination of pregnancy",
  "unpredict", "adriske6",   "Change in parent structure",
  "unpredict", "adriske65",  "Changed school without friends",
  "unpredict", "adriske71",  "Reduced standard of living",
  "unpredict", "adriske8",   "Moved four or more times in the past 5 years",
  "other",     "adriske22",  "Biological mother depressed (SMFQ score of 9 or more)",
  "other",     "adriskl121", "Biological parent received mental health services",
  "other",     "adriskl123", "Biological parent received services for drug or alcohol problems",
  "other",     "a_jn3l23",   "Parental arrest",
  "other",     "ajntra1",    "Diagnosis of a serious physical illness",
  "other",     "ajntra2",    "Serious accident",
  "other",     "ajntra9",    "Natural disaster",
  "other",     "ajntra10",   "Fire",
  "other",     "ajntra14",   "Exposure to a noxious agent",
  "pov",       "adriske1",   "Low socioeconomic status (two or more of: income below the poverty level, low parental education, low parental occupational status)"
)

item_data <- gsms %>%
  select(gsms_id, wt2, all_of(names(ADVERSITY_COMPONENTS))) %>%
  left_join(risk_factors %>% filter(wave == 1) %>% select(gsms_id, all_of(unique(ITEMS$item))),
            by = "gsms_id")
for (v in names(ADVERSITY_COMPONENTS)) {
  stopifnot(all(rowSums(item_data[, ITEMS$item[ITEMS$component == v], drop = FALSE]) == item_data[[v]]))
}

# The household poverty predictor is the household-income item of the
# deprivation component. Youth with missing household income are scored 0 on
# the item and are missing on the predictor.
income_missing <- is.na(gsms$p_poverty)
stopifnot(identical(item_data$gsms_id, gsms$gsms_id),
          all(item_data$apoverty[!income_missing] == gsms$p_poverty[!income_missing]),
          all(item_data$apoverty[income_missing] == 0))

items <- ITEMS %>%
  mutate(n_endorsed = map_dbl(item, ~ sum(item_data[[.x]] == 1)),
         weighted_pct = map_dbl(item, ~ 100 * wmean(item_data[[.x]], item_data$wt2))) %>%
  group_by(component) %>%
  arrange(desc(weighted_pct), .by_group = TRUE) %>%
  ungroup()
write_table(items, "tableS1_items")

# ---- Table S2: predictors and their overlap with the adversity count -----------

predictor_overlap <- imap_dfr(PREDICTORS, function(label, v) {
  x <- gsms[[v]]
  row <- tibble(variable = v, predictor = label, n = sum(!is.na(x)),
                weighted_pct = 100 * wmean(x, gsms$wt2),
                r_totalsum = wcor(x, gsms$totalsum, gsms$wt2))
  for (component in names(ADVERSITY_COMPONENTS)) {
    row[[paste0("r_", component)]] <- wcor(x, gsms[[component]], gsms$wt2)
  }
  row
})
write_table(predictor_overlap, "tableS2_predictors")

# ---- Adversity count without the socioeconomic components -----------------------
# The count is recomputed without poverty and deprivation, all ten scores are
# rebuilt from it, and the predictor and moderation analyses are repeated.
# Results under the full count are kept alongside for comparison.

gsms$totalsum_no_ses <- with(gsms, threat + loss + unpredict + other)
ADVERSITY_DEFINITIONS <- c(full = "totalsum", no_ses = "totalsum_no_ses")

ses_free_associations <- imap_dfr(ADVERSITY_DEFINITIONS, function(adversity, definition) {
  rescored <- score_all(gsms, adversity)
  pmap_dfr(expand_grid(spec = SCORES$spec, var = names(PREDICTORS)), function(spec, var) {
    fit_assoc(rescored, spec, var, "resilience_outcome", SCORES$type[match(spec, SCORES$spec)], logistic = FALSE)
  }) %>%
    transmute(adversity_definition = definition, spec, label = SCORE_LABEL[spec],
              predictor = var, predictor_label = PREDICTORS[var], n, beta, p)
})
write_table(ses_free_associations, "ses_free_associations")

ses_free_reversals <- ses_free_associations %>%
  group_by(adversity_definition, predictor, predictor_label) %>%
  summarize(n_sig = sum(p < ALPHA),
            n_sig_pos = sum(p < ALPHA & beta > 0),
            n_sig_neg = sum(p < ALPHA & beta < 0),
            sig_both_directions = n_sig_pos > 0 & n_sig_neg > 0, .groups = "drop")
write_table(ses_free_reversals, "ses_free_reversals")

ses_free_moderation <- imap_dfr(ADVERSITY_DEFINITIONS, function(adversity, definition) {
  map_dfr(c("mh_total", "mh_cum"), function(symptoms) {
    map_dfr(names(PREDICTORS), function(predictor) fit_moderation(gsms, adversity, symptoms, predictor))
  }) %>% mutate(adversity_definition = definition, .before = 1)
})
write_table(ses_free_moderation, "ses_free_moderation")
