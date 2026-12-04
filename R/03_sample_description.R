# ---------------------------------------------------------------------------
# 03_sample_description.R
# Purpose  Describe the analytic sample and compare participants with and
#          without adult outcome data.
# Inputs   `gsms`, `adult_interview_age` from 01_build_data.R.
# Outputs  tables/table2_sample_characteristics.csv
#          tables/sample_followup.csv
#          tables/tableS3_attrition.csv
# Produces Table 2 (sample characteristics); Table S3; Methods: Participants
#          and Adult Functioning; Results: Participant Characteristics.
# ---------------------------------------------------------------------------

# ---- Table 2: unweighted and weighted sample characteristics ------------------
# Percentages for dichotomous characteristics; means and standard deviations
# otherwise. Adult outcomes are shown in their original direction (higher
# values indicate more problems).

describe <- function(label, x, percent) {
  k <- !is.na(x)
  scale_by <- if (percent) 100 else 1
  tibble(characteristic = label, statistic = if (percent) "%" else "M (SD)", n = sum(k),
         unweighted = scale_by * mean(x[k]),
         unweighted_sd = if (percent) NA_real_ else sd(x[k]),
         weighted = scale_by * weighted.mean(x[k], gsms$wt2[k]),
         weighted_sd = if (percent) NA_real_ else wsd(x, gsms$wt2))
}

table2 <- bind_rows(
  describe("Female", gsms$female, TRUE),
  describe("White", gsms$race3 == 0, TRUE),
  describe("Black", gsms$race3 == 1, TRUE),
  describe("American Indian", gsms$race3 == 2, TRUE),
  describe("Household income below the federal poverty level", gsms$p_poverty, TRUE),
  describe("Parent without a high school diploma", gsms$p_parent_no_hs, TRUE),
  describe("Age at first assessment, years", gsms$jage, FALSE),
  describe("Adversity count", gsms$totalsum, FALSE),
  describe("Wave-1 symptom burden", gsms$mh_total, FALSE),
  describe("Whole-childhood symptom burden", gsms$mh_cum, FALSE),
  describe("Diagnosis at first assessment", gsms$dx_w1, TRUE),
  describe("Diagnosis at any childhood assessment", gsms$dx_child, TRUE),
  describe("Physical health problems", -gsms$o_health, FALSE),
  describe("Risky and criminal behavior", -gsms$o_safety, FALSE),
  describe("Financial and educational problems", -gsms$o_wealth, FALSE),
  describe("Interpersonal problems", -gsms$o_social, FALSE),
  describe("Emotional symptoms", -gsms$o_no_emo_sx, FALSE),
  describe("Any psychiatric disorder", 1 - gsms$o_no_any_dx, TRUE),
  describe("Substance use disorder", 1 - gsms$o_no_subst_dx, TRUE),
  describe("Any felony charge", 1 - gsms$o_no_felony, TRUE)
)
write_table(table2, "table2_sample_characteristics")

# ---- Follow-up: assessments completed, adult data, outcome intercorrelations --

followup_age <- gsms %>%
  filter(has_adult_interview) %>%
  left_join(adult_interview_age, by = "gsms_id") %>%
  count(adult_age)
stopifnot(!anyNA(followup_age$adult_age))

complete_outcomes <- gsms[complete.cases(gsms[, names(OUTCOMES)]), names(OUTCOMES)]
outcome_r <- cor(complete_outcomes)[lower.tri(diag(length(OUTCOMES)))]

sample_followup <- bind_rows(
  tibble(quantity = c("Analytic sample, n",
                      "Adversity count, minimum",
                      "Adversity count, maximum",
                      "Childhood assessments completed (ages 9-16), weighted mean",
                      "Childhood assessments completed (ages 9-16), weighted SD",
                      "Participants with adult outcome data, n",
                      "Participants with adult outcome data, %",
                      "Participants with felony-charge data, n"),
         value = c(nrow(gsms), min(gsms$totalsum), max(gsms$totalsum),
                   wmean(gsms$n_assessments, gsms$wt2), wsd(gsms$n_assessments, gsms$wt2),
                   sum(gsms$has_adult_interview), 100 * mean(gsms$has_adult_interview),
                   sum(!is.na(gsms$o_no_felony)))),
  tibble(quantity = c(sprintf("Most recent adult interview at age %d, n", followup_age$adult_age),
                      sprintf("Most recent adult interview at age %d, %%", followup_age$adult_age)),
         value = c(followup_age$n, 100 * followup_age$n / sum(followup_age$n))),
  tibble(quantity = c("Participants with all eight adult outcomes, n",
                      "Correlation between adult outcomes, minimum",
                      "Correlation between adult outcomes, maximum"),
         value = c(nrow(complete_outcomes), min(outcome_r), max(outcome_r)))
)
write_table(sample_followup, "sample_followup")

# ---- Table S3: participants with and without adult outcome data ---------------
# Design-based t tests; race and ethnicity with a Rao-Scott corrected test.

gsms$has_adult <- as.integer(gsms$has_adult_interview)
design <- svydesign(ids = ~1, weights = ~wt2, data = gsms)

ATTRITION_VARS <- c(female = TRUE, p_poverty = TRUE, jage = FALSE, totalsum = FALSE,
                    mh_total = FALSE, dx_w1 = TRUE, dx_child = TRUE, n_assessments = FALSE)

attrition <- imap_dfr(ATTRITION_VARS, function(percent, v) {
  f  <- as.formula(paste("~", v))
  m  <- svyby(f, ~has_adult, design, svymean, na.rm = TRUE)
  sv <- svyby(f, ~has_adult, design, svyvar, na.rm = TRUE)
  tt <- svyttest(as.formula(paste(v, "~ has_adult")), design)
  scale_by <- if (percent) 100 else 1
  tibble(variable = v,
         with_adult    = scale_by * m[m$has_adult == 1, v],
         without_adult = scale_by * m[m$has_adult == 0, v],
         sd_with    = if (percent) NA_real_ else sqrt(sv[sv$has_adult == 1, v]),
         sd_without = if (percent) NA_real_ else sqrt(sv[sv$has_adult == 0, v]),
         n_with    = sum(!is.na(gsms[[v]]) & gsms$has_adult == 1),
         n_without = sum(!is.na(gsms[[v]]) & gsms$has_adult == 0),
         test = "design-based t", stat = unname(tt$statistic),
         df = unname(tt$parameter), df2 = NA_real_, p = unname(tt$p.value))
})

RACE <- c("0" = "White", "1" = "Black", "2" = "American Indian")
rao_scott <- svychisq(~ race3 + has_adult, design, statistic = "F")
race_pct  <- svyby(~factor(race3), ~has_adult, design, svymean, na.rm = TRUE)

attrition_race <- bind_rows(
  tibble(variable = "race3", n_with = sum(gsms$has_adult == 1), n_without = sum(gsms$has_adult == 0),
         test = "Rao-Scott F", stat = unname(rao_scott$statistic),
         df = unname(rao_scott$parameter[1]), df2 = unname(rao_scott$parameter[2]),
         p = unname(rao_scott$p.value)),
  imap_dfr(RACE, function(label, code) {
    column <- paste0("factor(race3)", code)
    tibble(variable = paste0("race3_", code),
           with_adult    = 100 * race_pct[race_pct$has_adult == 1, column],
           without_adult = 100 * race_pct[race_pct$has_adult == 0, column])
  })
)

write_table(bind_rows(attrition, attrition_race), "tableS3_attrition")
