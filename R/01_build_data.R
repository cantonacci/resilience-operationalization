# ---------------------------------------------------------------------------
# 01_build_data.R
# Purpose  Assemble the analytic dataset: one row per participant with
#          adversity and symptom data at the first assessment (N = 1,323).
# Inputs   gotlibchild.sas7bdat  child-reported symptom counts, weights, sex
#          gotlib.sas7bdat       interview age, childhood predictors
#          riskfactors.sas7bdat  adversity count and components, diagnoses
#          gotlib2.sas7bdat      published Copeland et al. (2023) groups
#          adult30.sas7bdat      adult outcomes
# Outputs  `gsms` (analytic data frame); `interviews`, `risk_factors`,
#          `copeland_groups`, `adult_interview_age`; PREDICTORS, OUTCOMES,
#          OUTCOME_BINARY, ADVERSITY_COMPONENTS; is_child_obs().
# Produces Methods: Participants; Measures.
# ---------------------------------------------------------------------------

# ---- 1. Childhood symptom burden ---------------------------------------------
# Number of child-reported symptoms of conduct disorder, oppositional defiant
# disorder, depression, anxiety, and substance use in the preceding 3 months.

interviews <- read_gsms("gotlib.sas7bdat")

symptoms_long <- read_gsms("gotlibchild.sas7bdat") %>%
  left_join(interviews %>% select(gsms_id, wave, jage), by = c("gsms_id", "wave")) %>%
  mutate(mh_total = c4ncd + c4nopp + c4nda + ctotanx + cnsub)

# ---- 2. Adversity at the first assessment -------------------------------------
# The adversity count (`totalsum`) is the sum of six components.

ADVERSITY_COMPONENTS <- c(threat = "Threat", dep = "Deprivation", loss = "Loss",
                          unpredict = "Unpredictability", other = "Other adversity",
                          pov = "Poverty")

risk_factors <- read_gsms("riskfactors.sas7bdat")

adversity <- risk_factors %>%
  filter(wave == 1) %>%
  select(gsms_id, all_of(names(ADVERSITY_COMPONENTS)), totalsum)

# ---- 3. Analytic sample ---------------------------------------------------------

baseline <- symptoms_long %>%
  filter(wave == 1) %>%
  left_join(adversity, by = "gsms_id") %>%
  filter(!is.na(totalsum), !is.na(mh_total))

stopifnot(nrow(baseline) == 1323L)

# ---- 4. Childhood predictors (first assessment) -------------------------------

PREDICTORS <- c(
  p_no_confidant     = "No best friend or confidant",
  p_harsh_discipline = "Harsh parental discipline",
  p_lax_supervision  = "Low parental supervision",
  p_deviant_peers    = "Affiliation with deviant peers",
  p_bullied          = "Peer victimization",
  p_poverty          = "Household poverty",
  p_parent_no_hs     = "Parent without a high school diploma",
  p_single_parent    = "Single-parent household",
  p_female           = "Female sex",
  p_amer_indian      = "American Indian race"
)

predictors <- interviews %>%
  filter(wave == 1) %>%
  transmute(
    gsms_id,
    p_no_confidant     = drisk45,
    p_harsh_discipline = drisk11,
    p_lax_supervision  = drisk10,
    p_deviant_peers    = drisk41,
    p_bullied          = drisk43,
    p_poverty          = drisk86,
    p_parent_no_hs     = drisk87,
    p_single_parent    = drisk4,
    p_female           = as.integer(jsex == "F"),
    p_amer_indian      = as.integer(race3 == 2)
  )

# ---- 5. Childhood diagnosis and whole-childhood symptom burden ----------------
# A diagnosis is a depressive or anxiety disorder, three or more conduct
# disorder symptoms, or four or more oppositional defiant disorder symptoms.
# Whole-childhood measures use every assessment at ages 9-16. Waves 1-8 also
# contain the oldest cohort's interview at age 19, so childhood observations
# are selected on age as well as wave.

CHILD_MAX_AGE <- 16
is_child_obs <- function(wave, cohage) wave %in% 1:8 & cohage <= CHILD_MAX_AGE

has_diagnosis <- function(dep, anx, cd, odd) as.integer(dep == 1 | anx == 1 | cd >= 3 | odd >= 4)

dx_w1 <- risk_factors %>%
  filter(wave == 1) %>%
  transmute(gsms_id, dx_w1 = has_diagnosis(j4_anyd, j4l_anx, j4ncd, j4nopp))

dx_child <- suppressWarnings(
  risk_factors %>%
    filter(is_child_obs(wave, cohage)) %>%
    group_by(gsms_id) %>%
    summarize(dep = max(j4_anyd, na.rm = TRUE), anx = max(j4l_anx, na.rm = TRUE),
              cd  = max(j4ncd,   na.rm = TRUE), odd = max(j4nopp,  na.rm = TRUE),
              .groups = "drop") %>%
    transmute(gsms_id, dx_child = has_diagnosis(dep, anx, cd, odd)))

symptoms_child <- symptoms_long %>%
  filter(is_child_obs(wave, cohage), !is.na(mh_total)) %>%
  group_by(gsms_id) %>%
  summarize(mh_cum = mean(mh_total), n_assessments = n(), .groups = "drop")

# ---- 6. Published Copeland et al. (2023) groups -------------------------------
# res_group: 0 = childhood disorder, 1 = low risk/no disorder, 2 = resilient.

copeland_groups <- read_gsms("gotlib2.sas7bdat") %>%
  transmute(gsms_id, res_group = as.integer(res_group))

# ---- 7. Adult outcomes -----------------------------------------------------------
# Every outcome is oriented so that higher values indicate better functioning.

OUTCOMES <- c(
  o_health      = "Physical health",
  o_safety      = "Safety and low risky behavior",
  o_wealth      = "Financial and educational attainment",
  o_social      = "Interpersonal functioning",
  o_no_any_dx   = "No psychiatric disorder",
  o_no_subst_dx = "No substance use disorder",
  o_no_emo_sx   = "Low emotional symptoms",
  o_no_felony   = "No felony charge"
)
OUTCOME_BINARY <- c("o_no_any_dx", "o_no_subst_dx", "o_no_felony")

adult_outcomes <- read_gsms("adult30.sas7bdat") %>%
  transmute(
    gsms_id,
    o_health      = -healthy,
    o_safety      = -safety,
    o_wealth      = -wealth,
    o_social      = -inter,
    o_no_any_dx   = 1 - aany,
    o_no_subst_dx = 1 - asubst,
    o_no_emo_sx   = -ajnemo,
    o_no_felony   = 1 - any_chr_fel
  )

# Age at each participant's most recent adult interview (ages 26-30).
adult_interview_age <- interviews %>%
  filter(cohage >= 26) %>%
  group_by(gsms_id) %>%
  summarize(adult_age = max(cohage), .groups = "drop")

# ---- 8. Assemble -------------------------------------------------------------------

gsms <- baseline %>%
  select(gsms_id, wt2, jage, sex, race3, mh_total,
         all_of(names(ADVERSITY_COMPONENTS)), totalsum) %>%
  left_join(predictors,      by = "gsms_id") %>%
  left_join(copeland_groups, by = "gsms_id") %>%
  left_join(dx_child,        by = "gsms_id") %>%
  left_join(dx_w1,           by = "gsms_id") %>%
  left_join(symptoms_child,  by = "gsms_id") %>%
  left_join(adult_outcomes,  by = "gsms_id") %>%
  mutate(female = as.integer(sex == 0))

# Composite adult functioning: the mean of the standardized outcomes available
# for each participant with an adult interview. The felony indicator comes from
# official records and is also available for participants without an interview.
gsms$has_adult_interview <- !is.na(gsms$o_health) | !is.na(gsms$o_no_any_dx)
gsms$adult_composite <- NA_real_
gsms$adult_composite[gsms$has_adult_interview] <-
  rowMeans(scale(gsms[gsms$has_adult_interview, names(OUTCOMES)]), na.rm = TRUE)

stopifnot(sum(gsms$has_adult_interview) == 1183L,
          !anyNA(gsms$mh_cum), !anyNA(gsms$n_assessments), !anyNA(gsms$dx_child),
          isTRUE(all.equal(rowSums(gsms[, names(ADVERSITY_COMPONENTS)]), gsms$totalsum,
                           check.attributes = FALSE)))
