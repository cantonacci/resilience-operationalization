# ---------------------------------------------------------------------------
# 12_copeland_reproduction.R
# Purpose  Verify the Copeland classification: confirm the merge of the
#          published groups with the analytic sample, reconstruct the
#          classification from the raw data, and compare the variance in it
#          explained by the adversity and symptom measures used for the other
#          scores with the variance explained by the inputs to its own rule.
# Inputs   `gsms`, `interviews`, `risk_factors`, `copeland_groups` (01);
#          `composition_table` (04).
# Outputs  tables/copeland_merge_check.csv   tables/copeland_agreement.csv
#          tables/copeland_discrepancies.csv tables/copeland_r2.csv
# Produces Methods: Operationalizations of Resilience (kappa = .94);
#          Supplementary Methods and Results: Reproduction of the Copeland
#          Classification.
#
# Copeland et al. (2023) grouped the participants followed into adulthood:
#   resilient             adversity in two or more domains across childhood
#                         (ages 9-16) and no psychiatric problems
#   low risk/no disorder  one or no domains and no psychiatric problems
#   childhood disorder    a diagnosis or a subthreshold presentation at any
#                         childhood assessment
#
# Reconstruction. A domain counts if present at any assessment at ages 9-16:
#   low socioeconomic status   two or more of poverty, low parental education,
#                              low parental occupational status (drisk1)
#   unstable family structure  two or more of single parent, step-parent,
#                              change in parent structure, foster home at the
#                              same assessment
#   family dysfunction         five or more of nine indicators at the same
#                              assessment
#   maltreatment               neglect, physical abuse by a family member,
#                              sexual abuse, or rape
#   peer victimization         teased or bullied (drisk43)
# Psychiatric problems are any incapacity on the CAPA (jinn >= 1) or a
# depressive or anxiety diagnosis at any assessment at ages 9-16.
# ---------------------------------------------------------------------------

GROUP_LABEL <- c("0" = "childhood disorder", "1" = "low risk/no disorder", "2" = "resilient")

FAMILY_STRUCTURE   <- c("drisk4", "drisk5", "drisk6", "drisk7")
FAMILY_DYSFUNCTION <- c("drisk10", "drisk12", "drisk15", "drisk16", "drisk17", "drisk18",
                        "drisk19", "drisk22", "drisk24")
MALTREATMENT       <- c("drisk14", "jntra17", "jntra19", "jntra20")

# Cohen's kappa for classifications with any number of categories.
kappa_categorical <- function(a, b) {
  w <- rep(1 / length(a), length(a))
  levels <- sort(union(unique(a), unique(b)))
  po <- sum(w[a == b])
  pe <- sum(vapply(levels, function(l) sum(w[a == l]) * sum(w[b == l]), 0))
  (po - pe) / (1 - pe)
}

# ---- 1. Merge of the published groups with the analytic sample ----------------

in_analytic <- copeland_groups$gsms_id %in% gsms$gsms_id
group_sizes <- function(x) paste(table(factor(x, 0:2)), collapse = " / ")

merge_check <- tibble(
  check = c("Participants with a published group",
            "Unique participant identifiers",
            "Identifiers found in the childhood risk-factor file",
            "Published groups (childhood disorder / low risk / resilient)",
            "Participants with a published group in the analytic sample",
            "Groups in the analytic sample (childhood disorder / low risk / resilient)",
            "Analytic-sample participants with adult outcome data",
            "Analytic-sample participants with adult outcome data and a published group"),
  value = as.character(c(
    nrow(copeland_groups), n_distinct(copeland_groups$gsms_id),
    sum(copeland_groups$gsms_id %in% risk_factors$gsms_id),
    group_sizes(copeland_groups$res_group),
    sum(in_analytic), group_sizes(copeland_groups$res_group[in_analytic]),
    sum(gsms$has_adult_interview),
    sum(gsms$has_adult_interview & !is.na(gsms$res_group)))))
write_table(merge_check, "copeland_merge_check")

stopifnot(identical(as.integer(table(factor(copeland_groups$res_group, 0:2))), c(941L, 262L, 63L)))

# ---- 2. Reconstruction from the raw data ----------------------------------------

count_present <- function(d, vars) rowSums(d[, vars] == 1, na.rm = TRUE)
ever <- function(x) as.integer(any(x == 1, na.rm = TRUE))

childhood <- interviews %>%
  filter(is_child_obs(wave, cohage)) %>%
  left_join(risk_factors %>% filter(is_child_obs(wave, cohage)) %>%
              select(gsms_id, wave, j4l_anx, j4_anyd), by = c("gsms_id", "wave")) %>%
  mutate(n_structure   = count_present(., FAMILY_STRUCTURE),
         n_dysfunction = count_present(., FAMILY_DYSFUNCTION),
         n_maltreat    = count_present(., MALTREATMENT))

reconstructed <- childhood %>%
  group_by(gsms_id) %>%
  summarize(d_low_ses     = ever(drisk1),
            d_structure   = as.integer(max(n_structure) >= 2),
            d_dysfunction = as.integer(max(n_dysfunction) >= 5),
            d_maltreat    = as.integer(max(n_maltreat) >= 1),
            d_peer        = ever(drisk43),
            impairment = ever(jinn >= 1), depression = ever(j4_anyd), anxiety = ever(j4l_anx),
            .groups = "drop") %>%
  mutate(n_domains = d_low_ses + d_structure + d_dysfunction + d_maltreat + d_peer,
         multiple_domains = as.integer(n_domains >= 2),
         problems = as.integer(impairment == 1 | depression == 1 | anxiety == 1),
         recon_group = ifelse(problems == 1, 0L, ifelse(multiple_domains == 1, 2L, 1L)))

published <- copeland_groups %>% left_join(reconstructed, by = "gsms_id")

agreement_row <- function(comparison, a, b) {
  tibble(comparison = comparison, n = length(a), n_disagree = sum(a != b),
         kappa = kappa_categorical(a, b))
}
copeland_agreement <- bind_rows(
  agreement_row("Three groups", published$recon_group, published$res_group),
  agreement_row("Resilient versus other participants",
                as.integer(published$recon_group == 2), as.integer(published$res_group == 2)))
write_table(copeland_agreement, "copeland_agreement")

copeland_discrepancies <- published %>%
  filter(recon_group != res_group) %>%
  count(published = GROUP_LABEL[as.character(res_group)],
        reconstructed = GROUP_LABEL[as.character(recon_group)],
        n_domains, name = "n_participants")
write_table(copeland_discrepancies, "copeland_discrepancies")

# ---- 3. Variance in the classification explained by two sets of inputs --------

copeland_sample <- gsms %>%
  filter(!is.na(A1_copeland), wt2 > 0) %>%
  left_join(reconstructed %>% select(gsms_id, multiple_domains, problems), by = "gsms_id")
r2_own_rule <- summary(lm(scale(A1_copeland) ~ multiple_domains * problems,
                          data = copeland_sample, weights = copeland_sample$wt2))$r.squared

copeland_r2 <- tibble(
  inputs = c("Adversity count and whole-childhood symptom burden (as for the other scores)",
             "Two or more adversity domains, any psychiatric problem, and their interaction (the classification's own rule)"),
  n = nrow(copeland_sample),
  r2 = c(composition_table$r2[composition_table$spec == "A1_copeland"], r2_own_rule))
write_table(copeland_r2, "copeland_r2")
