# ---------------------------------------------------------------------------
# functions.R
# Purpose  Configuration, data access, and the estimators shared by the
#          analysis scripts.
# Inputs   config/config.yml (paths).
# Outputs  None. Defines DATA_DIR, TABLE_DIR, FIGURE_INPUT_DIR and the
#          functions below; sourced once by run_all.R.
# Used by  Every numbered script.
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(haven)
  library(janitor)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(tibble)
  library(readr)
  library(survey)
})

# ---- Configuration ---------------------------------------------------------

# Paths in config/config.yml are absolute or relative to the repository root.
read_config <- function(root) {
  path <- file.path(root, "config", "config.yml")
  if (!file.exists(path)) {
    stop("config/config.yml not found. Copy config/config.example.yml to ",
         "config/config.yml and set the paths.", call. = FALSE)
  }
  cfg <- yaml::read_yaml(path)
  resolve <- function(p) {
    if (grepl("^(/|~|[A-Za-z]:)", p)) path.expand(p) else file.path(root, p)
  }
  lapply(cfg[c("data_dir", "output_dir", "figure_dir")], resolve)
}

CONFIG           <- read_config(ROOT)
DATA_DIR         <- CONFIG$data_dir
TABLE_DIR        <- file.path(CONFIG$output_dir, "tables")
FIGURE_INPUT_DIR <- file.path(CONFIG$output_dir, "figure_inputs")
for (d in c(TABLE_DIR, FIGURE_INPUT_DIR)) dir.create(d, showWarnings = FALSE, recursive = TRUE)

if (!dir.exists(DATA_DIR)) stop("data_dir does not exist: ", DATA_DIR, call. = FALSE)

# ---- Data access and output -------------------------------------------------

# Read one GSMS SAS file with lower-case variable names and the participant
# identifier as `gsms_id`.
read_gsms <- function(file) {
  read_sas(file.path(DATA_DIR, file)) %>%
    clean_names() %>%
    rename(gsms_id = gsmsid) %>%
    mutate(gsms_id = as.factor(gsms_id))
}

write_table <- function(x, name) {
  write_csv(x, file.path(TABLE_DIR, paste0(name, ".csv")))
  invisible(x)
}

write_figure_input <- function(x, name) {
  write_csv(x, file.path(FIGURE_INPUT_DIR, paste0(name, ".csv")))
  invisible(x)
}

# ---- Weighted descriptive statistics ----------------------------------------

ALPHA <- .05      # significance level used to summarize conclusions

zs <- function(x) as.numeric(scale(x))

wmean <- function(x, w) {
  k <- !is.na(x) & w > 0
  weighted.mean(x[k], w[k])
}

# Weighted standard deviation (square root of the design-based variance).
wsd <- function(x, w) {
  k <- !is.na(x) & w > 0
  design <- svydesign(ids = ~1, weights = ~w, data = data.frame(x = x[k], w = w[k]))
  sqrt(as.numeric(svyvar(~x, design)))
}

# Weighted Pearson correlation.
wcor <- function(x, y, w) {
  k <- !is.na(x) & !is.na(y) & w > 0
  x <- x[k]; y <- y[k]; w <- w[k]
  mx <- weighted.mean(x, w); my <- weighted.mean(y, w)
  sum(w * (x - mx) * (y - my)) / sqrt(sum(w * (x - mx)^2) * sum(w * (y - my)^2))
}

# Cohen's kappa for two dichotomous classifications, computed with weights.
kappa_weighted <- function(a, b, w) {
  ok <- !is.na(a) & !is.na(b) & !is.na(w) & w > 0
  a <- a[ok]; b <- b[ok]; w <- w[ok]
  po <- weighted.mean(a == b, w)
  pa <- weighted.mean(a, w); pb <- weighted.mean(b, w)
  pe <- pa * pb + (1 - pa) * (1 - pb)
  (po - pe) / (1 - pe)
}

# Weighted percentage classified as resilient, with a design-based 95% CI
# computed on the logit scale and back-transformed.
prevalence_ci <- function(y, w) {
  d <- data.frame(y = y, w = w)
  d <- d[!is.na(d$y) & d$w > 0, ]
  des <- svydesign(ids = ~1, weights = ~w, data = d)
  ci <- as.numeric(attr(svyciprop(~y, des, method = "logit", level = 0.95), "ci"))
  c(pct = 100 * weighted.mean(d$y, d$w), lo = 100 * ci[1], hi = 100 * ci[2], n = nrow(d))
}

# ---- Composition of a score --------------------------------------------------

# Weighted regression of a standardized score on standardized adversity and
# reverse-scored symptom burden (`symptoms` names the symptom variable for the
# window used to construct the score). Positive coefficients mean that greater
# exposure or fewer symptoms, respectively, raise the score.
composition <- function(y, symptoms) {
  d <- data.frame(y = y, adv = gsms$totalsum, s = gsms[[symptoms]], w = gsms$wt2)
  d <- d[complete.cases(d) & d$w > 0, ]
  m <- lm(scale(y) ~ scale(adv) + scale(-s), data = d, weights = d$w)
  ci <- confint(m)
  c(n = nrow(d),
    w_adversity = unname(coef(m)[2]), adv_lo = ci[2, 1], adv_hi = ci[2, 2],
    w_symptoms  = unname(coef(m)[3]), sx_lo  = ci[3, 1], sx_hi  = ci[3, 2],
    r2 = summary(m)$r.squared)
}

# ---- Association between a score and a predictor or outcome -----------------

# One design-weighted linear model with both variables standardized and age at
# the first assessment and sex as covariates (sex is omitted when it is the
# predictor). With `logistic = TRUE`, when the dependent variable is
# dichotomous a weighted logistic model of that variable on the other
# (standardized) is fitted as well.
#   role = "resilience_outcome"    var is a childhood predictor of the score
#   role = "resilience_predictor"  the score is a predictor of adult outcome var
fit_assoc <- function(df, spec, var, role, spec_type, logistic = TRUE) {
  covs <- if (var == "p_female") "jage" else c("jage", "female")
  if (role == "resilience_outcome") {
    yv <- spec; xv <- var
  } else {
    yv <- var;  xv <- spec
  }

  d <- df[, c("gsms_id", "wt2", covs, yv, xv)]
  d <- d[complete.cases(d) & d$wt2 > 0, ]
  d$.y <- zs(d[[yv]])
  d$.x <- zs(d[[xv]])

  des <- svydesign(ids = ~1, weights = ~wt2, data = d)
  m   <- svyglm(as.formula(paste("`.y` ~ `.x` +", paste(covs, collapse = " + "))), design = des)
  cf  <- summary(m)$coefficients
  ci  <- suppressMessages(confint(m))[".x", ]

  bin_var <- if (!logistic) NA_character_
             else if (role == "resilience_outcome" && spec_type == "binary") spec
             else if (role == "resilience_predictor" && var %in% OUTCOME_BINARY) var
             else NA_character_
  or <- or_p <- or_lo <- or_hi <- NA_real_
  if (!is.na(bin_var)) {
    d$.b <- d[[bin_var]]
    d$.o <- zs(d[[setdiff(c(yv, xv), bin_var)]])
    des_b <- svydesign(ids = ~1, weights = ~wt2, data = d)
    mb <- suppressWarnings(svyglm(as.formula(paste("`.b` ~ `.o` +", paste(covs, collapse = " + "))),
                                  design = des_b, family = quasibinomial()))
    cb <- summary(mb)$coefficients
    ob <- exp(suppressMessages(confint(mb))[".o", ])
    or <- exp(cb[".o", "Estimate"]); or_p <- cb[".o", "Pr(>|t|)"]
    or_lo <- ob[1]; or_hi <- ob[2]
  }

  tibble(spec = spec, spec_type = spec_type, var = var, role = role, n = nrow(d),
         beta = cf[".x", "Estimate"], se = cf[".x", "Std. Error"],
         t = cf[".x", "t value"], p = cf[".x", "Pr(>|t|)"],
         ci_lo = ci[1], ci_hi = ci[2],
         or = or, or_p = or_p, or_lo = or_lo, or_hi = or_hi)
}

# ---- Difference between two scores' associations with one variable -----------

# Both associations are the standardized weighted coefficients of fit_assoc(),
# fitted to the participants with data for the predictor and both scores. The
# difference is recomputed under Rao-Wu rescaled bootstrap replicate weights;
# its standard error is the replicate standard error, the interval is the
# estimate +/- 1.96 SE, and p is from the normal approximation. The seed is
# set before each set of replicate weights is drawn.
N_REPLICATES   <- 2000
BOOTSTRAP_SEED <- 20261203

beta_w <- function(d, yv, xv, covs, w) {
  y <- zs(d[[yv]]); x <- zs(d[[xv]])
  unname(coef(lm.wfit(cbind(1, x, as.matrix(d[, covs, drop = FALSE])), y, w))[2])
}

rep_diff_test <- function(var, spec_a, spec_b) {
  covs <- if (var == "p_female") "jage" else c("jage", "female")
  d <- as.data.frame(gsms[, unique(c("wt2", covs, var, spec_a, spec_b))])
  d <- d[complete.cases(d) & d$wt2 > 0, ]
  des <- svydesign(ids = ~1, weights = ~wt2, data = d)
  set.seed(BOOTSTRAP_SEED)
  rep <- as.svrepdesign(des, type = "subbootstrap", replicates = N_REPLICATES)
  rr <- withReplicates(rep, function(w, dat) {
    a <- beta_w(dat, spec_a, var, covs, w)
    b <- beta_w(dat, spec_b, var, covs, w)
    c(a = a, b = b, diff = a - b)
  })
  est <- setNames(as.numeric(rr), c("a", "b", "diff"))
  d_est <- est[["diff"]]
  d_se  <- sqrt(diag(as.matrix(attr(rr, "var"))))[3]
  tibble(var = var, spec_a = spec_a, spec_b = spec_b, n = nrow(d),
         replicates = N_REPLICATES,
         beta_a = est[["a"]], beta_b = est[["b"]],
         diff = d_est, se = d_se,
         ci_lo = d_est - qnorm(.975) * d_se,
         ci_hi = d_est + qnorm(.975) * d_se,
         z = d_est / d_se,
         p = 2 * pnorm(-abs(d_est / d_se)))
}

# ---- Moderation of the adversity-symptom association --------------------------

# Design-weighted regression of reverse-scored symptom burden on standardized
# adversity, a standardized predictor, and their product, adjusting for age
# and sex. A negative interaction means that the predictor strengthens the
# association between adversity and symptoms. `adversity` names the adversity
# count in `df`; `symptoms` is "mh_total" (wave 1) or "mh_cum" (whole childhood).
fit_moderation <- function(df, adversity, symptoms, predictor) {
  covs <- if (predictor == "p_female") "jage" else c("jage", "female")
  d <- df[, unique(c(symptoms, predictor, adversity, covs, "wt2"))]
  d <- d[complete.cases(d), ]
  d$.y <- zs(-d[[symptoms]]); d$.a <- zs(d[[adversity]]); d$.p <- zs(d[[predictor]])
  m <- svyglm(as.formula(paste(".y ~ .a * .p +", paste(covs, collapse = " + "))),
              design = svydesign(ids = ~1, weights = ~wt2, data = d))
  s <- summary(m)$coefficients
  ci <- confint(m)
  tibble(window = ifelse(symptoms == "mh_total", "wave 1", "whole childhood"),
         predictor = predictor, predictor_label = PREDICTORS[[predictor]], n = nrow(d),
         b_interaction = s[".a:.p", 1], ci_lo = ci[".a:.p", 1], ci_hi = ci[".a:.p", 2],
         p_interaction = s[".a:.p", 4])
}

# ---- Adult outcomes -------------------------------------------------------------

# Increment in adjusted R-squared (%) when `predictors` are added to a weighted
# model of `outcome` on age and sex, both models fitted to the same rows.
adj_delta_r2 <- function(df, outcome, predictors) {
  d <- df[, c(outcome, predictors, "jage", "female", "wt2")]
  d <- d[complete.cases(d) & d$wt2 > 0, ]
  base <- summary(lm(d[[outcome]] ~ d$jage + d$female, weights = d$wt2))
  full <- summary(lm(as.formula(paste("d[[outcome]] ~",
                                      paste(sprintf("d[['%s']]", predictors), collapse = " + "),
                                      "+ d$jage + d$female")), weights = d$wt2))
  tibble(outcome = outcome, n = nrow(d),
         adj_delta_r2 = 100 * (full$adj.r.squared - base$adj.r.squared))
}

# Center and scale the columns of a matrix with weights.
wscale <- function(M, w) {
  M  <- as.matrix(M)
  mu <- colSums(M * w) / sum(w)
  C  <- sweep(M, 2, mu)
  sweep(C, 2, sqrt(colSums(C^2 * w) / sum(w)), "/")
}

# Partial Pillai's trace for a block of predictor terms in a fitted manova:
# trace(H (H + E)^-1), where H is the hypothesis matrix of the block (the sum
# of its sequential sums of squares and products) and E the residual matrix.
# For one term it equals the squared canonical correlation.
partial_pillai <- function(fit, terms) {
  ss <- summary(fit)$SS
  H  <- Reduce(`+`, ss[terms])
  E  <- ss[["Residuals"]]
  sum(diag(H %*% solve(H + E)))
}

# Design-based joint Wald test of predictor terms `terms` across the eight
# outcomes. `wide` holds one row per participant; the outcomes are stacked
# within participant, the design is clustered on participant, and the model
# has outcome-specific intercepts, outcome-specific slopes for each term, and
# age and sex effects common to the outcomes.
joint_wald <- function(wide, terms, test_terms = terms) {
  long <- pivot_longer(wide, all_of(names(OUTCOMES)), names_to = "out", values_to = "yv")
  long$out <- factor(long$out, levels = names(OUTCOMES))
  des <- svydesign(ids = ~gsms_id, weights = ~wt2, data = long)
  rhs <- paste(paste0("out:", terms), collapse = " + ")
  m   <- svyglm(as.formula(paste("yv ~ 0 + out +", rhs, "+ jage + female")), design = des)
  rt  <- regTermTest(m, as.formula(paste("~", paste(paste0("out:", test_terms), collapse = " + "))),
                     method = "Wald")
  list(F = as.numeric(rt$Ftest)[1], df1 = as.numeric(rt$df)[1],
       df2 = as.numeric(rt$ddf)[1], p = as.numeric(rt$p)[1])
}

# Partial Pillai's trace (age and sex entered first) and the joint Wald test
# for `predictors` taken together, among the participants in `mv` (complete
# outcome data).
# `Y` is the weighted-standardized outcome matrix for the same participants.
multivariate_test <- function(mv, Y, predictors) {
  X <- as.data.frame(wscale(mv[, predictors, drop = FALSE], mv$wt2))
  names(X) <- paste0("x", seq_along(predictors))
  dd <- cbind(as.data.frame(Y), X, jage = mv$jage, female = mv$female,
              wt2 = mv$wt2, gsms_id = mv$gsms_id)
  f  <- as.formula(paste("cbind(", paste(names(OUTCOMES), collapse = ","),
                         ") ~ jage + female +", paste(names(X), collapse = " + ")))
  jw <- joint_wald(dd, names(X))
  tibble(n = nrow(mv),
         pillai_partial = partial_pillai(manova(f, data = dd, weights = dd$wt2), names(X)),
         wald_F = jw$F, wald_df1 = jw$df1, wald_df2 = jw$df2, p_joint_wald = jw$p)
}

# The four groups formed by crossing an adversity threshold with
# whole-childhood diagnosis, compared with the binary 2x2 classification
# (high adversity and no diagnosis versus everyone else). The four-group model
# is the binary indicator plus two indicators that split the pooled group, so
# a Wald test of those two indicators asks whether keeping four groups
# improves prediction. Run for each outcome and for the composite.
four_group_vs_binary <- function(threshold) {
  base <- gsms %>% filter(wt2 > 0, !is.na(totalsum), !is.na(dx_child), !is.na(mh_cum))
  hi <- base$totalsum >= threshold
  base$group <- factor(paste0(ifelse(hi, "HighAdv", "LowAdv"), "_",
                              ifelse(base$dx_child == 1, "Dx", "NoDx")),
                       levels = c("LowAdv_NoDx", "HighAdv_NoDx", "LowAdv_Dx", "HighAdv_Dx"))
  map_dfr(c(names(OUTCOMES), "adult_composite"), function(o) {
    d <- base[!is.na(base[[o]]), ]
    d$.y        <- zs(d[[o]])
    d$hi_nodx   <- as.integer(d$group == "HighAdv_NoDx")
    d$g_lownodx <- as.integer(d$group == "LowAdv_NoDx")
    d$g_lowdx   <- as.integer(d$group == "LowAdv_Dx")
    des    <- svydesign(ids = ~1, weights = ~wt2, data = d)
    m_four <- svyglm(.y ~ hi_nodx + g_lownodx + g_lowdx + jage + female, design = des)
    rt     <- regTermTest(m_four, ~ g_lownodx + g_lowdx, method = "Wald")
    a0 <- summary(lm(.y ~ jage + female, data = d, weights = d$wt2))
    a1 <- summary(lm(.y ~ hi_nodx + jage + female, data = d, weights = d$wt2))
    a2 <- summary(lm(.y ~ group + jage + female, data = d, weights = d$wt2))
    tibble(threshold = threshold, outcome = ifelse(o == "adult_composite", "composite", o), n = nrow(d),
           n_low_nodx = sum(d$group == "LowAdv_NoDx"), n_high_nodx = sum(d$group == "HighAdv_NoDx"),
           n_low_dx   = sum(d$group == "LowAdv_Dx"),   n_high_dx   = sum(d$group == "HighAdv_Dx"),
           adj_dr2_binary = 100 * (a1$adj.r.squared - a0$adj.r.squared),
           adj_dr2_four   = 100 * (a2$adj.r.squared - a0$adj.r.squared),
           wald_F_four_vs_binary = as.numeric(rt$Ftest)[1],
           df1 = as.numeric(rt$df)[1], df2 = as.numeric(rt$ddf)[1],
           p_four_vs_binary = as.numeric(rt$p)[1])
  })
}

# Weighted mean composite adult functioning (95% CI) in each of the four
# groups and under the binary 2x2 classification.
four_group_means <- function(threshold) {
  d <- gsms %>% filter(wt2 > 0, !is.na(totalsum), !is.na(dx_child), !is.na(adult_composite))
  d$cell <- factor(paste0(ifelse(d$totalsum >= threshold, "High adversity", "Low adversity"), " / ",
                          ifelse(d$dx_child == 1, "diagnosis", "no diagnosis")),
                   levels = c("Low adversity / no diagnosis", "High adversity / no diagnosis",
                              "Low adversity / diagnosis", "High adversity / diagnosis"))
  d$resilient <- factor(ifelse(d$totalsum >= threshold & d$dx_child == 0,
                               "Classified resilient", "Classified not resilient"))
  des <- svydesign(ids = ~1, weights = ~wt2, data = d)
  one <- function(by, grouping) {
    sm <- svyby(~adult_composite, as.formula(paste0("~", by)), des, svymean)
    ci <- confint(sm)
    tibble(threshold = threshold, grouping = grouping, group = as.character(sm[[by]]),
           n = as.numeric(table(d[[by]])[as.character(sm[[by]])]),
           mean = sm$adult_composite, lo = ci[, 1], hi = ci[, 2])
  }
  bind_rows(one("cell", "four groups"), one("resilient", "binary 2x2"))
}
