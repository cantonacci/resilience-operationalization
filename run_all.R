# ---------------------------------------------------------------------------
# run_all.R
# Purpose  Run the full R analysis pipeline in order, in one session.
# Inputs   config/config.yml and the GSMS data files it points to.
# Outputs  <output_dir>/tables/*.csv, <output_dir>/figure_inputs/*.csv,
#          <output_dir>/sessionInfo.txt
# Usage    Rscript run_all.R        (from the repository root, or `make`)
# ---------------------------------------------------------------------------

file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
ROOT <- if (length(file_arg)) dirname(normalizePath(sub("^--file=", "", file_arg))) else getwd()

SCRIPTS <- c(
  "functions.R",
  "01_build_data.R",
  "02_score_resilience.R",
  "03_sample_description.R",
  "04_prevalence_agreement_composition.R",
  "05_associations.R",
  "06_difference_tests.R",
  "07_moderation.R",
  "08_adult_outcomes.R",
  "09_adversity_count_ses.R",
  "10_assessment_count_sensitivity.R",
  "11_threshold_sensitivity.R",
  "12_copeland_reproduction.R",
  "13_figure_inputs.R"
)

for (script in SCRIPTS) {
  message("==== ", script, " ====")
  source(file.path(ROOT, "R", script), echo = FALSE)
}

writeLines(capture.output(sessionInfo()), file.path(CONFIG$output_dir, "sessionInfo.txt"))
message("Done. Tables and figure inputs are in ", CONFIG$output_dir)
