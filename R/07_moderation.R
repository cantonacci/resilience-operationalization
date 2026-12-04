# ---------------------------------------------------------------------------
# 07_moderation.R
# Purpose  Test whether each childhood predictor moderates the association
#          between adversity and symptom burden, at wave 1 and across
#          childhood (fit_moderation() in functions.R).
# Inputs   `gsms`, PREDICTORS.
# Outputs  tables/moderation.csv
# Produces Results: Moderation Effects Were Rare and Differed Across
#          Measurement Windows; Supplementary Methods: Moderation Models.
# ---------------------------------------------------------------------------

moderation <- map_dfr(c("mh_total", "mh_cum"), function(symptoms) {
  map_dfr(names(PREDICTORS), function(predictor) {
    fit_moderation(gsms, "totalsum", symptoms, predictor)
  })
})
write_table(moderation, "moderation")
