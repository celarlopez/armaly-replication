# 04_extension.R
# Goal: ask whether the Alito story raised acceptance of RELIGIOUS considerations
#       more than PERSONAL considerations among respondents LOWER in Christian
#       nationalism.
# Input:  data/analysis_sample.rds   (made by 01_build_data.R)
# Output: output/tables/extension_results.csv

library(tidyverse)
source("code/00_helpers.R")   # loads effect_of_story_at()

# DECISIONS MADE IN ADVANCE (before looking at any extension results) -----------
# "Lower in Christian nationalism" = the 25th percentile of the scale among all
# 272 respondents in the control and Alito groups.
LOW_CN_PERCENTILE <- 0.25

# STEP 1: load data and create the gap outcome -------------------------------
analysis_sample <- readRDS("data/analysis_sample.rds") |>
  mutate(
    # Positive gap = respondent accepts religious considerations MORE than
    # personal considerations. Range is -1 to 1.
    religious_minus_personal = religious_support - personal_support
  )

low_cn_value <- as.numeric(quantile(analysis_sample$christian_nationalism,
                                    LOW_CN_PERCENTILE))
cat("Low Christian nationalism cutoff (25th percentile):", low_cn_value, "\n")

# STEP 2: fit the same model for three outcomes --------------------------------
model_religious <- lm(religious_support ~ alito_story * christian_nationalism,
                      data = analysis_sample)
model_personal  <- lm(personal_support ~ alito_story * christian_nationalism,
                      data = analysis_sample)
model_gap       <- lm(religious_minus_personal ~ alito_story * christian_nationalism,
                      data = analysis_sample)

# STEP 4: build the results table --------------------------------------------------
extension_results <- bind_rows(
  effect_of_story_at(model_religious, low_cn_value, "Religious considerations"),
  effect_of_story_at(model_personal,  low_cn_value, "Personal considerations"),
  effect_of_story_at(model_gap,       low_cn_value, "Difference (religious - personal)")
) |>
  mutate(across(where(is.numeric), \(x) round(x, 3)))

print(extension_results)

# Check: religious effect minus personal effect should equal the difference
cat("\nCheck:",
    extension_results$effect[1] - extension_results$effect[2],
    "should equal",
    extension_results$effect[3], "\n")

# STEP 5: save ------------------------------------------------------------------------
write_csv(extension_results, "output/tables/extension_results.csv")
saveRDS(list(religious = model_religious,
             personal  = model_personal,
             gap       = model_gap),
        "output/extension_models.rds")