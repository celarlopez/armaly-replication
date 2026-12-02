# 02_reproduce_table3.R
# Goal: reproduce Table 3 of Armaly et al. (2026): the effect of the Alito
#       story on support for religious considerations, by Christian nationalism.
# Input:  data/analysis_sample.rds   (made by 01_build_data.R)
# Output: output/tables/table3_reproduced.csv

library(tidyverse)
library(broom)   # turns regression output into a tidy table

# STEP 1: load the analysis sample ----------------------------------------
analysis_sample <- readRDS("data/analysis_sample.rds")

# STEP 2: run the regression ----------------------------------------------
# The outcome is support for religious considerations (0 to 1).
# alito_story * christian_nationalism means R fits:
#   - an effect of the story,
#   - an effect of Christian nationalism, and
#   - an interaction, which lets the story's effect change across the scale.
table3_model <- lm(
  religious_support ~ alito_story * christian_nationalism,
  data = analysis_sample
)

# STEP 3: put the results in a readable table ------------------------------
table3_reproduced <- tidy(table3_model) |>
  mutate(
    term = recode(term,
                  "(Intercept)"                     = "Constant",
                  "alito_story"                     = "Treatment",
                  "christian_nationalism"           = "Christian nationalism",
                  "alito_story:christian_nationalism" = "Treatment x Christian nationalism"
    )
  ) |>
  select(term, estimate, std.error)

# STEP 4: compare with the published Table 3 --------------------------------
table3_published <- tibble(
  term = c("Constant", "Treatment", "Christian nationalism",
           "Treatment x Christian nationalism"),
  published_estimate = c(0.055, 0.213, 0.789, -0.329),
  published_se       = c(0.061, 0.084, 0.109,  0.151)
)

table3_comparison <- table3_published |>
  left_join(table3_reproduced, by = "term") |>
  rename(reproduced_estimate = estimate, reproduced_se = std.error) |>
  mutate(across(where(is.numeric), \(x) round(x, 3)))

print(table3_comparison)
cat("\nObservations used:", nobs(table3_model), "(published: 272)\n")

# STEP 5: save results -------------------------------------------------------
write_csv(table3_comparison, "output/tables/table3_reproduced.csv")
saveRDS(table3_model, "output/table3_model.rds")   # reused for Figure 4
