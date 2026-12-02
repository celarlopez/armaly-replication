# 08_covariate_adjustment.R
# Goal: check whether adjusting for pre-treatment covariates changes the
#       extension results or makes them more precise.
# Inputs:  data/analysis_sample.rds
# Outputs: output/tables/covariate_adjusted_*.csv

# PRE-SPECIFIED DESIGN (written and committed to Git BEFORE this script was run)
# - The unadjusted analysis remains the primary analysis.
# - Covariates (fixed list): partisanship, ideology, attendance, knowledge_score,
#   age_scaled, education_scaled, female, white.
# - Missing values are replaced with the sample mean. Party ID and ideology also
#   get a 0/1 "was missing" flag. This keeps all 272 respondents.
# - Model: same interaction model plus the covariates (additively).
# - Quantities: the effect of the story at the 25th percentile of Christian
#   nationalism for religious, personal, and their difference, plus the eight
#   decision-making factors.
# - Both adjusted and unadjusted results are reported whatever they show.
# - If the adjusted interval for the difference still includes zero, the
#   conclusion is unchanged.

library(tidyverse)
source("code/00_helpers.R")

# STEP 1: load data and set up -------------------------------------------------
analysis_sample <- readRDS("data/analysis_sample.rds") |>
  mutate(religious_minus_personal = religious_support - personal_support)

low_cn_value <- as.numeric(quantile(analysis_sample$christian_nationalism, 0.25))

covariate_names <- c("partisanship", "ideology", "attendance", "knowledge_score",
                     "age_scaled", "education_scaled", "female", "white")
missing_flag_names <- c("partisanship_missing", "ideology_missing")

# STEP 2: handle missing covariate values ----------------------------------------
cat("Missing values per covariate:\n")
print(colSums(is.na(analysis_sample[, covariate_names])))

adjusted_sample <- analysis_sample |>
  mutate(
    # flags must be created BEFORE we fill in the missing values
    partisanship_missing = as.integer(is.na(partisanship)),
    ideology_missing     = as.integer(is.na(ideology)),
    across(all_of(covariate_names), \(x) replace_na(x, mean(x, na.rm = TRUE)))
  )

stopifnot(nrow(adjusted_sample) == 272)

# STEP 3: randomization check ------------------------------------------------------
# If the story was randomly assigned, covariates should NOT predict who got it.
balance_model <- lm(
  reformulate(c(covariate_names, missing_flag_names), response = "alito_story"),
  data = adjusted_sample
)
f_stat <- summary(balance_model)$fstatistic
cat("\nBalance test, p-value that covariates jointly predict assignment:",
    round(pf(f_stat[1], f_stat[2], f_stat[3], lower.tail = FALSE), 3), "\n")

# STEP 4: fit each outcome with and without covariates ------------------------------------
outcome_labels <- c(
  laws_support             = "Laws passed by Congress",
  precedent_support        = "Past Supreme Court decisions",
  science_support          = "Scientific evidence",
  politicians_support      = "Politicians' opinions",
  interest_groups_support  = "Interest groups' opinions",
  religious_support        = "Religious considerations",
  personal_support         = "Personal considerations",
  partisan_support         = "Partisan preferences",
  religious_minus_personal = "Difference (religious - personal)"
)

base_terms     <- "alito_story * christian_nationalism"
adjusted_terms <- paste(base_terms, "+",
                        paste(c(covariate_names, missing_flag_names), collapse = " + "))

compare_models <- map_dfr(names(outcome_labels), \(variable) {
  unadjusted_model <- lm(reformulate(base_terms, response = variable),
                         data = adjusted_sample)
  adjusted_model   <- lm(reformulate(adjusted_terms, response = variable),
                         data = adjusted_sample)
  
  bind_rows(
    effect_of_story_at(unadjusted_model, low_cn_value, outcome_labels[[variable]]) |>
      mutate(model = "Unadjusted", df = df.residual(unadjusted_model)),
    effect_of_story_at(adjusted_model, low_cn_value, outcome_labels[[variable]]) |>
      mutate(model = "Adjusted", df = df.residual(adjusted_model))
  )
}) |>
  mutate(p_value = 2 * pt(-abs(effect / std_error), df))

# STEP 5: main comparison table --------------------------------------------------------
comparison_table <- compare_models |>
  select(outcome, model, effect, std_error, ci_low, ci_high, p_value) |>
  pivot_wider(names_from = model,
              values_from = c(effect, std_error, ci_low, ci_high, p_value)) |>
  mutate(se_ratio = std_error_Adjusted / std_error_Unadjusted) |>
  select(outcome,
         effect_Unadjusted, std_error_Unadjusted,
         effect_Adjusted,   std_error_Adjusted,
         ci_low_Adjusted, ci_high_Adjusted, se_ratio) |>
  mutate(across(where(is.numeric), \(x) round(x, 3)))

print(comparison_table)
write_csv(comparison_table, "output/tables/covariate_adjusted_comparison.csv")

# STEP 6: Holm-adjusted p-values for the eight factors (adjusted model) -------------------
eight_factor_adjusted <- compare_models |>
  filter(model == "Adjusted", outcome != "Difference (religious - personal)") |>
  mutate(p_holm = p.adjust(p_value, method = "holm")) |>
  select(outcome, effect, std_error, ci_low, ci_high, p_value, p_holm) |>
  arrange(desc(effect)) |>
  mutate(across(where(is.numeric), \(x) round(x, 3)))

print(eight_factor_adjusted)
write_csv(eight_factor_adjusted, "output/tables/covariate_adjusted_eight_factors.csv")

# SAFETY CHECKS ------------------------------------------------------------------
# Make sure the helper works with extra covariates. (With an outdated helper,
# this would silently produce wrong numbers.)
check_model <- lm(reformulate(adjusted_terms, response = "religious_support"),
                  data = adjusted_sample)
manual_effect <- coef(check_model)["alito_story"] +
  low_cn_value * coef(check_model)["alito_story:christian_nationalism"]
helper_effect <- effect_of_story_at(check_model, low_cn_value, "check")$effect
stopifnot(abs(manual_effect - helper_effect) < 1e-10)

# The unadjusted result should match the main extension (.090)
unadjusted_check <- compare_models |>
  filter(model == "Unadjusted", outcome == "Religious considerations")
stopifnot(round(unadjusted_check$effect, 3) == 0.09)