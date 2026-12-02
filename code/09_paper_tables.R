# 09_paper_tables.R
# Goal: turn the saved results into paper-ready tables and a list of key
#       numbers the paper can quote.
# Inputs:  CSV files in output/tables/, models in output/, data/analysis_sample.rds
# Outputs: output/paper_tables/*.csv and output/paper_tables/key_numbers.rds

library(tidyverse)
source("code/00_helpers.R")

OUTPUT_FOLDER <- "output/paper_tables"
dir.create(OUTPUT_FOLDER, showWarnings = FALSE, recursive = TRUE)

# FORMATTING HELPERS ---------------------------------------------------------
fmt        <- function(x, digits = 3) formatC(x, format = "f", digits = digits)
fmt_est_se <- function(estimate, se) paste0(fmt(estimate), " (", fmt(se), ")")
fmt_ci     <- function(low, high) paste0("[", fmt(low), ", ", fmt(high), "]")
fmt_pct    <- function(x) paste0(fmt(100 * x, 1), "%")

read_results <- function(file_name) {
  read_csv(file.path("output/tables", file_name), show_col_types = FALSE)
}

# TABLE 1: reproduced vs. published Table 3 ------------------------------------
table3_model <- readRDS("output/table3_model.rds")

term_order <- c("Treatment", "Christian nationalism",
                "Treatment x Christian nationalism", "Constant")

table1_replication <- read_results("table3_reproduced.csv") |>
  mutate(term = factor(term, levels = term_order)) |>
  arrange(term) |>
  transmute(
    Term       = as.character(term),
    Published  = fmt_est_se(published_estimate, published_se),
    Reproduced = fmt_est_se(reproduced_estimate, reproduced_se)
  ) |>
  add_row(Term = "Observations", Published = "272",
          Reproduced = as.character(nobs(table3_model)))

# TABLE 2: main extension ----------------------------------------------------------
extension_results <- read_results("extension_results.csv")

table2_extension <- extension_results |>
  transmute(
    Outcome       = outcome,
    `Effect (SE)` = fmt_est_se(effect, std_error),
    `95% CI`      = fmt_ci(ci_low, ci_high)
  )

# APPENDIX TABLE A1: other comparison points ----------------------------------------
tableA1_percentiles <- read_results("extension_by_percentile.csv") |>
  transmute(
    Percentile    = paste0(round(percentile * 100), "th"),
    `CN value`    = fmt(cn_value),
    Outcome       = outcome,
    `Effect (SE)` = fmt_est_se(effect, std_error),
    `95% CI`      = fmt_ci(ci_low, ci_high)
  )

# APPENDIX TABLE A2: all eight factors -------------------------------------------------
tableA2_all_factors <- read_results("all_factors_results.csv") |>
  transmute(
    Factor             = outcome,
    `Baseline support` = fmt(control_mean),
    `Effect (SE)`      = fmt_est_se(effect, std_error),
    `95% CI`           = fmt_ci(ci_low, ci_high),
    p                  = fmt(p_value),
    `Holm p`           = fmt(p_holm)
  )

# APPENDIX TABLE A3: low / middle / high groups ----------------------------------------
tableA3_binned <- read_results("binned_effects.csv") |>
  mutate(cn_bin = factor(cn_bin, levels = c("Low", "Middle", "High"))) |>
  transmute(
    Outcome                = outcome,
    Group                  = as.character(cn_bin),
    `n (control/treated)`  = paste0(n_control, "/", n_treated),
    `Mean CN`              = fmt(mean_cn),
    `Effect`               = fmt(estimate),
    `95% CI`               = fmt_ci(conf.low, conf.high)
  )

# APPENDIX TABLE A4: covariate-adjusted comparison ----------------------------------------
covariate_comparison <- read_results("covariate_adjusted_comparison.csv")

tableA4_covariates <- covariate_comparison |>
  transmute(
    Outcome                       = outcome,
    `Unadjusted effect (SE)`      = fmt_est_se(effect_Unadjusted, std_error_Unadjusted),
    `Adjusted effect (SE)`        = fmt_est_se(effect_Adjusted, std_error_Adjusted),
    `Adjusted 95% CI`             = fmt_ci(ci_low_Adjusted, ci_high_Adjusted),
    `SE ratio`                    = fmt(se_ratio, 2)
  )

# APPENDIX TABLE A5: floor and ceiling ---------------------------------------------------
tableA5_floor_ceiling <- read_results("floor_ceiling.csv") |>
  transmute(
    Group                  = group,
    `Religious: floor`     = fmt_pct(religious_at_floor),
    `Religious: ceiling`   = fmt_pct(religious_at_ceiling),
    `Personal: floor`      = fmt_pct(personal_at_floor),
    `Personal: ceiling`    = fmt_pct(personal_at_ceiling)
  )

# APPENDIX TABLE A6: manipulation-check sample ------------------------------------------
tableA6_manipulation_check <- read_results("extension_passed_check.csv") |>
  transmute(
    Outcome       = outcome,
    `Effect (SE)` = fmt_est_se(effect, std_error),
    `95% CI`      = fmt_ci(ci_low, ci_high),
    N             = n
  )

# SAVE ALL TABLES ----------------------------------------------------------------------
paper_tables <- list(
  table1_replication         = table1_replication,
  table2_extension           = table2_extension,
  tableA1_percentiles        = tableA1_percentiles,
  tableA2_all_factors        = tableA2_all_factors,
  tableA3_binned             = tableA3_binned,
  tableA4_covariates         = tableA4_covariates,
  tableA5_floor_ceiling      = tableA5_floor_ceiling,
  tableA6_manipulation_check = tableA6_manipulation_check
)

iwalk(paper_tables, \(table, name) {
  write_csv(table, file.path(OUTPUT_FOLDER, paste0(name, ".csv")))
})

print(table1_replication)
print(table2_extension)

# KEY NUMBERS FOR THE TEXT ----------------------------------------------------------------
analysis_sample <- readRDS("data/analysis_sample.rds")

# Where does the story's effect on the religious item stop being significant?
# (Same direct test as in 03_reproduce_figure4.R)
effect_by_cn <- map_dfr(seq(0, 1, by = 0.001), \(cn) {
  effect_of_story_at(table3_model, cn, "religious")
})
cutoff_ours <- min(effect_by_cn$cn_value[effect_by_cn$ci_low <= 0])
stopifnot(abs(cutoff_ours - 0.424) < 0.001)

# The authors hard-coded their dashed line at this value in FiguresCode.r
cutoff_authors <- 0.495

treated_cn <- analysis_sample$christian_nationalism[analysis_sample$alito_story == 1]

# Manipulation check: same definition as in 07_extension_robustness.R
analysis_sample <- analysis_sample |>
  mutate(passed_check = case_when(
    group == "alito"   ~ q227 == 1,
    group == "control" ~ q228 == 2
  ))

table3_coefs <- coef(table3_model)

key_numbers <- list(
  n_survey              = 1136,
  n_total               = nrow(analysis_sample),
  n_control             = sum(analysis_sample$alito_story == 0),
  n_treated             = sum(analysis_sample$alito_story == 1),
  cn_p25                = as.numeric(quantile(analysis_sample$christian_nationalism, 0.25)),
  cutoff_ours           = cutoff_ours,
  cutoff_authors        = cutoff_authors,
  share_treated_below_ours    = mean(treated_cn < cutoff_ours),
  share_treated_below_authors = mean(treated_cn < cutoff_authors),
  share_treated_at_or_below_half = mean(treated_cn <= 0.5),
  crossover_cn          = unname(-table3_coefs["alito_story"] /
                                   table3_coefs["alito_story:christian_nationalism"]),
  religious_effect      = extension_results$effect[1],
  religious_ci_low      = extension_results$ci_low[1],
  religious_ci_high     = extension_results$ci_high[1],
  personal_effect       = extension_results$effect[2],
  personal_ci_low       = extension_results$ci_low[2],
  personal_ci_high      = extension_results$ci_high[2],
  difference_effect     = extension_results$effect[3],
  difference_se         = extension_results$std_error[3],
  difference_ci_low     = extension_results$ci_low[3],
  difference_ci_high    = extension_results$ci_high[3],
  adjusted_difference_effect  = covariate_comparison$effect_Adjusted[covariate_comparison$outcome == "Difference (religious - personal)"],
  adjusted_difference_ci_low  = covariate_comparison$ci_low_Adjusted[covariate_comparison$outcome == "Difference (religious - personal)"],
  adjusted_difference_ci_high = covariate_comparison$ci_high_Adjusted[covariate_comparison$outcome == "Difference (religious - personal)"],
  se_ratio_min          = min(covariate_comparison$se_ratio),
  se_ratio_max          = max(covariate_comparison$se_ratio),
  pass_rate_alito       = mean(analysis_sample$passed_check[analysis_sample$group == "alito"]),
  pass_rate_control     = mean(analysis_sample$passed_check[analysis_sample$group == "control"])
)

saveRDS(key_numbers, file.path(OUTPUT_FOLDER, "key_numbers.rds"))

cat("\nKey numbers saved:\n")
print(enframe(key_numbers, name = "name", value = "value") |>
        mutate(value = round(as.numeric(value), 3)), n = Inf)

cat("\nFiles in", OUTPUT_FOLDER, ":\n")
print(list.files(OUTPUT_FOLDER))