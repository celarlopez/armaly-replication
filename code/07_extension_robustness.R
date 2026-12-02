# 07_extension_robustness.R
# Goal: check how sensitive the extension is to our choices.
#   A. different definitions of "lower" Christian nationalism
#   B. the story's effect across the whole scale (figures)
#   C. floor and ceiling effects on the two outcomes
#   D. only respondents who passed the manipulation check
# Inputs: data/analysis_sample.rds, output/extension_models.rds
# Outputs: tables and figures in output/

library(tidyverse)
source("code/00_helpers.R")

analysis_sample <- readRDS("data/analysis_sample.rds") |>
  mutate(religious_minus_personal = religious_support - personal_support)
models <- readRDS("output/extension_models.rds")

low_cn_value <- as.numeric(quantile(analysis_sample$christian_nationalism, 0.25))

# A. OTHER COMPARISON POINTS ---------------------------------------------------
# The main analysis uses the 25th percentile. Here we show the 10th, 25th,
# 50th, and 75th percentiles for comparison.
percentile_points <- c(0.10, 0.25, 0.50, 0.75)
cn_at_percentile  <- as.numeric(quantile(analysis_sample$christian_nationalism,
                                         percentile_points))

by_percentile <- map2_dfr(percentile_points, cn_at_percentile, \(p, cn) {
  bind_rows(
    effect_of_story_at(models$religious, cn, "Religious"),
    effect_of_story_at(models$personal,  cn, "Personal"),
    effect_of_story_at(models$gap,       cn, "Difference")
  ) |>
    mutate(percentile = p)
}) |>
  select(percentile, cn_value, outcome, effect, std_error, ci_low, ci_high) |>
  mutate(across(where(is.numeric), \(x) round(x, 3)))

print(by_percentile)
write_csv(by_percentile, "output/tables/extension_by_percentile.csv")

# B. EFFECTS ACROSS THE FULL SCALE ---------------------------------------------
cn_grid <- seq(0, 1, by = 0.01)

effects_across_scale <- map_dfr(cn_grid, \(cn) {
  bind_rows(
    effect_of_story_at(models$religious, cn, "Religious considerations"),
    effect_of_story_at(models$personal,  cn, "Personal considerations"),
    effect_of_story_at(models$gap,       cn, "Difference (religious - personal)")
  )
})

# Figure: story effect on each item
figure_item_effects <- effects_across_scale |>
  filter(outcome != "Difference (religious - personal)") |>
  ggplot(aes(x = cn_value, y = effect, color = outcome, fill = outcome)) +
  geom_hline(yintercept = 0, color = "grey50") +
  geom_ribbon(aes(ymin = ci_low, ymax = ci_high), alpha = 0.2, color = NA) +
  geom_line(linewidth = 1) +
  geom_vline(xintercept = low_cn_value, linetype = "dashed", color = "grey40") +
  geom_rug(data = analysis_sample, aes(x = christian_nationalism),
           inherit.aes = FALSE, sides = "b", alpha = 0.3) +
  labs(x = "Christian nationalism",
       y = "Effect of Alito story on support (0-1 scale)",
       color = NULL, fill = NULL,
       caption = "Dashed line: 25th percentile. Marks along the bottom show respondents.") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

# Figure: the difference between the two effects
figure_difference <- effects_across_scale |>
  filter(outcome == "Difference (religious - personal)") |>
  ggplot(aes(x = cn_value, y = effect)) +
  geom_hline(yintercept = 0, color = "grey50") +
  geom_ribbon(aes(ymin = ci_low, ymax = ci_high), alpha = 0.25) +
  geom_line(linewidth = 1) +
  geom_vline(xintercept = low_cn_value, linetype = "dashed", color = "grey40") +
  geom_rug(data = analysis_sample, aes(x = christian_nationalism),
           inherit.aes = FALSE, sides = "b", alpha = 0.3) +
  labs(x = "Christian nationalism",
       y = "Difference in story effect (religious - personal)",
       caption = "Dashed line: 25th percentile. Marks along the bottom show respondents.") +
  theme_minimal(base_size = 12)

print(figure_item_effects)
print(figure_difference)
ggsave("output/figures/extension_item_effects.png", figure_item_effects,
       width = 6.5, height = 5, dpi = 300)
ggsave("output/figures/extension_difference.png", figure_difference,
       width = 6.5, height = 5, dpi = 300)

# C. FLOOR AND CEILING EFFECTS -----------------------------------------------------
# Share of respondents at the lowest (0) or highest (1) possible answer.
floor_ceiling <- analysis_sample |>
  summarise(
    religious_at_floor   = mean(religious_support == 0),
    religious_at_ceiling = mean(religious_support == 1),
    personal_at_floor    = mean(personal_support == 0),
    personal_at_ceiling  = mean(personal_support == 1),
    .by = group
  ) |>
  mutate(across(where(is.numeric), \(x) round(x, 3)))

print(floor_ceiling)
write_csv(floor_ceiling, "output/tables/floor_ceiling.csv")

# D. ONLY RESPONDENTS WHO PASSED THE MANIPULATION CHECK ------------------------------
# Alito group: should remember the story was about Samuel Alito (q227 == 1).
# Control group: should remember it was about the shape of the bench (q228 == 2).
analysis_sample <- analysis_sample |>
  mutate(passed_check = case_when(
    group == "alito"   ~ q227 == 1,
    group == "control" ~ q228 == 2
  ))

print(table(analysis_sample$group, analysis_sample$passed_check, useNA = "ifany"))

passed_sample <- analysis_sample |> filter(passed_check %in% TRUE)

# We keep the SAME comparison point (0.375) so results are comparable.
passed_results <- bind_rows(
  effect_of_story_at(
    lm(religious_support ~ alito_story * christian_nationalism, data = passed_sample),
    low_cn_value, "Religious"),
  effect_of_story_at(
    lm(personal_support ~ alito_story * christian_nationalism, data = passed_sample),
    low_cn_value, "Personal"),
  effect_of_story_at(
    lm(religious_minus_personal ~ alito_story * christian_nationalism, data = passed_sample),
    low_cn_value, "Difference")
) |>
  mutate(n = nrow(passed_sample), across(where(is.numeric), \(x) round(x, 3)))

print(passed_results)
write_csv(passed_results, "output/tables/extension_passed_check.csv")