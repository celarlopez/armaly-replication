# 06_functional_form.R
# Goal: check whether the straight-line interaction model in Table 3 describes
#       the data well, using three Christian nationalism groups instead.
# Inputs:  data/analysis_sample.rds, output/extension_models.rds
# Outputs: output/tables/binned_effects.csv, output/figures/functional_form_check.png
#
# PREDICTION (written before running): if the linear model is adequate, the
# group-specific effects should fall within the line's confidence band.

library(tidyverse)
library(broom)
source("code/00_helpers.R")

analysis_sample <- readRDS("data/analysis_sample.rds") |>
  mutate(religious_minus_personal = religious_support - personal_support)
models <- readRDS("output/extension_models.rds")

# STEP 1: split respondents into low / middle / high Christian nationalism -----------
# Cutpoints are the 33rd and 67th percentiles of the 272 respondents. Many people
# answer exactly 0.50, so the three groups will not be perfectly equal in size.
bin_cutpoints <- quantile(analysis_sample$christian_nationalism, c(1/3, 2/3))
print(bin_cutpoints)

analysis_sample <- analysis_sample |>
  mutate(cn_bin = factor(
    case_when(
      christian_nationalism <= bin_cutpoints[1] ~ "Low",
      christian_nationalism <= bin_cutpoints[2] ~ "Middle",
      TRUE                                      ~ "High"
    ),
    levels = c("Low", "Middle", "High")
  ))

# Group sizes and average Christian nationalism within each group
bin_summary <- analysis_sample |>
  summarise(
    mean_cn   = mean(christian_nationalism),
    n_control = sum(alito_story == 0),
    n_treated = sum(alito_story == 1),
    .by = cn_bin
  )
print(bin_summary)

# STEP 2: estimate the story's effect separately within each group -------------------------
# No interaction and no straight-line assumption: just treatment vs. control
# within each group.
outcomes <- c(
  "Religious considerations"          = "religious_support",
  "Personal considerations"           = "personal_support",
  "Difference (religious - personal)" = "religious_minus_personal"
)
outcome_order <- names(outcomes)

binned_effects <- map_dfr(names(outcomes), \(label) {
  analysis_sample |>
    group_by(cn_bin) |>
    group_modify(\(bin_data, bin_key) {
      fit <- lm(reformulate("alito_story", response = outcomes[[label]]),
                data = bin_data)
      tidy(fit, conf.int = TRUE) |> filter(term == "alito_story")
    }) |>
    ungroup() |>
    mutate(outcome = label)
}) |>
  left_join(bin_summary, by = "cn_bin") |>
  mutate(outcome = factor(outcome, levels = outcome_order))

binned_table <- binned_effects |>
  select(outcome, cn_bin, n_control, n_treated, mean_cn,
         estimate, conf.low, conf.high) |>
  mutate(across(where(is.numeric), \(x) round(x, 3)))

print(binned_table)
write_csv(binned_table, "output/tables/binned_effects.csv")

# STEP 3: the straight-line model's effects across the scale (for comparison) -------------
model_list <- list(
  "Religious considerations"          = models$religious,
  "Personal considerations"           = models$personal,
  "Difference (religious - personal)" = models$gap
)

linear_curve <- imap_dfr(model_list, \(model, label) {
  map_dfr(seq(0, 1, by = 0.01), \(cn) effect_of_story_at(model, cn, label))
}) |>
  mutate(outcome = factor(outcome, levels = outcome_order))

# STEP 4: plot the line with the group estimates on top -----------------------------------
figure_functional_form <- ggplot() +
  geom_hline(yintercept = 0, color = "grey50") +
  geom_ribbon(data = linear_curve,
              aes(x = cn_value, ymin = ci_low, ymax = ci_high), alpha = 0.2) +
  geom_line(data = linear_curve, aes(x = cn_value, y = effect)) +
  geom_pointrange(data = binned_effects,
                  aes(x = mean_cn, y = estimate, ymin = conf.low, ymax = conf.high)) +
  facet_wrap(~ outcome, ncol = 1) +
  labs(x = "Christian nationalism",
       y = "Effect of Alito story",
       caption = "Line and band: linear interaction model. Points: separate estimates for low, middle, and high groups.") +
  theme_minimal(base_size = 12)

print(figure_functional_form)
ggsave("output/figures/functional_form_check.png", figure_functional_form,
       width = 6.5, height = 8, dpi = 300)