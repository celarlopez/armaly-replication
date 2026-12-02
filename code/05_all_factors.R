# 05_all_factors.R
# Goal: test whether the Alito story's effect, among respondents LOWER in
#       Christian nationalism, differs across all eight judicial decision-making
#       factors, as legitimation theory predicts.
# Inputs:  data/analysis_sample.rds
# Outputs: output/tables/all_factors_results.csv and two figures

library(tidyverse)
source("code/00_helpers.R")

# PREDICTIONS WRITTEN BEFORE RUNNING THIS SCRIPT -------------------------------
# P1: positive effects on lower-baseline factors (religious, personal, partisan,
#     politicians, interest groups)
# P2: effects near zero on high-baseline factors (precedent, laws, science)
# P3: the lower the control group's baseline support, the larger the effect

LOW_CN_PERCENTILE <- 0.25   # same comparison point as the main extension

analysis_sample <- readRDS("data/analysis_sample.rds")
low_cn_value <- as.numeric(quantile(analysis_sample$christian_nationalism,
                                    LOW_CN_PERCENTILE))

# STEP 1: names of the eight outcome variables and how to label them -------------
factor_labels <- c(
  laws_support            = "Laws passed by Congress",
  precedent_support       = "Past Supreme Court decisions",
  science_support         = "Scientific evidence",
  politicians_support     = "Politicians' opinions",
  interest_groups_support = "Interest groups' opinions",
  religious_support       = "Religious considerations",
  personal_support        = "Personal considerations",
  partisan_support        = "Partisan preferences"
)

# Factors we predicted people already endorse (high baseline support)
high_baseline_factors <- c("laws_support", "precedent_support", "science_support")

# STEP 2: fit the same interaction model for each factor ------------------------
factor_results <- map_dfr(names(factor_labels), \(variable) {
  model <- lm(
    reformulate("alito_story * christian_nationalism", response = variable),
    data = analysis_sample
  )
  
  effect_of_story_at(model, low_cn_value, factor_labels[[variable]]) |>
    mutate(
      variable     = variable,
      # control group's average support = the "baseline"
      control_mean = mean(analysis_sample[[variable]][analysis_sample$alito_story == 0]),
      df           = df.residual(model)
    )
}) |>
  mutate(
    predicted_group = if_else(variable %in% high_baseline_factors,
                              "High baseline", "Lower baseline"),
    p_value = 2 * pt(-abs(effect / std_error), df),
    # Eight tests at once: Holm adjustment guards against chance findings
    p_holm  = p.adjust(p_value, method = "holm")
  )

# STEP 3: results table ---------------------------------------------------------------
all_factors_table <- factor_results |>
  arrange(control_mean) |>
  select(outcome, predicted_group, control_mean, effect, std_error,
         ci_low, ci_high, p_value, p_holm) |>
  mutate(across(where(is.numeric), \(x) round(x, 3)))

print(all_factors_table)
write_csv(all_factors_table, "output/tables/all_factors_results.csv")

# STEP 4: figure 1 - effect on each factor, with confidence intervals ---------------------
figure_all_factors <- factor_results |>
  ggplot(aes(x = effect, y = reorder(outcome, -control_mean),
             color = predicted_group)) +
  geom_vline(xintercept = 0, color = "grey50") +
  geom_pointrange(aes(xmin = ci_low, xmax = ci_high)) +
  scale_color_manual(values = c("Lower baseline" = "black",
                                "High baseline"  = "grey60")) +
  labs(x = "Effect of Alito story at 25th percentile of Christian nationalism",
       y = NULL, color = NULL,
       caption = "Factors ordered by control group baseline support (lowest at top).") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

# STEP 5: figure 2 - effect against baseline support (prediction P3) -------------------------
figure_baseline <- factor_results |>
  ggplot(aes(x = control_mean, y = effect)) +
  geom_hline(yintercept = 0, color = "grey50") +
  geom_pointrange(aes(ymin = ci_low, ymax = ci_high)) +
  geom_text(aes(label = outcome), vjust = -1.2, size = 3, check_overlap = TRUE) +
  labs(x = "Control group baseline support (0-1 scale)",
       y = "Effect of Alito story at 25th percentile of Christian nationalism") +
  theme_minimal(base_size = 12)

print(figure_all_factors)
print(figure_baseline)
ggsave("output/figures/all_factors_effects.png", figure_all_factors,
       width = 7, height = 5, dpi = 300)
ggsave("output/figures/effect_vs_baseline.png", figure_baseline,
       width = 7, height = 5, dpi = 300)