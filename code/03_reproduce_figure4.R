# 03_reproduce_figure4.R
# Goal: reproduce Figure 4 of Armaly et al. (2026): predicted support for
#       religious considerations across Christian nationalism, by group.
# Input:  output/table3_model.rds   (made by 02_reproduce_table3.R)
# Output: output/figures/figure4_reproduced.png

library(tidyverse)

# STEP 1: load the analysis sample and Table 3 model ---------------------------
analysis_sample <- readRDS("data/analysis_sample.rds")
table3_model <- readRDS("output/table3_model.rds")

# STEP 2: predicted values -----------------------------------------------------
# Build a grid: every Christian nationalism value from 0 to 1 in steps of .01,
# once for the control group (0) and once for the Alito story group (1).
prediction_grid <- expand_grid(
  christian_nationalism = seq(0, 1, by = 0.01),
  alito_story           = c(0, 1)
)

# predict() gives the model's predicted support and a 95% confidence interval
predictions <- bind_cols(
  prediction_grid,
  as_tibble(predict(table3_model, newdata = prediction_grid,
                    interval = "confidence", level = 0.95))
) |>
  rename(predicted = fit, ci_low = lwr, ci_high = upr) |>
  mutate(group_label = if_else(alito_story == 1, "Treatment", "Control"))

# STEP 3: where does the treatment effect stop being significant? --------------
# With an interaction, the effect of the story at a given Christian nationalism
# level c is:  (treatment coefficient) + (interaction coefficient) * c
# Its standard error uses the variances and covariance of those coefficients.
coefficients_all <- coef(table3_model)
covariance_matrix <- vcov(table3_model)
treatment_name   <- "alito_story"
interaction_name <- "alito_story:christian_nationalism"
t_critical <- qt(0.975, df = df.residual(table3_model))

effect_by_cn <- tibble(christian_nationalism = seq(0, 1, by = 0.001)) |>
  mutate(
    effect = coefficients_all[treatment_name] +
      coefficients_all[interaction_name] * christian_nationalism,
    std_error = sqrt(
      covariance_matrix[treatment_name, treatment_name] +
        christian_nationalism^2 *
        covariance_matrix[interaction_name, interaction_name] +
        2 * christian_nationalism *
        covariance_matrix[treatment_name, interaction_name]
    ),
    ci_low  = effect - t_critical * std_error,
    ci_high = effect + t_critical * std_error
  )

# The first Christian nationalism value where the lower bound reaches zero
significance_cutoff <- effect_by_cn |>
  filter(ci_low <= 0) |>
  slice_min(christian_nationalism, n = 1) |>
  pull(christian_nationalism)

cat("Treatment effect is significant below Christian nationalism =",
    significance_cutoff, "\n")

# STEP 4: draw the figure ---------------------------------------------------------
figure4_reproduced <- ggplot(
  predictions,
  aes(x = christian_nationalism, y = predicted,
      color = group_label, fill = group_label)
) +
  geom_ribbon(aes(ymin = ci_low, ymax = ci_high), alpha = 0.25, color = NA) +
  geom_line(linewidth = 1) +
  geom_vline(xintercept = significance_cutoff,
             linetype = "dashed", color = "grey40") +
  scale_color_manual(values = c(Control = "black", Treatment = "grey60")) +
  scale_fill_manual(values  = c(Control = "black", Treatment = "grey60")) +
  labs(
    x = "Christian nationalism",
    y = "Predicted support for religious logic",
    color = NULL, fill = NULL,
    caption = "Dashed line: treatment effect no longer significant to its right."
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

print(figure4_reproduced)

# STEP 5: save the figure and a few checkpoints ----------------------------------
ggsave("output/figures/figure4_reproduced.png", figure4_reproduced,
       width = 6, height = 5, dpi = 300)

checkpoints <- predictions |>
  filter(christian_nationalism %in% c(0, 1)) |>
  select(group_label, christian_nationalism, predicted, ci_low, ci_high) |>
  mutate(across(where(is.numeric), \(x) round(x, 3)))
print(checkpoints)

# STEP 6: compare our cutoff with the authors' --------------------------
# The authors hard-coded their dashed line at 0.495 in FiguresCode.r.
authors_cutoff <- 0.495

treated_cn <- analysis_sample$christian_nationalism[analysis_sample$alito_story == 1]
cat("Share of treated group below our cutoff   :", round(mean(treated_cn < significance_cutoff), 3), "\n")
cat("Share of treated group below authors' line:", round(mean(treated_cn < authors_cutoff), 3), "\n")