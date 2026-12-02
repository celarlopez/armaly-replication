# 00_helpers.R
# Shared helper functions used by the analysis scripts.

# Effect of the Alito story on an outcome at a chosen Christian nationalism level.
# Because the model has an interaction, the effect is:
#     (story coefficient) + (interaction coefficient) * cn_value
# Coefficients are picked out BY NAME, so this works whether or not the model
# also includes control variables.
effect_of_story_at <- function(model, cn_value, outcome_label) {
  coefs <- coef(model)
  vcov_matrix <- vcov(model)
  
  weights <- setNames(rep(0, length(coefs)), names(coefs))
  weights["alito_story"] <- 1
  weights["alito_story:christian_nationalism"] <- cn_value
  
  effect <- sum(weights * coefs)
  std_error <- sqrt(as.numeric(t(weights) %*% vcov_matrix %*% weights))
  t_critical <- qt(0.975, df = df.residual(model))
  
  tibble::tibble(
    outcome   = outcome_label,
    cn_value  = cn_value,
    effect    = effect,
    std_error = std_error,
    ci_low    = effect - t_critical * std_error,
    ci_high   = effect + t_critical * std_error
  )
}