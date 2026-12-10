library(tidyverse)
library(effectsize)

# Corte transversal terminal
df_ss <- df %>%
 filter(step == 2000)

# Escenario A: experimento completo
df_A <- df_ss

# Escenario B: excluir MT = 999
df_B <- df_ss %>%
 filter(max.triads.per.worker != 999)

# Escenario C: coordinación activa
df_C <- df_ss %>%
 filter(max.triads.per.worker %in% c(3, 5, 8))

outcomes <- c(
 "mean.firm.ck",
 "firms.with.commercial.capability",
 "firms.with.digital.capability",
 "firms.with.ai.capability",
 "mean.capability.count"
)

run_factorial_anova <- function(data, outcome) {
 
 formula <- as.formula(
  paste0(
   outcome,
   " ~ factor(max.triads.per.worker) * ",
   "factor(credit.limit.base)"
  )
 )
 
 fit <- aov(
  formula,
  data = data
 )
 
 list(
  anova = summary(fit),
  effect_sizes = effectsize::eta_squared(
   fit,
   partial = TRUE
  ),
  model = fit
 )
}

results_A <- lapply(
 outcomes,
 function(y) run_factorial_anova(df_A, y)
)

results_B <- lapply(
 outcomes,
 function(y) run_factorial_anova(df_B, y)
)

results_C <- lapply(
 outcomes,
 function(y) run_factorial_anova(df_C, y)
)

names(results_A) <- outcomes
names(results_B) <- outcomes
names(results_C) <- outcomes
