library(lavaan)

cfa_model <- '

#openmind
humility =~ omind1 + omind5 + omind6
openmind =~ omind2 + omind3 + omind4

#health behaviour
contact =~ contact1 + contact2 + contact3 + contact4 + contact5
hygiene =~ hygiene1 + hygiene2 + hygiene3 + hygiene4 + hygiene5

health_behaviour =~ contact + hygiene

#policy support
policy_support =~ psupport1+psupport2 + psupport3 + psupport4 + psupport5

'

fit_cfa <- cfa(
  cfa_model,
  data = cleaned_data, estimator="ML",
  missing = "fiml"
)

summary(
  fit_cfa,
  fit.measures = TRUE,
  standardized = TRUE
)

library(tidyverse)
#obtain factor scores
scores <- lavPredict(fit_cfa)

#add scores dataset
cleaned_data$openmind_score <- scores[, "openmind"]
cleaned_data$humility_score <- scores[, "humility"]
cleaned_data$health_behaviour_score <- scores[, "health_behaviour"]
cleaned_data$policy_score <- scores[, "policy_support"]


cleaned_data$openmind_c <- scale(cleaned_data$openmind_score,
                                 center = TRUE, scale = FALSE)

cleaned_data$policy_c <- scale(cleaned_data$policy_score,
                               center = TRUE, scale = FALSE)

cleaned_data$open_policy <- cleaned_data$openmind_c *
  cleaned_data$policy_c





modmed_model <- '
#outcome
health_cond ~ c*openmind_c +
              b*health_behaviour +
              humility_score

#mediator
health_behaviour ~ a1*openmind_c +
                   a2*policy_c +
                   a3*open_policy +
                   humility_score

#effects
indirect := a1*b
direct := c
total := c + (a1*b)


contact =~ contact1 + contact2 + contact3 + contact4 + contact5
hygiene =~ hygiene1 + hygiene2 + hygiene3 + hygiene4 + hygiene5

health_behaviour =~ contact + hygiene

'

fit_modmed <- sem(
  modmed_model,
  data = cleaned_data,
  estimator = "MLR",
  missing = "fiml"
)

summary(
  fit_modmed,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE)
