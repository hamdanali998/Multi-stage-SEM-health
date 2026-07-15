library(lavaan)
library(tidyverse)

#filtering only US,IN and TR observations
clean_data <- clean_data |>
  filter(country %in% c("US", "TR"))

clean_data$cognitive_reflection <- rowMeans(
  clean_data[, c(
    "cognitive_reflection_1",
    "cognitive_reflection_2",
    "cognitive_reflection_3")], na.rm = TRUE)

measurement_model <- '

humility =~ omind1 + omind5 + omind6
openmind =~ omind2 + omind3 + omind4

policy_support =~ psupport1 + psupport2 + psupport3 + psupport4 + psupport5
hygiene =~ hygiene1 + hygiene2 + hygiene3 + hygiene4 + hygiene5
contact =~ contact1 + contact2 + contact3 + contact4 + contact5
self_control =~ slfcont1 + slfcont2 + slfcont3 + slfcont4

health_behaviour =~ contact + hygiene

humility ~~ openmind + self_control
openmind ~~ self_control

policy_support ~~ health_behaviour

'
#configural invariance CFA


fit_configural <- cfa( measurement_model, data = clean_data, estimator = "WLSMV", group = "country")

summary(fit_configural, standardized = TRUE, fit.measures = TRUE)

#metric invariance

fit_metric <- cfa( measurement_model, data = clean_data,
                   estimator = "WLSMV", group = "country", group.equal = "loadings")

summary(fit_metric, standardized = TRUE, fit.measures = TRUE)
#scalar invariance

fit_scalar <- cfa( measurement_model, data = clean_data, estimator = "WLSMV",
              group = "country", group.equal = c("loadings", "intercepts"))
summary(fit_scalar, standardized = TRUE, fit.measures = TRUE)

#strict invariance
fit_strict <- cfa( measurement_model, data = clean_data, estimator = "WLSMV",
                   group = "country", group.equal = c("loadings", "intercepts", "residuals"))
summary(fit_strict, standardized = TRUE, fit.measures = TRUE)
