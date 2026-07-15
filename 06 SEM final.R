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

clean_data$self_control <- rowMeans(
  clean_data[, c(
    "slfcont1",
    "slfcont2",
    "slfcont3", "slfcont4")], na.rm = TRUE)

clean_data$open_mind <- rowMeans(
  clean_data[, c(
    "omind2",
    "omind3",
    "omind4")], na.rm = TRUE)

clean_data$humility1 <- rowMeans(
  clean_data[, c(
    "omind1",
    "omind4",
    "omind5")], na.rm = TRUE)

clean_data$policy_support_score <- rowMeans(
  clean_data[, c("psupport1", "psupport2", "psupport3", "psupport4", "psupport5")],
  na.rm = TRUE
)

clean_data$hygiene_score <- rowMeans(
  clean_data[, c("hygiene1", "hygiene2", "hygiene3", "hygiene4", "hygiene5")],
  na.rm = TRUE
)

clean_data$contact_score <- rowMeans(
  clean_data[, c("contact1", "contact2", "contact3", "contact4", "contact5")],
  na.rm = TRUE
)

model <- '

humility =~ omind1 + omind5 + omind6
openmind =~ omind2 + omind3 + omind4

policy_support=~ psupport1 + psupport2 + psupport3 + psupport4 + psupport5
hygiene =~ hygiene1 + hygiene2 + hygiene3 + hygiene4 + hygiene5
contact =~ contact1 + contact2 + contact3 + contact4 + contact5


health_behaviour =~ contact + hygiene

self_esteem ~~ self_control
humility ~~ openmind + self_control
openmind ~~ self_control

policy_support ~~ health_behaviour
policy_support ~~ health_cond
health_behaviour ~~ health_cond

cognitive_reflection ~~ sex + age + urban + marital1
sex ~~ age + urban + marital1
age ~~ urban + marital1
urban ~~ marital1

health_cond + health_behaviour + policy_support ~ humility + openmind + cognitive_reflection + self_control + self_esteem + sex + age + urban +marital1
'
fit <- sem(model, data = clean_data, estimator="WLSMV", group = "country")

summary(fit, standardized=TRUE, fit.measures = TRUE)



