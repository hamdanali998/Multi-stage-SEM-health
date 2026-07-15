library(lavaan)
library(tidyverse)
library(semTools)


#CFA measurment invariance for humility
#model
humility_model <- '
humility =~ omind1 + omind5 + omind6

'
#configural

humility_confg_fit <- cfa(humility_model, data = clean_data, group = "country", estimator = "DWLS", ordered = TRUE)

#metric
humility_metric_fit <- cfa(humility_model, data = clean_data, group = "country", estimator = "DWLS", ordered = TRUE, group.equal = "loadings")

#scalar
humility_scalar_fit <- cfa(humility_model, data = clean_data, group = "country", estimator = "DWLS", ordered = TRUE, group.equal = c("loadings", "thresholds"))

#strict

humility_strict_fit <- cfa(humility_model, data = clean_data, group = "country", estimator = "DWLS", ordered = TRUE, group.equal = c("loadings", "thresholds", "residuals"))


#compare
humility_compare <- compareFit(humility_confg_fit, humility_metric_fit, humility_scalar_fit, humility_strict_fit)

summary(humility_compare)

#################

#CFA measurment invariance for openmind
#model
openmind_model <- '
openmind =~ omind2 + omind3 + omind4

'
#configural

openmind_confg_fit <- cfa(openmind_model, data = clean_data, group = "country", estimator = "DWLS", ordered = TRUE)

#metric
openmind_metric_fit <- cfa(openmind_model, data = clean_data, group = "country", estimator = "DWLS", ordered = TRUE, group.equal = "loadings")

#scalar
openmind_scalar_fit <- cfa(openmind_model, data = clean_data, group = "country", estimator = "DWLS", ordered = TRUE, group.equal = c("loadings", "thresholds"))

#strict

openmind_strict_fit <- cfa(openmind_model, data = clean_data, group = "country", estimator = "DWLS", ordered = TRUE, group.equal = c("loadings", "thresholds", "residuals"))


#compare
openmind_compare <- compareFit(openmind_confg_fit, openmind_metric_fit, openmind_scalar_fit, openmind_strict_fit)

summary(openmind_compare)


#################

#CFA measurment invariance for self control

clean_data$slfcont3 <- 11 - clean_data$slfcont3
clean_data$slfcont4 <- 11 - clean_data$slfcont4
#model
selfcontrol_model <- '
selfcontrol =~ slfcont1 + slfcont2 + slfcont3 + slfcont4

'
#configural

selfcontrol_confg_fit <- cfa(selfcontrol_model, data = clean_data, group = "country", estimator = "DWLS", ordered = TRUE)

#metric
selfcontrol_metric_fit <- cfa(selfcontrol_model, data = clean_data, group = "country", estimator = "DWLS", ordered = TRUE, group.equal = "loadings")

#scalar
selfcontrol_scalar_fit <- cfa(selfcontrol_model, data = clean_data, group = "country", estimator = "DWLS", ordered = TRUE, group.equal = c("loadings", "thresholds"))

#strict

selfcontrol_strict_fit <- cfa(selfcontrol_model, data = clean_data, group = "country", estimator = "DWLS", ordered = TRUE, group.equal = c("loadings", "thresholds", "residuals"))


#compare
selfcontrol_compare <- compareFit(selfcontrol_confg_fit,selfcontrol_metric_fit, selfcontrol_scalar_fit, selfcontrol_strict_fit)
summary(selfcontrol_compare)

