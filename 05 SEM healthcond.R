library(lavaan)

model <- '
openmind =~ omind1 + omind2 + omind3 + omind4 + omind5 + omind6

crt =~ cognitive_reflection_1 + cognitive_reflection_2 + cognitive_reflection_3


health_cond ~ crt + openmind
'

fit <- sem(model, data= cleaned_data, estimator= "WLSMV")

summary(fit, standardized= TRUE, fit.measures= TRUE)
