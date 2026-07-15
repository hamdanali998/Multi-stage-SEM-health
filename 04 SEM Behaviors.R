library(lavaan)
library(tidyverse)

cleaned_data$contact2 <- 10 - cleaned_data$contact2



model <- '
openmind =~ omind1 + omind2 + omind3 + omind4 + omind5 + omind6

crt =~ cognitive_reflection_1 + cognitive_reflection_2 + cognitive_reflection_3

contact =~ contact1 + contact2 + contact3 + contact4 + contact5

hygiene=~ hygiene1 + hygiene2 + hygiene3 + hygiene4 + hygiene5

policysupport =~ psupport1 + psupport2 + psupport3 + psupport4 + psupport5


policysupport + hygiene + contact ~ crt + openmind + age + sex
'

fit <- sem(model, data= cleaned_data, estimator= "WLSMV")

summary(fit, standardized= TRUE, fit.measures= TRUE)
