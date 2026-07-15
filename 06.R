library(tidyverse)
library(lavaan)

#filtering only US observations
cleaned_data <- cleaned_data |> 
  filter(country == "US")

cleaned_data$omind1 <- 10 - cleaned_data$omind1
cleaned_data$omind5 <- 10 - cleaned_data$omind5
cleaned_data$omind6 <- 10 - cleaned_data$omind6

#CFA model for two factors

cfa_model1 <- '
openmind1 =~ omind2 + omind3 + omind4
test_factor =~ omind1 + omind5 + omind6

'
cfa_fit <- cfa(cfa_model1, data = cleaned_data, estimator="WLSMV")

summary(cfa_fit, standardized= TRUE, fit.measures= TRUE)


#CFA model for one factor

cfa_model_all <- '
openmind1 =~ omind2 + omind3 + omind4 + omind1 + omind5 + omind6

'
cfa_fit_all <- cfa(cfa_model_all, data = cleaned_data, estimator="WLSMV")

summary(cfa_fit_all, standardized= TRUE, fit.measures= TRUE)


