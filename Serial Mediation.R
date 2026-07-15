model <- '

humility =~ omind1 + omind5 + omind6
openmind =~ omind2 + omind3 + omind4

policy_support =~ psupport1 + psupport2 + psupport3 + psupport4 + psupport5

contact =~ contact1 + contact2 + contact3 + contact4 + contact5
hygiene =~ hygiene1 + hygiene2 + hygiene3 + hygiene4 + hygiene5
health_behaviour =~ contact + hygiene

policy_support ~ a*openmind + humility
health_behaviour ~ b*policy_support + c*openmind + humility
health_cond ~ d*health_behaviour + e*policy_support + f*openmind + humility

indirect1 := a*b
indirect2 := b*d
serial := a*b*d

direct := f
total := f + serial

'

fit <- sem( model, data = cleaned_data, estimator = "WLSMV")

summary(fit, standardized = TRUE, fit.measures = TRUE, rsquare = TRUE)
