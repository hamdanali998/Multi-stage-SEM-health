library(modsem)

model <- '

humility =~ omind1 + omind5 + omind6
openmind =~ omind2 + omind3 + omind4

contact =~ contact1 + contact2 + contact3 + contact4 + contact5
hygiene =~ hygiene1 + hygiene2 + hygiene3 + hygiene4 + hygiene5

health_behaviour =~ contact + hygiene


health_behaviour ~ a1*openmind + a2*humility + a3*openmind:humility

health_cond ~ c*openmind + b*health_behaviour + humility


indirect := a1*b
direct := c
total := c + (a1*b)

'

fit <- modsem( model, data = cleaned_data, method = "lms")

summary(fit)
