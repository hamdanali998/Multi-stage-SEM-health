library(lavaan)

onefactor_model <- '
selfcontrol =~ slfcont1 + slfcont2 + slfcont3 + slfcont4
'

fit_1factor <- cfa(
  onefactor_model,
  data = clean_data,
  estimator = "DWLS",
  ordered = TRUE
)

summary(fit_1factor,
        fit.measures = TRUE,
        standardized = TRUE)






twofactor_model <- '
SelfControl =~ slfcont1 + slfcont2
LackControl =~ slfcont3 + slfcont4
'

fit_2factor <- cfa(
  twofactor_model,
  data = clean_data,
  estimator = "DWLS",
  ordered = TRUE
)

summary(fit_2factor,
        fit.measures = TRUE,
        standardized = TRUE)



twofactor_model <- '
SelfControl =~ slfcont1 + slfcont2
LackControl =~ slfcont3 + slfcont4

SelfControl ~~ LackControl
'

fit_2factor <- cfa(
  twofactor_model,
  data = clean_data,
  estimator = "DWLS",
  ordered = TRUE
)

summary(fit_2factor,
        fit.measures = TRUE,
        standardized = TRUE)


fitMeasures(fit_1factor,
            c("cfi","tli","rmsea","srmr"))

fitMeasures(fit_2factor,
            c("cfi","tli","rmsea","srmr"))
