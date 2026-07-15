model_free <- '
humility =~ omind1 + omind5 + omind6
openmind =~ omind2 + omind3 + omind4
policy_support =~ psupport1 + psupport2 + psupport3 + psupport4 + psupport5
hygiene =~ hygiene1 + hygiene2 + hygiene3 + hygiene4 + hygiene5
contact =~ contact1 + contact2 + contact3 + contact4 + contact5
health_behaviour =~ contact + hygiene

health_cond ~ c(h1_TR,h1_US)*humility + c(h2_TR,h2_US)*openmind + c(h3_TR,h3_US)*cognitive_reflection + self_control + c(h4_TR,h4_US)*self_esteem + sex + age + urban + marital1

health_behaviour ~ c(h5_TR,h5_US)*humility + c(h6_TR,h6_US)*openmind + c(h7_TR,h7_US)*cognitive_reflection + self_control + c(h8_TR,h8_US)*self_esteem + sex + age + urban + marital1

policy_support ~ c(h9_TR,h9_US)*humility + c(h10_TR,h10_US)*openmind + c(h11_TR,h11_US)*cognitive_reflection + self_control + c(h12_TR,h12_US)*self_esteem + sex + age + urban + marital1

humility ~~ openmind + self_control
openmind ~~ self_control

policy_support ~~ health_behaviour
policy_support ~~ health_cond
health_behaviour ~~ health_cond

cognitive_reflection ~~ sex + age + urban + marital1
sex ~~ age + urban + marital1
age ~~ urban + marital1
urban ~~ marital1
'

fit_free <- sem(model_free, data = clean_data, group = "country", estimator = "DWLS")

summary(fit_free, standardized = TRUE, fit.measures = TRUE)



####
# HUMILITY → HEALTH CONDITION
model_h1_equal <- '
humility =~ omind1 + omind5 + omind6
openmind =~ omind2 + omind3 + omind4
policy_support =~ psupport1 + psupport2 + psupport3 + psupport4 + psupport5
hygiene =~ hygiene1 + hygiene2 + hygiene3 + hygiene4 + hygiene5
contact =~ contact1 + contact2 + contact3 + contact4 + contact5
health_behaviour =~ contact + hygiene

health_cond ~ c(h1,h1)*humility + c(h2_TR,h2_US)*openmind + c(h3_TR,h3_US)*cognitive_reflection + self_control + c(h4_TR,h4_US)*self_esteem + sex + age + urban + marital1

health_behaviour ~ c(h5_TR,h5_US)*humility + c(h6_TR,h6_US)*openmind + c(h7_TR,h7_US)*cognitive_reflection + self_control + c(h8_TR,h8_US)*self_esteem + sex + age + urban + marital1

policy_support ~ c(h9_TR,h9_US)*humility + c(h10_TR,h10_US)*openmind + c(h11_TR,h11_US)*cognitive_reflection + self_control + c(h12_TR,h12_US)*self_esteem + sex + age + urban + marital1

humility ~~ openmind + self_control
openmind ~~ self_control

policy_support ~~ health_behaviour
policy_support ~~ health_cond
health_behaviour ~~ health_cond

cognitive_reflection ~~ sex + age + urban + marital1
sex ~~ age + urban + marital1
age ~~ urban + marital1
urban ~~ marital1
'

fit_h1_equal <- sem(model_h1_equal, data = clean_data, group = "country", estimator = "DWLS")

summary(fit_h1_equal, standardized = TRUE, fit.measures = TRUE)

lavTestLRT(fit_free, fit_h1_equal)
#########################################
#Open-mindedness → Health Condition.
model_h2_equal <- '
humility =~ omind1 + omind5 + omind6
openmind =~ omind2 + omind3 + omind4
policy_support =~ psupport1 + psupport2 + psupport3 + psupport4 + psupport5
hygiene =~ hygiene1 + hygiene2 + hygiene3 + hygiene4 + hygiene5
contact =~ contact1 + contact2 + contact3 + contact4 + contact5
health_behaviour =~ contact + hygiene

health_cond ~ c(h1_TR,h1_US)*humility + c(h2,h2)*openmind + c(h3_TR,h3_US)*cognitive_reflection + self_control + c(h4_TR,h4_US)*self_esteem + sex + age + urban + marital1

health_behaviour ~ c(h5_TR,h5_US)*humility + c(h6_TR,h6_US)*openmind + c(h7_TR,h7_US)*cognitive_reflection + self_control + c(h8_TR,h8_US)*self_esteem + sex + age + urban + marital1

policy_support ~ c(h9_TR,h9_US)*humility + c(h10_TR,h10_US)*openmind + c(h11_TR,h11_US)*cognitive_reflection + self_control + c(h12_TR,h12_US)*self_esteem + sex + age + urban + marital1

humility ~~ openmind + self_control
openmind ~~ self_control

policy_support ~~ health_behaviour
policy_support ~~ health_cond
health_behaviour ~~ health_cond

cognitive_reflection ~~ sex + age + urban + marital1
sex ~~ age + urban + marital1
age ~~ urban + marital1
urban ~~ marital1
'

fit_h2_equal <- sem(model_h2_equal, data = clean_data, group = "country", estimator = "DWLS")

summary(fit_h2_equal, standardized = TRUE, fit.measures = TRUE)

lavTestLRT(fit_free, fit_h2_equal)
################

#Self-control → Health Condition


model_sc_hc_equal <- '
humility =~ omind1 + omind5 + omind6
openmind =~ omind2 + omind3 + omind4
policy_support =~ psupport1 + psupport2 + psupport3 + psupport4 + psupport5
hygiene =~ hygiene1 + hygiene2 + hygiene3 + hygiene4 + hygiene5
contact =~ contact1 + contact2 + contact3 + contact4 + contact5
health_behaviour =~ contact + hygiene

health_cond ~ c(h1_TR,h1_US)*humility + c(h2_TR,h2_US)*openmind + c(h3_TR,h3_US)*cognitive_reflection + c(h13,h13)*self_control + c(h4_TR,h4_US)*self_esteem + sex + age + urban + marital1

health_behaviour ~ c(h5_TR,h5_US)*humility + c(h6_TR,h6_US)*openmind + c(h7_TR,h7_US)*cognitive_reflection + self_control + c(h8_TR,h8_US)*self_esteem + sex + age + urban + marital1

policy_support ~ c(h9_TR,h9_US)*humility + c(h10_TR,h10_US)*openmind + c(h11_TR,h11_US)*cognitive_reflection + self_control + c(h12_TR,h12_US)*self_esteem + sex + age + urban + marital1

humility ~~ openmind + self_control
openmind ~~ self_control

policy_support ~~ health_behaviour
policy_support ~~ health_cond
health_behaviour ~~ health_cond

cognitive_reflection ~~ sex + age + urban + marital1
sex ~~ age + urban + marital1
age ~~ urban + marital1
urban ~~ marital1
'

fit_sc_hc_equal <- sem(model_sc_hc_equal, data = clean_data, group = "country", estimator = "DWLS")

summary(fit_sc_hc_equal, standardized = TRUE, fit.measures = TRUE)

lavTestLRT(fit_free, fit_sc_hc_equal)
#####################
#self esteem -> health cond
model_se_hc_equal <- '
humility =~ omind1 + omind5 + omind6
openmind =~ omind2 + omind3 + omind4
policy_support =~ psupport1 + psupport2 + psupport3 + psupport4 + psupport5
hygiene =~ hygiene1 + hygiene2 + hygiene3 + hygiene4 + hygiene5
contact =~ contact1 + contact2 + contact3 + contact4 + contact5
health_behaviour =~ contact + hygiene

health_cond ~ c(h1_TR,h1_US)*humility + c(h2_TR,h2_US)*openmind + c(h3_TR,h3_US)*cognitive_reflection + self_control + c(h4,h4)*self_esteem + sex + age + urban + marital1

health_behaviour ~ c(h5_TR,h5_US)*humility + c(h6_TR,h6_US)*openmind + c(h7_TR,h7_US)*cognitive_reflection + self_control + c(h8_TR,h8_US)*self_esteem + sex + age + urban + marital1

policy_support ~ c(h9_TR,h9_US)*humility + c(h10_TR,h10_US)*openmind + c(h11_TR,h11_US)*cognitive_reflection + self_control + c(h12_TR,h12_US)*self_esteem + sex + age + urban + marital1

humility ~~ openmind + self_control
openmind ~~ self_control

policy_support ~~ health_behaviour
policy_support ~~ health_cond
health_behaviour ~~ health_cond

cognitive_reflection ~~ sex + age + urban + marital1
sex ~~ age + urban + marital1
age ~~ urban + marital1
urban ~~ marital1
'

fit_se_hc_equal <- sem(model_se_hc_equal, data = clean_data, group = "country", estimator = "DWLS")

summary(fit_se_hc_equal, standardized = TRUE, fit.measures = TRUE)

lavTestLRT(fit_free, fit_se_hc_equal)
#############
#Humility → Health Behaviour
model_h5_equal <- '
humility =~ omind1 + omind5 + omind6
openmind =~ omind2 + omind3 + omind4
policy_support =~ psupport1 + psupport2 + psupport3 + psupport4 + psupport5
hygiene =~ hygiene1 + hygiene2 + hygiene3 + hygiene4 + hygiene5
contact =~ contact1 + contact2 + contact3 + contact4 + contact5
health_behaviour =~ contact + hygiene

health_cond ~ c(h1_TR,h1_US)*humility + c(h2_TR,h2_US)*openmind + c(h3_TR,h3_US)*cognitive_reflection + self_control + c(h4_TR,h4_US)*self_esteem + sex + age + urban + marital1

health_behaviour ~ c(h5,h5)*humility + c(h6_TR,h6_US)*openmind + c(h7_TR,h7_US)*cognitive_reflection + self_control + c(h8_TR,h8_US)*self_esteem + sex + age + urban + marital1

policy_support ~ c(h9_TR,h9_US)*humility + c(h10_TR,h10_US)*openmind + c(h11_TR,h11_US)*cognitive_reflection + self_control + c(h12_TR,h12_US)*self_esteem + sex + age + urban + marital1

humility ~~ openmind + self_control
openmind ~~ self_control

policy_support ~~ health_behaviour
policy_support ~~ health_cond
health_behaviour ~~ health_cond

cognitive_reflection ~~ sex + age + urban + marital1
sex ~~ age + urban + marital1
age ~~ urban + marital1
urban ~~ marital1
'

fit_h5_equal <- sem(model_h5_equal, data = clean_data, group = "country", estimator = "DWLS")

summary(fit_h5_equal, standardized = TRUE, fit.measures = TRUE)

lavTestLRT(fit_free, fit_h5_equal)
###############
# OPEN-MINDEDNESS → HEALTH BEHAVIOUR

model_h6_equal <- '
humility =~ omind1 + omind5 + omind6
openmind =~ omind2 + omind3 + omind4
policy_support =~ psupport1 + psupport2 + psupport3 + psupport4 + psupport5
hygiene =~ hygiene1 + hygiene2 + hygiene3 + hygiene4 + hygiene5
contact =~ contact1 + contact2 + contact3 + contact4 + contact5
health_behaviour =~ contact + hygiene

health_cond ~ c(h1_TR,h1_US)*humility + c(h2_TR,h2_US)*openmind + c(h3_TR,h3_US)*cognitive_reflection + self_control + c(h4_TR,h4_US)*self_esteem + sex + age + urban + marital1

health_behaviour ~ c(h5_TR,h5_US)*humility + c(h6,h6)*openmind + c(h7_TR,h7_US)*cognitive_reflection + self_control + c(h8_TR,h8_US)*self_esteem + sex + age + urban + marital1

policy_support ~ c(h9_TR,h9_US)*humility + c(h10_TR,h10_US)*openmind + c(h11_TR,h11_US)*cognitive_reflection + self_control + c(h12_TR,h12_US)*self_esteem + sex + age + urban + marital1

humility ~~ openmind + self_control
openmind ~~ self_control

policy_support ~~ health_behaviour
policy_support ~~ health_cond
health_behaviour ~~ health_cond

cognitive_reflection ~~ sex + age + urban + marital1
sex ~~ age + urban + marital1
age ~~ urban + marital1
urban ~~ marital1
'

fit_h6_equal <- sem(model_h6_equal, data = clean_data, group = "country", estimator = "DWLS")

summary(fit_h6_equal, standardized = TRUE, fit.measures = TRUE)

lavTestLRT(fit_free, fit_h6_equal)
#############
# SELF-CONTROL → HEALTH BEHAVIOUR
model_sc_hb_equal <- '
humility =~ omind1 + omind5 + omind6
openmind =~ omind2 + omind3 + omind4
policy_support =~ psupport1 + psupport2 + psupport3 + psupport4 + psupport5
hygiene =~ hygiene1 + hygiene2 + hygiene3 + hygiene4 + hygiene5
contact =~ contact1 + contact2 + contact3 + contact4 + contact5
health_behaviour =~ contact + hygiene

health_cond ~ c(h1_TR,h1_US)*humility + c(h2_TR,h2_US)*openmind + c(h3_TR,h3_US)*cognitive_reflection + self_control + c(h4_TR,h4_US)*self_esteem + sex + age + urban + marital1

health_behaviour ~ c(h5_TR,h5_US)*humility + c(h6_TR,h6_US)*openmind + c(h7_TR,h7_US)*cognitive_reflection + c(h13,h13)*self_control + c(h8_TR,h8_US)*self_esteem + sex + age + urban + marital1

policy_support ~ c(h9_TR,h9_US)*humility + c(h10_TR,h10_US)*openmind + c(h11_TR,h11_US)*cognitive_reflection + self_control + c(h12_TR,h12_US)*self_esteem + sex + age + urban + marital1

humility ~~ openmind + self_control
openmind ~~ self_control

policy_support ~~ health_behaviour
policy_support ~~ health_cond
health_behaviour ~~ health_cond

cognitive_reflection ~~ sex + age + urban + marital1
sex ~~ age + urban + marital1
age ~~ urban + marital1
urban ~~ marital1
'

fit_sc_hb_equal <- sem(model_sc_hb_equal, data = clean_data, group = "country", estimator = "DWLS")

summary(fit_sc_hb_equal, standardized = TRUE, fit.measures = TRUE)

lavTestLRT(fit_free, fit_sc_hb_equal)
####################
# Self-esteem → Health Behaviour
model_se_hb_equal <- '
humility =~ omind1 + omind5 + omind6
openmind =~ omind2 + omind3 + omind4
policy_support =~ psupport1 + psupport2 + psupport3 + psupport4 + psupport5
hygiene =~ hygiene1 + hygiene2 + hygiene3 + hygiene4 + hygiene5
contact =~ contact1 + contact2 + contact3 + contact4 + contact5
health_behaviour =~ contact + hygiene

health_cond ~ c(h1_TR,h1_US)*humility + c(h2_TR,h2_US)*openmind + c(h3_TR,h3_US)*cognitive_reflection + self_control + c(h4_TR,h4_US)*self_esteem + sex + age + urban + marital1

health_behaviour ~ c(h5_TR,h5_US)*humility + c(h6_TR,h6_US)*openmind + c(h7_TR,h7_US)*cognitive_reflection + self_control + c(h8,h8)*self_esteem + sex + age + urban + marital1

policy_support ~ c(h9_TR,h9_US)*humility + c(h10_TR,h10_US)*openmind + c(h11_TR,h11_US)*cognitive_reflection + self_control + c(h12_TR,h12_US)*self_esteem + sex + age + urban + marital1

humility ~~ openmind + self_control
openmind ~~ self_control

policy_support ~~ health_behaviour
policy_support ~~ health_cond
health_behaviour ~~ health_cond

cognitive_reflection ~~ sex + age + urban + marital1
sex ~~ age + urban + marital1
age ~~ urban + marital1
urban ~~ marital1
'

fit_se_hb_equal <- sem(model_se_hb_equal, data = clean_data, group = "country", estimator = "DWLS")

summary(fit_se_hb_equal, standardized = TRUE, fit.measures = TRUE)

lavTestLRT(fit_free, fit_se_hb_equal)
##################
# OPEN-MINDEDNESS → POLICY SUPPORT
model_h10_equal <- '
humility =~ omind1 + omind5 + omind6
openmind =~ omind2 + omind3 + omind4
policy_support =~ psupport1 + psupport2 + psupport3 + psupport4 + psupport5
hygiene =~ hygiene1 + hygiene2 + hygiene3 + hygiene4 + hygiene5
contact =~ contact1 + contact2 + contact3 + contact4 + contact5
health_behaviour =~ contact + hygiene

health_cond ~ c(h1_TR,h1_US)*humility + c(h2_TR,h2_US)*openmind + c(h3_TR,h3_US)*cognitive_reflection + self_control + c(h4_TR,h4_US)*self_esteem + sex + age + urban + marital1

health_behaviour ~ c(h5_TR,h5_US)*humility + c(h6_TR,h6_US)*openmind + c(h7_TR,h7_US)*cognitive_reflection + self_control + c(h8_TR,h8_US)*self_esteem + sex + age + urban + marital1

policy_support ~ c(h9_TR,h9_US)*humility + c(h10,h10)*openmind + c(h11_TR,h11_US)*cognitive_reflection + self_control + c(h12_TR,h12_US)*self_esteem + sex + age + urban + marital1

humility ~~ openmind + self_control
openmind ~~ self_control

policy_support ~~ health_behaviour
policy_support ~~ health_cond
health_behaviour ~~ health_cond

cognitive_reflection ~~ sex + age + urban + marital1
sex ~~ age + urban + marital1
age ~~ urban + marital1
urban ~~ marital1
'

fit_h10_equal <- sem(model_h10_equal, data = clean_data, group = "country", estimator = "DWLS")

summary(fit_h10_equal, standardized = TRUE, fit.measures = TRUE)

lavTestLRT(fit_free, fit_h10_equal)
#################
# SELF ESTEEM → POLICY SUPPORT
model_h12_equal <- '
humility =~ omind1 + omind5 + omind6
openmind =~ omind2 + omind3 + omind4
policy_support =~ psupport1 + psupport2 + psupport3 + psupport4 + psupport5
hygiene =~ hygiene1 + hygiene2 + hygiene3 + hygiene4 + hygiene5
contact =~ contact1 + contact2 + contact3 + contact4 + contact5
health_behaviour =~ contact + hygiene

health_cond ~ c(h1_TR,h1_US)*humility + c(h2_TR,h2_US)*openmind + c(h3_TR,h3_US)*cognitive_reflection + self_control + c(h4_TR,h4_US)*self_esteem + sex + age + urban + marital1

health_behaviour ~ c(h5_TR,h5_US)*humility + c(h6_TR,h6_US)*openmind + c(h7_TR,h7_US)*cognitive_reflection + self_control + c(h8_TR,h8_US)*self_esteem + sex + age + urban + marital1

policy_support ~ c(h9_TR,h9_US)*humility + c(h10_TR,h10_US)*openmind + c(h11_TR,h11_US)*cognitive_reflection + self_control + c(h12,h12)*self_esteem + sex + age + urban + marital1

humility ~~ openmind + self_control
openmind ~~ self_control

policy_support ~~ health_behaviour
policy_support ~~ health_cond
health_behaviour ~~ health_cond

cognitive_reflection ~~ sex + age + urban + marital1
sex ~~ age + urban + marital1
age ~~ urban + marital1
urban ~~ marital1
'

fit_h12_equal <- sem(model_h12_equal, data = clean_data, group = "country", estimator = "DWLS")

summary(fit_h12_equal, standardized = TRUE, fit.measures = TRUE)

lavTestLRT(fit_free, fit_h12_equal)
#########
# Humility → Policy Support

model_h9_equal <- '
humility =~ omind1 + omind5 + omind6
openmind =~ omind2 + omind3 + omind4
policy_support =~ psupport1 + psupport2 + psupport3 + psupport4 + psupport5
hygiene =~ hygiene1 + hygiene2 + hygiene3 + hygiene4 + hygiene5
contact =~ contact1 + contact2 + contact3 + contact4 + contact5
health_behaviour =~ contact + hygiene

health_cond ~ c(h1_TR,h1_US)*humility + c(h2_TR,h2_US)*openmind + c(h3_TR,h3_US)*cognitive_reflection + self_control + c(h4_TR,h4_US)*self_esteem + sex + age + urban + marital1

health_behaviour ~ c(h5_TR,h5_US)*humility + c(h6_TR,h6_US)*openmind + c(h7_TR,h7_US)*cognitive_reflection + self_control + c(h8_TR,h8_US)*self_esteem + sex + age + urban + marital1

policy_support ~ c(h9,h9)*humility + c(h10_TR,h10_US)*openmind + c(h11_TR,h11_US)*cognitive_reflection + self_control + c(h12_TR,h12_US)*self_esteem + sex + age + urban + marital1

humility ~~ openmind + self_control
openmind ~~ self_control

policy_support ~~ health_behaviour
policy_support ~~ health_cond
health_behaviour ~~ health_cond

cognitive_reflection ~~ sex + age + urban + marital1
sex ~~ age + urban + marital1
age ~~ urban + marital1
urban ~~ marital1
'

fit_h9_equal <- sem(model_h9_equal, data = clean_data, group = "country", estimator = "DWLS")

summary(fit_h9_equal, standardized = TRUE, fit.measures = TRUE)

lavTestLRT(fit_free, fit_h9_equal)
#############
# Self-control → Policy Support
model_sc_ps_equal <- '
humility =~ omind1 + omind5 + omind6
openmind =~ omind2 + omind3 + omind4
policy_support =~ psupport1 + psupport2 + psupport3 + psupport4 + psupport5
hygiene =~ hygiene1 + hygiene2 + hygiene3 + hygiene4 + hygiene5
contact =~ contact1 + contact2 + contact3 + contact4 + contact5
health_behaviour =~ contact + hygiene

health_cond ~ c(h1_TR,h1_US)*humility + c(h2_TR,h2_US)*openmind + c(h3_TR,h3_US)*cognitive_reflection + self_control + c(h4_TR,h4_US)*self_esteem + sex + age + urban + marital1

health_behaviour ~ c(h5_TR,h5_US)*humility + c(h6_TR,h6_US)*openmind + c(h7_TR,h7_US)*cognitive_reflection + self_control + c(h8_TR,h8_US)*self_esteem + sex + age + urban + marital1

policy_support ~ c(h9_TR,h9_US)*humility + c(h10_TR,h10_US)*openmind + c(h11_TR,h11_US)*cognitive_reflection + c(h13,h13)*self_control + c(h12_TR,h12_US)*self_esteem + sex + age + urban + marital1

humility ~~ openmind + self_control
openmind ~~ self_control

policy_support ~~ health_behaviour
policy_support ~~ health_cond
health_behaviour ~~ health_cond

cognitive_reflection ~~ sex + age + urban + marital1
sex ~~ age + urban + marital1
age ~~ urban + marital1
urban ~~ marital1
'

fit_sc_ps_equal <- sem(model_sc_ps_equal, data = clean_data, group = "country", estimator = "DWLS")

summary(fit_sc_ps_equal, standardized = TRUE, fit.measures = TRUE)

lavTestLRT(fit_free, fit_sc_ps_equal)
