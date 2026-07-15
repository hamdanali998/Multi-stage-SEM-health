#open mind composite
cleaned_data$openmind_scale <- rowMeans(cleaned_data[ c("omind1",
                                                        "omind2",
                                                        "omind3",
                                                        "omind4",
                                                        "omind5",
                                                        "omind6"
)],
na.rm = TRUE)

#contact composite
cleaned_data$contact_composite <- rowMeans(cleaned_data[c("contact1",
                                                        "contact2",
                                                        "contact3",
                                                        "contact4",
                                                        "contact5")
], na.rm = TRUE
)
#ctheory composite
cleaned_data$theory_composite <- rowMeans( cleaned_data [c( "ctheory1",
                                                            "ctheory2",
                                                            "ctheory3",
                                                            "ctheory4"
)], na.rm = TRUE)

# CRT composite
cleaned_data$crt_composite <- rowMeans(cleaned_data[c( "cognitive_reflection_1",
                                                       "cognitive_reflection_2",
                                                       "cognitive_reflection_3"
)], na.rm = TRUE)

# regression : dependent : self rated health, independent : CRT composite
# control : age, sex
crt_health_model <- lm(
  health_cond ~ crt_composite +
    age +
    sex, data = cleaned_data
)
summary(crt_health_model)

# regression : dependent : self rated health, independent : Open-Mindedness Scale
# control : age, sex

openmind_health_model <- lm(
  health_cond ~ openmind_scale +
    age +
    sex, data = cleaned_data
)
summary(openmind_health_model)

# regression : dependent : self rated health, independent :contact composite
# control : age, sex

contact_health_model <- lm(
  health_cond ~ contact_composite +
    age +
    sex, data = cleaned_data
)
summary(contact_health_model)

# regression : dependent : self rated health, independent :ctheory composite
# control : age, sex

theory_health_model <- lm(
  health_cond ~ theory_composite +
    age +
    sex, data = cleaned_data
)
summary(theory_health_model)
