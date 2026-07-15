# regression : dependent : self rated health, independent : cognitive Reflection Test
# control : age, sex

model_crt <- lm(
  health_cond ~ cognitive_reflection_1 +
    cognitive_reflection_2 +
    cognitive_reflection_3 +
    age +
    sex,
  data = cleaned_data
)
summary(model_crt)

# regression : dependent : self rated health, independent : Open-Mindedness Scale
# control : age, sex

model_oms <- lm(
  health_cond ~ omind1 +
    omind2 +
    omind3 +
    omind4 +
    omind5 +
    omind6 +
    age +
    sex,
  data = cleaned_data
)
summary(model_oms)

# regression : dependent : self rated health, independent : contact variables
# control : age, sex

model_contact <- lm(
  health_cond ~ contact1 +
    contact2 +
    contact3 +
    contact4 +
    contact5 +
    age +
    sex,
  data = cleaned_data
)
summary(model_contact)

# regression : dependent : self rated health, independent : ctheory variables
# control : age, sex
model_ct <- lm(
  health_cond ~ ctheory1 +
    ctheory2 +
    ctheory3 +
    ctheory4 +
    age +
    sex,
  data = cleaned_data
)
summary(model_ct)