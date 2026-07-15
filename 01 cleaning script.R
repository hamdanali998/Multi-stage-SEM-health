# load libraries
library(janitor)
library(tidyverse)

# while trying to view(covidfinal), it gives the message
      # error in nchar(col, type = "width"):
      # invalid multibyte string
# reason is one or more text values contained encoding issues (non-UTF-8 or corrupted characters)

# solution : Convert character variables to UTF-8 encoding

covidfinal[] <- lapply(covidfinal, function(x) {
  if (is.character(x)) { iconv(x, from = "", to = "UTF-8", sub = "")} else {x}})

# selecting and renaming variables of interest 
clean_data <- covidfinal |> 
  select(
    omind1, omind2, omind3, omind4, omind5, omind6,
    contact1, contact2, contact3, contact4, contact5,
    CRT1, CRT2, CRT3, country, self_esteem,
    ctheory1, ctheory2, ctheory3, ctheory4,
    contact1, contact2, contact3, contact4, contact5,
    hygiene1, hygiene2, hygiene3, hygiene4, hygiene5,
    psupport1, psupport2, psupport3, psupport4, psupport5,
    health_cond, age, sex1, slfcont1, slfcont2, slfcont3, slfcont4,
    urban, marital1
  ) |> 
  rename(
    
    # cognitive reflection test
    cognitive_reflection_1 = CRT1,
    cognitive_reflection_2 = CRT2,
    cognitive_reflection_3 = CRT3,
    sex = sex1)

View(clean_data)

# check variables types
str(clean_data)

# Percentage missing
missing_pct <- round(
  colSums(is.na(clean_data)) / nrow(clean_data) * 100,
  2
)

sort(missing_pct, decreasing = TRUE)

# the 3 cognitive reflection variables have missing pct of (8.28%, 9%, 10.9%)

# perfoming multiple imputation

library(missRanger)

clean_data <- missRanger(clean_data, pmm.k = 3, num.trees = 100, seed = 42)

# check for duplicates
sum(duplicated(clean_data))


#check for outliers
numeric_vars <- clean_data[sapply(clean_data, is.numeric)]

outlier_count <- sapply(numeric_vars, function(x) {
  sum(x < quantile(x, .25, na.rm = TRUE) - 1.5*IQR(x, na.rm = TRUE) |
        x > quantile(x, .75, na.rm = TRUE) + 1.5*IQR(x, na.rm = TRUE),
      na.rm = TRUE)
})


clean_data$omind1 <- 10 - clean_data$omind1
clean_data$omind5 <- 10 - clean_data$omind5
clean_data$omind6 <- 10 - clean_data$omind6

clean_data$contact2 <- 10 - clean_data$contact2

