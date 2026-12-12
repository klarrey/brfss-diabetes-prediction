# Data cleaning and preprocessing

# Load required packages

library(tidyverse)
library(here)
library(janitor)
library(naniar)
library(skimr)

# Import selected dataset

brfss_selected <- readRDS(
  here("data", "processed", "brfss_selected.rds")
)

dim(brfss_selected)

rm(brfss_raw)

gc()


glimpse(brfss_selected)

# Assess missing values before recoding
colSums(is.na(brfss_selected))


missing_before <- brfss_selected %>%
  summarise(
    across(
      everything(),
      ~ sum(is.na(.x))
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "missing_count"
  ) %>%
  mutate(
    missing_percentage = round(
      missing_count / nrow(brfss_selected) * 100,
      2
    )
  ) %>%
  arrange(desc(missing_percentage))

print(missing_before, n = Inf)


write_csv(
  missing_before,
  here(
    "results",
    "tables",
    "missing_values_before_recoding.csv"
  )
)


categorical_variables <- c(
  "DIABETE4",
  "SEXVAR",
  "_RACEGR3",
  "EDUCA",
  "INCOME3",
  "EMPLOY1",
  "MARITAL",
  "_SMOKER3",
  "EXERANY2",
  "BPHIGH6",
  "TOLDHI3",
  "GENHLTH",
  "CVDSTRK3",
  "CVDINFR4",
  "CVDCRHD4",
  "DIFFWALK"
)


for (variable in categorical_variables) {
  
  cat("\n------------------------------\n")
  
  cat("Variable:", variable, "\n")
  
  print(
    table(
      brfss_selected[[variable]],
      useNA = "always"
    )
  )
  
}


brfss_selected %>%
  select(
    `_AGE80`,
    `_BMI5`,
    PHYSHLTH,
    MENTHLTH,
    ALCDAY4
  ) %>%
  summary()


# Recode the outcome variable
brfss_clean <- brfss_selected %>%
  mutate(
    diabetes = case_when(
      DIABETE4 == 1 ~ 1L,
      DIABETE4 == 3 ~ 0L,
      TRUE ~ NA_integer_
    )
  )


table(
  brfss_clean$DIABETE4,
  brfss_clean$diabetes,
  useNA = "always"
)


table(
  brfss_clean$diabetes,
  useNA = "always"
)


stopifnot(
  sum(brfss_clean$diabetes == 1, na.rm = TRUE) == 59786,
  sum(brfss_clean$diabetes == 0, na.rm = TRUE) == 358706,
  sum(is.na(brfss_clean$diabetes)) == 14831
)

brfss_model <- brfss_clean %>%
  filter(!is.na(diabetes))

dim(brfss_model)

brfss_model %>%
  count(diabetes) %>%
  mutate(
    percentage = round(
      n / sum(n) * 100,
      2
    )
  )

# Recode age and BMI
summary(brfss_model$`_AGE80`)
summary(brfss_model$`_BMI5`)

head(brfss_model$`_BMI5`, 20)

brfss_model <- brfss_model %>%
  mutate(
    age = `_AGE80`,
    bmi = `_BMI5` / 100
  )


brfss_model %>%
  select(
    `_AGE80`,
    age,
    `_BMI5`,
    bmi
  ) %>%
  head(15)


brfss_model %>%
  select(age, bmi) %>%
  summary()


stopifnot(
  all(
    brfss_model$age >= 18 &
      brfss_model$age <= 80,
    na.rm = TRUE
  ),
  all(
    brfss_model$bmi >= 12 &
      brfss_model$bmi < 100,
    na.rm = TRUE
  )
)


