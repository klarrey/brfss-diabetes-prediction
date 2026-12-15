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


# Recode demographic and socioeconomic variables
brfss_model <- brfss_model %>%
  mutate(
    sex = factor(
      SEXVAR,
      levels = c(1, 2),
      labels = c("Male", "Female")
    )
  )


table(
  brfss_model$SEXVAR,
  brfss_model$sex,
  useNA = "always"
)

str(brfss_model$sex)

glm(
  diabetes ~ sex,
  data = brfss_model,
  family = binomial
)


# Recoding race and ethnicity
brfss_model <- brfss_model %>%
  mutate(
    race_ethnicity = factor(
      `_RACEGR3`,
      levels = c(1, 2, 3, 4, 5),
      labels = c(
        "White non-Hispanic",
        "Black non-Hispanic",
        "Other non-Hispanic",
        "Multiracial non-Hispanic",
        "Hispanic"
      )
    )
  )


table(
  brfss_model$race_ethnicity,
  useNA = "always"
)

# Recoding educational attainment
brfss_model <- brfss_model %>%
  mutate(
    education = factor(
      EDUCA,
      levels = 1:6,
      labels = c(
        "No schooling or kindergarten",
        "Elementary",
        "Some high school",
        "High school graduate",
        "Some college",
        "College graduate"
      )
    )
  )

# Make High school graduate the referencee group
brfss_model <- brfss_model %>%
  mutate(
    education = relevel(
      education,
      ref = "High school graduate"
    )
  )

levels(brfss_model$education)

table(
  brfss_model$education,
  useNA = "always"
)


# Recode house hold income
brfss_model <- brfss_model %>%
  mutate(
    income = factor(
      INCOME3,
      levels = 1:11,
      labels = c(
        "Less than $10,000",
        "$10,000-14,999",
        "$15,000-19,999",
        "$20,000-24,999",
        "$25,000-34,999",
        "$35,000-49,999",
        "$50,000-74,999",
        "$75,000-99,999",
        "$100,000-149,999",
        "$150,000-199,999",
        "$200,000 or more"
      )
    )
  )


# change reference category
brfss_model <- brfss_model %>%
  mutate(
    income = relevel(
      income,
      ref = "$50,000-74,999"
    )
  )


table(
  brfss_model$income,
  useNA = "always"
)



# Income status
brfss_model <- brfss_model %>%
  mutate(
    employment = factor(
      EMPLOY1,
      levels = 1:8,
      labels = c(
        "Employed for wages",
        "Self-employed",
        "Unemployed 1 year or more",
        "Unemployed less than 1 year",
        "Homemaker",
        "Student",
        "Retired",
        "Unable to work"
      )
    )
  )

table(
  brfss_model$employment,
  useNA = "always"
)


# Marital status
brfss_model <- brfss_model %>%
  mutate(
    marital_status = factor(
      MARITAL,
      levels = 1:6,
      labels = c(
        "Married",
        "Divorced",
        "Widowed",
        "Separated",
        "Never married",
        "Unmarried couple"
      )
    )
  )

table(
  brfss_model$marital_status,
  useNA = "always"
)


# Recode behavioral variables
# Smoking status

brfss_model <- brfss_model %>%
  mutate(
    smoking_status = factor(
      `_SMOKER3`,
      levels = c(4, 3, 2, 1),
      labels = c(
        "Never smoker",
        "Former smoker",
        "Occasional smoker",
        "Daily smoker"
      )
    )
  )

table(
  brfss_model$`_SMOKER3`,
  brfss_model$smoking_status,
  useNA = "always"
)


# Physical activity
brfss_model <- brfss_model %>%
  mutate(
    physical_activity = factor(
      EXERANY2,
      levels = c(2, 1),
      labels = c("No", "Yes")
    )
  )

table(
  brfss_model$physical_activity,
  useNA = "always"
)

# Alcohol consumption
table(
  brfss_model$ALCDAY4,
  useNA = "always"
)


# Alcohol consumption
# 101–107:	Drinking days per week
# 201–230	Drinking days during the past 30 days
brfss_model <- brfss_model %>%
  mutate(
    alcohol_days_month = case_when(
      
      ALCDAY4 == 888 ~ 0,
      
      between(ALCDAY4, 101, 107) ~
        (ALCDAY4 - 100) * 30 / 7,
      
      between(ALCDAY4, 201, 230) ~
        ALCDAY4 - 200,
      
      TRUE ~ NA_real_
    )
  )


brfss_model %>%
  select(
    ALCDAY4,
    alcohol_days_month
  ) %>%
  distinct() %>%
  arrange(ALCDAY4) %>%
  print(n = Inf)

summary(brfss_model$alcohol_days_month)


stopifnot(
  all(
    between(
      brfss_model$alcohol_days_month,
      0,
      30
    ),
    na.rm = TRUE
  )
)

# Recoding health-related variables
brfss_model <- brfss_model %>%
  mutate(
    hypertension = factor(
      BPHIGH6,
      levels = c(3, 1, 2, 4),
      labels = c(
        "No",
        "Yes",
        "Pregnancy only",
        "Borderline"
      )
    )
  )

table(
  brfss_model$hypertension,
  useNA = "always"
)

# Create a reusable function for binary variables
recode_binary <- function(x) {
  
  factor(
    x,
    levels = c(2, 1),
    labels = c("No", "Yes")
  )
  
}


brfss_model <- brfss_model %>%
  mutate(
    high_cholesterol = recode_binary(TOLDHI3),
    
    stroke = recode_binary(CVDSTRK3),
    
    heart_attack = recode_binary(CVDINFR4),
    
    coronary_disease = recode_binary(CVDCRHD4),
    
    difficulty_walking = recode_binary(DIFFWALK)
  )


brfss_model %>%
  select(
    high_cholesterol,
    stroke,
    heart_attack,
    coronary_disease,
    difficulty_walking
  ) %>%
  summary()


# General health status
brfss_model <- brfss_model %>%
  mutate(
    general_health = factor(
      GENHLTH,
      levels = 1:5,
      labels = c(
        "Excellent",
        "Very good",
        "Good",
        "Fair",
        "Poor"
      )
    )
  )


table(
  brfss_model$general_health,
  useNA = "always"
)

# Physical and mental health

table(
  brfss_model$PHYSHLTH,
  useNA = "always"
)

table(
  brfss_model$MENTHLTH,
  useNA = "always"
)


recode_unhealthy_days <- function(x) {
  
  case_when(
    x == 88 ~ 0,
    between(x, 1, 30) ~ as.numeric(x),
    TRUE ~ NA_real_
  )
  
}


brfss_model <- brfss_model %>%
  mutate(
    physical_health_days =
      recode_unhealthy_days(PHYSHLTH),
    
    mental_health_days =
      recode_unhealthy_days(MENTHLTH)
  )


brfss_model %>%
  select(
    physical_health_days,
    mental_health_days
  ) %>%
  summary()



# Create the final cleaned analysis dataset
dim(brfss_model)

names(brfss_model)

brfss_analysis <- brfss_model %>%
  select(
    
    # Outcome
    diabetes,
    
    # Demographic variables
    age,
    sex,
    race_ethnicity,
    
    # Socioeconomic variables
    education,
    income,
    employment,
    marital_status,
    
    # Behavioral variables
    smoking_status,
    physical_activity,
    alcohol_days_month,
    
    # Health-related variables
    bmi,
    hypertension,
    high_cholesterol,
    general_health,
    physical_health_days,
    mental_health_days,
    stroke,
    heart_attack,
    coronary_disease,
    difficulty_walking,
    
    # Survey design variables
    survey_weight = `_LLCPWT`,
    stratum = `_STSTR`,
    psu = `_PSU`,
    state = `_STATE`
    
  )


dim(brfss_analysis)

# Validate the cleaned dataset
glimpse(brfss_analysis)

summary(brfss_analysis)

skimr::skim(brfss_analysis)


# Perform automated quality control
stopifnot(
  
  nrow(brfss_analysis) == 418492,
  
  ncol(brfss_analysis) == 25,
  
  !anyNA(brfss_analysis$diabetes),
  
  all(brfss_analysis$diabetes %in% c(0, 1)),
  
  all(
    between(brfss_analysis$age, 18, 80),
    na.rm = TRUE
  ),
  
  all(
    between(brfss_analysis$alcohol_days_month, 0, 30),
    na.rm = TRUE
  ),
  
  all(
    between(brfss_analysis$physical_health_days, 0, 30),
    na.rm = TRUE
  ),
  
  all(
    between(brfss_analysis$mental_health_days, 0, 30),
    na.rm = TRUE
  ),
  
  all(brfss_analysis$survey_weight > 0)
  
)

message("All specified data validation checks passed.")

# Reassess missing values after recoding
missing_after <- brfss_analysis %>%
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
      missing_count / nrow(brfss_analysis) * 100,
      2
    )
  ) %>%
  arrange(desc(missing_percentage))

print(missing_after, n = Inf)

sum(complete.cases(brfss_analysis))
mean(complete.cases(brfss_analysis)) * 100

sum(!complete.cases(brfss_analysis))
mean(!complete.cases(brfss_analysis)) * 100


# Visualize missing data
p_missing <- missing_after %>%
  filter(missing_count > 0) %>%
  ggplot(
    aes(
      x = reorder(variable, missing_percentage),
      y = missing_percentage
    )
  ) +
  
  geom_col(
    fill = "#0072B2",
    width = 0.7
  ) +
  
  geom_text(
    aes(
      label = paste0(missing_percentage, "%")
    ),
    hjust = -0.15,
    size = 3.8
  ) +
  
  coord_flip() +
  
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.20))
  ) +
  
  labs(
    title = "Distribution of missing data",
    subtitle = "CDC BRFSS 2023 diabetes modeling cohort",
    x = NULL,
    y = "Missing observations (%)"
  ) +
  
  theme_classic(base_size = 12) +
  
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "plain"
    ),
    plot.subtitle = element_text(
      hjust = 0.5
    ),
    axis.text = element_text(
      color = "black"
    )
  )

p_missing


ggsave(
  filename = here(
    "results",
    "figures",
    "missing_data_distribution.png"
  ),
  plot = p_missing,
  width = 9,
  height = 7,
  dpi = 300,
  bg = "white"
)

ggsave(
  filename = here(
    "results",
    "figures",
    "missing_data_distribution.pdf"
  ),
  plot = p_missing,
  width = 9,
  height = 7
)


# Save the cleaned dataset
saveRDS(
  brfss_analysis,
  here(
    "data",
    "processed",
    "brfss_analysis.rds"
  )
)



# Save the missing-data summary
write_csv(
  missing_after,
  here(
    "results",
    "tables",
    "missing_values_after_recoding.csv"
  )
)
