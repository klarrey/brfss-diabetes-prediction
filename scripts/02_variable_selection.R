# Verify the availability of our candidate variables

outcome_variable <- "DIABETE4"

predictor_variables <- c(
  "_AGE80",
  "SEXVAR",
  "_RACEGR3",
  "EDUCA",
  "INCOME3",
  "EMPLOY1",
  "MARITAL",
  "_SMOKER3",
  "EXERANY2",
  "ALCDAY4",
  "_BMI5",
  "BPHIGH6",
  "TOLDHI3",
  "GENHLTH",
  "PHYSHLTH",
  "MENTHLTH",
  "CVDSTRK3",
  "CVDINFR4",
  "CVDCRHD4",
  "DIFFWALK"
)

survey_variables <- c(
  "_LLCPWT",
  "_STSTR",
  "_PSU",
  "_STATE"
)


selected_variables <- c(
  outcome_variable,
  predictor_variables,
  survey_variables
)


length(selected_variables)


missing_variables <- setdiff(
  selected_variables,
  names(brfss_raw)
)

print(missing_variables)


brfss_selected <- brfss_raw %>%
  select(all_of(selected_variables))

dim(brfss_selected)


saveRDS(
  brfss_selected,
  here("data", "processed", "brfss_selected.rds")
)
