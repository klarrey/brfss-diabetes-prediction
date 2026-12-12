library(tidyverse)
library(haven)
library(janitor)
library(here)


list.files(here("data", "raw"))

zip_file <- list.files(
  path = here("data", "raw"),
  pattern = "\\.zip$",
  full.names = TRUE,
  ignore.case = TRUE
)

print(zip_file)

# Verify that one file was identified
stopifnot(length(zip_file) == 1)


unzip(
  zipfile = zip_file,
  exdir = here("data", "raw")
)

list.files(here("data", "raw"))

xpt_file <- list.files(
  path = here("data", "raw"),
  pattern = "\\.xpt$",
  full.names = TRUE,
  ignore.case = TRUE,
  recursive = TRUE
)

print(xpt_file)


stopifnot(length(xpt_file) == 1)


brfss_raw <- read_xpt(xpt_file)

dim(brfss_raw)
nrow(brfss_raw)
ncol(brfss_raw)

format(
  object.size(brfss_raw),
  units = "GB"
)

glimpse(brfss_raw)

brfss_raw %>%
  select(1:15) %>%
  glimpse()

brfss_raw %>%
  select(1:10) %>%
  head()


variable_dictionary <- tibble(
  
  variable = names(brfss_raw),
  
  description = map_chr(
    brfss_raw,
    function(x) {
      
      label <- attr(x, "label")
      
      if (is.null(label)) {
        return(NA_character_)
      }
      
      return(label)
    }
  ),
  
  data_type = map_chr(
    brfss_raw,
    function(x) {
      class(x)[1]
    }
  )
  
)


View(variable_dictionary)


write_csv(
  variable_dictionary,
  here("data", "metadata", "variable_dictionary.csv")
)


variable_dictionary %>%
  filter(
    str_detect(
      description,
      regex("diabet", ignore_case = TRUE)
    )
  )


# Examine distributions
table(
  brfss_raw$DIABETE4,
  useNA = "always"
)

# Alternative
brfss_raw %>%
  count(DIABETE4) %>%
  mutate(
    percentage = round(n / sum(n) * 100, 2)
  )





