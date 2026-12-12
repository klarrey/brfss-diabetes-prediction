
# Define project directories

directories <- c(
  "data/raw",
  "data/processed",
  "data/metadata",
  "scripts",
  "results/tables",
  "results/figures",
  "results/models",
  "reports",
  "dashboard",
  "docs"
)

# Create directories

for (directory in directories) {
  
  dir.create(
    path = directory,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
}



list.dirs(
  path = ".",
  recursive = TRUE
)

all(dir.exists(directories))



# Define required packages

packages <- c(
  "tidyverse",
  "haven",
  "janitor",
  "skimr",
  "naniar",
  "survey",
  "srvyr",
  "gtsummary",
  "here"
)

# Identify installed packages

installed_packages <- packages %in%
  rownames(installed.packages())

# Install missing packages

if (any(!installed_packages)) {
  
  install.packages(
    packages[!installed_packages]
  )
  
}


