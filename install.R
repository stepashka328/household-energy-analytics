packages <- c("readr", "dplyr", "lubridate", "ggplot2", "psych", "tidyr",
              "corrplot", "lmtest", "car", "factoextra")
missing <- setdiff(packages, rownames(installed.packages()))
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
