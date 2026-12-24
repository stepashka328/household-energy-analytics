library(readr)
library(dplyr)
library(lubridate)

# Загрузка датасета
df <- read_delim(
  "data/household_power_consumption.txt",
  delim = ";",
  na = "?",
  col_types = cols(
    Date = col_character(),
    Time = col_character(),
    .default = col_double()
  )
)

# Проверка количества строк в загруженном файле
cat("Rows before clearing:", nrow(df), "\n")

# Создание столбца datetime и производных признаков
df <- df %>%
  mutate(
    datetime = dmy_hms(paste(Date, Time)),
    hour     = hour(datetime),
    weekday  = wday(datetime, label = TRUE),
    month    = month(datetime)
  ) %>%
  filter(!is.na(Global_active_power))

# Проверка результата
cat("Rows after clearing:", nrow(df), "\n")
cat("Period:", format(min(df$datetime)), "—", format(max(df$datetime)), "\n")
glimpse(df)
