library(dplyr)
library(ggplot2)
library(psych)
library(tidyr)

# Агрегация по часам
df_hourly <- df %>%
  group_by(date = as.Date(datetime), hour) %>%
  summarise(
    gap_mean  = mean(Global_active_power),
    grp_mean  = mean(Global_reactive_power),
    volt_mean = mean(Voltage),
    gi_mean   = mean(Global_intensity),
    sm1_sum   = sum(Sub_metering_1),
    sm2_sum   = sum(Sub_metering_2),
    sm3_sum   = sum(Sub_metering_3),
    .groups   = "drop"
  )

cat("Rows in hourly (df with agregation by the hours):", nrow(df_hourly), "\n")

# Описательная статистика
stats <- describe(df_hourly[, c("gap_mean","grp_mean","volt_mean",
                                "gi_mean","sm1_sum","sm2_sum","sm3_sum")])
print(round(stats[, c("mean","median","sd","min","max","skew","kurtosis")], 3))

# Гистограммы
p1 <- ggplot(df_hourly, aes(x = gap_mean)) +
  geom_histogram(bins = 50, fill = "steelblue", color = "white") +
  labs(title = "Распределение активной мощности",
       x = "кВт", y = "Частота") +
  theme_minimal()

ggsave("plots/hist_gap.png", p1, width = 8, height = 5, dpi = 150)

# Боксплоты по часам суток
p2 <- ggplot(df_hourly, aes(x = factor(hour), y = gap_mean)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  labs(title = "Активная мощность по часам суток",
       x = "Час", y = "кВт") +
  theme_minimal()

ggsave("plots/boxplot_hour.png", p2, width = 10, height = 5, dpi = 150)

cat("The graphs are saved to a folder plots/\n")

# Гистограммы всех 7 переменных
df_long <- df_hourly %>%
  select(gap_mean, grp_mean, volt_mean, gi_mean,
         sm1_sum, sm2_sum, sm3_sum) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "value")

p3 <- ggplot(df_long, aes(x = value)) +
  geom_histogram(bins = 40, fill = "steelblue", color = "white") +
  facet_wrap(~ variable, scales = "free") +
  labs(title = "Distributions of all variables", x = "", y = "Count") +
  theme_minimal()

ggsave("plots/hist_all.png", p3, width = 12, height = 8, dpi = 150)

df_long2 <- df_hourly %>%
  select(hour, gap_mean, grp_mean, volt_mean, gi_mean,
         sm1_sum, sm2_sum, sm3_sum) %>%
  pivot_longer(-hour, names_to = "variable", values_to = "value")

p4 <- ggplot(df_long2, aes(x = factor(hour), y = value)) +
  geom_boxplot(fill = "steelblue", alpha = 0.6, outlier.size = 0.3) +
  facet_wrap(~ variable, scales = "free_y") +
  labs(title = "Variables by hour of day", x = "Hour", y = "") +
  theme_minimal()

ggsave("plots/boxplot_all.png", p4, width = 14, height = 9, dpi = 150)

Q1  <- quantile(df_hourly$gap_mean, 0.25)
Q3  <- quantile(df_hourly$gap_mean, 0.75)
IQR <- Q3 - Q1

df_hourly$outlier <- df_hourly$gap_mean < (Q1 - 1.5*IQR) | 
                     df_hourly$gap_mean > (Q3 + 1.5*IQR)

p5 <- ggplot(df_hourly, aes(x = "", y = gap_mean)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7, outlier.shape = NA) +
  geom_jitter(data = df_hourly[df_hourly$outlier == TRUE, ],
              aes(color = "outlier"), width = 0.1, size = 0.8, alpha = 0.5) +
  scale_color_manual(values = c("outlier" = "red"), name = "") +
  labs(title = "Outliers in global_active_power (IQR method)",
       x = "", y = "kW") +
  theme_minimal()

ggsave("plots/outliers_gap.png", p5, width = 6, height = 7, dpi = 150)
