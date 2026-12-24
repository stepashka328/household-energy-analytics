# ============================================================
# 06_hypothesis_testing.R — Однофакторный ANOVA
# ============================================================

# Предполагается, что df_hourly уже загружен (02_eda.R)

library(dplyr)
library(ggplot2)
library(lubridate)

if (!dir.exists("plots")) dir.create("plots")

# --- Период суток как фактор ---
df_hourly$time_period <- cut(
  df_hourly$hour,
  breaks = c(-1, 5, 11, 17, 23),
  labels = c("Ночь (0-5)", "Утро (6-11)",
             "День (12-17)", "Вечер (18-23)")
)

# --- Описательные статистики ---
cat("Average active power by day period:\n")
desc_period <- df_hourly %>%
  group_by(time_period) %>%
  summarise(n = n(), mean = mean(gap_mean), sd = sd(gap_mean),
            .groups = "drop")
print(desc_period)

# --- ANOVA ---
cat("\nANOVA:\n")
anova_result <- aov(gap_mean ~ time_period, data = df_hourly)
print(summary(anova_result))

# --- Тест Левене (гомогенность дисперсий) ---
if (requireNamespace("car", quietly = TRUE)) {
  library(car)
  cat("\nThe Levene Test:\n")
  print(leveneTest(gap_mean ~ time_period, data = df_hourly))
}

# --- Пост-хок Tukey HSD ---
cat("\nPairwise comparisons (Tukey HSD):\n")
print(TukeyHSD(anova_result))

# --- Эта-квадрат ---
ss_between <- summary(anova_result)[[1]]["time_period", "Sum Sq"]
ss_total   <- sum(summary(anova_result)[[1]][, "Sum Sq"])
eta_sq     <- ss_between / ss_total
cat("\nEta-square:", round(eta_sq, 4), "\n")

# --- График ---
p <- ggplot(df_hourly, aes(x = time_period, y = gap_mean, fill = time_period)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.2) +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Активная мощность по периодам суток",
       x = "Период суток", y = "Активная мощность, кВт") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none")

ggsave("plots/anova_timeperiod.png", p, width = 8, height = 5, dpi = 150)
cat("Saved: plots/anova_timeperiod.png\n")
