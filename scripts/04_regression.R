# ============================================================
# 04_regression.R — Множественная линейная регрессия
# Отклик: gap_mean (среднечасовая активная мощность, кВт)
# ============================================================


library(dplyr)
library(ggplot2)
library(lmtest)   # bptest()
library(car)      # vif()

# --- 1. Модель ----------------------------------------------
model <- lm(
  gap_mean ~ grp_mean + volt_mean + gi_mean +
             sm1_sum  + sm2_sum   + sm3_sum,
  data = df_hourly
)

summary(model)
cat("R^2     =", round(summary(model)$r.squared,     4), "\n")
cat("R^2_adj =", round(summary(model)$adj.r.squared, 4), "\n")

# --- 2. Мультиколлинеарность (VIF) -------------------------
cat("\nVIF predictors:\n")
print(round(vif(model), 3))

# --- 3. Гомоскедастичность (тест Бройша–Пагана) -----------
bp <- bptest(model)
cat("\nBreusch-Pagan test: BP =", round(bp$statistic, 2),
    ", p =", format.pval(bp$p.value, digits = 3), "\n")

# --- 4. Диагностические графики ----------------------------
png("plots/regression_diagnostics.png", width = 1000, height = 900)
par(mfrow = c(2, 2))
plot(model)
dev.off()

# --- 5. График «факт vs прогноз» ---------------------------
ggplot(data.frame(actual = df_hourly$gap_mean,
                  predicted = fitted(model)),
       aes(x = predicted, y = actual)) +
  geom_point(alpha = 0.05, size = 0.6, color = "#2C7BB6") +
  geom_abline(slope = 1, intercept = 0,
              color = "red", linewidth = 0.8, linetype = "dashed") +
  labs(title = "Факт vs прогноз: активная мощность (кВт)",
       x = "Прогнозное значение, кВт",
       y = "Фактическое значение, кВт") +
  theme_minimal(base_size = 13)

ggsave("plots/regression_actual_vs_predicted.png",
       width = 7, height = 6, dpi = 150)

# --- 6. Таблица коэффициентов ------------------------------
cat("\nCoefficients of the model:\n")
print(round(as.data.frame(summary(model)$coefficients), 6))
