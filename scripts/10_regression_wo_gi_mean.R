model2 <- lm(
  gap_mean ~ grp_mean + volt_mean +
             sm1_sum  + sm2_sum   + sm3_sum,
  data = df_hourly
)

summary(model2)
cat("R2 =", round(summary(model2)$r.squared, 4), "\n")
cat("R2_adj =", round(summary(model2)$adj.r.squared, 4), "\n")

# VIF
library(car)
cat("\nVIF:\n")
print(round(vif(model2), 3))

# Hold-out
set.seed(42)
train_idx <- sample(nrow(df_hourly), size = 0.7 * nrow(df_hourly))
train_data <- df_hourly[train_idx, ]
test_data  <- df_hourly[-train_idx, ]

model_train2 <- lm(
  gap_mean ~ grp_mean + volt_mean +
             sm1_sum  + sm2_sum   + sm3_sum,
  data = train_data
)

pred_test   <- predict(model_train2, newdata = test_data)
actual_test <- test_data$gap_mean

rmse_train <- sqrt(mean(residuals(model_train2)^2))
rmse_test  <- sqrt(mean((actual_test - pred_test)^2))
r2_train   <- summary(model_train2)$r.squared
r2_test    <- 1 - sum((actual_test - pred_test)^2) /
                  sum((actual_test - mean(actual_test))^2)

cat("Train: R2 =", round(r2_train, 4), "RMSE =", round(rmse_train, 4), "\n")
cat("Test:  R2 =", round(r2_test, 4), "RMSE =", round(rmse_test, 4), "\n")

# Таблица коэффициентов
print(round(as.data.frame(summary(model2)$coefficients), 6))

# Compare both specifications on the same held-out hours.
with_current <- update(model_train2, . ~ . + gi_mean)
score <- function(fit) {
  errors <- actual_test - predict(fit, newdata = test_data)
  c(R2 = 1 - sum(errors^2) / sum((actual_test - mean(actual_test))^2),
    RMSE_kW = sqrt(mean(errors^2)))
}
print(round(rbind(with_current = score(with_current),
                  without_current = score(model_train2)), 4))
