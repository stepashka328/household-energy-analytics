# 05_kmeans.R


library(ggplot2)
library(factoextra)

# --- 1. Подготовка и сэмплирование -------------------------
cluster_vars <- na.omit(df_hourly[, c("gap_mean", "grp_mean", "volt_mean",
                                       "gi_mean", "sm1_sum", "sm2_sum", "sm3_sum")])
set.seed(42)
sample_idx        <- sample(nrow(cluster_vars), 5000)
cluster_scaled       <- scale(cluster_vars)
cluster_scaled_small <- cluster_scaled[sample_idx, ]

# --- 2. Выбор k (на малой выборке) -------------------------
if (!dir.exists("plots")) dir.create("plots")

png("plots/kmeans_wss.png", width = 600, height = 400)
print(fviz_nbclust(cluster_scaled_small, kmeans, method = "wss", k.max = 10))
dev.off()

png("plots/kmeans_silhouette.png", width = 600, height = 400)
print(fviz_nbclust(cluster_scaled_small, kmeans, method = "silhouette", k.max = 10))
dev.off()

# --- 3. k-means на полных данных ---------------------------
k_opt     <- 3  # заменить по графикам
km_result <- kmeans(cluster_scaled, centers = k_opt, nstart = 25, iter.max = 100)

cat("Cluster sizes:\n");  print(km_result$size)
cat("Centroids:\n");          print(round(km_result$centers, 3))

df_hourly$cluster <- factor(km_result$cluster)
cat("Cluster averages:\n")
print(aggregate(cluster_vars, by = list(cluster = df_hourly$cluster), FUN = mean))

# --- 4. Визуализация ----------------------------------------
png("plots/kmeans_clusters.png", width = 700, height = 500)
print(fviz_cluster(list(data    = cluster_scaled_small,
                        cluster = km_result$cluster[sample_idx]),
                   geom = "point", ellipse.type = "convex",
                   ggtheme = theme_minimal()))
dev.off()

hour_cluster <- as.data.frame(table(hour    = df_hourly$hour,
                                    cluster = df_hourly$cluster))
png("plots/kmeans_heatmap.png", width = 800, height = 400)
print(
  ggplot(hour_cluster, aes(x = hour, y = cluster, fill = Freq)) +
    geom_tile() +
    scale_fill_gradient(low = "white", high = "#2C7BB6") +
    theme_minimal(base_size = 13)
)
dev.off()

# Рисунок 2.9 — временной ряд за одну неделю
week_data <- df_hourly[df_hourly$date >= as.Date("2007-01-01") &
                        df_hourly$date <= as.Date("2007-01-07"), ]
png("plots/timeseries_cluster.png", width = 900, height = 400)
print(ggplot(week_data, aes(x = as.POSIXct(paste(date, hour), format="%Y-%m-%d %H"),
                             y = gap_mean, color = cluster)) +
  geom_line() +
  labs(title = "Active power time series (one week)",
       x = "Date", y = "gap_mean, kW") +
  theme_minimal(base_size = 13))
dev.off()

# Рисунок 2.10 — диаграмма рассеяния
png("plots/scatter_gi_gap.png", width = 700, height = 500)
print(ggplot(df_hourly[sample(nrow(df_hourly), 5000), ],
             aes(x = gi_mean, y = gap_mean, color = cluster)) +
  geom_point(alpha = 0.3, size = 0.8) +
  labs(title = "Active power vs Current intensity",
       x = "global_intensity, A", y = "gap_mean, kW") +
  theme_minimal(base_size = 13))
dev.off()

# Рисунок 2.11 — профили субметров по часам
library(tidyr)
sm_long <- df_hourly %>%
  select(hour, sm1_sum, sm2_sum, sm3_sum) %>%
  pivot_longer(-hour, names_to = "submetering", values_to = "value")

png("plots/submetering_profiles.png", width = 900, height = 400)
print(ggplot(sm_long, aes(x = hour, y = value, color = submetering)) +
  geom_smooth(se = FALSE) +
  labs(title = "Average daily profiles by submetering",
       x = "Hour", y = "Wh") +
  theme_minimal(base_size = 13))
dev.off()
