library(corrplot)

vars <- df_hourly[, c("gap_mean","grp_mean","volt_mean",
                       "gi_mean","sm1_sum","sm2_sum","sm3_sum")]
cor_matrix <- cor(vars, use = "complete.obs", method = "pearson")
print(round(cor_matrix, 3))

png("plots/corrplot.png", width = 800, height = 800)
corrplot(cor_matrix,
         method      = "color",
         type        = "upper",
         addCoef.col = "black",
         number.cex  = 0.7,
         tl.col      = "black",
         tl.cex      = 0.9)
dev.off()
