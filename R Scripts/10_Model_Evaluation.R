cat("REGRESSION EVALUATION\n")
cat("R² (train):", round(summary(model)$r.squared, 4), "\n")
cat("Adjusted R²:", round(summary(model)$adj.r.squared, 4), "\n")
cat("RMSE (test):", round(rmse, 4), "\n")
cat("MAE (test):", round(mae, 4), "\n")
cat("CV R²:", round(cv_model$results$Rsquared, 4), "\n")

cat("\nCLUSTERING EVALUATION\n")
cat("Optimal K (silhouette):", which.max(sil_width), "\n")
cat("Avg Silhouette (K=4):", round(mean(sil_final[, 3]), 4), "\n")
cat("WSS (K=4):", round(final_km$tot.withinss, 2), "\n")
cat("Between SS / Total SS:", round(final_km$betweenss / final_km$totss, 4), "\n")

#model compare(K values)
comparison_df <- data.frame(
  K          = 2:6,
  Silhouette = sil_width[2:6],
  WSS        = sapply(2:6, function(k) kmeans(cluster_data, centers = k, nstart = 25)$tot.withinss)
)
print(comparison_df)
cat("\nBest K by silhouette:", comparison_df$K[which.max(comparison_df$Silhouette)], "\n")


#all result
write.csv(cluster_insights, "Output/Tables/cluster_profiles.csv", row.names = FALSE)
write.csv(coef_df, "Output/Tables/regression_coefficients.csv", row.names = FALSE)
write.csv(comparison_df, "Output/Tables/cluster_comparison.csv", row.names = FALSE)

cat("\nAll evaluation results saved to Output/Tables/\n")