cluster_data <- cluster_scaled

#elbow method use
set.seed(123)
wss <- numeric(10)
for (k in 1:10) {
  km_temp <- kmeans(cluster_data, centers = k, nstart = 25)
  wss[k]  <- km_temp$tot.withinss
}
elbow_df <- data.frame(k = 1:10, WSS = wss)
p_elbow <- ggplot(elbow_df, aes(x = k, y = WSS)) +
  geom_line(color = "blue") + geom_point() +
  labs(title = "Elbow Method for Optimal K",
       x = "Number of Clusters", y = "Within-Cluster SS") + theme_minimal()
ggsave("Output/Graphs/09_elbow.png", p_elbow, width = 8, height = 5)

#silhouette Analysis
sil_width <- numeric(10)
for (k in 2:10) {
  km_temp <- kmeans(cluster_data, centers = k, nstart = 25)
  sil     <- silhouette(km_temp$cluster, dist(cluster_data))
  sil_width[k] <- mean(sil[, 3])
}
sil_df <- data.frame(k = 2:10, Silhouette = sil_width[2:10])
p_sil <- ggplot(sil_df, aes(x = k, y = Silhouette)) +
  geom_line(color = "red") + geom_point() +
  labs(title = "Silhouette Analysis", x = "Number of Clusters",
       y = "Avg Silhouette Width") + theme_minimal()
ggsave("Output/Graphs/10_silhouette.png", p_sil, width = 8, height = 5)

#Final Model (K = 4, justify with elbow + silhouette)
set.seed(123)
final_km <- kmeans(cluster_data, centers = 4, nstart = 25)
vgsales$Cluster <- final_km$cluster

#cluster prof
cluster_profiles <- aggregate(cluster_data,
                              by = list(Cluster = final_km$cluster), mean)
print(cluster_profiles)

#clstr Visualize
p_cluster <- fviz_cluster(final_km, data = cluster_data,
                          palette = "Set2", geom = "point",
                          ellipse.type = "convex",
                          ggtheme = theme_minimal(),
                          main = "K-Means Clusters (K=4)")
ggsave("Output/Graphs/11_cluster_plot.png", p_cluster, width = 8, height = 6)

#clustr quality
sil_final <- silhouette(final_km$cluster, dist(cluster_data))
cat("Average Silhouette Width:", round(mean(sil_final[, 3]), 4), "\n")
cat("WSS:", round(final_km$tot.withinss, 2), "\n")
cat("Between SS / Total SS:", round(final_km$betweenss / final_km$totss, 4), "\n")

#Business Interpretation
cluster_insights <- vgsales %>% group_by(Cluster) %>%
  summarise(
    Avg_NA     = mean(NA_Sales),
    Avg_EU     = mean(EU_Sales),
    Avg_JP     = mean(JP_Sales),
    Avg_Other  = mean(Other_Sales),
    Avg_Global = mean(Global_Sales),
    Count      = n(),
    Hit_Rate   = mean(Global_Sales > 1),
    .groups    = "drop"
  )
print(cluster_insights)

#hit prof by cluster
cat("\n=== Hit Profile by Cluster ===\n")
print(cluster_insights %>% select(Cluster, Hit_Rate, Avg_Global) %>% arrange(desc(Hit_Rate)))

# Top genr per clustr
top_genres_cluster <- vgsales %>% group_by(Cluster, Genre) %>%
  summarise(Total = sum(Global_Sales), .groups = "drop") %>%
  group_by(Cluster) %>% slice_max(Total, n = 3)
print(top_genres_cluster)