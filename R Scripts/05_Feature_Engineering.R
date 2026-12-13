#data ready for regression analysis

#group publishers(top 20)
top_publishers <- names(sort(table(vgsales$Publisher), decreasing = TRUE))[1:20]
vgsales$Publisher_Grouped <- ifelse(vgsales$Publisher %in% top_publishers,
                                     vgsales$Publisher, "Other")

#year convert for decade
vgsales$Decade <- floor(vgsales$Year / 10) * 10

#naem count clasification (franchise indicator method)
vgsales$Franchise <- ifelse(duplicated(vgsales$Name) |
                              duplicated(vgsales$Name, fromLast = TRUE), 1, 0)

#platform genre
vgsales$Platform_Gen <- case_when(
  vgsales$Platform %in% c("NES", "2600", "GEN") ~ "Retro",
  vgsales$Platform %in% c("SNES", "PS", "N64", "GB") ~ "Classic",
  vgsales$Platform %in% c("PS2", "XB", "GC", "GBA") ~ "Modern",
  TRUE ~ "Current"
)

#data ready for clustering

vgsales$NA_Ratio <- vgsales$NA_Sales / vgsales$Global_Sales
vgsales$EU_Ratio <- vgsales$EU_Sales / vgsales$Global_Sales
vgsales$JP_Ratio <- vgsales$JP_Sales / vgsales$Global_Sales

#scaling
#knn
cluster_features <- vgsales %>% select(NA_Sales, EU_Sales, JP_Sales, Other_Sales)
cluster_scaled   <- scale(cluster_features)

#hit or non-hit clasification
vgsales$Hit <- ifelse(vgsales$Global_Sales > 1, "Hit", "Non-Hit")

# Verify
cat("Hit count:", sum(vgsales$Hit == "Hit"), "\n")
cat("Non-Hit count:", sum(vgsales$Hit == "Non-Hit"), "\n")
cat("Hit rate:", round(mean(vgsales$Hit == "Hit") * 100, 2), "%\n")