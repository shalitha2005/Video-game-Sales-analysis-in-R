#1-Top 10 (by Genres)
p1 <- ggplot(genre_sales %>% head(10),
             aes(x = reorder(Genre, Total_Sales), y = Total_Sales)) +
  geom_col(fill = "steelblue") + coord_flip() +
  labs(title = "Top 10 Genres by Global Sales",
       x = "Genre", y = "Total Sales (M)") + theme_minimal()
ggsave("Output/Graphs/01_genre_sales.png", p1, width = 8, height = 5)

#2-Top 15 (by Platforms)
p2 <- ggplot(platform_sales,
             aes(x = reorder(Platform, Total_Sales), y = Total_Sales)) +
  geom_col(fill = "darkgreen") + coord_flip() +
  labs(title = "Top 15 Platforms by Global Sales",
       x = "Platform", y = "Total Sales (M)") + theme_minimal()
ggsave("Output/Graphs/02_platform_sales.png", p2, width = 8, height = 6)

#3-sales Trend (by Year)
p3 <- ggplot(year_sales, aes(x = Year, y = Total_Sales)) +
  geom_line(color = "red", linewidth = 1) + geom_point() +
  labs(title = "Global Sales Trend by Year",
       x = "Year", y = "Total Sales (M)") + theme_minimal()
ggsave("Output/Graphs/03_year_trend.png", p3, width = 8, height = 5)


#4-Regional boxplot
regional_long <- vgsales %>%
  pivot_longer(cols = c(NA_Sales, EU_Sales, JP_Sales, Other_Sales),
               names_to = "Region", values_to = "Sales")
p4 <- ggplot(regional_long, aes(x = Region, y = Sales, fill = Region)) +
  geom_boxplot() + scale_y_log10() +
  labs(title = "Regional Sales Distribution (log scale)",
       x = "Region", y = "Sales (M, log)") + theme_minimal()
ggsave("Output/Graphs/04_regional_boxplot.png", p4, width = 8, height = 5)

#5-Correlation heatmap
png("Output/Graphs/05_correlation_heatmap.png", width = 800, height = 600)
corrplot(cor_matrix, method = "color", type = "upper",
         addCoef.col = "black", tl.col = "black", tl.srt = 45)
dev.off()

#6-heatmap(genre x region)
regional_genre_long <- regional_genre %>%
  pivot_longer(cols = c(NA_Total, EU_Total, JP_Total, Other),
               names_to = "Region", values_to = "Sales")
p6 <- ggplot(regional_genre_long,
             aes(x = Region, y = reorder(Genre, Sales), fill = Sales)) +
  geom_tile() + scale_fill_gradient(low = "white", high = "darkred") +
  labs(title = "Genre Preferences by Region",
       x = "Region", y = "Genre") + theme_minimal()
ggsave("Output/Graphs/06_genre_region_heatmap.png", p6, width = 8, height = 6)

#7-chart of Hit vs Non-Hit (by Genre)
p7 <- ggplot(vgsales, aes(x = reorder(Genre, Global_Sales, FUN = median), fill = Hit)) +
  geom_bar(position = "fill") + coord_flip() +
  labs(title = "Hit Proportion by Genre",
       x = "Genre", y = "Proportion") + theme_minimal()
ggsave("Output/Graphs/07_hit_by_genre.png", p7, width = 8, height = 6)

#8-scatter plot(sale with year)
p8 <- ggplot(vgsales, aes(x = Year, y = Global_Sales)) +
  geom_point(alpha = 0.3, color = "purple") + scale_y_log10() +
  labs(title = "Global Sales vs Year (log scale)",
       x = "Year", y = "Sales (M, log)") + theme_minimal()
ggsave("Output/Graphs/08_sales_year_scatter.png", p8, width = 8, height = 5)

cat("All 8 charts saved to Output/Graphs/\n")