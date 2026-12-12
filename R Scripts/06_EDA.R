summary(vgsales[, c("NA_Sales", "EU_Sales", "JP_Sales", "Other_Sales", "Global_Sales")])

#Correlation matrix
cor_matrix <- cor(vgsales[, c("NA_Sales", "EU_Sales", "JP_Sales",
                               "Other_Sales", "Global_Sales")], use = "complete.obs")
print(round(cor_matrix, 3))

#Sales(genre)
genre_sales <- vgsales %>% group_by(Genre) %>%
  summarise(Total_Sales = sum(Global_Sales), Avg_Sales = mean(Global_Sales),
            Count = n()) %>% arrange(desc(Total_Sales))
print(genre_sales)

#top 15 platform (sales)
platform_sales <- vgsales %>% group_by(Platform) %>%
  summarise(Total_Sales = sum(Global_Sales), Count = n()) %>%
  arrange(desc(Total_Sales)) %>% head(15)
print(platform_sales)

#Sales(Year)
year_sales <- vgsales %>% group_by(Year) %>%
  summarise(Total_Sales = sum(Global_Sales))
print(year_sales)

#Regional totals
regional_totals <- colSums(vgsales[, c("NA_Sales", "EU_Sales", "JP_Sales", "Other_Sales")])
print(regional_totals)
print(round(regional_totals / sum(regional_totals) * 100, 2))

#hit or non-hit(genre)
hit_genre <- vgsales %>% group_by(Genre, Hit) %>%
  summarise(Count = n(), .groups = "drop") %>%
  group_by(Genre) %>% mutate(Percent = Count / sum(Count) * 100)
print(hit_genre)

#regional genre
regional_genre <- vgsales %>% group_by(Genre) %>%
  summarise(NA_Total = sum(NA_Sales), EU_Total = sum(EU_Sales),
            JP_Total = sum(JP_Sales), Other = sum(Other_Sales))
print(regional_genre)