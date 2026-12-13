str(vgsales)
summary(vgsales)
sapply(vgsales, class)

# identifying missing value
missing_summary <- data.frame(
  Variable        = names(vgsales),
  Missing_Count   = colSums(is.na(vgsales)),
  Missing_Percent = round(colSums(is.na(vgsales)) / nrow(vgsales) * 100, 2)
)
print(missing_summary)

# get duplicate value in our dataset
cat("Full duplicate rows:", sum(duplicated(vgsales)), "\n")
cat("Rank duplicates:", sum(duplicated(vgsales$Rank)), "\n")
cat("Name duplicates (same game, diff platforms):", sum(duplicated(vgsales$Name)), "\n")

# Unique values
cat("Platforms:", length(unique(vgsales$Platform)), "\n")
cat("Genres:", length(unique(vgsales$Genre)), "\n")
cat("Publishers:", length(unique(vgsales$Publisher)), "\n")

# Outliers (boxplot view)
boxplot(vgsales$Global_Sales,
        main = "Global Sales Distribution (Outliers Visible)",
        ylab = "Global Sales (M)",
        col = "lightblue",
        horizontal = TRUE,
        notch = TRUE)

Q1 <- quantile(vgsales$Global_Sales, 0.25, na.rm = TRUE)
Q3 <- quantile(vgsales$Global_Sales, 0.75, na.rm = TRUE)
IQR_val <- Q3 - Q1
outliers <- vgsales[vgsales$Global_Sales > Q3 + 1.5 * IQR_val, ]
cat("Outlier count (IQR method):", nrow(outliers), "\n")
cat("Max sales:", max(vgsales$Global_Sales, na.rm = TRUE), "\n")

#year range
cat("Year range:", range(vgsales$Year, na.rm = TRUE), "\n")

# leakage check (Rank vs Global_Sales)
cor(vgsales$Rank, vgsales$Global_Sales, use = "complete.obs")
