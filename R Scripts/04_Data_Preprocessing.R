#clean rank lekage
vgsales <- vgsales %>% select(-Rank)

#Year N/A value = median imputation method
median_year <- median(vgsales$Year, na.rm = TRUE)
vgsales$Year[is.na(vgsales$Year)] <- median_year

#publisher N/A data = "Unknown"
vgsales$Publisher[is.na(vgsales$Publisher)] <- "Unknown"

#clean full duplicate data
vgsales <- vgsales %>% distinct()

#data Type stable
vgsales$Year         <- as.numeric(vgsales$Year)
vgsales$Global_Sales <- as.numeric(vgsales$Global_Sales)

#Negative or zero sales check
cat("Zero/negative sales:", sum(vgsales$Global_Sales <= 0, na.rm = TRUE), "\n")

#log transform for outliers balance
vgsales$Log_Global_Sales <- log1p(vgsales$Global_Sales)

#skewness comparison
cat("Original skewness:", round(moments::skewness(vgsales$Global_Sales), 3), "\n")
cat("Log skewness:", round(moments::skewness(vgsales$Log_Global_Sales), 3), "\n")

#check missing value(after cleaning)
cat("Remaining NA:", sum(is.na(vgsales)), "\n")