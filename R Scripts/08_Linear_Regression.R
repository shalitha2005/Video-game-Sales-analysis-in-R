set.seed(123)
split <- sample.split(vgsales$Global_Sales, SplitRatio = 0.8)
train <- subset(vgsales, split == TRUE)
test  <- subset(vgsales, split == FALSE)

cat("Train:", nrow(train), "| Test:", nrow(test), "\n")

#Model Building
model <- lm(Log_Global_Sales ~ Platform + Genre + Year +
              Publisher_Grouped + Franchise,
            data = train)
summary(model)

#assumptions Check
par(mfrow = c(2, 2))
plot(model)   # Residuals vs Fitted, Q-Q, Scale-Location, Residuals vs Leverage
par(mfrow = c(1, 1))

#multicollinearity (VIF)
if (!require(car)) install.packages("car")
library(car)
vif_values <- vif(model)
print(vif_values)
cat("Max VIF:", max(vif_values), "(<5 = no multicollinearity)\n")

predictions <- predict(model, newdata = test)
actual      <- test$Log_Global_Sales

r_squared <- 1 - sum((actual - predictions)^2) / sum((actual - mean(actual))^2)
rmse      <- sqrt(mean((actual - predictions)^2))
mae       <- mean(abs(actual - predictions))

cat("Test R²:", round(r_squared, 4), "\n")
cat("Test RMSE:", round(rmse, 4), "\n")
cat("Test MAE:", round(mae, 4), "\n")

#Cross-Validation
cv_model <- train(Log_Global_Sales ~ Platform + Genre + Year +
                    Publisher_Grouped + Franchise + Platform_Gen,
                  data = train, method = "lm",
                  trControl = trainControl(method = "cv", number = 10))
print(cv_model)
cat("CV R²:", round(cv_model$results$Rsquared, 4), "\n")

#business Interpretation
coef_df <- data.frame(
  Variable    = names(coef(model)),
  Coefficient = coef(model)
) %>% arrange(desc(abs(Coefficient))) %>% head(15)
print(coef_df)

#get top positive drivers
cat("\n=== Top Positive Drivers (high-sales indicators) ===\n")
print(coef_df %>% filter(Coefficient > 0) %>% head(5))

#hit potential indicate
cat("\n=== Hit Potential (from regression coefficients) ===\n")
cat("Genres/platforms with highest positive coefficients are associated with higher sales.\n")
cat("Publishers can use these as 'hit potential' indicators without a separate classification model.\n")