getwd()
setwd("/Users/Yubin/Documents/Graduate School/School/Duke/Class/Fall1/Data Science for Business/Assignment/Team Project")
# -------- Installing packages --------- # 
install.packages("ggplot2")
library(ggplot2)
install.packages ("readxl")
library(readxl)
df <- read_excel("Insurance File.xlsx")
install.packages("corrplot")
library(corrplot)
install.packages("rpart")
install.packages("rpart.plot")
install.packages("caTools")
library(rpart)
library(rpart.plot)
library(caTools)
install.packages("randomForest")
library(randomForest)
# ----------- Scatter Plot ----------- # (Age Vs Charges, Colored by smoker status)
ggplot(df, aes(x = age, y = charges, color = smoker)) +
  geom_point(alpha = 0.7) + # Use alpha for transparency to help with overplotting
  labs(
    title = "Age vs. Medical Charges by Smoker Status",
    subtitle = "Smokers consistently face higher charges, a gap that widens with age",
    x = "Age",
    y = "Medical Charges ($)",
    color = "Smoker Status" # This renames the legend title
  ) +
  theme_minimal()
# ----------- Correlation Heatmap ------------ #
numeric_df <-df[,c("age","bmi","children","charges")]
corr_matrix <- cor(numeric_df)
# 2. Run the plot command directly without 'png()' or 'dev.off()'
corrplot(corr_matrix, 
         method = "color", 
         type = "upper",
         addCoef.col = "black", 
         tl.col = "black", 
         tl.srt = 45,
         main = "Correlation Matrix of Numerical Features")
# ------------ Violin Plots for Categorical Features ------ #
ggplot(df, aes(x = region, y = charges, fill = region)) +
  geom_violin() +
  geom_boxplot(width=0.1, fill="white") + # Overlay a small boxplot
  labs(
    title = "Distribution of Charges by Region",
    x = "Region",
    y = "Medical Charges ($)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
# ------------- Making Factors for Regression -------- #
set.seed(42)
sample_index <- sample(1:nrow(df), 0.8*nrow(df))
# -------------- Splitting the data sets ------------ #
train_set <- df[sample_index,]
test_set <- df[-sample_index,]
# -------------- Running Multiple Linear Regression -------- #
model <-lm(charges ~ age + sex + bmi + children + smoker + region, data = df)
summary (model)
predictions <- predict(model, newdata = test_set)
actuals <- test_set$charges
mae <- mean(abs(actuals-predictions))
print(paste("Mean Absolute Error:", round(mae,2)))
# ------------ Running Random Forest Regression --------- #
rf_model_final <- randomForest(charges ~ age + sex + bmi + children + smoker + region, 
                               data = train_set,
                               ntree = 500,
                               importance = TRUE)
print(rf_model_final)
rf_predictions <- predict(rf_model_final, newdata = test_set)
rf_actuals <- test_set$charges
rf_mae <- mean(abs(rf_actuals-rf_predictions))
print(paste("Random Forest Mean Absolute Error:", round(rf_mae,2)))
rss <- sum((rf_predictions - rf_actuals) ^ 2)
tss <- sum((rf_actuals - mean(rf_actuals)) ^ 2)
rf_test_r_squared <- 1 - rss/tss
print(paste("Random Forest Test R-squared:", round(rf_test_r_squared, 4)))
#------------------ Random Forest Plot --------------------------------#
varImpPlot(rf_model_final,
           main = "Feature Importance for Predicting Medical Charges",
           n.var = 10, # Show the top 10 most important variables
           pch = 19)   # Use solid dots for a cleaner look
# ------------------ Running the CART Model ---------------------------- #
clean_df <- df[, c("age", "sex", "bmi", "children", "smoker", "region", "charges")] #removing redundant variables
set.seed(123)
train_set2 <- train_set[, c("age", "sex", "bmi", "children", "smoker", "region", "charges")]
test_set2 <- test_set[, c("age", "sex", "bmi", "children", "smoker", "region", "charges")]
cart_model <- rpart(charges ~ ., data = train_set2, method = "anova")
print(cart_model)
predictions <- predict(cart_model, newdata = test_set2)
mae <- mean(abs(predictions - test_set2$charges))
rss <- sum((predictions - test_set2$charges)^2)
tss <- sum((test_set2$charges - mean(test_set2$charges))^2)
r_squared <- 1 - rss/tss
print("--- CART Model Performance (on Test Data) ---")
print(paste("Mean Absolute Error:", round(mae, 2)))
print(paste("R-squared:", round(r_squared, 4)))

# ----------------- Visualizing the Decision Tree --------------------- #
rpart.plot(cart_model, 
           type = 2, 
           extra = 101, 
           box.palette = "BuGn",
           branch.lty = 3,
           shadow.col = "gray",
           main = "Decision Tree for Predicting Medical Charges")

# Create a Results Data Frame
results_df <- data.frame(
  Actual_Charges=test_set$charges,
  Predicted_Charges= predictions
)
# --- 3. Create the Predicted vs. Actual Plot ---
predictions <- predict(rf_model_final, newdata = test_set)

# --- 2. Create a Results Data Frame ---
# This combines the actual values and predictions for easy plotting
results_df <- data.frame(
  Actual_Charges = test_set$charges,
  Predicted_Charges = predictions
)
# --- 3. Create the Predicted vs. Actual Plot ---
predictions <- predict(rf_model_final, newdata = test_set)

# --- 2. Create a Results Data Frame ---
# This combines the actual values and predictions for easy plotting
results_df <- data.frame(
  Actual_Charges = test_set$charges,
  Predicted_Charges = predictions
)

# --- 3. Create the Predicted vs. Actual Plot ---
ggplot(results_df, aes(x = Actual_Charges, y = Predicted_Charges)) +
  geom_point(alpha = 0.6, color = "blue") + # Creates the scatter plot
  geom_abline(color = "red", linetype = "dashed", size = 1) + # Adds the 45-degree line of perfect prediction
  labs(
    title = "Actual vs. Predicted Charges (Random Forest Model)",
    subtitle = "Points closer to the red line indicate more accurate predictions",
    x = "Actual Medical Charges ($)",
    y = "Predicted Medical Charges ($)"
  ) +
  theme_minimal()

