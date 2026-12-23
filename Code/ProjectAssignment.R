#────────────────────────────────────────────────────────────────────
# Wine Quality and Type Analysis - Final R Script
#────────────────────────────────────────────────────────────────────
# Install Required Packages
install.packages("tidyverse")
install.packages("e1071")
install.packages("nortest")
install.packages("car")
install.packages("caret")
install.packages("pROC")
install.packages("psych")
install.packages("factoextra")

# Load Required Packages
library(tidyverse)
library(e1071)       # skewness
library(nortest)     # normality tests
library(car)         # VIF, Levene’s test
library(caret)       # confusionMatrix, data split
library(pROC)        # ROC curves
library(psych)       # KMO, FA
library(factoextra)  # factor analysis plots

#────────────────────────────────────────────────────────────────────
# 1. Load Data
#────────────────────────────────────────────────────────────────────

wine <- read.csv("C:/Users/sudes/Desktop/DataScience/wine.csv",
                 stringsAsFactors = FALSE) %>%
  select(-X)

str(wine)
sapply(wine, function(x) sum(is.na(x)))

#────────────────────────────────────────────────────────────────────
# 2. Summary Statistics & Skewness
#────────────────────────────────────────────────────────────────────

num_cols <- wine %>% select(where(is.numeric))

summary_stats <- num_cols %>%
  summarise(across(everything(),
                   list(mean   = ~mean(.),
                        sd     = ~sd(.),
                        min    = ~min(.),
                        q1     = ~quantile(., 0.25),
                        median = ~median(.),
                        q3     = ~quantile(., 0.75),
                        max    = ~max(.),
                        skew   = ~skewness(.)),
                   .names = "{.col}_{.fn}"))

summary_table <- summary_stats %>%
  pivot_longer(everything(),
               names_to = c("Variable", "Stat"),
               names_sep = "_",
               values_to = "Value") %>%
  pivot_wider(names_from = Stat, values_from = Value)

print(summary_table)

#────────────────────────────────────────────────────────────────────
# 3. Frequency of Categorical Variables
#────────────────────────────────────────────────────────────────────

table(wine$variety, useNA = "ifany")

#────────────────────────────────────────────────────────────────────
# 4. Visualizations for Numeric Variables
#────────────────────────────────────────────────────────────────────

for (col in names(num_cols)) {
  print(
    ggplot(wine, aes(x = .data[[col]])) +
      geom_histogram(bins = 30, fill = "steelblue", alpha = 0.7) +
      geom_density(aes(y = after_stat(count)), color = "darkred") +
      labs(title = paste("Histogram of", col), x = col, y = "Frequency") +
      theme_minimal()
  )
  
  print(
    ggplot(wine, aes(y = .data[[col]])) +
      geom_boxplot(fill = "orange", alpha = 0.6) +
      labs(title = paste("Boxplot of", col), y = col) +
      theme_minimal()
  )
}

#────────────────────────────────────────────────────────────────────
# 5. t-Test: Alcohol Content Between Red and White
#────────────────────────────────────────────────────────────────────

t.test(alcohol ~ variety, data = wine)

# Normality and variance checks
ad.test(wine$alcohol[wine$variety == "red"])
ad.test(wine$alcohol[wine$variety == "white"])
leveneTest(alcohol ~ variety, data = wine)

#────────────────────────────────────────────────────────────────────
# 6. Linear Regression for Red Wines
#────────────────────────────────────────────────────────────────────

# Filter red wines and remove the 'variety' column before modeling
red_wine <- wine %>%
  filter(variety == "red") %>%
  select(-variety)

# Fit the linear regression model
lm_model <- lm(quality ~ ., data = red_wine)
summary(lm_model)
par(mfrow = c(2, 2))
plot(lm_model)
par(mfrow = c(1, 1))


#────────────────────────────────────────────────────────────────────
# 7. Classification: Good vs Bad Wines (Quality 8+ or ≤4)
#────────────────────────────────────────────────────────────────────

wine_clf <- wine %>%
  mutate(label = case_when(
    quality >= 8 ~ "good",
    quality <= 4 ~ "bad",
    TRUE ~ NA_character_)) %>%
  filter(!is.na(label)) %>%
  mutate(target = factor(ifelse(label == "good", 1, 0), levels = c(0, 1)))

table(wine_clf$target)

# Train/Test Split
set.seed(42)
idx <- createDataPartition(wine_clf$target, p = 0.7, list = FALSE)
train_clf <- wine_clf[idx, ]
test_clf <- wine_clf[-idx, ]

if (length(unique(train_clf$target)) < 2) stop("Target has <2 levels in training data")

clf_model <- glm(target ~ fixed.acidity + volatile.acidity + citric.acid +
                   residual.sugar + chlorides + free.sulfur.dioxide +
                   total.sulfur.dioxide + density + pH + sulphates + alcohol,
                 data = train_clf, family = binomial)

summary(clf_model)

pred_prob <- predict(clf_model, newdata = test_clf, type = "response")
pred_label <- factor(ifelse(pred_prob > 0.5, 1, 0), levels = c(0, 1))

confusionMatrix(pred_label, test_clf$target, positive = "1")

roc_clf <- roc(test_clf$target, pred_prob)
plot(roc_clf, main = paste("ROC Curve (AUC =", round(auc(roc_clf), 3), ")"))

#────────────────────────────────────────────────────────────────────
# 8. Classification: Predict Wine Color
#────────────────────────────────────────────────────────────────────

wine_color <- wine %>%
  mutate(color = factor(ifelse(variety == "white", 1, 0), levels = c(0, 1)))

set.seed(123)
idx_color <- createDataPartition(wine_color$color, p = 0.7, list = FALSE)
train_color <- wine_color[idx_color, ]
test_color <- wine_color[-idx_color, ]

if (length(unique(train_color$color)) < 2) stop("Color has <2 levels in training data")

color_model <- glm(color ~ fixed.acidity + volatile.acidity + citric.acid +
                     residual.sugar + chlorides + free.sulfur.dioxide +
                     total.sulfur.dioxide + density + pH + sulphates + alcohol,
                   data = train_color, family = binomial)

summary(color_model)

pred_color_prob <- predict(color_model, newdata = test_color, type = "response")
pred_color <- factor(ifelse(pred_color_prob > 0.5, 1, 0), levels = c(0, 1))

confusionMatrix(pred_color, test_color$color, positive = "1")

roc_color <- roc(test_color$color, pred_color_prob)
plot(roc_color, main = paste("ROC Curve (AUC =", round(auc(roc_color), 3), ")"))

#────────────────────────────────────────────────────────────────────
# 9. Factor Analysis on Numeric Variables
#────────────────────────────────────────────────────────────────────

fa_data <- wine %>% select(where(is.numeric)) %>% select(-quality)

# Suitability Tests
print(KMO(fa_data))
print(cortest.bartlett(fa_data))

# Parallel analysis to choose number of factors
fa.parallel(fa_data, fa = "fa", n.iter = 100)



# Factor analysis with 5 factors (or use result from scree plot)
fa_model <- fa(fa_data, nfactors = 5, rotate = "varimax", fm = "ml")
print(fa_model)


loadings <- fa_model$loadings
print(loadings, cutoff = 0.4)
fa.diagram(fa_model)

