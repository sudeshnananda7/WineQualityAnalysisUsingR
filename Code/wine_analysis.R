#────────────────────────────────────────────────────────────────────
# Wine Quality and Type Analysis - Enhanced R Script with Better Plots
#────────────────────────────────────────────────────────────────────

# Install Required Packages (run this section once)
packages_needed <- c(
  "tidyverse",     # data manipulation and ggplot2
  "e1071",         # skewness calculations
  "nortest",       # normality tests (Anderson-Darling)
  "car",           # VIF, Levene's test
  "caret",         # confusionMatrix, data partitioning
  "pROC",          # ROC curves and AUC
  "psych",         # KMO, factor analysis
  "factoextra",    # enhanced factor analysis plots
  "gridExtra",     # arrange multiple plots
  "scales",        # better axis formatting
  "viridis",       # accessible color palettes
  "RColorBrewer"   # additional color palettes
)

# Check which packages are not installed and install them
packages_to_install <- packages_needed[!packages_needed %in% installed.packages()[,"Package"]]

if(length(packages_to_install) > 0) {
  cat("Installing missing packages:", paste(packages_to_install, collapse = ", "), "\n")
  install.packages(packages_to_install, dependencies = TRUE)
  cat("Installation complete!\n")
} else {
  cat("All required packages are already installed.\n")
}

# Load Required Packages
cat("Loading packages...\n")
library(tidyverse)
library(e1071)       # skewness
library(nortest)     # normality tests
library(car)         # VIF, Levene's test
library(caret)       # confusionMatrix, data split
library(pROC)        # ROC curves
library(psych)       # KMO, FA
library(factoextra)  # factor analysis plots
library(gridExtra)   # arrange multiple plots
library(scales)      # for better axis formatting
library(viridis)     # color palettes
library(RColorBrewer) # additional color palettes
cat("All packages loaded successfully!\n\n")

# Set global theme for consistent plotting
theme_set(theme_minimal() + 
            theme(plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
                  plot.subtitle = element_text(hjust = 0.5, size = 12),
                  legend.position = "right",
                  panel.grid.minor = element_blank()))

#────────────────────────────────────────────────────────────────────
# 1. Load Data
#────────────────────────────────────────────────────────────────────

wine <- read.csv("C:/Users/nanda/Documents/algoproject/R project/wine.csv",
                 stringsAsFactors = FALSE) %>%
  select(-X)

str(wine)
cat("Missing values per column:\n")
print(sapply(wine, function(x) sum(is.na(x))))

#────────────────────────────────────────────────────────────────────
# 2. Enhanced Summary Statistics & Skewness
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
  pivot_wider(names_from = Stat, values_from = Value) %>%
  mutate(across(where(is.numeric), ~round(., 3)))

print(summary_table)

# Create a nice summary plot
summary_long <- summary_table %>%
  select(Variable, mean, sd, skew) %>%
  pivot_longer(cols = c(mean, sd, skew), names_to = "metric", values_to = "value")

p_summary <- ggplot(summary_long, aes(x = Variable, y = value, fill = metric)) +
  geom_col(position = "dodge", alpha = 0.8) +
  facet_wrap(~metric, scales = "free_y", ncol = 1) +
  scale_fill_viridis_d(name = "Metric") +
  labs(title = "Summary Statistics Overview",
       subtitle = "Mean, Standard Deviation, and Skewness by Variable") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p_summary)

#────────────────────────────────────────────────────────────────────
# 3. Enhanced Frequency of Categorical Variables
#────────────────────────────────────────────────────────────────────

variety_counts <- table(wine$variety, useNA = "ifany")
print(variety_counts)

# Create a nice bar plot for wine varieties
p_variety <- wine %>%
  count(variety) %>%
  ggplot(aes(x = variety, y = n, fill = variety)) +
  geom_col(alpha = 0.8) +
  geom_text(aes(label = paste0(n, "\n(", round(100*n/sum(n), 1), "%)")), 
            vjust = -0.5, size = 4, fontface = "bold") +
  scale_fill_manual(values = c("red" = "#8B0000", "white" = "#F5F5DC"),
                    name = "Wine Type") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Distribution of Wine Types",
       subtitle = "Count and Percentage by Variety",
       x = "Wine Variety", y = "Count") +
  theme(legend.position = "none")

print(p_variety)

#────────────────────────────────────────────────────────────────────
# 4. Enhanced Visualizations for Numeric Variables
#────────────────────────────────────────────────────────────────────

# Create comprehensive plots for each numeric variable
create_enhanced_plots <- function(data, var_name) {
  # Histogram with density overlay
  p1 <- ggplot(data, aes(x = .data[[var_name]])) +
    geom_histogram(aes(y = after_stat(density)), bins = 30, 
                   fill = "steelblue", alpha = 0.7, color = "white") +
    geom_density(color = "darkred", size = 1.2) +
    scale_x_continuous(labels = comma_format()) +
    labs(title = paste("Distribution of", str_to_title(gsub("\\.", " ", var_name))),
         x = str_to_title(gsub("\\.", " ", var_name)), 
         y = "Density") +
    theme_minimal()
  
  # Boxplot by wine variety
  p2 <- ggplot(data, aes(x = variety, y = .data[[var_name]], fill = variety)) +
    geom_boxplot(alpha = 0.8, outlier.alpha = 0.6) +
    scale_fill_manual(values = c("red" = "#8B0000", "white" = "#F5F5DC"),
                      name = "Wine Type") +
    scale_y_continuous(labels = comma_format()) +
    labs(title = paste(str_to_title(gsub("\\.", " ", var_name)), "by Wine Type"),
         x = "Wine Variety", 
         y = str_to_title(gsub("\\.", " ", var_name)))
  
  # Violin plot for distribution comparison
  p3 <- ggplot(data, aes(x = variety, y = .data[[var_name]], fill = variety)) +
    geom_violin(alpha = 0.8, trim = FALSE) +
    geom_boxplot(width = 0.1, fill = "white", alpha = 0.8) +
    scale_fill_manual(values = c("red" = "#8B0000", "white" = "#F5F5DC"),
                      name = "Wine Type") +
    scale_y_continuous(labels = comma_format()) +
    labs(title = paste("Distribution Shape:", str_to_title(gsub("\\.", " ", var_name))),
         x = "Wine Variety", 
         y = str_to_title(gsub("\\.", " ", var_name)))
  
  # Quality correlation scatter plot
  p4 <- ggplot(data, aes(x = .data[[var_name]], y = quality, color = variety)) +
    geom_point(alpha = 0.6, size = 1.5) +
    geom_smooth(method = "lm", se = TRUE, alpha = 0.3) +
    scale_color_manual(values = c("red" = "#8B0000", "white" = "#DAA520"),
                       name = "Wine Type") +
    scale_x_continuous(labels = comma_format()) +
    labs(title = paste(str_to_title(gsub("\\.", " ", var_name)), "vs Quality"),
         x = str_to_title(gsub("\\.", " ", var_name)), 
         y = "Quality Rating")
  
  return(list(p1, p2, p3, p4))
}

# Generate plots for each numeric variable
for (col in names(num_cols)) {
  if (col != "quality") {
    plots <- create_enhanced_plots(wine, col)
    
    # Print individual plots
    print(plots[[1]])  # Histogram
    print(plots[[2]])  # Boxplot
    print(plots[[3]])  # Violin plot
    print(plots[[4]])  # Scatter with quality
    
    # Create a combined plot
    combined <- grid.arrange(plots[[1]], plots[[2]], plots[[3]], plots[[4]], 
                             ncol = 2, nrow = 2)
    print(combined)
  }
}

# Quality distribution plot
p_quality <- wine %>%
  ggplot(aes(x = factor(quality), fill = variety)) +
  geom_bar(position = "dodge", alpha = 0.8) +
  scale_fill_manual(values = c("red" = "#8B0000", "white" = "#F5F5DC"),
                    name = "Wine Type") +
  labs(title = "Quality Distribution by Wine Type",
       subtitle = "Count of wines by quality rating and variety",
       x = "Quality Rating", y = "Count") +
  theme(legend.position = "top")

print(p_quality)

#────────────────────────────────────────────────────────────────────
# 5. Enhanced t-Test Analysis
#────────────────────────────────────────────────────────────────────

# t-Test: Alcohol Content Between Red and White
t_test_result <- t.test(alcohol ~ variety, data = wine)
print(t_test_result)

# Create enhanced visualization for t-test
p_ttest <- wine %>%
  ggplot(aes(x = variety, y = alcohol, fill = variety)) +
  geom_violin(alpha = 0.7, trim = FALSE) +
  geom_boxplot(width = 0.2, fill = "white", alpha = 0.8) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3, 
               fill = "yellow", color = "black") +
  scale_fill_manual(values = c("red" = "#8B0000", "white" = "#F5F5DC"),
                    name = "Wine Type") +
  labs(title = "Alcohol Content Comparison",
       subtitle = paste("t-test p-value:", format.pval(t_test_result$p.value, digits = 3)),
       x = "Wine Variety", y = "Alcohol Content (%)") +
  annotate("text", x = 1.5, y = max(wine$alcohol) * 0.95,
           label = paste("Mean difference:", round(diff(t_test_result$estimate), 2), "%"),
           size = 4, fontface = "bold")

print(p_ttest)

# Normality and variance checks
ad_red <- ad.test(wine$alcohol[wine$variety == "red"])
ad_white <- ad.test(wine$alcohol[wine$variety == "white"])
levene_result <- leveneTest(alcohol ~ variety, data = wine)

cat("\nNormality Tests:\n")
cat("Red wine alcohol - Anderson-Darling p-value:", format.pval(ad_red$p.value), "\n")
cat("White wine alcohol - Anderson-Darling p-value:", format.pval(ad_white$p.value), "\n")
cat("Levene's test for equal variances p-value:", format.pval(levene_result$`Pr(>F)`[1]), "\n")

#────────────────────────────────────────────────────────────────────
# 6. Enhanced Linear Regression for Red Wines
#────────────────────────────────────────────────────────────────────

red_wine <- wine %>%
  filter(variety == "red") %>%
  select(-variety)

lm_model <- lm(quality ~ ., data = red_wine)
summary(lm_model)

# Enhanced diagnostic plots
par(mfrow = c(2, 2), bg = "white")
plot(lm_model, col = "#8B0000", pch = 16, cex = 0.8)
par(mfrow = c(1, 1))

# Create coefficient plot
coef_data <- data.frame(
  variable = names(coef(lm_model))[-1],
  coefficient = coef(lm_model)[-1],
  std_error = summary(lm_model)$coefficients[-1, 2]
) %>%
  mutate(
    lower = coefficient - 1.96 * std_error,
    upper = coefficient + 1.96 * std_error,
    significant = abs(coefficient) > 1.96 * std_error
  )

p_coef <- ggplot(coef_data, aes(x = reorder(variable, coefficient), y = coefficient)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(ymin = lower, ymax = upper, color = significant), 
                width = 0.2, size = 1) +
  geom_point(aes(color = significant), size = 3) +
  scale_color_manual(values = c("FALSE" = "gray60", "TRUE" = "#8B0000"),
                     name = "Significant\n(p < 0.05)") +
  coord_flip() +
  labs(title = "Linear Regression Coefficients (Red Wines)",
       subtitle = "Predicting Wine Quality with 95% Confidence Intervals",
       x = "Variables", y = "Coefficient Value") +
  theme(axis.text.y = element_text(size = 10))

print(p_coef)

#────────────────────────────────────────────────────────────────────
# 7. Enhanced Classification: Good vs Bad Wines
#────────────────────────────────────────────────────────────────────

wine_clf <- wine %>%
  mutate(label = case_when(
    quality >= 8 ~ "good",
    quality <= 4 ~ "bad",
    TRUE ~ NA_character_)) %>%
  filter(!is.na(label)) %>%
  mutate(target = factor(ifelse(label == "good", 1, 0), levels = c(0, 1)))

# Visualize class distribution
p_class_dist <- wine_clf %>%
  ggplot(aes(x = label, fill = variety)) +
  geom_bar(position = "dodge", alpha = 0.8) +
  scale_fill_manual(values = c("red" = "#8B0000", "white" = "#F5F5DC"),
                    name = "Wine Type") +
  labs(title = "Distribution of Good vs Bad Wines",
       subtitle = "Quality ≥8 = Good, Quality ≤4 = Bad",
       x = "Wine Quality Category", y = "Count") +
  theme(legend.position = "top")

print(p_class_dist)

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

cm <- confusionMatrix(pred_label, test_clf$target, positive = "1")
print(cm)

# Enhanced ROC Curve
roc_clf <- roc(test_clf$target, pred_prob)
roc_df <- data.frame(
  specificity = roc_clf$specificities,
  sensitivity = roc_clf$sensitivities
)

p_roc_clf <- ggplot(roc_df, aes(x = 1 - specificity, y = sensitivity)) +
  geom_line(color = "#8B0000", size = 1.5) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "gray50") +
  labs(title = "ROC Curve - Wine Quality Classification",
       subtitle = paste("AUC =", round(auc(roc_clf), 3)),
       x = "1 - Specificity (False Positive Rate)",
       y = "Sensitivity (True Positive Rate)") +
  theme(aspect.ratio = 1)

print(p_roc_clf)

#────────────────────────────────────────────────────────────────────
# 8. Enhanced Classification: Predict Wine Color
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

cm_color <- confusionMatrix(pred_color, test_color$color, positive = "1")
print(cm_color)

# Enhanced ROC Curve for color prediction
roc_color <- roc(test_color$color, pred_color_prob)
roc_color_df <- data.frame(
  specificity = roc_color$specificities,
  sensitivity = roc_color$sensitivities
)

p_roc_color <- ggplot(roc_color_df, aes(x = 1 - specificity, y = sensitivity)) +
  geom_line(color = "#DAA520", size = 1.5) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "gray50") +
  labs(title = "ROC Curve - Wine Color Classification",
       subtitle = paste("AUC =", round(auc(roc_color), 3)),
       x = "1 - Specificity (False Positive Rate)",
       y = "Sensitivity (True Positive Rate)") +
  theme(aspect.ratio = 1)

print(p_roc_color)

# Compare both ROC curves
roc_comparison_df <- rbind(
  roc_df %>% mutate(model = "Quality Classification"),
  roc_color_df %>% mutate(model = "Color Classification")
)

p_roc_comparison <- ggplot(roc_comparison_df, aes(x = 1 - specificity, y = sensitivity, color = model)) +
  geom_line(size = 1.5) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "gray50") +
  scale_color_manual(values = c("Quality Classification" = "#8B0000", 
                                "Color Classification" = "#DAA520"),
                     name = "Classification Task") +
  labs(title = "ROC Curves Comparison",
       subtitle = paste("Quality AUC =", round(auc(roc_clf), 3), 
                        "| Color AUC =", round(auc(roc_color), 3)),
       x = "1 - Specificity (False Positive Rate)",
       y = "Sensitivity (True Positive Rate)") +
  theme(aspect.ratio = 1, legend.position = "bottom")

print(p_roc_comparison)

#────────────────────────────────────────────────────────────────────
# 9. Enhanced Factor Analysis
#────────────────────────────────────────────────────────────────────

fa_data <- wine %>% select(where(is.numeric)) %>% select(-quality)

# Suitability Tests
kmo_result <- KMO(fa_data)
bartlett_result <- cortest.bartlett(fa_data)

print(kmo_result)
print(bartlett_result)

# Enhanced parallel analysis plot with custom ggplot
fa_parallel_result <- fa.parallel(fa_data, fa = "fa", n.iter = 100, 
                                  main = "Parallel Analysis Scree Plots",
                                  show.legend = TRUE)

# Factor analysis with optimal number of factors
n_factors <- 5  # Adjust based on parallel analysis results
fa_model <- fa(fa_data, nfactors = n_factors, rotate = "varimax", fm = "ml")
print(fa_model)

# Enhanced factor loadings visualization with better formatting
loadings_df <- as.data.frame(unclass(fa_model$loadings)) %>%
  rownames_to_column("variable") %>%
  pivot_longer(cols = -variable, names_to = "factor", values_to = "loading") %>%
  mutate(
    abs_loading = abs(loading),
    significant = abs_loading >= 0.4,
    variable_clean = str_replace_all(variable, "\\.", " ") %>% str_to_title()
  )

p_loadings <- ggplot(loadings_df, aes(x = factor, y = reorder(variable_clean, abs_loading), 
                                      fill = loading)) +
  geom_tile(color = "white", size = 0.5) +
  geom_text(aes(label = ifelse(significant, round(loading, 2), "")), 
            color = "white", fontweight = "bold", size = 2.5) +
  scale_fill_gradient2(low = "#8B0000", mid = "white", high = "#4682B4",
                       midpoint = 0, name = "Loading", 
                       breaks = c(-0.8, -0.4, 0, 0.4, 0.8),
                       labels = c("-0.8", "-0.4", "0", "0.4", "0.8")) +
  labs(title = "Factor Loadings Heatmap",
       subtitle = "Values ≥ 0.4 shown (significant loadings)",
       x = "Factors", y = "Variables") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    axis.text.x = element_text(angle = 0, size = 10),
    axis.text.y = element_text(size = 9),
    legend.position = "right",
    panel.grid = element_blank(),
    plot.margin = margin(10, 10, 10, 10)
  )

print(p_loadings)

# Factor scores by wine type with better layout
factor_scores <- as.data.frame(fa_model$scores) %>%
  mutate(variety = wine$variety)

factor_scores_long <- factor_scores %>%
  pivot_longer(cols = -variety, names_to = "factor", values_to = "score")

p_factor_scores <- ggplot(factor_scores_long, aes(x = variety, y = score, fill = variety)) +
  geom_boxplot(alpha = 0.8, outlier.alpha = 0.6) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 2, 
               fill = "yellow", color = "black") +
  facet_wrap(~factor, scales = "free_y", ncol = 2, 
             labeller = labeller(factor = function(x) paste("Factor", x))) +
  scale_fill_manual(values = c("red" = "#8B0000", "white" = "#F5F5DC"),
                    name = "Wine Type") +
  labs(title = "Factor Scores Distribution by Wine Type",
       subtitle = "Yellow diamonds show mean values",
       x = "Wine Variety", y = "Factor Score") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    axis.text.x = element_text(angle = 0, size = 10),
    axis.text.y = element_text(size = 9),
    legend.position = "top",
    strip.text = element_text(size = 10, face = "bold"),
    panel.grid.minor = element_blank(),
    plot.margin = margin(10, 10, 10, 10)
  )

print(p_factor_scores)

# Create a custom factor structure diagram using ggplot instead of fa.diagram
# Extract loadings matrix for visualization
loadings_matrix <- fa_model$loadings[,1:n_factors]
loadings_clean <- loadings_df %>%
  filter(significant) %>%
  select(variable_clean, factor, loading)

# Create a network-style factor structure plot
p_structure <- ggplot(loadings_clean, aes(x = factor, y = variable_clean)) +
  geom_point(aes(size = abs(loading), color = loading), alpha = 0.8) +
  geom_text(aes(label = round(loading, 2)), vjust = -1.2, size = 3) +
  scale_size_continuous(range = c(2, 8), name = "Abs(Loading)") +
  scale_color_gradient2(low = "#8B0000", mid = "gray70", high = "#4682B4",
                        midpoint = 0, name = "Loading") +
  labs(title = "Factor Structure Plot",
       subtitle = "Significant loadings (≥ 0.4) with values displayed",
       x = "Factors", y = "Variables") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 9),
    legend.position = "right",
    panel.grid.minor = element_blank(),
    plot.margin = margin(10, 10, 10, 10)
  )

print(p_structure)

# Create factor interpretation table
factor_interpretation <- loadings_clean %>%
  group_by(factor) %>%
  summarise(
    variables = paste(variable_clean, "(", round(loading, 2), ")", collapse = ", "),
    n_variables = n(),
    .groups = "drop"
  ) %>%
  mutate(
    interpretation = case_when(
      str_detect(variables, "Acidity") ~ "Acidity Profile",
      str_detect(variables, "Sulfur") ~ "Preservation",
      str_detect(variables, "Alcohol") ~ "Strength",
      str_detect(variables, "Sugar") ~ "Sweetness",
      TRUE ~ "Mixed Profile"
    )
  )

print("Factor Interpretation:")
print(factor_interpretation)

# Summary statistics
cat("\n=== ANALYSIS SUMMARY ===\n")
cat("Dataset:", nrow(wine), "wines with", ncol(wine)-1, "features\n")
cat("Wine types: Red =", sum(wine$variety == "red"), 
    "| White =", sum(wine$variety == "white"), "\n")
cat("Quality range:", min(wine$quality), "-", max(wine$quality), "\n")
cat("Classification models AUC: Quality =", round(auc(roc_clf), 3), 
    "| Color =", round(auc(roc_color), 3), "\n")
cat("Factor Analysis: KMO =", round(kmo_result$MSA, 3), 
    "| Bartlett p-value <", format.pval(bartlett_result$p.value), "\n")

cat("\nAnalysis complete! All enhanced visualizations generated.\n")