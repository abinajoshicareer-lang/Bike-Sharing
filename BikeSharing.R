# Load packages
library(ggplot2)
library(dplyr)
library(tidyr)
library(corrplot)

# Read the dataset
bike <- read.csv("day.csv")

# Quick structure check
str(bike)

#checking for missing value
any(is.na(bike))

colSums(is.na(bike))

#convert categorical variables to factors

bike <- bike %>%
  mutate(
    season     = factor(season, 
                        levels = c(1, 2, 3, 4),
                        labels = c("Spring", "Summer", "Fall", "Winter")),
    mnth     = factor(mnth, 
                        levels = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12),
                        labels = c("January", "February", "March", "April", "May", "June", "July", "August", "September", "October", "November", "December")),
    holiday    = factor(holiday, levels = c(0, 1),
                        labels = c("No", "Yes")),
    workingday = factor(workingday, levels = c(0, 1),
                        labels = c("No", "Yes")),
    weekday    = factor(weekday, levels = 0:6,
                        labels = c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat")),
    weathersit = factor(weathersit,
                        levels = c(1, 2, 3, 4),
                        labels = c("Clear", "Mist/Cloudy", "Light Snow/Rain", "Heavy Rain/Snow"))
  )

#checking data type of variables

str(bike)

names(bike)[sapply(bike, is.numeric)]
names(bike)[sapply(bike, is.factor)]

#defining numeric and categorical 

num_vars <- c("temp", "atemp", "hum", "windspeed", "casual", "registered", "cnt")

cat_vars <- c("season", "mnth", "holiday", "workingday", "weekday", "weathersit")


#scatterplots and correlation matrix

num_vars <- c("temp","atemp","hum","windspeed","casual","registered","cnt")

for(i in 1:(length(num_vars)-1)){
  for(j in (i+1):length(num_vars)){
    xvar <- num_vars[i]
    yvar <- num_vars[j]
    print(
      ggplot(bike, aes_string(x = xvar, y = yvar)) +
        geom_point(alpha = 0.3, color = "steelblue") +
        geom_smooth(method = "lm", se = FALSE, color = "red") +
        ggtitle(paste(xvar, "vs", yvar))
    )
  }
}

#corelation matrix

numeric_data <- bike[, c("temp","atemp","hum","windspeed","casual","registered","cnt")]

cor_matrix <- cor(numeric_data)
corrplot(cor_matrix, method = "color", type = "upper", tl.col = "black")

#contingency table and heatmaps

# Get all combinations of 2 categorical variables
pairs_cat <- combn(cat_vars, 2, simplify = FALSE)

for (pair in pairs_cat) {
  var1 <- pair[1]
  var2 <- pair[2]
  
  cat("\n============================\n")
  cat("Contingency table:", var1, "x", var2, "\n")
  cat("============================\n\n")
  
  # Raw counts
  tab <- table(bike[[var1]], bike[[var2]])
  print(tab)
  
  cat("\nRow-wise proportions:\n")
  print(round(prop.table(tab, margin = 1), 3))
}

#heatmaps

plot_heatmap <- function(data, var1, var2) {
  data %>%
    count(.data[[var1]], .data[[var2]]) %>%
    ggplot(aes(x = .data[[var2]], y = .data[[var1]], fill = n)) +
    geom_tile() +
    geom_text(aes(label = n)) +
    scale_fill_gradient(name = "Count") +
    labs(
      title = paste(var1, "vs", var2),
      x = var2,
      y = var1
    ) +
    theme_minimal()
}

for (pair in pairs_cat) {
  var1 <- pair[1]
  var2 <- pair[2]
  
  print(plot_heatmap(bike, var1, var2))
}

#histogram and density plots

plot_hist_density <- function(data, var) {
  ggplot(data, aes_string(x = var)) +
    geom_histogram(aes(y = ..density..), bins = 20, 
                   fill = "lightblue", color = "black", alpha = 0.7) +
    geom_density(color = "red", linewidth = 1) +
    geom_vline(aes(xintercept = mean(.data[[var]])), 
               color = "blue", linetype = "dashed", linewidth = 1) +
    geom_vline(aes(xintercept = median(.data[[var]])), 
               color = "darkgreen", linetype = "dotted", linewidth = 1) +
    labs(
      title = paste("Histogram & Density of", var),
      x = var,
      y = "Density"
    ) +
    theme_minimal()
}

for (v in num_vars) {
  print(plot_hist_density(bike, v))
}

#barplots for single variable

plot_bar <- function(data, var) {
  ggplot(data, aes_string(x = var)) +
    geom_bar(fill = "steelblue", color = "black", alpha = 0.8) +
    geom_text(stat = "count",
              aes(label = ..count..), 
              vjust = -0.5, size = 4) +
    labs(
      title = paste("Barplot of", var),
      x = var,
      y = "Count"
    ) +
    theme_minimal()
}

for (v in cat_vars) {
  print(plot_bar(bike, v))
}

#barplots for double variable

plot_grouped_bar <- function(data, var1, var2) {
  ggplot(data, aes_string(x = var1, fill = var2)) +
    geom_bar(position = "dodge") +
    labs(
      title = paste("Grouped Barplot of", var1, "by", var2),
      x = var1,
      y = "Count",
      fill = var2
    ) +
    theme_minimal()
}

pairs_cat <- combn(cat_vars, 2, simplify = FALSE)

for (pair in pairs_cat) {
  var1 <- pair[1]
  var2 <- pair[2]
  
  print(plot_grouped_bar(bike, var1, var2))
}

#summary statistics

summary_clean <- bike %>%
  summarise(
    across(
      all_of(num_vars),
      list(
        Mean = mean,
        Median = median,
        SD = sd,
        Min = min,
        Max = max
      )
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = c("Variable", ".value"),
    names_sep = "_"
  )

summary_clean

#boxplots 

plot_box <- function(data, cat_var, num_var) {
  ggplot(data, aes_string(x = cat_var, y = num_var)) +
    geom_boxplot(outlier.color = "red", outlier.alpha = 0.7) +
    labs(
      title = paste("Boxplot of", num_var, "by", cat_var),
      x = cat_var,
      y = num_var
    ) +
    theme_minimal()
}

for (cat_var in cat_vars) {
  for (num_var in num_vars) {
    print(plot_box(bike, cat_var, num_var))
  }
}

#outliers

detect_outliers <- function(x) {
  Q1 <- quantile(x, 0.25)
  Q3 <- quantile(x, 0.75)
  IQR <- Q3 - Q1
  
  lower <- Q1 - 1.5 * IQR
  upper <- Q3 + 1.5 * IQR
  
  which(x < lower | x > upper)   # returns row numbers of outliers
}

outlier_list <- lapply(bike[num_vars], detect_outliers)

names(outlier_list) <- num_vars
outlier_list

outlier_counts <- sapply(bike[num_vars], function(x) length(detect_outliers(x)))
outlier_counts

#cluster analysis

# Subset numeric data
bike_num <- bike[, num_vars]

# Scale numeric data (mean 0, sd 1)
bike_scaled <- scale(bike_num)

# Quick check
head(bike_scaled)

set.seed(123)  # for reproducibility

wss <- numeric(10)

for (k in 1:10) {
  km <- kmeans(bike_scaled, centers = k, nstart = 25)
  wss[k] <- km$tot.withinss
}

# Plot elbow curve
plot(1:10, wss, type = "b",
     xlab = "Number of clusters (k)",
     ylab = "Total within-cluster sum of squares",
     main = "Elbow Method for Choosing k")

set.seed(123)  # reproducible

k <- 3  # or 4, depending on elbow plot

kmeans_result <- kmeans(bike_scaled, centers = k, nstart = 25)

# Cluster assignment for each day
kmeans_result$cluster[1:10]  # first 10 days' cluster labels

bike$cluster <- factor(kmeans_result$cluster)

str(bike$cluster)

ggplot(bike, aes(x = temp, y = cnt, color = cluster)) +
  geom_point(alpha = 0.7) +
  labs(
    title = "Clusters in Temperature vs Total Rentals",
    x = "Temperature (normalized)",
    y = "Total Rentals"
  ) +
  theme_minimal()

ggplot(bike, aes(x = registered, y = casual, color = cluster)) +
  geom_point(alpha = 0.7) +
  labs(
    title = "Clusters in Registered vs Casual Users",
    x = "Registered Users",
    y = "Casual Users"
  ) +
  theme_minimal()

library(ggplot2)

plot_cluster_scatter <- function(data, xvar, yvar, cluster_var = "cluster") {
  ggplot(data, aes_string(x = xvar, y = yvar, color = cluster_var)) +
    geom_point(alpha = 0.7) +
    labs(
      title = paste("Clusters in", xvar, "vs", yvar),
      x = xvar,
      y = yvar,
      color = "Cluster"
    ) +
    theme_minimal()
}

pairs_num <- combn(num_vars, 2, simplify = FALSE)

for (pair in pairs_num) {
  xvar <- pair[1]
  yvar <- pair[2]
  
  print(plot_cluster_scatter(bike, xvar, yvar, "cluster"))
}

#heirarchial clustering

dist_matrix <- dist(bike_scaled, method = "euclidean")

hc <- hclust(dist_matrix, method = "ward.D2")

plot(hc, labels = FALSE, hang = -1,
     main = "Hierarchical Clustering Dendrogram",
     xlab = "Observations (days)",
     ylab = "Height")

k <- 3  # or 4, etc.

hc_clusters <- cutree(hc, k = k)

table(hc_clusters)

bike$hc_cluster <- factor(hc_clusters)

str(bike$hc_cluster)

