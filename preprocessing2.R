
############################################################
# CUSTOMER SEGMENTATION PROJECT
# WHOLESALE CUSTOMERS DATASET
# SELECTION, PREPROCESSING AND TRANSFORMATION
############################################################
# Load required packages
library(cluster)
library(factoextra)
library(dbscan)

############################################################
# 1. LOAD THE DATASET
############################################################

data <- read.csv("Wholesale customers data.csv")

head(data)
dim(data)
names(data)
str(data)


############################################################
# 2. EXPLORATORY ANALYSIS
############################################################

# Select the six numerical spending attributes

numeric_data <- data[, 3:8]


# 2.1 Distribution of customers by Channel

barplot(
  table(data$Channel),
  main = "Distribution of Customers by Channel",
  xlab = "Channel",
  ylab = "Number of Customers",
  col = "lightblue"
)


# 2.2 Histogram of Fresh spending

hist(
  numeric_data$Fresh,
  main = "Distribution of Fresh Spending",
  xlab = "Annual Spending",
  ylab = "Frequency",
  col = "lightgreen"
)


# 2.3 Scatter plot: Milk vs Grocery

plot(
  data$Milk,
  data$Grocery,
  main = "Milk vs Grocery Spending",
  xlab = "Milk Spending",
  ylab = "Grocery Spending",
  pch = 19,
  col = "blue"
)


# 2.4 Summary statistics

summary(data)

summary_stats <- data.frame(
  Attribute = names(numeric_data),
  Mean = sapply(numeric_data, mean),
  Median = sapply(numeric_data, median),
  SD = sapply(numeric_data, sd),
  Minimum = sapply(numeric_data, min),
  Maximum = sapply(numeric_data, max)
)

summary_stats[, -1] <- round(summary_stats[, -1], 2)

print(summary_stats)

write.csv(
  summary_stats,
  "summary_statistics.csv",
  row.names = FALSE
)


############################################################
# 3. CHECK MISSING VALUES
############################################################

colSums(is.na(data))

sum(is.na(data))


############################################################
# 4. CHECK DUPLICATE RECORDS
############################################################

sum(duplicated(data))


############################################################
# 5. CHECK DATA TYPES
############################################################

str(data)

sapply(data, class)


############################################################
# 6. OUTLIER DETECTION USING BOXPLOTS
############################################################

boxplot(
  numeric_data,
  main = "Outlier Detection",
  xlab = "Product Categories",
  ylab = "Annual Spending",
  las = 2,
  col = "lightblue"
)


############################################################
# 7. COUNT OUTLIERS USING IQR METHOD
############################################################

for (column in names(numeric_data)) {
  
  Q1 <- quantile(numeric_data[[column]], 0.25)
  
  Q3 <- quantile(numeric_data[[column]], 0.75)
  
  IQR_value <- IQR(numeric_data[[column]])
  
  lower <- Q1 - 1.5 * IQR_value
  
  upper <- Q3 + 1.5 * IQR_value
  
  outliers <- sum(
    numeric_data[[column]] < lower |
      numeric_data[[column]] > upper
  )
  
  print(paste(column, ":", outliers))
}


############################################################
# 8. EXAMINE OUTLIERS IN FRESH ATTRIBUTE
############################################################

Q1 <- quantile(numeric_data$Fresh, 0.25)

Q3 <- quantile(numeric_data$Fresh, 0.75)

IQR_value <- IQR(numeric_data$Fresh)

lower <- Q1 - 1.5 * IQR_value

upper <- Q3 + 1.5 * IQR_value

numeric_data[
  numeric_data$Fresh < lower |
    numeric_data$Fresh > upper,
]


############################################################
# 9. CHECK INVALID VALUES
############################################################

# Check negative spending values

colSums(numeric_data < 0)

# Display Channel categories

unique(data$Channel)

# Display Region categories

unique(data$Region)


############################################################
# 10. CREATE A CLEAN WORKING COPY
############################################################

clean_data <- data

dim(clean_data)

head(clean_data)

sum(is.na(clean_data))


############################################################
# 11. SAVE THE CLEANED DATASET
############################################################

write.csv(
  clean_data,
  "clean_wholesale_customers.csv",
  row.names = FALSE
)


############################################################
# 12. TRANSFORMATION PHASE
# Z-SCORE STANDARDIZATION
############################################################

# Select numerical attributes

features <- clean_data[, 3:8]

# Apply Standardization

features_scaled <- scale(features)

# Check the new means

colMeans(features_scaled)

# Check the standard deviations

apply(features_scaled, 2, sd)


############################################################
# 13. BEFORE AND AFTER STANDARDIZATION
############################################################

# Before standardization

hist(
  clean_data$Fresh,
  main = "Before Standardization",
  xlab = "Fresh Spending",
  col = "lightblue"
)

# After standardization

hist(
  features_scaled[, "Fresh"],
  main = "After Standardization",
  xlab = "Standardized Fresh",
  col = "lightgreen"
)


############################################################
# 14. CREATE THE FINAL TRANSFORMED DATASET
############################################################

final_data <- data.frame(
  Channel = clean_data$Channel,
  Region = clean_data$Region,
  features_scaled
)

head(final_data)

dim(final_data)

summary(final_data)


############################################################
# 15. SAVE THE TRANSFORMED DATASET
############################################################

write.csv(
  final_data,
  "processed_wholesale_customers.csv",
  row.names = FALSE
)

write.csv(
  features_scaled,
  "clustering_features.csv",
  row.names = FALSE
)


############################################################
# END OF SELECTION, PREPROCESSING
# AND TRANSFORMATION PHASES

############################################################


# Select numerical spending attributes
features <- c("Fresh", "Milk", "Grocery",
              "Frozen", "Detergents_Paper",
              "Delicassen")

# Prepare standardized data
df_scaled <- scale(clean_data[, features])

# Check the dimensions
dim(df_scaled)

# Check standardized values
round(colMeans(df_scaled), 3)
round(apply(df_scaled, 2, sd), 3)

# 1. Determine the optimal number of clusters

set.seed(42)

wss <- numeric(10)

for (k in 1:10) {
  
  km <- kmeans(df_scaled,
               centers = k,
               nstart = 25)
  
  wss[k] <- km$tot.withinss
}

# 2. Plot the Elbow Method

plot(1:10, wss,
     type = "b",
     pch = 19,
     col = "blue",
     xlab = "Number of Clusters (k)",
     ylab = "Total Within-Cluster Sum of Squares",
     main = "Elbow Method for K-Means")

# 3. Final K-Means model

k_opt <- 3  # Replace 3 with the value selected from the elbow plot

set.seed(42)

final_km <- kmeans(df_scaled,
                   centers = k_opt,
                   nstart = 25)

# 4. Print the results

print(final_km)

# 5. Display cluster sizes

table(final_km$cluster)

# 6. Calculate SSE

final_km$tot.withinss

# Visualize K-Means clusters

fviz_cluster(list(data = df_scaled,
                  cluster = final_km$cluster),
             geom = "point",
             ellipse = FALSE,
             main = "K-Means Customer Segmentation")

# 1. Set DBSCAN parameters

min_pts <- 12

# 2. Plot k-Nearest Neighbor distances

kNNdistplot(df_scaled,
            k = min_pts)
eps <- 2.0

# 3. Run DBSCAN algorithm

db_res <- dbscan(df_scaled,
                 eps = eps,
                 minPts = min_pts)

# 4. Print results

print(db_res)

# 5. Count clusters and noise points

table(db_res$cluster)

# Number of clusters
num_clusters <- length(setdiff(unique(db_res$cluster), 0))

# Number of noise points
num_noise <- sum(db_res$cluster == 0)

cat("Number of clusters:", num_clusters, "\n")
cat("Number of noise points:", num_noise, "\n")

# Visualize DBSCAN clusters

fviz_cluster(list(data = df_scaled,
                  cluster = db_res$cluster),
             geom = "point",
             ellipse = FALSE,
             main = "DBSCAN Customer Segmentation")

# Compare the number of clusters

cat("K-Means clusters:", k_opt, "\n")

cat("DBSCAN clusters:", num_clusters, "\n")

cat("DBSCAN noise points:", num_noise, "\n")

# Load cluster evaluation functions

library(cluster)

# 1. K-Means Silhouette Score

km_sil <- silhouette(final_km$cluster,
                     dist(df_scaled))

km_sil_score <- mean(km_sil[, 3])

# 2. DBSCAN Silhouette Score
# Exclude noise points (Cluster 0)

valid_points <- db_res$cluster != 0

db_labels <- db_res$cluster[valid_points]

if (length(unique(db_labels)) >= 2) {
  
  db_sil <- silhouette(
    db_labels,
    dist(df_scaled[valid_points, ])
  )
  
  db_sil_score <- mean(db_sil[, 3])
  
} else {
  
  db_sil_score <- NA
}

# 3. Print evaluation results

cat("K-Means SSE:", final_km$tot.withinss, "\n")

cat("K-Means Silhouette:", km_sil_score, "\n")

cat("DBSCAN Silhouette:", db_sil_score, "\n")

cat("DBSCAN Noise Points:", num_noise, "\n")

# Create comparison table

results <- data.frame(
  
  Algorithm = c("K-Means", "DBSCAN"),
  
  Number_of_Clusters = c(k_opt, num_clusters),
  
  Silhouette_Score = c(km_sil_score, db_sil_score),
  
  Noise_Points = c(0, num_noise),
  
  SSE = c(final_km$tot.withinss, NA)
)

print(results)

# K-Means without standardization

set.seed(42)

km_original <- kmeans(clean_data[, features],
                      centers = k_opt,
                      nstart = 25)

# K-Means with standardization

set.seed(42)

km_scaled <- kmeans(df_scaled,
                    centers = k_opt,
                    nstart = 25)

# Compare SSE

comparison <- data.frame(
  
  Data = c("Original Data", "Standardized Data"),
  
  SSE = c(km_original$tot.withinss,
          km_scaled$tot.withinss)
  
)
print(comparison)
# Interpretation
# Add K-Means cluster labels

km_data <- clean_data[, features]

km_data$Cluster <- final_km$cluster

# Calculate average spending for each cluster

km_profiles <- aggregate(
  km_data[, features],
  by = list(Cluster = km_data$Cluster),
  FUN = mean
)

print(km_profiles)

# Add DBSCAN cluster labels

db_data <- clean_data[, features]

db_data$Cluster <- db_res$cluster

# Calculate average spending for each cluster

db_profiles <- aggregate(
  db_data[, features],
  by = list(Cluster = db_data$Cluster),
  FUN = mean
)

print(db_profiles)
# K-Means cluster distribution

barplot(table(final_km$cluster),
        col = "steelblue",
        main = "K-Means Cluster Distribution",
        xlab = "Clusters",
        ylab = "Number of Customers")

# DBSCAN cluster distribution

barplot(table(db_res$cluster),
        col = "darkgreen",
        main = "DBSCAN Cluster Distribution",
        xlab = "Clusters (0 = Noise)",
        ylab = "Number of Customers")