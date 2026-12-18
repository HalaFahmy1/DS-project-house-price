# Task 2: K-Means Clustering

House_Price <- read.csv("cleaned_house_price.csv")

kmeans_vars <- c(
  "Price", "Bedrooms", "Bathrooms",
  "Living_Area", "Land_Area", "Floors", "Year_Built"
)
kmeans_data <- House_Price[, kmeans_vars]

# Scaling data
scaled_data <- scale(kmeans_data)

set.seed(42)
Kmean_clustering <- kmeans(scaled_data, centers = 5, nstart = 25)
Kmean_clustering

# Number of houses in each cluster
Kmean_clustering$size

# Cluster centers (scaled)
Kmean_clustering$centers

# Cluster assigned to each house
House_Price$Cluster <- Kmean_clustering$cluster

# Visualizing cluster distribution using a Scatter Plot
plot(
  scaled_data[, "Living_Area"],
  scaled_data[, "Price"],
  col = Kmean_clustering$cluster,
  pch = 19,
  cex = 0.7,
  main = "Living Area vs Price by Cluster (K = 5)",
  xlab = "Living Area (Scaled)",
  ylab = "Price (Scaled)"
)
legend(
  "topleft",
  legend = paste("Cluster", 1:5),
  col = 1:5,
  pch = 19
)