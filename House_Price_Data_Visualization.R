# Read the data
data <- read.csv("cleaned_house_price.csv")


# Question 3
# How does living area relate to house prices?
plot(x = data$Living_Area,
     y = data$Price,
     main = "House Price vs. Living Area",
     xlab = "Living Area",
     ylab = "Price",
     col = "blue")

# CONCLUSION:
# We can see a positive correlation between living area and price.
# Bigger houses usually cost more.
# So living area is an important variable for predicting price.


# Question 5
# How do prices vary by construction period, and what unusual values can we identify?
boxplot(
  data$Price[data$Year_Built >= 1900 & data$Year_Built <= 1924],
  data$Price[data$Year_Built >= 1925 & data$Year_Built <= 1949],
  data$Price[data$Year_Built >= 1950 & data$Year_Built <= 1974],
  data$Price[data$Year_Built >= 1975 & data$Year_Built <= 1999],
  data$Price[data$Year_Built >= 2000 & data$Year_Built <= 2015],
  names = c("1900-1924", "1925-1949", "1950-1974",
            "1975-1999", "2000-2015"),
  main = "House Prices by Period",
  xlab = "Period",
  ylab = "Price"
)

# CONCLUSION:
# Houses built in 1900-1924 have the highest median price,
# and houses built in 1950-1974 have the lowest.
# So newer houses are not always more expensive.
# The circles are outliers, mainly very expensive houses.
# They are important because they can affect prediction results.
