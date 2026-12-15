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


# Question 5
# How do prices vary by construction period, and what unusual values can we identify?

# Price vs. year built
plot(x = data$Year_Built,
     y = data$Price,
     main = "House Price vs. Year Built",
     xlab = "Year Built",
     ylab = "Price",
     col = "blue")

# CONCLUSION:
# There is no clear pattern between the year built and the price.
# Expensive houses appear in all periods.

# Unusual values in price
boxplot(x = data$Price,
        main = "Distribution of House Prices",
        xlab = "Price")

# CONCLUSION:
# The circles above the box are outliers.
# They are houses with very high prices compared to the other houses.
