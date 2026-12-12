# First Question: House Price Distribution
summary(data$Price)
# Histogram: House Price Distribution
hist(data$Price,
     main = "House Price Distribution",
     xlab = "House Price",
     ylab = "Frequency",
     col = "pink",
     border = "white")
# Question 2: Bedrooms vs House Price

boxplot(Price ~ Bedrooms,
        data = data,
        main = "House Price by Number of Bedrooms",
        xlab = "Number of Bedrooms",
        ylab = "House Price",
        col = "pink")

# Condition vs House Price

boxplot(Price ~ Condition,
        data = data,
        main = "House Price by Property Condition",
        xlab = "Property Condition",
        ylab = "House Price",
        col = "pink")

# Histogram Frequency Analysis

price_hist <- hist(data$Price, plot = FALSE)

price_frequency <- data.frame(
  Price_Range = paste(
    head(price_hist$breaks, -1),
    tail(price_hist$breaks, -1),
    sep = " - "
  ),
  Frequency = price_hist$counts
)

price_frequency

# Median Price by Bedrooms

aggregate(Price ~ Bedrooms,
          data = data,
          FUN = median)
# Median Price by Condition

aggregate(Price ~ Condition,
          data = data,
          FUN = median)
aggregate(Price ~ Bedrooms,
          data = data,
          FUN = median)
price_frequency