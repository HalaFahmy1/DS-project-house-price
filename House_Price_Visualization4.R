#DATA VISUALIZATION
#4-Relationship Between Numerical Attributes and House Prices.
data <- read.csv("cleaned_house_price.csv")

#relationship between living area and house price
plot(x = data$Living_Area,
     y = data$Price,
     main = "House Price vs Living Area",
     xlab = "Living Area",
     ylab = "House Price",
     col = "blue")
#	Positive and relatively clear


# Relationship between Land Area and House Price
plot(x = data$Land_Area,
     y = data$Price,
     main = "House Price vs Land Area",
     xlab = "Land Area",
     ylab = "House Price",
     col = "black")
#weak/unclear


# Relationship between Bedrooms and House Price
plot(x = data$Bedrooms,
     y = data$Price,
     main = "House Price vs Bedrooms",
     xlab = "Bedrooms",
     ylab = "House Price",
     col = "red")
#Weak positive relationship


# Relationship between Bathrooms and House Price
plot(x = data$Bathrooms,
     y = data$Price,
     main = "House Price vs Bathrooms",
     xlab = "Bathrooms",
     ylab = "House Price",
     col = "orange")
#Positive relationship with noticeable scatter


# Relationship between Floors and House Price
plot(x = data$Floors,
     y = data$Price,
     main = "House Price vs Floors",
     xlab = "Floors",
     ylab = "House Price",
     col = "green")
#Weak / unclear


# Relationship between Condition and House Price
plot(x = data$Condition,
     y = data$Price,
     main = "House Price vs Condition",
     xlab = "Condition",
     ylab = "House Price",
     col = "brown")
#Weak / unclear


# Relationship between Year Built and House Price
plot(x = data$Year_Built,
     y = data$Price,
     main = "House Price vs Year Built",
     xlab = "Year Built",
     ylab = "House Price",
     col = "skyblue")
#No clear relationship