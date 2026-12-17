#load libraries.
library(arules) 
library(readxl)

#explore dataset.
data_ap<- read.csv("C:/Users/User/Downloads/cleaned_house_price (1).csv")
summary(data_ap)

#converting numerical attributes into meaningful categories.
#price category
data_ap$Price_cat <- "medium"
data_ap$Price_cat[data_ap$Price < 310000]<- "low"
data_ap$Price_cat[data_ap$Price >= 600000]<- "high"

#living area category
data_ap$Living_Area_cat <- "medium"
data_ap$Living_Area_cat[data_ap$Living_Area<1390] <- "small"
data_ap$Living_Area_cat[data_ap$Living_Area>= 2360]<- "large"

#bathrooms category
data_ap$Bathrooms_cat<-"medium"
data_ap$Bathrooms_cat[data_ap$Bathrooms<1.500]<-"small"
data_ap$Bathrooms_cat[data_ap$Bathrooms>=2.500]<-"large"

#land area category
data_ap$Land_Area_cat<- "medium_lot"
data_ap$Land_Area_cat[data_ap$Land_Area<4882]<- "small_lot"
data_ap$Land_Area_cat[data_ap$Land_Area>=9234]<- "large_lot"

#year built category
data_ap$Year_Built_cat<-"mid"
data_ap$Year_Built_cat[data_ap$Year_Built< 1950]  <- "old"
data_ap$Year_Built_cat[data_ap$Year_Built>=1997]  <- "modern"

#creating data frame
apriori_data <- data.frame ( Price = as.factor(data_ap$Price_cat),
                             Living_Area= as.factor(data_ap$Living_Area_cat),
                             Land_Area= as.factor(data_ap$Land_Area_cat),
                             Year_Built= as.factor(data_ap$Year_Built_cat),
                             Bedrooms= as.factor(data_ap$Bedrooms),
                             Bathrooms= as.factor(data_ap$Bathrooms_cat),
                             Floors= as.factor(data_ap$Floors),
                             Condition= as.factor(data_ap$Condition)
                             )

summary(apriori_data)

#Converting data frame into transactions
trans <- as (apriori_data , "transactions")

#Creating item frequency plot to see relativity.
itemFrequencyPlot( trans , topN=10 ,type="relative")

#Generate association rules
rules <- apriori(trans , parameter= list(supp =0.05 , conf = 0.6 , minlen= 2))

#Q1:which attribute combinations occur most frequently?
rules_2 <- sort(rules , by = "support")
inspect(head(rules_2,10))
length(rules_2)
# Attribute combinatons [1] and [2] occur the most with 36% support, 1.39 lift.



#Q2: which rules are most useful considering support , confidence and lift?
rules_pos<- subset(rules ,  support> 0.05 & confidence >0.6 & lift> 1.0)
inspect(head(sort(rules_pos , by = c("lift" ,"support", "confidence"), 10)))
#Strongest and most useful rules: 
#[1]{Year_Built= old, Bathrooms=small , Floors=1}     => {Bedrooms=2} , with lift=5.1, support=5.1% , conf=67.5%.
#[4]{Living_Area=small , Year_Built=old , Bedrooms=2} => {Bathrooms=small} , with lift=4.69, support=5.04% , conf=90.3%.
#[6]{Living_Area=small , Year_Built=old , Floors=1}   => {Bathrooms=small} , with lift = 4.3,support=6.56% , conf=84.4%.



#Q3: How do different support and confidence values affect the results?
rules_high <- apriori(trans ,parameter= list(supp= 0.10 , conf= 0.80 , minlen=2))
inspect(head(rules_high , 10))
length(rules_high)
#High threshold( supp= 0.10, conf=0.80):
#Increasing supp and conf reduced rules from 1503 to 81.
#most frequent patterns have appeared , while rare patterns are missed.


rules_low <- apriori (trans , parameter= list(supp= 0.02, conf= 0.30, minlen=2))
inspect(head(rules_low,10))
length(rules_low)
#Low threshold( supp= 0.02, conf=0.30):
#Decreasing supp and conf increased rules from 1503 to 10102.
#most frequent and rare patterns showed , along with weak ones too.


#Q4 : How could the discovered rules be used in practice?
# 1. valuation: Estmating price ranges based on houses specifications (Area , Number of Bedrooms ,etc...)
# 2. Recommendation systems:  Using the discovered rules in Recommendation systems and shopping filters in applications and websites will help the customer for easier purchasing operation.
# 3. Investing Decisions: investors will start to know which kind of houses are most commonly purchased, and upgrade houses conditions.
# 4. Marketing: By usuing social media , companies can know which features to highlight for each type of customer.















