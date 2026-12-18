#Algorithms: Option B: Apriori and Association Rules.

#load libraries.
library(arules) 

#explore dataset.
data_ap<- read.csv("cleaned_house_price.csv")
summary(data_ap)

#converting numerical attributes into meaningful categories (from 1st and 3rd quartiles).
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

#Plot the top 10 most frequent items by relative frequency.
itemFrequencyPlot( trans , topN=10 ,type="relative" , main="top 10 frequent features")

#Plot the top 10 most frequent items by absolute count.
itemFrequencyPlot( trans , topN=10 , type="absolute" , main="top 10 frequent features (absolute)")

#Generate association rules
rules <- apriori(trans , parameter= list(supp =0.05 , conf = 0.6 , minlen= 2))

#Q1:which attribute combinations occur most frequently?
rules_2 <- sort(rules , by = "support")
inspect(head(rules_2,10))
length(rules_2)
# Frequent Attribute combinations:
#[1] {Year_Built=mid} => {Floor=1} , lift=1.4, support=36%.
#[2] {Floors=1} => {Year_Built=mid} , lift=1.4, support=36%



#Q2: which rules are most useful considering support , confidence and lift?
rules_pos<- subset(rules ,  support> 0.05 & confidence >0.6 & lift> 1.0)
inspect(head(sort(rules_pos , by = c("lift" ,"support", "confidence")),10))
#Strongest and most useful rules: 
#[1]{Year_Built= old, Bathrooms=small , Floors=1}     => {Bedrooms=2} , lift=5.1, support=5.1% , conf=67.5%.
#[4]{Living_Area=small , Year_Built=old , Bedrooms=2} => {Bathrooms=small} , lift=4.69, support=5.04% , conf=90.3%.
#[6]{Living_Area=small , Year_Built=old , Floors=1}   => {Bathrooms=small} , lift = 4.3,support=6.56% , conf=84.4%.

#Rules predicting Price categories.
price_rules<- subset(rules , rhs %pin% "Price=")
length(price_rules)
inspect(head(sort( price_rules , by= c("lift" , "confidence" , "support")),10))
#Price insights: 
#[1] {Living_Area=large , Land_Area=large_lot} => {Price= high} , lift=2.48, confidence=62%, support=5.4%
#[2] {Living_Area=small , Year_Built=mid, Bedrooms=3} => {Price=low} , lift=2.46, confidence=60.4%, support=5.3%
#[5] {Living_Area=small, Land_Area=small_lot} => {Price=medium} , lift=1.42, confidence=71.5%, support=5.7%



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
# 1. valuation: Estimating price ranges based on houses specifications (Area , Number of Bedrooms ,etc...)
# 2. Recommendation systems:  Using the discovered rules in Recommendation systems and shopping filters in applications and websites will help the customer for easier purchasing operation.
# 3. Investing Decisions: investors will start to know which kind of houses are most commonly purchased, and upgrade houses conditions.
# 4. Marketing: By using social media , companies can know which features to highlight for each type of customer.















