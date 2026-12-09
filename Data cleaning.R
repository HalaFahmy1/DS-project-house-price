data <- read.csv("/cloud/project/House_Price (1).csv")
#identify duplicate rows
duplicated (data)
# how many duplicate rows rows
sum(duplicated (data))
#remove duplicate  rows
data <- unique(data)
##identify missing values including NA & NAN values
is.na(data)
sum(is.na(data))
# remove rows include NA & NAN values
data <- na.omit(data)
# identify missing values including blank values 
data[] <- lapply(data,function(col){
  if(is.character(col)){
    trimmed <- trimws(col)
    trimmed [trimmed ==""]<-NA
    return (trimmed)
  }
  return (col)
}
  )
#how many blank entries 
sum(is.na(data))
#remove balnk entries
data <- na.omit(data)
#inspecting outlier values in price column
outlier1 = boxplot(data$Price)$out
#printing outlier values in price column 
outlier1
#printing rows of outlier values in price column 
data[which(data$Price%in%outlier1),]
#inspecting outlier values in bedrooms column 
outlier2 = boxplot(data$Bedrooms)$out
#printing outlier values in bedrooms column 
outlier2
##priting rows of outlier values in bedrooms column 
data[which(data$Bedrooms%in%outlier2),]
#remove rows of outlier values in bedrooms column 
data = data[-which(data$Bedrooms%in%outlier2),]
##inspecting outlier values in bathrooms  column 
outlier3 = boxplot(data$Bathrooms)$out
#printing outlier values in bathrooms column 
outlier3
#printing rows of outlier values in bathrooms column 
data[which(data$Bathrooms%in%outlier3),]
#remove rows of outlier values in bathrooms column 
data = data[-which(data$Bathrooms%in%outlier3),]
#inspecting outlier values in Living_Area column 
outlier4 = boxplot(data$Living_Area)$out
#printing outlier values in Living_Area column 
outlier4
#printing rows of outlier values in Living_Area column 
data[which(data$Living_Area%in%outlier4),]
# remove rows of outlier values in Living_Area column 
data = data[-which(data$Living_Area%in%outlier4),]
#inspecting outlier values in Land_Area column 
outlier5 = boxplot (data$Land_Area)$out
#printing outlier values in Land_Area column 
outlier5
#printing rows of outlier values in Land_Area column 
data[which(data$Land_Area%in%outlier5),]
#remove rows of outlier values in Land_Area column 
data = data[-which(data$Land_Area%in%outlier5),]
#inspecting outlier values in floors column 
outlier6 = boxplot(data$Floors)$out
#printing outlier values in floors column 
outlier6
#printing rows of outlier values in floors column 
data[which(data$Floors%in%outlier6),]
#remove rows of outlier values in floors column 
data = data[!(data$Floors%in%outlier6),]
data[is.na(data$Condition) | data$Condition < 1 | data$Condition > 5 ,]
dim(data)
data
write.csv(data, "cleaned_house_price.csv", row.names=FALSE)
