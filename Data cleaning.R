data <- read.csv("/cloud/project/House_Price (1).csv")
#dimension of data before cleaning 
dim(data)
#number of rows before cleaning 
n_initial <- nrow(data)
#identify duplicate rows
duplicated (data)
# how many duplicate rows rows
sum(duplicated (data))
#remove duplicate  rows
data <- unique(data)
#number of rows after remove duplicated rows
n_no_dup <- nrow(data)
#identify missing values including NA & NAN values
is.na(data)
sum(is.na(data))
# remove rows include NA & NAN values
data <- na.omit(data)
#number of rows after remove rows include NA & NAN values
n_no_na <- nrow(data)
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
#number of rows after remove blank entries 
n-no_blank <-nrow(data)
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
data = data[!(data$Bedrooms%in%outlier2),]
#number of rows after remove outlier values in bedrooms column
n_no_out_bed <- nrow(data)
##inspecting outlier values in bathrooms  column 
outlier3 = boxplot(data$Bathrooms)$out
#printing outlier values in bathrooms column 
outlier3
#printing rows of outlier values in bathrooms column 
data[which(data$Bathrooms%in%outlier3),]
#remove rows of outlier values in bathrooms column 
data = data[!(data$Bathrooms%in%outlier3),]
#number of rows after remove outlier values in bathrooms column
n_no_out_bath <- nrow(data)
#inspecting outlier values in Living_Area column 
outlier4 = boxplot(data$Living_Area)$out
#printing outlier values in Living_Area column 
outlier4
#printing rows of outlier values in Living_Area column 
data[which(data$Living_Area%in%outlier4),]
# remove rows of outlier values in Living_Area column 
data = data[!(data$Living_Area%in%outlier4),]
#number of rows after remove outlier values in Living_Area column 
n_no_out_living <- nrow(data)
#inspecting outlier values in Land_Area column 
outlier5 = boxplot (data$Land_Area)$out
#printing outlier values in Land_Area column 
outlier5
#printing rows of outlier values in Land_Area column 
data[which(data$Land_Area%in%outlier5),]
#remove rows of outlier values in Land_Area column 
data = data[!(data$Land_Area%in%outlier5),]
#number of rows after remove outlier values in Land_Area column 
n_no_out_land <- nrow(data)
#inspecting outlier values in floors column 
outlier6 = boxplot(data$Floors)$out
#printing outlier values in floors column 
outlier6
#printing rows of outlier values in floors column 
data[which(data$Floors%in%outlier6),]
#remove rows of outlier values in floors column 
data = data[!(data$Floors%in%outlier6),]
#number of rows after remove outlier values in floors column 
n_no_out_floors <- nrow(data)
data[is.na(data$Condition) | data$Condition < 1 | data$Condition > 5 ,]
dim(data)
data
write.csv(data, "cleaned_house_price.csv", row.names=FALSE)
