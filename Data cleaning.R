data <- read.csv("House_Price (1).csv")
#printing data before cleaning 
data
#dimension of data before cleaning 
dim(data)
#number of columns before cleaning and their names
ncol(data)
names(data)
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
    #remove spaces 
    trimmed <- trimws(col)
    #converting blank entries into NA values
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
n_no_blank <-nrow(data)
#saving a copy of data before removing outlier values 
data_before_outliers <- data
#inspecting outlier values in price column
outlier1 = boxplot(data$Price,main="price_outlier check")$out
#printing outlier values in price column 
outlier1
#printing rows of outlier values in price column 
data[which(data$Price%in%outlier1),]
#inspecting outlier values in bedrooms column 
outlier2 = boxplot(data$Bedrooms,main="bedrooms outlier check")$out
#printing outlier values in bedrooms column 
outlier2
##priting rows of outlier values in bedrooms column 
data[which(data$Bedrooms%in%outlier2),]
#remove rows of outlier values in bedrooms column 
data = data[-which(data$Bedrooms%in%outlier2),]
#number of rows after remove outlier values in bedrooms column
n_no_out_bed <- nrow(data)
##inspecting outlier values in bathrooms  column 
outlier3 = boxplot(data$Bathrooms,main="bathrooms outlier check")$out
#printing outlier values in bathrooms column 
outlier3
#printing rows of outlier values in bathrooms column 
data[which(data$Bathrooms%in%outlier3),]
#remove rows of outlier values in bathrooms column 
data = data[-which(data$Bathrooms%in%outlier3),]
#number of rows after remove outlier values in bathrooms column
n_no_out_bath <- nrow(data)
#inspecting outlier values in Living_Area column 
outlier4 = boxplot(data$Living_Area,main="Living_Area outlier check")$out
#printing outlier values in Living_Area column 
outlier4
#printing rows of outlier values in Living_Area column 
data[which(data$Living_Area%in%outlier4),]
# remove rows of outlier values in Living_Area column 
data = data[-which(data$Living_Area%in%outlier4),]
#number of rows after remove outlier values in Living_Area column 
n_no_out_living <- nrow(data)
#inspecting outlier values in Land_Area column 
outlier5 = boxplot (data$Land_Area,main="Land_Area outlier check")$out
#printing outlier values in Land_Area column 
outlier5
#printing rows of outlier values in Land_Area column 
data[which(data$Land_Area%in%outlier5),]
#remove rows of outlier values in Land_Area column 
data = data[-which(data$Land_Area%in%outlier5),]
#number of rows after remove outlier values in Land_Area column 
n_no_out_land <- nrow(data)
#inspecting outlier values in floors column 
outlier6 = boxplot(data$Floors,main="floors outlier check")$out
#printing outlier values in floors column 
outlier6
#printing rows of outlier values in floors column 
data[which(data$Floors%in%outlier6),]
#remove rows of outlier values in floors column 
data = data[!(data$Floors%in%outlier6),]
#number of rows after remove outlier values in floors column 
n_no_out_floors <- nrow(data)
#inspecting outlier values in year_built column
outlier7 = boxplot (data$Year_Built,main="Year_Built outlier check")$out
#checking invalid values in Condition column (expected scale is from 1 to 5)
data[is.na(data$Condition) | data$Condition < 1 | data$Condition > 5 ,]
#saving a copy of data after removing outlier values 
data_after_outliers <- data
#dimension of data after cleaning 
dim(data)
#number of columns after cleaning and their names
ncol(data)
names(data)
#printing data after cleaning 
data
#gathering numbers of rows after every cleaning process 
rows_after <- c(
  n_initial, 
  n_no_dup, 
  n_no_na, 
  n_no_blank, 
  n_no_out_bed, 
  n_no_out_bath, 
  n_no_out_living, 
  n_no_out_land, 
  n_no_out_floors
)
#gathering number of removed rows in every cleaning process 
rows_removed <- c(
  0,
  n_initial - n_no_dup,
  n_no_dup - n_no_na,
  n_no_na - n_no_blank,
  n_no_blank - n_no_out_bed,
  n_no_out_bed - n_no_out_bath,
  n_no_out_bath - n_no_out_living,
  n_no_out_living - n_no_out_land,
  n_no_out_land - n_no_out_floors
)
#creating summary table for data cleaning 
summary_table <- data.frame(
  Step = c(
    "1. Initial Data",
    "2. Remove Duplicates",
    "3. Remove NA/NaN",
    "4. Remove Blanks",
    "5. Remove Bedrooms Outliers",
    "6. Remove Bathrooms Outliers",
    "7. Remove Living_Area Outliers",
    "8. Remove Land_Area Outliers",
    "9. Remove Floors Outliers"
  ),
  Remaining_Rows = rows_after,
  Removed_Rows = rows_removed
)
#printing summary table 
print(summary_table)
#columns selected for IQR outlier inspection and before/after boxplots 
cols_to_check <- c("Price" ,"Bedrooms", "Bathrooms", "Living_Area", "Land_Area", "Floors","Year_Built")
#plotting before/after boxplots for each column,  Outliers are removed only for structural columns 
for (col in cols_to_check){
  x_pre <- data_before_outliers[[col]]
q1 <- quantile(x_pre, 0.25)
q3 <- quantile(x_pre, 0.75)
iqr_val <- IQR(x_pre)
low <- q1 - 1.5 * iqr_val
high <- q3 + 1.5 * iqr_val
out_vals <- x_pre[x_pre < low | x_pre > high]
par(mfrow = c(1, 2))
boxplot(x_pre, main = paste(col, "- Before"), col = "lightblue")
if (col != "Price" && col != "Year_Built") {
  data_after_outliers <- data_after_outliers[!(data_after_outliers[[col]] %in% out_vals), ]
}
boxplot(data_after_outliers[[col]], main = paste(col, "- After"), col = "lightgreen")

}
par(mfrow = c(1, 1))
#initializing summary table for IQR bounds , outlier counts , sample values and decision
outlier_summary <- data.frame(
  Column = character(),
  Lower_Bound = numeric(),
  Upper_Bound = numeric(),
  Outlier_Count = integer(),
  Outlier_Values = character(),
  Decision = character()
)
#populating outlier_summary for each checked column using pre_removal data
for (col in cols_to_check) {
  x_val <- data_before_outliers[[col]]
  
  q1 <- unname(quantile(x_val, 0.25))
  q3 <- unname(quantile(x_val, 0.75))
  iqr_val <- unname(IQR(x_val))
  
  low <- q1 - 1.5 * iqr_val
  high <- q3 + 1.5 * iqr_val
  outs <- x_val[x_val < low | x_val > high]
  decision_txt <- if (col == "Price" || col == "Year_Built") "Kept" else "Removed"
  
  vals_txt <- if (length(outs) == 0) {
    "None"
  } else if (length(outs) > 10) {
    paste0(paste(head(outs, 10), collapse = ", "), ", ...")
  } else {
    paste(outs, collapse = ", ")
  }
  
  outlier_summary <- rbind(outlier_summary, data.frame(
    Column = col,
    Lower_Bound = low,
    Upper_Bound = high,
    Outlier_Count = length(outs),
    Outlier_Values = vals_txt,
    Decision = decision_txt
  ))
}

rownames(outlier_summary) <- NULL
#printing outlier_summary table
print(outlier_summary)

write.csv(data, "cleaned_house_price.csv", row.names=FALSE)
