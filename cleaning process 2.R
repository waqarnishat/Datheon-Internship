library(stringr)
library(skimr)
library(readxl)
library(janitor)
library(lubridate)
library(tibble)
library(tidyr)
library(dplyr)
library(knitr)
library(httr2)
## loaded required libraries for Data cleaning
df<-read.csv("D:/Internship projects/Datheon/superstore_sales.csv") ## importing raw dataset
df           ## viewing and loading dataset
dim(df)  ## will display number of records and variables
colnames(df)  ##will display all variable names in the dataset
head(df)  ## preview 1st five records
tail(df)  ## preview last five records
str(df)   ## will display the whole structure like variable names, their types & their few values

## handling duplicates

sum(duplicated(df)) ## will tell you total number of records that are 100% duplicate of any other records

## before handling of missing values and outliers it is important to deal with duplicates so it maynot affect the statistics
cdf<-distinct(df)  ## it will remove the duplicate records and save it in another variable
cdf
## it deleted 504 records
sum(duplicated(cdf))
## now dealing with inconsistent data

## as from datatype we can see that order_date and shipping_date have invalid datatype , so 1st we will deal with it

cdf$Order.Date<-as.Date(cdf$Order.Date,format = "%m/%d/%Y")
cdf$Ship.Date<-as.Date(cdf$Ship.Date,format = "%m/%d/%Y")
class(cdf$Order.Date) 
class(cdf$Ship.Date)  
## datatype successfully changes to date format and type
str(cdf)    ## again checking datatypes

## for displaying classified summary of numeric and character variables

skimr::skim(cdf)
## it will give unique names used in string columns, number of missing values and other summary of numeric column

colSums(is.na(cdf))  ## will tell you number of missing values in each columns

## as we can see that there are 31208 and 31441 values missing in date columns so dropping those records would not be a good technique so we wil try to use alternate best method

## imputation of mean in numeric column(profit)
cdf$Profit[is.na(cdf$Profit)]<-mean(cdf$Profit,na.rm=TRUE)  ## it will impute mean in missing cells
cdf$Postal.Code[is.na(cdf$Postal.Code)]<-mean(cdf$Postal.Code,na.rm=TRUE)
cdf$Sales[is.na(cdf$Sales)]<-mean(cdf$Sales,na.rm=TRUE)
cdf$Quantity[is.na(cdf$Quantity)]<-mean(cdf$Quantity,na.rm=TRUE)
cdf$Discount[is.na(cdf$Discount)]<-mean(cdf$Discount,na.rm=TRUE)
colSums(is.na(cdf))## for checking missing values in profit column

fdf<-cdf|>
  fill(Order.Date,Ship.Date,.direction = "down")  ## it will downfill the missing dates

colSums(is.na(fdf))  ## for checking missing values in all columns

## now you can see that there are no missing values now 

## handling outliers now
numeric_data<-fdf[sapply(fdf, is.numeric)]  ## it will display numerical columns 
names(numeric_data)

new<-lapply(numeric_data,function(x){
  Q1<-quantile(x,0.25,na.rm=TRUE)
  Q3<-quantile(x,0.75,na.rm=TRUE)
  IQR_value<-IQR(x,na.rm=TRUE)
  lower=Q1-1.5*IQR_value
  upper=Q3+1.5*IQR_value
  sum(x<lower|x>upper,na.rm = TRUE)
})   ## it will display  number of outliers in each columns that are flagged as an outlier by RStudio
new
outlier_summary<-data.frame(
  variable=names(new),
  outliers=unlist(new)
)
outlier_summary

## dealing with extra spaces in product_name columns because it has 14 values needs to be handled 

clean_data<-fdf
view(clean_data)
sum(duplicated(clean_data))
sum(is.na(clean_data))
## now we can see that there are no more missing , duplicate or inconsistent values anymore

write.csv(clean_data,"D:/Internship projects/Datheon/Cleaned Data.csv",row.names = FALSE)
text_data<-clean_data[sapply(clean_data,is.character)]
text_data
colSums(is.na(text_data))
