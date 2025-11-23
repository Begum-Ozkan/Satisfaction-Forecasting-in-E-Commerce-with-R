#I found the dataset from kaggle:
#https://www.kaggle.com/datasets/adarsh0806/influencer-merchandise-sales/data
#First of all I have 14 variables in dataset but I added new variables(18) and I select 2023 November and December Sales.
#I want to estimating rating because this dataset belongs to influencer brands and I'm wondering the rate level.
#Uploading csv files and find uploading location

setwd("C:/Users/begum ozkan/r0")
getwd()
#data <- read.csv("C:/Users/begum ozkan/r0/dataset.csv", header = TRUE, sep = ";", stringsAsFactors = FALSE)
data <- read.csv("dataset.csv", header = TRUE, sep = ";", stringsAsFactors = FALSE)
View(data)

data() 
data(package = .packages(all.available = TRUE))

#Uploading necessary packages and libraries

install.packages("dplyr")  
library(dplyr)
install.packages('ISLR')
library(ISLR)
install.packages("corrplot")
library(corrplot)
install.packages("PerformanceAnalytics")
library("PerformanceAnalytics")
install.packages("lattice")
library(lattice)
install.packages("arules")
library(arules)
install.packages("scales")
library(scales)
install.packages("factoextra")
install.packages("dendextend")
install.packages("cluster")

library(dendextend)
library(factoextra)
library(ggplot2)
library(cluster)

install.packages("NbClust")
library(NbClust)
install.packages("rpart")
library(rpart)
install.packages("caret")
library(caret)
install.packages("xlsx")
library(xlsx)
install.packages("C50")
library(C50)
install.packages("gmodels")
library(gmodels)
install.packages("openxlsx")  
library(openxlsx)
install.packages("randomForest")
library(randomForest)


#Data type transformation for each columns(variables)

data <- data %>%
  mutate(
    Order.ID = as.character(Order.ID),# Order ID character type
    Product.ID = as.character(Product.ID), #Character type
    Product.Category = as.factor(Product.Category),  # Product Category factor type
    Buyer.Gender = as.factor(Buyer.Gender),  # Buyer Gender factor type
    Buyer.Age=as.numeric(Buyer.Age),  #Buyer Age numeric type
    Order.Location = as.factor(Order.Location),  # Order Location factor type
    International.Shipping = ifelse(International.Shipping == "Yes", TRUE, FALSE),  # International Shipping transformation to logical
    Sales.Price=as.numeric(Sales.Price), #Numeric type
    Shipping.Charges=as.numeric(Shipping.Charges), #numeric type
    Sales.per.Unit=as.numeric(Sales.per.Unit), 
    Quantity=as.integer(Quantity),
    Total.Sales=as.numeric(Total.Sales),
    Rating=as.numeric(Rating),
    Order.Date=as.Date.character(Order.Date, format = "%m.%d.%Y")
    )
str(data)  #Controlling data type
head(data) #For printing top 6 rows.
tail(data) #For printing end 6 rows.

#Controlling NA values. In my dataset has 8000 rows but I create 1152 rows by using old version of dataset.Later than Order.Date variable has a lot of NA values so, I cleaned and fixed this column.

View(is.na(data))
View(is.na(data$Order.Date))

#data.Order.Date.cleaned <- data[!is.na(data$Order.Date),]
#nrow(data.Order.Date.cleaned)
#View(data.Order.Date.cleaned)
#str(data.Order.Date.cleaned)
#data <- data.Order.Date.cleaned
#str(data)


#Controlling duplicate values, there is not duplicate value.
data[duplicated(data), ]

#I added a new categoric variable(rate_categori,type:factor). It's depending Rate column.
data <- data %>%
  mutate(
    rate_categori = case_when(
      Rating == 1 ~ "The customer is not satisfied",
      Rating == 2 ~ "Low satisfaction",
      Rating == 3 ~ "Medium level satisfaction",
      Rating == 4 ~ "Good satisfaction",
      Rating == 5 ~ "Excellent satisfaction",
      
    )
  )

 #I transformed the type.
data$rate_categori <- as.factor(data$rate_categori)
str(data)

# Controlling dataset features.
print(data) #It shows 66 rows

#It shows columns name
names(data) 
colnames(data)
colnames(data)[2] #2nd colums name

#It shows rows name
rownames(data)
colnames(data)[2] #2nd rows name

dim(data) #It shows dimension of dataset

length(data) # It shows length of columns

attributes(data) # It inludes names of columns, rows and class of dataset.

class(data)#It shows class of dataset(dataframe)

View(data)
nrow(data) #Number of rows
ncol(data) #Number of columns
typeof(data) #It shows storage type of dataset
typeof(data$Buyer.Gender)  #It shows storage type of Buyer.Gender

levels(data$Product.Category)  #It shows level of factor. For example: Buyer.Gender has 2 level: Male and Female.

#table shows it calculates the number of times the values are repeated (frequency) and is used to summarize.
table(data$Buyer.Age)
table(data$Buyer.Gender)
table(data$Order.Location)
table(data$International.Shipping)
table(data$Sales.Price)
table(data$Quantity)
table(data$Rating)
table(data$rate_categori)
table(data$Product.Category)
table(data$Order.Date)
 #Summary shows min,max,median and mean
summary(data$Buyer.Age) 
#Sum shows sum of Total sales.
sum(data$Total.Sales)
#It calculates average(mean)
mean(data$Total.Sales)
#It shows the most repeating value of Sales Price
median(data$Sales.Price)
#It calculates variation.
var(data$Buyer.Age)
#Calculate standard derivation
sd(data$Buyer.Age)
sd(data$Total.Sales)

#It shows choosing rows or columns what you are choose
dataRow2<- data[2,]
dataRow_2_5<- data[c(2,5),]
dataColumn6<- data[,6]
dataColumn_1_3_5<- data[,c(1,3,5)]
View(dataColumn_1_3_5)

#It shows not repeated unique values on dataset.
unique(data$Buyer.Age)
unique(data$Order.ID)
#Dataset sorting by Rating column and shows this sorting 1 to 5 Rating
Ordrate <- order(data$Rating)
View(data [Ordrate, ])

#Shows Rating=1 
dataNotsatisfaction <- data[data$Rating == 1, ]
View(dataNotsatisfaction)
#Shows rating=5
View(data[data$Rating == 5, ])
#shows Order.ID for 1 Rating-Not satistification orders
data[data$Rating == 1, ]$Order.ID

#Corelation
#Corelation between Sales per unit and sales price. It's positive and close to 1.Positive and strong relationship.
cor(data$Sales.per.Unit, data$Sales.Price, method = "pearson")
with(data, cor(Sales.per.Unit, Sales.Price, method = "pearson"))

#It calculates corelation 6,9,10,11,12,13,14 columns between each other.
corrmat_pearson <- cor(data[, c(6, 9:14)], method = "pearson")
View(corrmat_pearson)

#It calculates corelation between buyer age and quantity.Buyer age and quantity has very weak relationship in fact, a relationship that is almost almost non-existent.Because it's very close to 0.
cor(data$Buyer.Age, data$Quantity, method = "pearson")
with(data, cor(Buyer.Age, Quantity, method = "pearson"))
#Buyer Age ve Quantity aras??ndaki korelasyon yok denecek kadar zay??f.(0.0074)

#corelation between sales price and total sales.It's positive relationship.(0.51)
cor(data$Sales.Price, data$Total.Sales, method = "pearson")
with(data, cor(Sales.Price, Total.Sales, method = "pearson"))

##corelation between quantity and total sales.It's positive and strong relationship.(0.62)
cor(data$Quantity, data$Total.Sales, method = "pearson")
with(data, cor(Quantity, Total.Sales, method = "pearson"))

#Corelation graphs: Relationships has blue tons.Dark blue tons close to 1 so,strong relationships.

corrplot(corrmat_pearson, method="circle")
corrplot(corrmat_pearson, method="pie")
corrplot(corrmat_pearson, method="color")
corrplot(corrmat_pearson, method="number")

corrplot(corrmat_pearson, type = "upper")
corrplot(corrmat_pearson, type = "lower")

corrplot(corrmat_pearson, type="upper", order="hclust", col=c("black", "white"),
         bg="lightblue")

corrplot(corrmat_pearson, type = "upper", order = "hclust", 
         tl.col = "black", tl.srt = 25)

corrplot(corrmat_pearson, method = "square", type = "upper", order = "hclust", 
         tl.col = "black", tl.srt = 25)
corrplot.mixed(corrmat_pearson,
               upper = "square",
               lower = "number",
               addgrid.col = "black",
               tl.col = "black")


#histogram of correlation
#numbers of x-y axis showing corelation coefficient
#according to the density at the points: buyer age 20-40,sales price low cost(less than 50),Rating 2-4 
#In scatter plot part, between Buyer.Age  and Sales.Price specific non-relationship.
#Sales.Price - Total.Sales strong positive relationship.
#Quantity - Total.Sales positive relationship.
#Shipping charges-rating low positive relationship.
#Quantity - Total.Sales:Every increasing in quantity, total sales is increasing.
#Red line shows dimension of relation ship, If the line goes up it's positive.If the line goes down ,it's negative relationship.
#If the red line stabil and no down or up there is very low ,not meaningful relationship.
#To sum up, Total sales has many strong positive relationship but rating has many low relatinship.

chart.Correlation(data[, c(6, 9:14)], histogram=TRUE, pch=19)

#There is no relationship between buyer age and rating because of space of points
par(mar = c(5, 5, 4, 2))
plot (data$Buyer.Age, data$Rating, 
      main = "The Relationship between Buyer Age and Rating",
      ylab = "Rating",
      xlab = "Buyer Age",
      xlim = c(min(data$Buyer.Age, na.rm = TRUE), max(data$Buyer.Age, na.rm = TRUE)), # X ekseni s??n??r??
      ylim = c(min(data$Rating, na.rm = TRUE), max(data$Rating, na.rm = TRUE)),       # Y ekseni s??n??r??
      axes = TRUE, 
      pch=5, cex=1.2, col=c("green"))

par(mar = c(5, 5, 4, 2))
plot (data$Sales.Price, data$Sales.per.Unit, 
      main = "The Relationship between Sales Price and Sales per Unit",
      ylab = "Sales per Unit",
      xlab = "Sales Price",
      pch=16, cex=1.2 , col=c("darkgreen"))

#Between Quantity=1 and Total sales 0-200 has relationship
xyplot(Quantity ~ Total.Sales, data, col = "darkblue", pch = 16)
#quantity=1 has more than 60% percent.
histogram(~ Quantity, data, type = "percent")
#It shows distribution percent of buyer age 
histogram(~ Buyer.Age, data, breaks = 10)

hist(data$Quantity,
     main = "Quantity",
     ylab = "Frequency",
     xlab = "Quantity",
     col = "darkblue", border ="black")

#There is no outlies because in the boxplot between buyer age and rate categori has nopoint from up or down.
boxplot(Buyer.Age ~ rate_categori, data = data)

bwplot(Sales.Price ~ rate_categori, data = data)
#Between Total Sales and Rate categori has outliers.
bwplot(Total.Sales ~ rate_categori, data = data)
#There are outliers.
bwplot(Total.Sales ~ Product.Category, data = data)

#Pie chart
pie(table(data$Order.Location),
    col=c("#FFB3BA", "#FFDFBA", "#FFFFBA", "#BAFFC9", "#D5A6BD", "#FFCC99", "#C2C2F0"),
    main="Order Location Percent",
    radius = 2) 

pie(table(data$Product.Category),
    col=c( "#FFDFBA", "lightblue", "#BAFFC9"),
    main="Product Category Percent",
    radius = 2)  

pie(table(data$International.Shipping),
    col=c( "darkred", "darkgreen"),
    main="International Shipping Percent",
    radius = 2)  

#barcharts
barchart(Order.Location ~ Rating, data,
         col = c("#FFD1DC", "#D6A8E6", "#F8C1B5", "#B9E1D4", "#B0D6F0"),  
         main = "Rating by Order Location",   
         xlab = "Rating",            
         ylab = "Order Location",                  
         scales = list(y = list(rot = 0)),  
         auto.key = list(space = "right", points = FALSE, rectangles = TRUE))  

barchart(Order.Location ~ Product.Category, data,
         col = c("#FFD1DC", "#D6A8E6", "#F8C1B5", "#B9E1D4", "#B0D6F0"),  
         main = "Product Category by Order Location",   
         xlab = "Product Category",            
         ylab = "Order Location",                   
         scales = list(y = list(rot = 0)),  
         auto.key = list(space = "right", points = FALSE, rectangles = TRUE))  

#detecting age frequency
mean(data$Buyer.Age)
table(cut(data$Buyer.Age,breaks=seq(0,40,by=10)))

hist(data$Buyer.Age,
     xlab = "hwy",
     main = "Histogram of Buyer Age",
     breaks = seq(0,40,by=10)
)

# boxplots to detect potential outliers in buer age.
boxplot(data$Buyer.Age,
        ylab = "Buyer Age"
)

# controlling to extract the values of the potential outliers based on the IQR criterion 
boxplot.stats(data$Buyer.Age)$out

#controlling to extract the row number corresponding to these outliers:
out <- boxplot.stats(data$Buyer.Age)$out
out_row <- which(data$Buyer.Age %in% c(out))

#print all variables for these outliers:
View(data [out_row, ])
#####################################
#finding total sales outliers
mean(data$Total.Sales)
max(data$Total.Sales)

table(cut(data$Total.Sales,breaks=seq(0,900,by=100)))

hist(data$Total.Sales,
     xlab = "hwy",
     main = "Histogram of Total Sales",
     breaks = seq(0,900,by=100)
)

#boxplots to detect potential outliers.
boxplot(data$Total.Sales,
        ylab = "Total Sales"
)

# controling to extract the values of the potential outliers based on the IQR criterion 
boxplot.stats(data$Total.Sales)$out

#controling to extract the row number corresponding to these outliers:
out <- boxplot.stats(data$Total.Sales)$out
out_row <- which(data$Total.Sales %in% c(out))

#print all variables for these outliers:
View(data [out_row, ])

#The percentiles for outliers detection 

# With the percentiles method, all observations that lie outside the interval formed by the 2.5 and 97.5 percentiles will be 
# considered as potential outliers.

lower_bound <- quantile(data$Buyer.Age, 0.025)
upper_bound <- quantile(data$Buyer.Age, 0.975)


outlier_row <- which(data$Buyer.Age < lower_bound | data$Buyer.Age > upper_bound)

View(data[outlier_row, ])

#Decreasing percentage.
lower_bound <- quantile(data$Buyer.Age, 0.01)
upper_bound <- quantile(data$Buyer.Age, 0.99)

outlier_row <- which(data$Buyer.Age < lower_bound | data$Buyer.Age > upper_bound)

View(data[outlier_row, ])

############################################
#Percentages methof for total sales

lower_bound <- quantile(data$Total.Sales, 0.025)
upper_bound <- quantile(data$Total.Sales, 0.975)


outlier_row <- which(data$Total.Sales < lower_bound | data$Total.Sales > upper_bound)

View(data[outlier_row, ])


lower_bound <- quantile(data$Total.Sales, 0.01)
upper_bound <- quantile(data$Total.Sales, 0.99)

outlier_row <- which(data$Total.Sales < lower_bound | data$Total.Sales > upper_bound)

View(data[outlier_row, ])
###############

data$scaled.Total.Sales <- scale(data$Total.Sales)
View(data$scaled.Total.Sales)
summary(data$scaled.Total.Sales)

out_row <- which(data$scaled.Total.Sales > 3)

#print all variables for these outliers:
View(data [out_row, ])

#Replace outlier
lower_bound <- quantile(data$Total.Sales, 0.01)
upper_bound <- quantile(data$Total.Sales, 0.99)

outlier_row <- which(data$Total.Sales < lower_bound | data$Total.Sales > upper_bound)
data[outlier_row,]$Total.Sales <- median(data$Total.Sales)

View(data[outlier_row,])

###############################



disc_catSP<- discretize(data$Sales.Price, "frequency", breaks = 3, labels = c("Cheap", "Average", "Expensive"))
order(data$Sales.Price)
View(data[order(data$Sales.Price),])
data$Sales.Price2 <- disc_catSP
View(data)

######################################


#z score normalization for total sales
data.z <- scale(data$Total.Sales)

View(data.z)

#min-max normalization for Rating
data$Rating.rescaled <- rescale(data$Rating)

View(data)


# Categorical Variable Encoding 

#Label Encoding
#Transforming numeric from factor

transformed_data <- data


transformed_data$Buyer.Gender <- as.numeric(factor(data$Buyer.Gender, levels = unique(data$Buyer.Gender)))

transformed_data$Product.Category <- as.numeric(factor(transformed_data$Product.Category, levels = unique(transformed_data$Product.Category)))

transformed_data$Order.Location <- as.numeric(factor(transformed_data$Order.Location, levels = unique(transformed_data$Order.Location)))

View(transformed_data)

#7-)Clustering

fviz_nbclust(data.z, kmeans, method = "wss", k.max=12)

fviz_nbclust(data.z, kmeans, method = "wss", k.max=12) +
  geom_vline(xintercept = 4, linetype = 2)


# All of the data tranform to numeric
data_numeric <- data

# Controlling and transformation
data_numeric[] <- lapply(data_numeric, function(x) {
  if(is.factor(x) || is.character(x) || is.integer(x) || inherits(x, "Date") || is.logical(x)) {
    return(as.numeric(as.factor(x)))
  } else {
    return(x)
  }
})

#View and controlling
str(data_numeric)

cust_clustering <- kmeans(data_numeric, 100, nstart = 20)

cust_clustering$size

cust_cluster <- cust_clustering$cluster
table(cust_cluster)


#Hierarchical cluster
set.seed(123)

# Compute pairwise distance matrices
dist.res <- dist(data_numeric, method = "euclidean")

# Hierarchical clustering results
cust_Clustering <- hclust(dist.res, method = "ward.D")

# Visualization 
plot(cust_Clustering, labels = FALSE, hang = -1)

# Highlight clusters on the dendrogram 
rect.hclust(cust_Clustering, h = 100)

# Create a new dendrogram
plot(cust_Clustering, labels = FALSE, hang = -1)


rect.hclust(cust_Clustering, k = 4, border = 2:5)


cust_cluster <- cutree(cust_Clustering, k = 4) 
table(cust_cluster)




#Modeling for Rating Level C50 Model
#Target variable is Rating

RatingLevel <- discretize(data_numeric$Rating, "interval", 
                                breaks =5, labels = c("Terrible", "Low", "Average",
                                                      "Good", "Excellent"))
data_numeric$Rating<- RatingLevel

data_numeric<-data_numeric[-14]
View(data_numeric$Rating)

#####################################################
# split the data set to %70 training+ %30testing
install.packages("caTools")
library(caTools)
set.seed(123) #It catch random 123 point in data set
sample_data = sample.split(data_numeric$Rating, SplitRatio = 0.70)

train_data <- subset(data_numeric, sample_data == TRUE)
test_data <- subset(data_numeric, sample_data == FALSE)

View(train_data)
View(test_data)

prop.table(table(train_data$Rating))
prop.table(table(test_data$Rating))


#Controlling percentage of truth and error modeling 

rtree <- rpart(Rating ~ ., train_data)
rtree_pred <- predict(rtree, test_data, type = 'class')
cm<-confusionMatrix(rtree_pred, test_data$Rating)
cm$table
cm$byClass
View(cm$byClass)
cm$overall

test_accuracy <- round(cm$overall[1]*100, digits=2)
zeroR_accuracy <- round(cm$overall[5]*100, digits=2)

View(test_accuracy) #(100)
View(zeroR_accuracy)#(29.77)
#Training and testing data set has same names for variables and same number of columns

C5_model <- C5.0(train_data[-17], train_data$Rating) #I removed the 17. column(target variable) because of the dataset must have same features 
summary(C5_model)

test_data_no_target <- test_data[, -17]

C5_model_pred <- predict(C5_model, test_data_no_target)

print(C5_model_pred)

# C5.0 modeling decision tree
plot(C5_model)

#Testing


CrossTable(test_data_no_target$Rating, C5_model_pred,
           prop.chisq = FALSE, prop.c = FALSE, prop.r = FALSE,
           dnn = c('actual ', 'predicted'))

cm<-confusionMatrix(C5_model_pred, test_data$Rating)
cm$table
test_accuracy <- round(cm$overall[1]*100, digits=2)
zeroR_accuracy <- round(cm$overall[5]*100, digits=2)

#Savig the results xlsx file.
write.xlsx(cm$byClass, "CARTPredResults.xlsx")


summary(C5_model_pred)

cm$byClass
View(cm$byClass)

#Savig the results xlsx file.
write.xlsx(cm$byClass, "C5PredResults1.xlsx")
getwd()
#Random forest modeling
#rf_model <- randomForest(Rating ~ ., data = train_data)
#summary(rf_model)
#rf_pred <- predict(rf_model, test_data)

#cm <- confusionMatrix(rf_pred, test_data$Rating)
#cm$table
#test_accuracy <- round(cm$overall[1] * 100, digits = 2)
#zeroR_accuracy <- round(cm$overall[5] * 100, digits = 2)

#test_accuracy
#zeroR_accuracy
#write.xlsx(cm$byClass, "RandomForestPredResults.xlsx")
## First visualizations
#for (i in 1:5) {
#print(rf_model$trees[[i]])  # Random Forest i??indeki a??ac?? g??ster
  #plot(rf_model$trees[[i]], main = paste("Tree", i))
  #text(rf_model$trees[[i]], use.n = TRUE)}


