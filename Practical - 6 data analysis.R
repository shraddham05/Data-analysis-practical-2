# ASSIGNMENT NO. 6 Data Aggregation, Frequency Tables, Cross-Tabulation & Chi-Square Test in R
# PART 1: Create Dataset
 set.seed(123)

# data <- data.frame(
  #CustomerID = 1:100,
  #Gender = sample(c("Male", "Female"), 100, replace=TRUE),
  #Region = sample(c("North", "South", "East", "West"), 100, replace=TRUE),
  #Purchase = sample(c("Yes", "No"), 100, replace=TRUE),
  #Amount = sample(1000:10000, 100, replace=TRUE))

# Save files
 write.csv(data, "customer_data.csv", row.names=FALSE)
 install.packages("writexl")   # Run once
 library(writexl)
# write_xlsx(data, "customer_data.xlsx")
  # 1) Sales Performance Analysis
   #(a) Total Sales by Region
    aggregate(Amount ~ Region, data, sum)
   #(b) Average Sales per Gender
    aggregate(Amount ~ Gender, data, mean)
   #(c) Frequency of Purchases
    table(data$Purchase)
   #(d) Cross-Tab: Region vs Purchase
    table(data$Region, data$Purchase)
   #(e) Chi-Square Test
    chisq.test(table(data$Region, data$Purchase))
    
# 2) Customer Segmentation
 #(a) Count Customers by Region
  table(data$Region)
 #(b) Average Purchase by Region (tapply)
  tapply(data$Amount, data$Region, mean)
 #(c) Frequency of Gender
  table(data$Gender)
 #(d) Cross-Tab: Gender vs Region
  table(data$Gender, data$Region)
 #(e) Chi-Square Test
  chisq.test(table(data$Gender, data$Region))
  
# 3) Purchase Pattern Analysis
 #(a) Total Purchase Amount
  sum(data$Amount)
 #(b) Row-Wise Sum (apply)
  numeric_data <- data[, c("CustomerID", "Amount")]
  apply(numeric_data, 1, sum)
 #(c) Frequency of Purchase
  table(data$Purchase)
 #(d) Cross-Tab: Purchase vs Region
  table(data$Purchase, data$Region)
 #(e) Chi-Square Test
  chisq.test(table(data$Purchase, data$Region))
  
# 4) High-Value Customer Analysis
#(a) Filter Amount > 5000
high_value <- subset(data, Amount > 5000)
#(b) Mean Purchase of Filtered Group
mean(high_value$Amount)
#(c) Frequency of Region (Filtered)
table(high_value$Region)
#(d) Cross-Tab: Gender vs Purchase (Filtered)
table(high_value$Gender, high_value$Purchase)
#(e) Chi-Square Test (Filtered)
chisq.test(table(high_value$Gender, high_value$Purchase))

#5) Business Decision Analysis
#(a) Total Revenue
sum(data$Amount)
#(b) Average Revenue per Region
aggregate(Amount ~ Region, data, mean)
#(c) Frequency Distribution of Regions
table(data$Region)
#(d) Cross-Tab: Region vs Purchase
table(data$Region, data$Purchase)
#(e) Statistical Inference
chisq.test(table(data$Region, data$Purchase))