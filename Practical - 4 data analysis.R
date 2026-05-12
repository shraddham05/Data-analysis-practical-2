# ASSIGNMENT NO. 4 Data Management and Manipulation in R
# First Load Required Package
 install.packages("readxl")   # Run once
 library(readxl)
# 1) Importing and Exploring Data
 # (a) Import CSV and Excel
# Import CSV
sales_data <- read.csv("sales_data.csv")

# Import Excel
sales_data_Excel <- read_excel("sales_data.xlsx")
# (b) Display First 10 Rows
head(sales_data, 10)
# (c) Display Last 10 Rows
tail(sales_data, 10)
# (d) Check Structure
str(sales_data)
# (e) Summary Statistics
summary(sales_data)

# 2) Exporting Data
# (a) Export to CSV
write.csv(sales_data, "output_data.csv", row.names = FALSE)
# (b) Export to Excel
 install.packages("writexl")   # Run once
 library(writexl)

write_xlsx(sales_data, "output_data.xlsx")
# (c) Export Only Electronics Category
  electronics_data <- subset(sales_data, Category == "Electronics")

write.csv(electronics_data, "electronics_data.csv", row.names = FALSE)
# (d) Export Customers from Pune
  pune_data <- subset(sales_data, City == "Pune")

write.csv(pune_data, "pune_customers.csv", row.names = FALSE)
# (e) Export Top 20 Rows
  top20 <- head(sales_data, 20)

write.csv(top20, "top20_data.csv", row.names = FALSE)

# 3) Modifying Data & Subset Creation
 # (1) Create Profit Column
  sales_data$Profit <- sales_data$Revenue * 0.20
 # (2) Rename FinalAmount Column
   names(sales_data)[names(sales_data) == "FinalAmount"] <- "TotalAmount"
 # (3) Remove DiscountAmount Column
    sales_data$DiscountAmount <- NULL
 # (4) Add Tax Column (18%)
  sales_data$Tax <- sales_data$Revenue * 0.18
 # (5) Select Orders with Quantity > 5
  subset(sales_data, Quantity > 5)
  
# 4) Column Selection
  # (1) Select CustomerName and Product
   sales_data[, c("CustomerName", "Product")]
  # (2) Select First 5 Columns
   sales_data[, 1:5]
  # (3) Select Numeric Columns
   sales_data[, sapply(sales_data, is.numeric)]
  # (4) Remove Discount Column
   sales_data$Discount <- NULL
  # (5) Select Specific Columns Using Index

# Example: Select columns 2, 4, and 6
  sales_data[, c(2,4,6)]
  
# 5) Sorting Data & Aggregation
  # (1) Sort by City Alphabetically
   sales_data[order(sales_data$City), ]
  # (2) Sort by City and Revenue
   sales_data[order(sales_data$City, -sales_data$Revenue), ]
  # (3) Average Price by City
   aggregate(Price ~ City, sales_data, mean)
  # (4) Maximum Order Value by City
   aggregate(Revenue ~ City, sales_data, max)
  # (5) Total Quantity Sold by City
   aggregate(Quantity ~ City, sales_data, sum)