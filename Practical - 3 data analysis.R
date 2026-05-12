# Practical 3 :Advanced Data Manipulation Techniques in R (Using Base R & dplyr)

# First Create Dataset (Given in Question)
set.seed(123)

sales_data <- data.frame(
  OrderID = 1:200,
  CustomerName = sample(c("Rahul","Amit","Priya","Neha","Arjun","Sneha","Rohit","Kiran"),
                        200, replace=TRUE),
  City = sample(c("Pune","Mumbai","Delhi","Bangalore","Hyderabad"),
                200, replace=TRUE),
  Product = sample(c("Laptop","Mobile","Tablet","Shoes","Watch"),
                   200, replace=TRUE),
  Category = sample(c("Electronics","Fashion"),
                    200, replace=TRUE),
  Quantity = sample(1:10,200,replace=TRUE),
  Price = sample(seq(500,50000,500),200,replace=TRUE),
  Discount = sample(c(0,5,10,15,20),200,replace=TRUE),
  PaymentMethod = sample(c("Cash","Card","UPI"),200,replace=TRUE)
)

# Creating required columns
sales_data$Revenue <- sales_data$Quantity * sales_data$Price
sales_data$DiscountAmount <- sales_data$Revenue * sales_data$Discount/100
sales_data$FinalAmount <- sales_data$Revenue - sales_data$DiscountAmount

# 1) Recoding, Sorting & New Variables
# (a) Create OrderSize (Small, Medium, Large)
sales_data$OrderSize <- ifelse(sales_data$Quantity <= 3, "Small",
                               ifelse(sales_data$Quantity <= 7, "Medium", "Large"))
# (b) Sort by Quantity (Descending)
sales_data[order(-sales_data$Quantity), ]
# (c) Sort by City and Revenue
sales_data[order(sales_data$City, -sales_data$Revenue), ]
# (d) Create Tax Column (18%)
sales_data$Tax <- sales_data$FinalAmount * 0.18
# (e) Create TotalBill Column
sales_data$TotalBill <- sales_data$FinalAmount + sales_data$Tax

# 2) Using dplyr (select & filter)
# Load Package
install.packages("dplyr")   # Run once
library(dplyr)
# (a) Select CustomerName & Product
sales_data %>% select(CustomerName, Product)
# (b) Select Numeric Columns
sales_data %>% select(where(is.numeric))
# (c) Remove Discount Column
sales_data %>% select(-Discount)
# (d) Filter Pune Customers
sales_data %>% filter(City == "Pune")
# (e) Filter Price > 20000 AND Quantity > 5
sales_data %>% 
  filter(Price > 20000 & Quantity > 5)

# 3) Using mutate() and arrange()
# (a) Create Tax
sales_data <- sales_data %>%
  mutate(Tax = FinalAmount * 0.18)
# (b) Create Profit Variable (20%)
sales_data <- sales_data %>%
  mutate(Profit = FinalAmount * 0.20)
# (c) Create OrderCategory
sales_data <- sales_data %>%
  mutate(OrderCategory = ifelse(FinalAmount > 100000, "High",
                                ifelse(FinalAmount > 50000, "Medium", "Low")))
# (d) Create DiscountCategory
sales_data <- sales_data %>%
  mutate(DiscountCategory = ifelse(Discount > 10, "High Discount", "Normal"))
# (e) Create PaymentType Variable
sales_data <- sales_data %>%
  mutate(PaymentType = ifelse(PaymentMethod == "Cash",
                              "Offline", "Online"))
# (f) Sort by Revenue Descending
sales_data %>%
  arrange(desc(Revenue))

# 4) Using group_by() & summarise()
# (a) Total Revenue by City
sales_data %>%
  group_by(City) %>%
  summarise(TotalRevenue = sum(Revenue))
# (b) Average Price by Product
sales_data %>%
  group_by(Product) %>%
  summarise(AveragePrice = mean(Price))
# (c) Total Quantity by Product
sales_data %>%
  group_by(Product) %>%
  summarise(TotalQuantity = sum(Quantity))
# (d) Maximum Revenue by City
sales_data %>%
  group_by(City) %>%
  summarise(MaxRevenue = max(Revenue))
# (e) Minimum Revenue by Product
sales_data %>%
  group_by(Product) %>%
  summarise(MinRevenue = min(Revenue))

# 5) Customer Analysis
# (1) Count Orders per Customer
  sales_data %>%
  group_by(CustomerName) %>%
  summarise(OrderCount = n())
# (2) Total Revenue per Customer
sales_data %>%
  group_by(CustomerName) %>%
  summarise(TotalRevenue = sum(Revenue))
# (3) Average Order Value
sales_data %>%
  group_by(CustomerName) %>%
  summarise(AverageOrderValue = mean(Revenue))
# (4) Top Customer
  sales_data %>%
  group_by(CustomerName) %>%
  summarise(TotalRevenue = sum(Revenue)) %>%
  arrange(desc(TotalRevenue)) %>%
  head(1)
# (5) Sort Customers by Revenue
  sales_data %>%
  group_by(CustomerName) %>%
  summarise(TotalRevenue = sum(Revenue)) %>%
  arrange(desc(TotalRevenue))
