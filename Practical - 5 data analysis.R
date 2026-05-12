# Assignment 5
# Data Visualization in R (Using ggplot2)

# Make sure you install and load ggplot2 first:
  
  install.packages("ggplot2")   # Run once
library(ggplot2)
# Q1) Basic ggplot Charts
# (a) Scatter Plot – Price vs Revenue
ggplot(sales_data, aes(x = Price, y = Revenue)) +
  geom_point() +
  labs(title = "Scatter Plot: Price vs Revenue",
       x = "Price",
       y = "Revenue")
# (b) Bar Chart – City
ggplot(sales_data, aes(x = City)) +
  geom_bar(fill = "blue") +
  labs(title = "Bar Chart: City Distribution",
       x = "City",
       y = "Count")
# (c) Histogram – Price
ggplot(sales_data, aes(x = Price)) +
  geom_histogram(binwidth = 5000, fill = "green", color = "black") +
  labs(title = "Histogram of Price",
       x = "Price",
       y = "Frequency")
# (d) Boxplot – Revenue by Category
ggplot(sales_data, aes(x = Category, y = Revenue)) +
  geom_boxplot(fill = "orange") +
  labs(title = "Boxplot: Revenue by Category",
       x = "Category",
       y = "Revenue")
# (e) Line Chart – Revenue by OrderID
ggplot(sales_data, aes(x = OrderID, y = Revenue)) +
  geom_line(color = "red") +
  labs(title = "Line Chart: Revenue by OrderID",
       x = "Order ID",
       y = "Revenue")
# Q2) Customized Visualization
# (a) Add Title
ggplot(sales_data, aes(x = Price, y = Revenue)) +
  geom_point() +
  ggtitle("Price vs Revenue Analysis")
# (b) Change Axis Labels
ggplot(sales_data, aes(x = Price, y = Revenue)) +
  geom_point() +
  labs(title = "Analysis",
       x = "Product Price",
       y = "Total Revenue")
# (c) Change Color of Bars
ggplot(sales_data, aes(x = City)) +
  geom_bar(fill = "purple") +
  labs(title = "City Count")
# (d) Change Theme Style
ggplot(sales_data, aes(x = City)) +
  geom_bar(fill = "skyblue") +
  theme_minimal() +
  labs(title = "City Distribution with Minimal Theme")

# Other themes:
  theme_classic()
  theme_dark()
# (e) Rotate X-Axis Labels
ggplot(sales_data, aes(x = Product)) +
  geom_bar(fill = "steelblue") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Product Distribution")
# Q3) Multi-Variable Visualization
# (a) Price vs Revenue Colored by Category
ggplot(sales_data, aes(x = Price, y = Revenue, color = Category)) +
  geom_point() +
  labs(title = "Price vs Revenue by Category")
# (b) Price vs Quantity Colored by Category
ggplot(sales_data, aes(x = Price, y = Quantity, color = Category)) +
  geom_point() +
  labs(title = "Price vs Quantity by Category")
# (c) Revenue vs Discount
ggplot(sales_data, aes(x = Discount, y = Revenue)) +
  geom_point(color = "darkgreen") +
  labs(title = "Revenue vs Discount")
# (d) Top Cities by Revenue
city_rev <- aggregate(Revenue ~ City, sales_data, sum)

ggplot(city_rev, aes(x = City, y = Revenue)) +
  geom_bar(stat = "identity", fill = "blue") +
  labs(title = "Total Revenue by City")
# (e) Top Products by Sales
product_rev <- aggregate(Revenue ~ Product, sales_data, sum)

ggplot(product_rev, aes(x = Product, y = Revenue)) +
  geom_bar(stat = "identity", fill = "red") +
  labs(title = "Revenue by Product")
# Q4) Analysis Charts
# (a) Number of Orders per City
ggplot(sales_data, aes(x = City)) +
  geom_bar(fill = "cyan") +
  labs(title = "Orders per City")
# (b) Quantity vs Revenue
ggplot(sales_data, aes(x = Quantity, y = Revenue)) +
  geom_point() +
  labs(title = "Quantity vs Revenue")
# (c) Distribution of Quantity
ggplot(sales_data, aes(x = Quantity)) +
  geom_histogram(binwidth = 1, fill = "pink") +
  labs(title = "Quantity Distribution")
# (d) Histogram by Category
ggplot(sales_data, aes(x = Revenue, fill = Category)) +
  geom_histogram(binwidth = 10000, position = "dodge") +
  labs(title = "Revenue Distribution by Category")
# Q5) Box Plot & Facet
# (a) Revenue by Category
ggplot(sales_data, aes(x = Category, y = Revenue)) +
  geom_boxplot() +
  labs(title = "Revenue by Category")
# (b) Faceted Chart
ggplot(sales_data, aes(x = Product)) +
  geom_bar() +
  facet_wrap(~Category) +
  labs(title = "Product Count by Category")