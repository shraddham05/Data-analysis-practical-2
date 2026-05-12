# ASSIGNMENT NO. 8 Working with CSV and Excel Files in R
# Load Required Package
install.packages("readxl")   # Run once
library(readxl)
# 1) Retail Sales Analysis (sales.csv)
# (a) Load Dataset & Display First 10 Records
sales <- read.csv("sales.csv")
head(sales, 10)
# (b) Total Revenue for Each Product

# (Assuming Revenue column exists)

aggregate(Revenue ~ Product, sales, sum)
# (c) Top 5 Products with Highest Revenue
product_revenue <- aggregate(Revenue ~ Product, sales, sum)
product_revenue[order(-product_revenue$Revenue), ][1:5, ]
# (d) Filter Quantity > 50
subset(sales, Quantity > 50)
# (e) Average Product Price by Category
aggregate(Price ~ Category, sales, mean)

# 2) E-Commerce Customer Analysis (customers.csv)
#(a) Load Dataset
customers <- read.csv("customers.csv")
head(customers, 10)
#(b) Average Purchase Amount
mean(customers$PurchaseAmount)
#(c) Customers Above Average Purchase
avg_value <- mean(customers$PurchaseAmount)
subset(customers, PurchaseAmount > avg_value)
#(d) Count Male and Female Customers
table(customers$Gender)
#(e) Create Age Groups
customers$AgeGroup <- ifelse(customers$Age < 25, "Youth",
                             ifelse(customers$Age <= 50, "Adult", "Senior"))
#(f) Top 10 Highest Spending Customers
customers[order(-customers$PurchaseAmount), ][1:10, ]

# Q3) Banking Transaction Analysis (transactions.csv)
#(a) Load Dataset
transactions <- read.csv("transactions.csv")
head(transactions, 10)
#(b) Total Deposits
sum(transactions$Amount[transactions$Type == "Deposit"])
#(c) Total Withdrawals
sum(transactions$Amount[transactions$Type == "Withdrawal"])
#(d) Transactions > 10000
subset(transactions, Amount > 10000)
#(e) Average Transaction Amount
mean(transactions$Amount)
#(f) Count Transactions by Type
table(transactions$Type)

# Q4) Healthcare Patient Dataset (patients.csv)
#(a) Load Dataset
patients <- read.csv("patients.csv")
head(patients, 10)
#(c) Fever (>37°C)
subset(patients, Temperature > 37)
#(d) Average Age
mean(patients$Age)
#(e) Max & Min Blood Pressure
max(patients$BloodPressure)
min(patients$BloodPressure)
#(f) Patients Above 60
length(which(patients$Age > 60))

# Q5) Student Performance Dataset (students.csv)
#(a) Load Dataset
students <- read.csv("students.csv")
head(students, 10)
#(b) Students Scoring Above 80
subset(students, Marks > 80)
#(c) Average Marks by Subject
aggregate(Marks ~ Subject, students, mean)
#(d) Top Scoring Student
students[which.max(students$Marks), ]
#(e) Students Who Failed (Marks < 40)
subset(students, Marks < 40)
#(f) Count Students per Subject
table(students$Subject)

# Q6) Social Media Analytics (posts.csv)
#(a) Load Dataset
posts <- read.csv("posts.csv")
head(posts, 10)
#(b) Total Engagement per Post

#(Assuming Likes + Comments + Shares)

posts$Engagement <- posts$Likes + posts$Comments + posts$Shares
#(c) Posts with Engagement > 500
subset(posts, Engagement > 500)
#(d) Most Liked Post
posts[which.max(posts$Likes), ]
#(e) Average Engagement
mean(posts$Engagement)
#(f) Low Engagement (<100)
subset(posts, Engagement < 100)