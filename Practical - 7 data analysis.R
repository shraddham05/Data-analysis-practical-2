# ASSIGNMENT NO. 7 Correlation, Probability Distributions & Univariate Analysis in R
# PART 1: Create Dataset
set.seed(123)

data <- data.frame(
  ID = 1:100,
  Age = sample(18:60, 100, replace=TRUE),
  Income = sample(20000:100000, 100, replace=TRUE),
  SpendingScore = sample(1:100, 100, replace=TRUE),
  Purchase = sample(c("Yes","No"), 100, replace=TRUE),
  Region = sample(c("North","South","East","West"), 100, replace=TRUE)
)

write.csv(data, "analysis_data.csv", row.names=FALSE)

install.packages("writexl")  # Run once
library(writexl)
write_xlsx(data, "analysis_data.xlsx")

# 1) Retail Income vs Spending Strategy
 # Pearson Correlation
cor(data$Income, data$SpendingScore)

Interpretation:
  #Value close to +1 → strong positive relation
  #Value close to -1 → strong negative relation

# Significance Test
cor.test(data$Income, data$SpendingScore)

# If p < 0.05 → Significant relationship

 #Normal Distribution (Using Income)
rnorm(100, mean(data$Income), sd(data$Income))
# One-Sample T-Test (H0: Mean = 50000)
t.test(data$Income, mu = 50000)

#If p < 0.05 → Mean income differs from ₹50,000

# Binomial Test (Purchase Rate)
  binom.test(sum(data$Purchase=="Yes"), nrow(data), p=0.5)

# If p < 0.05 → Purchase rate differs from 50%

# 2) Customer Segmentation Strategy
#Correlation Matrix
cor(data[, c("Age","Income","SpendingScore")])
# Strongest Relationship

#Check highest absolute value in matrix.

# Normal Distribution (SpendingScore)
rnorm(100, mean(data$SpendingScore), sd(data$SpendingScore))
# T-Test (SpendingScore = 60)
t.test(data$SpendingScore, mu = 60)
# Kruskal-Wallis Test
kruskal.test(SpendingScore ~ Region, data=data)

# 3) Financial Risk Assessment
# Correlation
cor(data$Income, data$SpendingScore)
# Significance
cor.test(data$Income, data$SpendingScore)
# Poisson Distribution
rpois(50, lambda = 5)
# T-Test (Income = 40000)
t.test(data$Income, mu=40000)
# Binomial Test (60% Safe Customers)
binom.test(60, 100, p=0.6)

# 4) Product Demand Forecasting
# Spearman Correlation
cor(data$Age, data$Income, method="spearman")
# Explanation:
  
 # Used when relationship is monotonic (not strictly linear).

# Binomial Distribution
rbinom(50, 10, 0.5)
# T-Test (Age = 35)
t.test(data$Age, mu=35)
# Chi-Square GOF
chisq.test(table(data$Region))

# 5) Customer Satisfaction Modeling
# Pearson Correlation
cor(data$Income, data$SpendingScore)
# Spearman Correlation
cor(data$Income, data$SpendingScore, method="spearman")
# Normal Distribution
rnorm(100, mean(data$SpendingScore), sd(data$SpendingScore))
# T-Test (Mean = 55)
t.test(data$SpendingScore, mu=55)
# Wilcoxon Test
wilcox.test(data$Age, data$SpendingScore)

# 6) Sales Probability Analysis
# Binary Correlation
data$PurchaseBinary <- ifelse(data$Purchase=="Yes",1,0)
cor(data$PurchaseBinary, data$Income)
# Binomial Distribution
rbinom(50, 10, 0.5)
# Binomial Test
binom.test(sum(data$Purchase=="Yes"), nrow(data), p=0.5)
# T-Test (Income = 55000)
t.test(data$Income, mu=55000)
# Chi-Square Test
chisq.test(table(data$Purchase))

# 7) Strategic Business Decision Model
# Correlation Matrix
cor(data[, c("Age","Income","SpendingScore")])
# Strongest Predictor

# Check highest absolute correlation with SpendingScore.

# Poisson Distribution
rpois(50, lambda=10)
# T-Test (Income = 60000)
t.test(data$Income, mu=60000)
# Kruskal-Wallis (Age across Regions)
kruskal.test(Age ~ Region, data=data)