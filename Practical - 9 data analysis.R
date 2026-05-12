# Load required libraries
library(readxl)
library(methods)

# Load the dataset (adjust path as needed)
data <- read_excel("oop_customer_data.xlsx")
head(data)

## Q1) Customer Object Modeling (S3 System)


# 1. Create S3 class "Customer" using first row
cust1 <- list(
  name = data$Name[1],
  age = data$Age[1],
  income = data$Income[1],
  membership = data$Membership[1]
)
class(cust1) <- "Customer"

# 2. Custom print method
print.Customer <- function(x) {
  cat("Customer Details:\n")
  cat("Name:", x$name, "\n")
  cat("Age:", x$age, "\n")
  cat("Income:", x$income, "\n")
  cat("Membership:", x$membership, "\n")
}

# 3. Display customer details
print(cust1)

# 4. Modify attribute
cust1$income <- 75000
print(cust1)

## Q2) Advanced Customer Class (S4 System)

# 1. Define S4 class with validation
setClass("Customer",
         slots = list(
           name = "character",
           age = "numeric",
           income = "numeric",
           membership = "character"
         ),
         validity = function(object) {
           if(object@age < 18 || object@age > 100) {
             return("Age must be between 18 and 100")
           }
           if(object@income < 0) {
             return("Income cannot be negative")
           }
           return(TRUE)
         }
)

# 2. Create object from first row
cust_s4 <- new("Customer",
               name = as.character(data$Name[1]),
               age = as.numeric(data$Age[1]),
               income = as.numeric(data$Income[1]),
               membership = as.character(data$Membership[1]))

# 3. Show method
setMethod("show", "Customer",
          function(object) {
            cat("Customer Details:\n")
            cat("Name:", object@name, "\n")
            cat("Age:", object@age, "\n")
            cat("Income:", object@income, "\n")
            cat("Membership:", object@membership, "\n")
          })


## Q3) Object Referencing and Copy Behavior

# 1. Assign dataset to new variable
original_data <- data
copy_data <- original_data

# 2. Modify one column in copied dataset
copy_data$Age[1] <- 99

# 3. Check if original dataset changes
cat("Original Age[1]:", original_data$Age[1], "\n")
cat("Copy Age[1]:", copy_data$Age[1], "\n")

# 4. Compare objects
identical(original_data, copy_data)
all.equal(original_data, copy_data)

## Q4) Memory Optimization Study

# 1. Create large object (repeat dataset)
large_data <- do.call("rbind", replicate(1000, data, simplify = FALSE))

# 2. Check memory usage
cat("Original data size:", format(object.size(data), units = "MB"), "\n")
cat("Large data size:", format(object.size(large_data), units = "MB"), "\n")

# 3. Remove unnecessary objects
rm(large_data)
gc()

# 4. Check memory after cleanup
cat("Memory after cleanup:\n")
print(gc())

## Q5) List-Based Customer Object System

# 1. Convert dataset into list of customers
customer_list <- lapply(1:nrow(data), function(i) {
  cust <- list(
    name = data$Name[i],
    age = data$Age[i],
    income = data$Income[i],
    membership = data$Membership[i]
  )
  class(cust) <- "Customer"
  return(cust)
})

names(customer_list) <- data$Name

# 2. Access nested values
customer_list[[1]]$income
customer_list[["FirstCustomer"]]$age  # if names exist

# 3. Modify one customer's data
customer_list[[1]]$income <- 100000

# 4. Print structure
str(customer_list[1:3], max.level = 2)

# Test print method on list element
print(customer_list[[1]])

## Q6) Class Inspection and Documentation

# 1. Check class of dataset
class(data)

# 2. Inspect structure
str(data)

# 3. Extract attributes
attributes(data)

# 4. Summary overview
summary(data)

# Additional inspections
cat("Column classes:\n")
sapply(data, class)

cat("\nData dimensions:", dim(data), "\n")
```

## Q7) S4 Slot Manipulation

# 1. Create S4 class "SpendingProfile"
setClass("SpendingProfile",
         slots = list(
           spending_score = "numeric",
           income = "numeric",
           customer_id = "character"
         )
)

# 2. Create object using dataset values (assuming SpendingScore column exists)
# If not, create sample data
if(!"SpendingScore" %in% names(data)) {
  data$SpendingScore <- runif(nrow(data), 0, 100)
}

sp1 <- new("SpendingProfile",
           spending_score = data$SpendingScore[1],
           income = data$Income[1],
           customer_id = as.character(data$Name[1]))

# 3. Access slots
sp1@income
sp1@spending_score

# 4. Modify slot values
sp1@spending_score <- 85.5
sp1

# 5. Validation
validObject(sp1)
```

## Q8) Advanced Data Structure Integration

# 1. Create nested list containing dataset and summary
nested_structure <- list(
  raw_data = data,
  summary_stats = list(
    avg_age = mean(data$Age, na.rm = TRUE),
    avg_income = mean(data$Income, na.rm = TRUE),
    total_customers = nrow(data)
  ),
  metadata = list(
    created = Sys.time(),
    source = "oop_customer_data.xlsx"
  )
)

# 2. Access inner elements
nested_structure$raw_data$Income[1]
nested_structure$summary_stats$avg_income

# 3. Modify nested structure
nested_structure$summary_stats$avg_age <- median(data$Age, na.rm = TRUE)

# 4. Apply class to nested object
class(nested_structure) <- "CustomerAnalysis"

# 5. Display structure
str(nested_structure, max.level = 3)

## Q9) Object-Oriented Data Analysis

# 1. Convert dataset into S3 object
class(data) <- c("CustomerData", class(data))

# 2. Create function to calculate average income
avg_income <- function(obj) {
  if(inherits(obj, "CustomerData")) {
    mean(obj$Income, na.rm = TRUE)
  } else {
    mean(obj, na.rm = TRUE)
  }
}

# 3. Apply function to object
avg_income(data)

# 4. Extend object with new attribute
data$income_category <- ifelse(data$Income > median(data$Income), "High", "Low")

# 5. Validate object consistency
summary(data$Income)
table(data$income_category)

## Q10) Enterprise-Level Object System Design

# S3 Version
create_s3_customers <- function(df) {
  customers_s3 <- lapply(1:nrow(df), function(i) {
    cust <- list(
      name = df$Name[i],
      age = df$Age[i],
      income = df$Income[i]
    )
    class(cust) <- "EnterpriseCustomer"
    cust
  })
  return(customers_s3)
}

customers_s3 <- create_s3_customers(data)

# S4 Version
setClass("EnterpriseCustomerS4",
         slots = list(
           name = "character",
           age = "integer",
           income = "numeric",
           id = "integer"
         )
)

customers_s4 <- lapply(1:nrow(data), function(i) {
  new("EnterpriseCustomerS4",
      name = as.character(data$Name[i]),
      age = as.integer(data$Age[i]),
      income = as.numeric(data$Income[i]),
      id = i)
})

# Summary method for both
summary.EnterpriseCustomer <- function(obj_list) {
  incomes <- sapply(obj_list, function(x) x$income)
  cat("S3 Summary:\n")
  cat("Avg Income:", mean(incomes, na.rm = TRUE), "\n")
  cat("Customer Count:", length(obj_list), "\n")
}

setMethod("summary", "EnterpriseCustomerS4",
          function(object) {
            cat("S4 Summary for", object@name, ":\n")
            cat("Income:", object@income, "\n")
          }
)

# Compare
cat("=== S3 vs S4 Comparison ===\n")
cat("S3 - Flexible, simple, no validation\n")
cat("S4 - Strict typing, validation, better for enterprise\n")

summary.EnterpriseCustomer(customers_s3[1:3])
summary(customers_s4[[1]])

## Summary Table: S3 vs S4

cat("\n=== OOP Systems Comparison ===\n")
comparison <- data.frame(
  Feature = c("Structure", "Validation", "Flexibility", "Performance", "Use Case"),
  S3 = c("Informal", "None", "High", "Faster", "Quick prototyping"),
  S4 = c("Formal", "Strong", "Lower", "Slower", "Enterprise systems")
)
print(comparison)
