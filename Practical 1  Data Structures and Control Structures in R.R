# Practical 1 : Data Structures and Control Structures in R

# Q1) Write an R program that:
# 1.Takes two numeric values from user.
# 2.Performs all arithmetic operations (+, −, *, /, power, modulus).
# 3.Stores the results in a vector.
# 4.Displays maximum, minimum, and average of results.
# Solution:
  # Take input from user
  a <- as.numeric(readline("Enter first number: "))
b <- as.numeric(readline("Enter second number: "))

# Perform arithmetic operations
sum_val <- a + b
diff_val <- a - b
prod_val <- a * b
div_val <- a / b
power_val <- a ^ b
mod_val <- a %% b

# Store results in vector
results <- c(sum_val, diff_val, prod_val, div_val, power_val, mod_val)

# Display results
print("Results Vector:")
print(results)

# Maximum, Minimum, Average
print(paste("Maximum:", max(results)))
print(paste("Minimum:", min(results)))
print(paste("Average:", mean(results)))

# Q2) Generate 10 random numbers (1–100) and compute square root, round, ceiling, floor. Store in data frame.
# Solution:
  # Generate random numbers
  set.seed(123)
numbers <- sample(1:100, 10)

# Calculations
sqrt_val <- sqrt(numbers)
round_val <- round(sqrt_val, 2)
ceiling_val <- ceiling(sqrt_val)
floor_val <- floor(sqrt_val)

# Create data frame
df <- data.frame(
  Number = numbers,
  SquareRoot = sqrt_val,
  Rounded = round_val,
  Ceiling = ceiling_val,
  Floor = floor_val
)

print(df)

# Q3) Program for names:
# 1.Convert to uppercase
# 2.Count characters
# 3.Combine name and length
# Solution:
  # List of names
  names_list <- c("Rahul", "Amit", "Priya")

# Convert to uppercase
upper_names <- toupper(names_list)

# Count characters
lengths <- nchar(names_list)

# Combine into sentence
result <- paste(upper_names, "has", lengths, "characters")

print(result)

# Q4) Vector 1 to 200:
# 1.Find numbers divisible by 3 and 5
# 2.Calculate square root and square
# 3.Display in table format
# Solution:
  # Create vector
  numbers <- 1:200

# Divisible by 3 and 5
filtered <- numbers[numbers %% 3 == 0 & numbers %% 5 == 0]

# Calculations
sqrt_vals <- sqrt(filtered)
square_vals <- filtered^2

# Create table
table_result <- data.frame(
  Number = filtered,
  SquareRoot = sqrt_vals,
  Square = square_vals
)

print(table_result)

# Q5) Quadratic Equation Solver

Formula:
  ax² + bx + c = 0
# Discriminant: D = b² − 4ac
# Roots: (-b ± √D) / 2a

# Solution:
  # Input values
  a <- as.numeric(readline("Enter value of a: "))
b <- as.numeric(readline("Enter value of b: "))
c <- as.numeric(readline("Enter value of c: "))

# Discriminant
D <- b^2 - 4*a*c

# Check type of roots
if(D > 0){
  root1 <- (-b + sqrt(D)) / (2*a)
  root2 <- (-b - sqrt(D)) / (2*a)
  print("Real and Distinct Roots:")
  print(root1)
  print(root2)
  
} else if(D == 0){
  root <- -b / (2*a)
  print("Real and Equal Roots:")
  print(root)
  
} else {
  print("Complex Roots:")
  root1 <- (-b + sqrt(as.complex(D))) / (2*a)
  root2 <- (-b - sqrt(as.complex(D))) / (2*a)
  print(root1)
  print(root2)
}