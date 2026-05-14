# ASSIGNMENT 9: S3 and S4 Classes, R Objects and References
# ============================================================

# Dataset for OOP assignments
set.seed(123)
oop_data <- data.frame(
  CustomerID  = 1:50,
  Age         = sample(18:65, 50, replace=TRUE),
  Income      = sample(20000:100000, 50, replace=TRUE),
  SpendingScore = sample(1:100, 50, replace=TRUE),
  Membership  = sample(c("Gold","Silver","Bronze"), 50, replace=TRUE)
)


# Q1: Customer Object Modeling (S3 System)
# 1. Create S3 class from first row
cust_obj <- as.list(oop_data[1, ])
class(cust_obj) <- "Customer"

# 2. Attributes already assigned (Age, Income, Membership from data)
cat("Age:", cust_obj$Age, "| Income:", cust_obj$Income, "| Membership:", cust_obj$Membership, "\n")

# 3. Custom print method
print.Customer <- function(x, ...) {
  cat("=== Customer Record ===\n")
  cat("Customer ID :", x$CustomerID, "\n")
  cat("Age         :", x$Age, "\n")
  cat("Income      :", x$Income, "\n")
  cat("Membership  :", x$Membership, "\n")
  cat("SpendingScore:", x$SpendingScore, "\n")
}
print(cust_obj)

# 4. Extract details
cat("Income accessed directly:", cust_obj$Income, "\n")

# 5. Modify attribute
cust_obj$Income <- 75000
cat("Updated Income:", cust_obj$Income, "\n")


# Q2: Advanced Customer Class (S4 System)
# 1. Define S4 class
setClass("CustomerS4",
         slots = list(
           CustomerID    = "numeric",
           Age           = "numeric",
           Income        = "numeric",
           SpendingScore = "numeric",
           Membership    = "character"
         )
)

# 2. Create object from dataset row
row2 <- oop_data[2, ]
cust_s4 <- new("CustomerS4",
               CustomerID    = row2$CustomerID,
               Age           = row2$Age,
               Income        = row2$Income,
               SpendingScore = row2$SpendingScore,
               Membership    = as.character(row2$Membership)
)

# 3. Show method
setMethod("show", "CustomerS4", function(object) {
  cat("=== S4 Customer ===\n")
  cat("ID         :", object@CustomerID, "\n")
  cat("Age        :", object@Age, "\n")
  cat("Income     :", object@Income, "\n")
  cat("Score      :", object@SpendingScore, "\n")
  cat("Membership :", object@Membership, "\n")
})
cust_s4  # calls show()


# Q3: Object Referencing and Copy Behavior
# 1. Assign dataset to new variable
data_copy <- oop_data

# 2. Modify a column in the copy
data_copy$Age[1] <- 99

# 3. Check if original changed
cat("Original Age[1]:", oop_data$Age[1], "\n")
cat("Copy Age[1]    :", data_copy$Age[1], "\n")
cat("Conclusion: R uses copy-on-modify — original is unchanged.\n")

# 4. Use identical() to compare
cat("Are they identical?", identical(oop_data, data_copy), "\n")


# Q4: Memory Optimization Study
# 1. Create large object
large_obj <- oop_data

# 2. Check memory
cat("Object size:", format(object.size(large_obj), units="Kb"), "\n")

# 3. Remove unnecessary objects
temp_var <- 1:10000
rm(temp_var)

# 4. Garbage collection
gc_result <- gc()
print(gc_result)


# Q5: List-Based Customer Object System
# 1. Convert dataset to list of customers
customer_list <- lapply(1:nrow(oop_data), function(i) {
  obj <- as.list(oop_data[i, ])
  class(obj) <- "Customer"
  obj
})

# 2. S3 class already assigned above

# 3. Access nested values (e.g., 3rd customer's Income)
cat("Customer 3 Income:", customer_list[[3]]$Income, "\n")

# 4. Modify one customer's data
customer_list[[3]]$Income <- 80000
cat("Updated Customer 3 Income:", customer_list[[3]]$Income, "\n")

# 5. Print structure
str(customer_list[[1]])


# Q6: Class Inspection and Documentation
# 1. Check class
cat("Class:", class(oop_data), "\n")

# 2. Inspect structure
str(oop_data)

# 3. Extract attributes
print(attributes(oop_data))

# 4. Summary overview
summary(oop_data)


# Q7: S4 Slot Manipulation
# 1. Create S4 class SpendingProfile
setClass("SpendingProfile",
         slots = list(
           SpendingScore = "numeric",
           Income        = "numeric"
         )
)

# 2 & 3. Create object using dataset values
sp_obj <- new("SpendingProfile",
              SpendingScore = oop_data$SpendingScore[1],
              Income        = oop_data$Income[1]
)

# 4. Access slots
cat("SpendingScore:", sp_obj@SpendingScore, "\n")
cat("Income       :", sp_obj@Income, "\n")

# 5. Modify and validate
sp_obj@Income <- 90000
cat("Updated Income:", sp_obj@Income, "\n")
isVirtualClass("SpendingProfile")   # validate class exists


# Q8: Advanced Data Structure Integration
# 1. Create nested list
nested_data <- list(
  raw_data  = oop_data,
  summary   = summary(oop_data),
  row_count = nrow(oop_data)
)

# 2. Access inner elements
cat("Row count:", nested_data$row_count, "\n")
print(head(nested_data$raw_data, 3))

# 3. Modify nested structure
nested_data$description <- "OOP Customer Dataset"

# 4. Apply class
class(nested_data) <- "DataPackage"

# 5. Display structure
str(nested_data)


# Q9: Object-Oriented Data Analysis
# 1. Convert dataset to S3 object
analysis_obj <- oop_data
class(analysis_obj) <- c("CustomerAnalysis", "data.frame")

# 2. Function to calculate average income
calc_avg_income <- function(obj) {
  UseMethod("calc_avg_income")
}
calc_avg_income.CustomerAnalysis <- function(obj) {
  mean(obj$Income)
}

# 3. Apply function
cat("Average Income:", calc_avg_income(analysis_obj), "\n")

# 4. Extend object with new attribute
attr(analysis_obj, "analysis_date") <- Sys.Date()
cat("Analysis Date:", as.character(attr(analysis_obj, "analysis_date")), "\n")

# 5. Validate consistency
cat("Is data frame:", is.data.frame(analysis_obj), "\n")
cat("Class:", class(analysis_obj), "\n")


# Q10: Enterprise-Level Object System Design
# 1. S3 version
s3_obj <- oop_data
class(s3_obj) <- "EnterpriseData"

# 2. S4 version
setClass("EnterpriseDataS4",
         slots = list(
           data   = "data.frame",
           source = "character"
         )
)
s4_obj <- new("EnterpriseDataS4", data = oop_data, source = "OOP Dataset")

# 3. Summary method for S3
summary.EnterpriseData <- function(object, ...) {
  cat("=== Enterprise Data Summary ===\n")
  cat("Rows:", nrow(object), "| Cols:", ncol(object), "\n")
  cat("Avg Income:", mean(object$Income), "\n")
  cat("Avg SpendingScore:", mean(object$SpendingScore), "\n")
}
summary(s3_obj)

# 4. Key differences:
cat("\n--- S3 vs S4 Comparison ---\n")
cat("S3: Flexible, informal, no strict type checking, uses 'class()' attribute.\n")
cat("S4: Formal, strict type checking, slot-based access with '@', safer for large systems.\n")
