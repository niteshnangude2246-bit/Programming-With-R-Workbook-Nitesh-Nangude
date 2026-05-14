# ASSIGNMENT 8: Working with CSV and Excel Files in R
# ============================================================

# Note: Replace dataset paths with actual file paths.
# Datasets are created here for demonstration.

library(readxl)
library(writexl)

# Q1: Retail Sales Analysis
# (Assuming sales.csv columns: ProductID, Product, Category, Quantity, Price, Revenue)
set.seed(1)
sales_df <- data.frame(
  ProductID = 1:100,
  Product   = sample(c("Laptop","Mobile","Tablet","Shoes","Watch"), 100, replace=TRUE),
  Category  = sample(c("Electronics","Fashion"), 100, replace=TRUE),
  Quantity  = sample(1:200, 100, replace=TRUE),
  Price     = sample(seq(500, 50000, 500), 100, replace=TRUE)
)
sales_df$Revenue <- sales_df$Quantity * sales_df$Price

# a) First 10 records
print(head(sales_df, 10))

# b) Total revenue per product
print(aggregate(Revenue ~ Product, sales_df, sum))

# c) Top 5 products by revenue
prod_rev <- aggregate(Revenue ~ Product, sales_df, sum)
print(prod_rev[order(-prod_rev$Revenue), ][1:5, ])

# d) Quantity > 50
print(sales_df[sales_df$Quantity > 50, ])

# e) Average price by category
print(aggregate(Price ~ Category, sales_df, mean))


# Q2: E-Commerce Customer Analysis
set.seed(2)
customers_df <- data.frame(
  CustomerID     = 1:100,
  Name           = paste0("Customer_", 1:100),
  Gender         = sample(c("Male","Female"), 100, replace=TRUE),
  Age            = sample(18:70, 100, replace=TRUE),
  PurchaseAmount = sample(500:20000, 100, replace=TRUE)
)

# a) First 10 records
print(head(customers_df, 10))

# b) Average purchase amount
cat("Average Purchase:", mean(customers_df$PurchaseAmount), "\n")

# c) Customers above average purchase
avg_purch <- mean(customers_df$PurchaseAmount)
print(customers_df[customers_df$PurchaseAmount > avg_purch, ])

# d) Count male and female
print(table(customers_df$Gender))

# e) Age groups
customers_df$AgeGroup <- ifelse(customers_df$Age < 25, "Youth",
                                ifelse(customers_df$Age <= 50, "Adult", "Senior"))
print(table(customers_df$AgeGroup))

# f) Top 10 highest spending customers
top10_spend <- customers_df[order(-customers_df$PurchaseAmount), ][1:10, ]
print(top10_spend[, c("Name","PurchaseAmount")])


# Q3: Banking Transaction Analysis
set.seed(3)
transactions_df <- data.frame(
  TransactionID = 1:100,
  AccountID     = sample(1:20, 100, replace=TRUE),
  Type          = sample(c("Deposit","Withdrawal"), 100, replace=TRUE),
  Amount        = sample(100:50000, 100, replace=TRUE)
)

# a) First 10 records
print(head(transactions_df, 10))

# b) Total deposits
total_dep <- sum(transactions_df$Amount[transactions_df$Type == "Deposit"])
cat("Total Deposits:", total_dep, "\n")

# c) Total withdrawals
total_wd <- sum(transactions_df$Amount[transactions_df$Type == "Withdrawal"])
cat("Total Withdrawals:", total_wd, "\n")

# d) Accounts with Amount > 10000
print(transactions_df[transactions_df$Amount > 10000, ])

# e) Average transaction amount
cat("Average Transaction:", mean(transactions_df$Amount), "\n")

# f) Count by type
print(table(transactions_df$Type))


# Q4: Healthcare Patient Dataset
set.seed(4)
patients_df <- data.frame(
  PatientID   = 1:100,
  Age         = sample(18:90, 100, replace=TRUE),
  Temperature = round(runif(100, 36, 40), 1),
  BloodPressure = sample(100:180, 100, replace=TRUE)
)

# a) First 10 records
print(head(patients_df, 10))

# b) High BP (> 140)
print(patients_df[patients_df$BloodPressure > 140, ])

# c) Fever (> 37°C)
print(patients_df[patients_df$Temperature > 37, ])

# d) Average age
cat("Average Patient Age:", mean(patients_df$Age), "\n")

# e) Max and Min blood pressure
cat("Max BP:", max(patients_df$BloodPressure), "| Min BP:", min(patients_df$BloodPressure), "\n")

# f) Patients above 60
cat("Patients above 60:", nrow(patients_df[patients_df$Age > 60, ]), "\n")


# Q5: Student Performance Dataset
set.seed(5)
students_df <- data.frame(
  StudentID = 1:100,
  Name      = paste0("Student_", 1:100),
  Subject   = sample(c("Maths","Science","English","History"), 100, replace=TRUE),
  Marks     = sample(20:100, 100, replace=TRUE)
)

# a) First 10 records
print(head(students_df, 10))

# b) Students with marks > 80
print(students_df[students_df$Marks > 80, ])

# c) Average marks by subject
print(aggregate(Marks ~ Subject, students_df, mean))

# d) Top scoring student
top_student <- students_df[which.max(students_df$Marks), ]
print(top_student)

# e) Students who failed (Marks < 40)
print(students_df[students_df$Marks < 40, ])

# f) Count by subject
print(table(students_df$Subject))


# Q6: Social Media Analytics
set.seed(6)
posts_df <- data.frame(
  PostID    = 1:100,
  Likes     = sample(0:1000, 100, replace=TRUE),
  Comments  = sample(0:500, 100, replace=TRUE),
  Shares    = sample(0:300, 100, replace=TRUE)
)
posts_df$TotalEngagement <- posts_df$Likes + posts_df$Comments + posts_df$Shares

# a) First 10 records
print(head(posts_df, 10))

# b) Total engagement per post (already computed above)
print(head(posts_df[, c("PostID","TotalEngagement")]))

# c) Posts with engagement > 500
print(posts_df[posts_df$TotalEngagement > 500, ])

# d) Most liked post
most_liked <- posts_df[which.max(posts_df$Likes), ]
print(most_liked)

# e) Average engagement
cat("Average Engagement:", mean(posts_df$TotalEngagement), "\n")

# f) Low engagement posts (< 100)
print(posts_df[posts_df$TotalEngagement < 100, ])
