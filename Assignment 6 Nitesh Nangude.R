# ASSIGNMENT 6: Data Aggregation, Cross-Tabulation,
#               Frequency and Contingency Tables
# ============================================================

# Dataset creation (or load from file)
set.seed(123)
cust_data <- data.frame(
  CustomerID = 1:100,
  Gender     = sample(c("Male","Female"), 100, replace=TRUE),
  Region     = sample(c("North","South","East","West"), 100, replace=TRUE),
  Purchase   = sample(c("Yes","No"), 100, replace=TRUE),
  Amount     = sample(1000:10000, 100, replace=TRUE)
)
# write.csv(cust_data, "customer_data.csv", row.names=FALSE)  # to save


# Q1: Sales Performance Analysis
# a) Total sales by region
cat("\n--- Total Sales by Region ---\n")
print(aggregate(Amount ~ Region, cust_data, sum))

# b) Average sales per gender
cat("\n--- Average Sales per Gender ---\n")
print(aggregate(Amount ~ Gender, cust_data, mean))

# c) Frequency distribution of purchase
cat("\n--- Frequency of Purchase ---\n")
print(table(cust_data$Purchase))

# d) Cross-tab: Region vs Purchase
cat("\n--- Cross-Tab: Region vs Purchase ---\n")
print(table(cust_data$Region, cust_data$Purchase))

# e) Chi-square test
cat("\n--- Chi-Square Test: Region vs Purchase ---\n")
print(chisq.test(table(cust_data$Region, cust_data$Purchase)))


# Q2: Customer Segmentation
# a) Count customers by region
cat("\n--- Count by Region ---\n")
print(table(cust_data$Region))

# b) Average purchase by region using tapply
cat("\n--- Average Purchase by Region (tapply) ---\n")
print(tapply(cust_data$Amount, cust_data$Region, mean))

# c) Frequency of gender
cat("\n--- Gender Frequency ---\n")
print(table(cust_data$Gender))

# d) Cross-tab: Gender vs Region
cat("\n--- Cross-Tab: Gender vs Region ---\n")
print(table(cust_data$Gender, cust_data$Region))

# e) Chi-square test
cat("\n--- Chi-Square Test: Gender vs Region ---\n")
print(chisq.test(table(cust_data$Gender, cust_data$Region)))


# Q3: Purchase Pattern Analysis
# a) Total purchase amount
cat("Total Purchase Amount:", sum(cust_data$Amount), "\n")

# b) Row-wise sum using apply (on numeric matrix)
mat <- matrix(cust_data$Amount[1:20], nrow = 4)
cat("\n--- Row-wise Sum (apply) ---\n")
print(apply(mat, 1, sum))

# c) Frequency of purchase
print(table(cust_data$Purchase))

# d) Cross-tab: Purchase vs Region
cat("\n--- Cross-Tab: Purchase vs Region ---\n")
print(table(cust_data$Purchase, cust_data$Region))

# e) Chi-square test
print(chisq.test(table(cust_data$Purchase, cust_data$Region)))


# Q4: High-Value Customer Analysis
# a) Filter Amount > 5000
high_val <- cust_data[cust_data$Amount > 5000, ]
cat("High-Value Customers:", nrow(high_val), "\n")

# b) Mean purchase of filtered group
cat("Mean Purchase (High-Value):", mean(high_val$Amount), "\n")

# c) Frequency of region in filtered group
cat("\n--- Region Frequency (High-Value) ---\n")
print(table(high_val$Region))

# d) Cross-tab: Gender vs Purchase (filtered)
cat("\n--- Cross-Tab: Gender vs Purchase (High-Value) ---\n")
print(table(high_val$Gender, high_val$Purchase))

# e) Chi-square test on filtered data
print(chisq.test(table(high_val$Gender, high_val$Purchase)))


# Q5: Business Decision Analysis
# a) Total revenue
cat("Total Revenue:", sum(cust_data$Amount), "\n")

# b) Average revenue per region
cat("\n--- Average Revenue by Region ---\n")
print(aggregate(Amount ~ Region, cust_data, mean))

# c) Frequency distribution of regions
cat("\n--- Region Frequency ---\n")
print(table(cust_data$Region))

# d) Cross-tab: Region vs Purchase
cat("\n--- Cross-Tab: Region vs Purchase ---\n")
ct <- table(cust_data$Region, cust_data$Purchase)
print(ct)

# e) Statistical inference
result <- chisq.test(ct)
print(result)
if (result$p.value < 0.05) {
  cat("Conclusion: Significant association between Region and Purchase (p < 0.05)\n")
} else {
  cat("Conclusion: No significant association between Region and Purchase (p >= 0.05)\n")
}
