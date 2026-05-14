# ASSIGNMENT 4: Data Management and Manipulation in R
# ============================================================

# Note: Replace paths with your actual file paths.
# Assuming sales_data.csv is available. We'll use the in-memory dataset for demo.

library(readxl)
library(writexl)

# Q1: Importing and Exploring Data
# a) Import dataset
# sales_data <- read.csv("path/to/sales_data.csv")
# sales_data_Excel <- read_excel("path/to/sales_data.xlsx")

# b) Display first 10 rows
print(head(sales_data, 10))

# c) Display last 10 rows
print(tail(sales_data, 10))

# d) Check structure
str(sales_data)

# e) Summary statistics
summary(sales_data)


# Q2: Exporting Data
# a) Export to CSV
write.csv(sales_data, "sales_export.csv", row.names = FALSE)

# b) Export to Excel
write_xlsx(sales_data, "sales_export.xlsx")

# c) Export only Electronics
electronics_data <- sales_data[sales_data$Category == "Electronics", ]
write.csv(electronics_data, "electronics_export.csv", row.names = FALSE)

# d) Export Pune customers
pune_data <- sales_data[sales_data$City == "Pune", ]
write.csv(pune_data, "pune_customers.csv", row.names = FALSE)

# e) Export top 20 rows
write.csv(head(sales_data, 20), "top20_rows.csv", row.names = FALSE)
cat("All exports completed.\n")


# Q3: Modifying Data and Subset Creation
# 1. Create Profit column
sales_data$Profit <- sales_data$FinalAmount * 0.20

# 2. Rename FinalAmount to TotalSaleAmount
names(sales_data)[names(sales_data) == "FinalAmount"] <- "TotalSaleAmount"

# 3. Remove DiscountAmount column
sales_data$DiscountAmount <- NULL

# 4. Add Tax column (18%)
sales_data$Tax <- sales_data$TotalSaleAmount * 0.18

# 5. Subset: Quantity > 5
high_qty_subset <- subset(sales_data, Quantity > 5)
cat("Rows with Quantity > 5:", nrow(high_qty_subset), "\n")
print(head(high_qty_subset[, c("OrderID","Quantity","Revenue")]))


# Q4: Column Selection
# 1. CustomerName and Product
df1 <- sales_data[, c("CustomerName", "Product")]
print(head(df1))

# 2. First 5 columns
df2 <- sales_data[, 1:5]
print(head(df2))

# 3. Numeric columns only
numeric_cols <- sapply(sales_data, is.numeric)
df3 <- sales_data[, numeric_cols]
print(head(df3))

# 4. Remove Discount column
df4 <- sales_data
df4$Discount <- NULL
cat("Columns after removing Discount:", names(df4), "\n")

# 5. Select by column index (e.g., columns 1, 3, 5, 7)
df5 <- sales_data[, c(1, 3, 5, 7)]
print(head(df5))


# Q5: Sorting and Aggregation
# 1. Sort by City alphabetically
sorted_city2 <- sales_data[order(sales_data$City), ]
print(head(sorted_city2[, c("OrderID","City","Revenue")]))

# 2. Sort by City then Revenue
sorted_city_rev2 <- sales_data[order(sales_data$City, sales_data$Revenue), ]
print(head(sorted_city_rev2[, c("OrderID","City","Revenue")]))

# 3. Average price by city
avg_price_city <- aggregate(Price ~ City, sales_data, mean)
print(avg_price_city)

# 4. Maximum order value by city
max_order_city <- aggregate(Revenue ~ City, sales_data, max)
print(max_order_city)

# 5. Total quantity sold by city
total_qty_city <- aggregate(Quantity ~ City, sales_data, sum)
print(total_qty_city)
