# ASSIGNMENT 2: Data Structures and Control Structures in R
# ============================================================

# Dataset creation
set.seed(123)
sales_data <- data.frame(
  OrderID       = 1:100,
  CustomerName  = sample(c("Rahul","Amit","Priya","Neha","Arjun","Sneha","Rohit","Kiran"), 100, replace=TRUE),
  City          = sample(c("Pune","Mumbai","Delhi","Bangalore","Hyderabad"), 100, replace=TRUE),
  Product       = sample(c("Laptop","Mobile","Tablet","Shoes","Watch"), 100, replace=TRUE),
  Category      = sample(c("Electronics","Fashion"), 100, replace=TRUE),
  Quantity      = sample(1:10, 100, replace=TRUE),
  Price         = sample(seq(500, 50000, 500), 100, replace=TRUE),
  Discount      = sample(c(0,5,10,15,20), 100, replace=TRUE),
  PaymentMethod = sample(c("Cash","Card","UPI"), 100, replace=TRUE)
)
sales_data$Revenue        <- sales_data$Quantity * sales_data$Price
sales_data$DiscountAmount <- sales_data$Revenue * sales_data$Discount / 100
sales_data$FinalAmount    <- sales_data$Revenue - sales_data$DiscountAmount


# Q1: Filtering Rows
# 1. Orders where Price > 20000
cat("\n--- Orders with Price > 20000 ---\n")
print(sales_data[sales_data$Price > 20000, ])

# 2. Orders from Pune
cat("\n--- Orders from Pune ---\n")
print(sales_data[sales_data$City == "Pune", ])

# 3. Orders where Quantity > 5
cat("\n--- Orders with Quantity > 5 ---\n")
print(sales_data[sales_data$Quantity > 5, ])

# 4. Electronics orders
cat("\n--- Electronics Orders ---\n")
print(sales_data[sales_data$Category == "Electronics", ])

# 5. Combined condition: Electronics AND Price > 20000
cat("\n--- Electronics with Price > 20000 ---\n")
print(sales_data[sales_data$Category == "Electronics" & sales_data$Price > 20000, ])


# Q2: Sorting Data
# 1. Sort by Price ascending
sorted_price <- sales_data[order(sales_data$Price), ]
print(head(sorted_price))

# 2. Sort by Revenue ascending
sorted_rev <- sales_data[order(sales_data$Revenue), ]
print(head(sorted_rev))

# 3. Sort by City alphabetically
sorted_city <- sales_data[order(sales_data$City), ]
print(head(sorted_city))

# 4. Sort by Quantity descending
sorted_qty_desc <- sales_data[order(-sales_data$Quantity), ]
print(head(sorted_qty_desc))

# 5. Sort by multiple columns: City then Revenue descending
sorted_multi <- sales_data[order(sales_data$City, -sales_data$Revenue), ]
print(head(sorted_multi))


# Q3: Aggregation
# 1. Total revenue by city
cat("\n--- Total Revenue by City ---\n")
print(aggregate(Revenue ~ City, sales_data, sum))

# 2. Average price by category
cat("\n--- Average Price by Category ---\n")
print(aggregate(Price ~ Category, sales_data, mean))

# 3. Total quantity sold by product
cat("\n--- Total Quantity by Product ---\n")
print(aggregate(Quantity ~ Product, sales_data, sum))

# 4. Maximum order value by city
cat("\n--- Max Revenue by City ---\n")
print(aggregate(Revenue ~ City, sales_data, max))

# 5. Minimum order value by product
cat("\n--- Min Revenue by Product ---\n")
print(aggregate(Revenue ~ Product, sales_data, min))


# Q4: Conditional Statements
# 1. Mark "High Discount" if Discount > 10
sales_data$DiscountLabel <- ifelse(sales_data$Discount > 10, "High Discount", "Normal Discount")
print(head(sales_data[, c("OrderID", "Discount", "DiscountLabel")]))

# 2. Classify orders: High / Medium / Low value using if-else
sales_data$OrderValue <- ifelse(sales_data$Revenue > 100000, "High",
                                ifelse(sales_data$Revenue > 50000, "Medium", "Low"))
print(table(sales_data$OrderValue))

# 3. Print revenue of each order using for loop
for (i in 1:10) {  # showing first 10 for brevity
  cat("OrderID:", sales_data$OrderID[i], "| Revenue:", sales_data$Revenue[i], "\n")
}

# 4. Calculate cumulative revenue using while loop
total   <- 0
idx     <- 1
while (idx <= nrow(sales_data)) {
  total <- total + sales_data$Revenue[idx]
  idx   <- idx + 1
}
cat("Cumulative Revenue:", total, "\n")

# 5. Skip Fashion category (print only non-Fashion rows)
for (i in 1:nrow(sales_data)) {
  if (sales_data$Category[i] == "Fashion") next
  # (process Electronics orders only – printing first 3 as demo)
  if (i <= 3) cat("OrderID:", sales_data$OrderID[i], "| Category:", sales_data$Category[i], "\n")
}


# Q5: Discount Analysis
# 1. Average discount
cat("Average Discount:", mean(sales_data$Discount), "%\n")

# 2. Orders with discount > 10%
high_disc <- sales_data[sales_data$Discount > 10, ]
cat("Orders with Discount > 10%:", nrow(high_disc), "\n")

# 3. Total discount amount
cat("Total Discount Amount:", sum(sales_data$DiscountAmount), "\n")

# 4. City with highest average discount
city_disc <- aggregate(Discount ~ City, sales_data, mean)
cat("City with Highest Average Discount:", city_disc$City[which.max(city_disc$Discount)], "\n")

# 5. Count of each discount level
print(table(sales_data$Discount))


# Q6: Multi Condition Filtering
# 1. Electronics AND Price > 20000
cat("\n--- Electronics + Price > 20000 ---\n")
print(sales_data[sales_data$Category == "Electronics" & sales_data$Price > 20000, c("OrderID","Product","Category","Price")])

# 2. Fashion AND Quantity > 5
cat("\n--- Fashion + Quantity > 5 ---\n")
print(sales_data[sales_data$Category == "Fashion" & sales_data$Quantity > 5, c("OrderID","Product","Category","Quantity")])

# 3. Pune AND Discount > 10
cat("\n--- Pune + Discount > 10 ---\n")
print(sales_data[sales_data$City == "Pune" & sales_data$Discount > 10, c("OrderID","City","Discount")])

# 4. Revenue > 50000 AND Cash payment
cat("\n--- Revenue > 50000 + Cash ---\n")
print(sales_data[sales_data$Revenue > 50000 & sales_data$PaymentMethod == "Cash", c("OrderID","Revenue","PaymentMethod")])

# 5. High price (> 30000) AND high quantity (> 7)
cat("\n--- High Price + High Quantity ---\n")
print(sales_data[sales_data$Price > 30000 & sales_data$Quantity > 7, c("OrderID","Price","Quantity")])

