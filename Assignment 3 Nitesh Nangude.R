# ASSIGNMENT 3: Advanced Data Manipulation Techniques in R
# ============================================================

library(dplyr)

set.seed(123)
sales_data <- data.frame(
  OrderID       = 1:200,
  CustomerName  = sample(c("Rahul","Amit","Priya","Neha","Arjun","Sneha","Rohit","Kiran"), 200, replace=TRUE),
  City          = sample(c("Pune","Mumbai","Delhi","Bangalore","Hyderabad"), 200, replace=TRUE),
  Product       = sample(c("Laptop","Mobile","Tablet","Shoes","Watch"), 200, replace=TRUE),
  Category      = sample(c("Electronics","Fashion"), 200, replace=TRUE),
  Quantity      = sample(1:10, 200, replace=TRUE),
  Price         = sample(seq(500, 50000, 500), 200, replace=TRUE),
  Discount      = sample(c(0,5,10,15,20), 200, replace=TRUE),
  PaymentMethod = sample(c("Cash","Card","UPI"), 200, replace=TRUE)
)
sales_data$Revenue        <- sales_data$Quantity * sales_data$Price
sales_data$DiscountAmount <- sales_data$Revenue * sales_data$Discount / 100
sales_data$FinalAmount    <- sales_data$Revenue - sales_data$DiscountAmount


# Q1: Recoding Variables, Sorting and New Variable Creation
# a) Create OrderSize (Small, Medium, Large) based on Quantity
sales_data$OrderSize <- ifelse(sales_data$Quantity <= 3, "Small",
                               ifelse(sales_data$Quantity <= 7, "Medium", "Large"))

# b) Sort by Quantity descending
sorted_qty <- sales_data[order(-sales_data$Quantity), ]
print(head(sorted_qty[, c("OrderID","Quantity","OrderSize")]))

# c) Sort by City then Revenue
sorted_city_rev <- sales_data[order(sales_data$City, sales_data$Revenue), ]
print(head(sorted_city_rev[, c("OrderID","City","Revenue")]))

# d) Create Tax column (18% GST on FinalAmount)
sales_data$Tax <- sales_data$FinalAmount * 0.18

# e) Create TotalBill column
sales_data$TotalBill <- sales_data$FinalAmount + sales_data$Tax
print(head(sales_data[, c("OrderID","FinalAmount","Tax","TotalBill")]))


# Q2: dplyr select() and filter()
# a) Select CustomerName and Product
df_a <- sales_data %>% select(CustomerName, Product)
print(head(df_a))

# b) Select numeric columns only
df_b <- sales_data %>% select(where(is.numeric))
print(head(df_b))

# c) Remove Discount column
df_c <- sales_data %>% select(-Discount)
print(head(df_c))

# d) Filter Pune customers
df_d <- sales_data %>% filter(City == "Pune")
print(head(df_d))

# e) Filter Price > 20000 AND Quantity > 5
df_e <- sales_data %>% filter(Price > 20000, Quantity > 5)
print(head(df_e[, c("OrderID","City","Price","Quantity")]))


# Q3: mutate() and arrange()
# a) Create Tax variable
sales_data <- sales_data %>% mutate(Tax = FinalAmount * 0.18)

# b) Create Profit variable (20% of FinalAmount)
sales_data <- sales_data %>% mutate(Profit = FinalAmount * 0.20)

# c) Create OrderCategory (High/Medium/Low based on Revenue)
sales_data <- sales_data %>%
  mutate(OrderCategory = case_when(
    Revenue > 200000 ~ "High",
    Revenue > 100000 ~ "Medium",
    TRUE             ~ "Low"
  ))

# d) Create DiscountCategory
sales_data <- sales_data %>%
  mutate(DiscountCategory = ifelse(Discount > 10, "High Discount", "Low Discount"))

# e) Create PaymentType (Digital/Physical)
sales_data <- sales_data %>%
  mutate(PaymentType = ifelse(PaymentMethod == "Cash", "Physical", "Digital"))

# f) Sort by Revenue descending
sales_data_sorted <- sales_data %>% arrange(desc(Revenue))
print(head(sales_data_sorted[, c("OrderID","Revenue","OrderCategory")]))


# Q4: group_by() and summarise()
# a) Total revenue by city
city_rev <- sales_data %>%
  group_by(City) %>%
  summarise(TotalRevenue = sum(Revenue))
print(city_rev)

# b) Average price by product
avg_price <- sales_data %>%
  group_by(Product) %>%
  summarise(AvgPrice = mean(Price))
print(avg_price)

# c) Total quantity sold by product
total_qty <- sales_data %>%
  group_by(Product) %>%
  summarise(TotalQuantity = sum(Quantity))
print(total_qty)

# d) Maximum revenue by city
max_rev <- sales_data %>%
  group_by(City) %>%
  summarise(MaxRevenue = max(Revenue))
print(max_rev)

# e) Minimum revenue by product
min_rev <- sales_data %>%
  group_by(Product) %>%
  summarise(MinRevenue = min(Revenue))
print(min_rev)


# Q5: Customer Analysis
# 1. Count orders per customer
orders_per_cust <- sales_data %>%
  group_by(CustomerName) %>%
  summarise(OrderCount = n())
print(orders_per_cust)

# 2. Total revenue per customer
rev_per_cust <- sales_data %>%
  group_by(CustomerName) %>%
  summarise(TotalRevenue = sum(Revenue))
print(rev_per_cust)

# 3. Average order value per customer
avg_order <- sales_data %>%
  group_by(CustomerName) %>%
  summarise(AvgOrderValue = mean(FinalAmount))
print(avg_order)

# 4. Top customer by total revenue
top_customer <- rev_per_cust %>% arrange(desc(TotalRevenue)) %>% slice(1)
cat("Top Customer:", top_customer$CustomerName, "| Revenue:", top_customer$TotalRevenue, "\n")

# 5. Sort customers by revenue descending
sorted_customers <- rev_per_cust %>% arrange(desc(TotalRevenue))
print(sorted_customers)
