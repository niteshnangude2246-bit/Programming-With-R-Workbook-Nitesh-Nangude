# ASSIGNMENT 5: Data Visualization with ggplot2 in R
# ============================================================

library(ggplot2)

# Re-create clean sales_data for visualization
set.seed(123)
sales_data <- data.frame(
  OrderID       = 1:200,
  CustomerName  = sample(c("Rahul","Amit","Priya","Neha","Arjun","Sneha","Rohit","Kiran"), 200, replace=TRUE),
  City          = sample(c("Pune","Mumbai","Delhi","Bangalore","Hyderabad"), 200, replace=TRUE),
  Product       = sample(c("Laptop","Mobile","Tablet","Shoes","Watch"), 200, replace=TRUE),
  Category      = sample(c("Electronics","Fashion"), 200, replace=TRUE),
  Quantity      = sample(1:10, 200, replace=TRUE),
  Price         = sample(seq(500, 50000, 500), 200, replace=TRUE),
  Discount      = sample(c(0, 5, 10, 15, 20), 200, replace=TRUE),
  PaymentMethod = sample(c("Cash","Card","UPI"), 200, replace=TRUE)
)
sales_data$Revenue        <- sales_data$Quantity * sales_data$Price
sales_data$DiscountAmount <- sales_data$Revenue * sales_data$Discount / 100
sales_data$FinalAmount    <- sales_data$Revenue - sales_data$DiscountAmount
sales_data$Profit         <- sales_data$FinalAmount * 0.20


# Q1: Basic ggplot Charts
# a) Scatter plot: Price vs Revenue
p1a <- ggplot(sales_data, aes(x = Price, y = Revenue)) +
  geom_point(color = "steelblue") +
  labs(title = "Price vs Revenue", x = "Price", y = "Revenue")
print(p1a)

# b) Bar chart for City
p1b <- ggplot(sales_data, aes(x = City)) +
  geom_bar(fill = "coral") +
  labs(title = "Number of Orders by City", x = "City", y = "Count")
print(p1b)

# c) Histogram of Price
p1c <- ggplot(sales_data, aes(x = Price)) +
  geom_histogram(bins = 20, fill = "darkgreen", color = "white") +
  labs(title = "Distribution of Price", x = "Price", y = "Frequency")
print(p1c)

# d) Boxplot of Revenue by Category
p1d <- ggplot(sales_data, aes(x = Category, y = Revenue, fill = Category)) +
  geom_boxplot() +
  labs(title = "Revenue Distribution by Category")
print(p1d)

# e) Line chart: Revenue by OrderID
p1e <- ggplot(sales_data, aes(x = OrderID, y = Revenue)) +
  geom_line(color = "purple") +
  labs(title = "Revenue Trend by Order", x = "Order ID", y = "Revenue")
print(p1e)


# Q2: Customized Visualization
# a) Add title
p2a <- ggplot(sales_data, aes(x = City)) +
  geom_bar(fill = "steelblue") +
  labs(title = "Orders per City")
print(p2a)

# b) Change axis labels
p2b <- ggplot(sales_data, aes(x = Price, y = Revenue)) +
  geom_point() +
  labs(title = "Sales Chart", x = "Product Price (INR)", y = "Total Revenue (INR)")
print(p2b)

# c) Change bar colors
p2c <- ggplot(sales_data, aes(x = Product)) +
  geom_bar(fill = "tomato", color = "black") +
  labs(title = "Products Sold")
print(p2c)

# d) Change theme
p2d <- ggplot(sales_data, aes(x = City, y = Revenue)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  theme_minimal() +
  labs(title = "Revenue by City (Minimal Theme)")
print(p2d)

# e) Rotate x-axis labels
p2e <- ggplot(sales_data, aes(x = Product)) +
  geom_bar(fill = "darkorange") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Product Order Count")
print(p2e)


# Q3: Multi-Variable Visualization
# a) Price vs Revenue colored by Category
p3a <- ggplot(sales_data, aes(x = Price, y = Revenue, color = Category)) +
  geom_point(alpha = 0.7) +
  labs(title = "Price vs Revenue by Category")
print(p3a)

# b) Price vs Quantity colored by Category
p3b <- ggplot(sales_data, aes(x = Price, y = Quantity, color = Category)) +
  geom_point(alpha = 0.7) +
  labs(title = "Price vs Quantity by Category")
print(p3b)

# c) Revenue vs Discount
p3c <- ggplot(sales_data, aes(x = Discount, y = Revenue)) +
  geom_point(color = "darkblue") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Revenue vs Discount %")
print(p3c)

# d) Top cities by revenue (aggregated bar)
city_rev_agg <- aggregate(Revenue ~ City, sales_data, sum)
p3d <- ggplot(city_rev_agg, aes(x = reorder(City, -Revenue), y = Revenue)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  labs(title = "Top Cities by Revenue", x = "City", y = "Total Revenue")
print(p3d)

# e) Top products by total sales
prod_sales_agg <- aggregate(Revenue ~ Product, sales_data, sum)
p3e <- ggplot(prod_sales_agg, aes(x = reorder(Product, -Revenue), y = Revenue)) +
  geom_bar(stat = "identity", fill = "coral") +
  labs(title = "Top Products by Revenue", x = "Product", y = "Total Revenue")
print(p3e)


# Q4: Bar Chart, Scatter Plot, Histogram
# a) Number of orders per city (Bar)
p4a <- ggplot(sales_data, aes(x = City)) +
  geom_bar(fill = "skyblue", color = "black") +
  labs(title = "Number of Orders per City")
print(p4a)

# b) Price vs Revenue (Scatter)
p4b <- ggplot(sales_data, aes(x = Price, y = Revenue)) +
  geom_point(color = "purple", alpha = 0.6) +
  labs(title = "Price vs Revenue Scatter Plot")
print(p4b)

# c) Quantity vs Revenue (Scatter)
p4c <- ggplot(sales_data, aes(x = Quantity, y = Revenue)) +
  geom_point(color = "darkgreen", alpha = 0.6) +
  labs(title = "Quantity vs Revenue")
print(p4c)

# d) Distribution of Quantity (Histogram)
p4d <- ggplot(sales_data, aes(x = Quantity)) +
  geom_histogram(bins = 10, fill = "gold", color = "black") +
  labs(title = "Quantity Distribution")
print(p4d)

# e) Histogram by Category (faceted)
p4e <- ggplot(sales_data, aes(x = Price, fill = Category)) +
  geom_histogram(bins = 15, color = "white") +
  facet_wrap(~ Category) +
  labs(title = "Price Distribution by Category")
print(p4e)


# Q5: Box Plot, Line Chart, Faceted Chart
# a) Revenue by Category (Box Plot)
p5a <- ggplot(sales_data, aes(x = Category, y = Revenue, fill = Category)) +
  geom_boxplot() +
  labs(title = "Revenue by Category (Box Plot)")
print(p5a)

# b) Price by Product (Box Plot)
p5b <- ggplot(sales_data, aes(x = Product, y = Price, fill = Product)) +
  geom_boxplot() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Price Distribution by Product")
print(p5b)

# c) Revenue Trend by OrderID (Line Chart)
p5c <- ggplot(sales_data, aes(x = OrderID, y = Revenue)) +
  geom_line(color = "steelblue") +
  labs(title = "Revenue Trend by Order ID")
print(p5c)

# d) Discount Trend by OrderID (Line Chart)
p5d <- ggplot(sales_data, aes(x = OrderID, y = Discount)) +
  geom_line(color = "red") +
  labs(title = "Discount Trend by Order ID")
print(p5d)

# e) City orders by category (Faceted Bar Chart)
p5e <- ggplot(sales_data, aes(x = City, fill = Category)) +
  geom_bar() +
  facet_wrap(~ Category) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Orders by City and Category")
print(p5e)
