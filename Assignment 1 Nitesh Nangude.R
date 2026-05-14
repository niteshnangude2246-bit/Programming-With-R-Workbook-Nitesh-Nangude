# ASSIGNMENT 1: Introduction to R and Basic Operations
# ============================================================

# Q1: Two numeric values, all arithmetic operations, max/min/avg of results
a <- 15
b <- 4

results <- c(
  Addition       = a + b,
  Subtraction    = a - b,
  Multiplication = a * b,
  Division       = a / b,
  Power          = a ^ b,
  Modulus        = a %% b
)

cat("Results Vector:\n"); print(results)
cat("Maximum:", max(results), "\n")
cat("Minimum:", min(results), "\n")
cat("Average:", mean(results), "\n")


# Q2: 10 random numbers, sqrt/round/ceiling/floor, store in data frame
set.seed(42)
nums <- sample(1:100, 10)
sq_roots <- sqrt(nums)

result_df <- data.frame(
  Number   = nums,
  SqRoot   = round(sq_roots, 4),
  Rounded  = round(sq_roots),
  Ceiling  = ceiling(sq_roots),
  Floor    = floor(sq_roots)
)
print(result_df)


# Q3: List of names, uppercase, char count, formatted sentence
names_list <- c("Rahul", "Priya", "Amit", "Sneha", "Arjun")

upper_names <- toupper(names_list)
char_counts  <- nchar(names_list)

for (i in seq_along(names_list)) {
  cat(paste0("The name '", upper_names[i], "' has ", char_counts[i], " characters.\n"))
}


# Q4: Vector 1–200, divisible by 3 AND 5, sqrt and square, table format
numbers <- 1:200
div_3_5  <- numbers[numbers %% 3 == 0 & numbers %% 5 == 0]

result_table <- data.frame(
  Number      = div_3_5,
  SquareRoot  = round(sqrt(div_3_5), 4),
  Square      = div_3_5 ^ 2
)
print(result_table)


# Q5: Quadratic equation solver (real or complex roots)
solve_quadratic <- function(a, b, c) {
  D <- b^2 - 4*a*c
  if (D > 0) {
    x1 <- (-b + sqrt(D)) / (2*a)
    x2 <- (-b - sqrt(D)) / (2*a)
    cat("Two distinct real roots:\n")
    cat("x1 =", x1, "\nx2 =", x2, "\n")
  } else if (D == 0) {
    x <- -b / (2*a)
    cat("One repeated real root:\nx =", x, "\n")
  } else {
    real_part <- -b / (2*a)
    imag_part <- sqrt(abs(D)) / (2*a)
    cat("Complex roots:\n")
    cat("x1 =", real_part, "+", imag_part, "i\n")
    cat("x2 =", real_part, "-", imag_part, "i\n")
  }
}

# Example usage
solve_quadratic(1, -5, 6)   # Real roots: 3 and 2
solve_quadratic(1, 2, 5)    # Complex roots
