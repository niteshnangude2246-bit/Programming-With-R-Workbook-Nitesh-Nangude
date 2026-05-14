# ASSIGNMENT 7: Correlation and Probability Distributions
#               Univariate Analyses
# ============================================================

# Dataset
set.seed(123)
analysis_data <- data.frame(
  ID            = 1:100,
  Age           = sample(18:60, 100, replace=TRUE),
  Income        = sample(20000:100000, 100, replace=TRUE),
  SpendingScore = sample(1:100, 100, replace=TRUE),
  Purchase      = sample(c("Yes","No"), 100, replace=TRUE),
  Region        = sample(c("North","South","East","West"), 100, replace=TRUE)
)


# Q1: Retail Income vs Spending Strategy
# a) Pearson correlation between Income and SpendingScore
r_val <- cor(analysis_data$Income, analysis_data$SpendingScore)
cat("Pearson Correlation (Income vs SpendingScore):", round(r_val, 4), "\n")
cat("Interpretation:", ifelse(abs(r_val) > 0.5, "Strong", ifelse(abs(r_val) > 0.3, "Moderate", "Weak")),
    ifelse(r_val > 0, "positive", "negative"), "relationship\n")

# b) Test significance
print(cor.test(analysis_data$Income, analysis_data$SpendingScore))

# c) Generate normal distribution using Income stats
synthetic_income <- rnorm(100, mean(analysis_data$Income), sd(analysis_data$Income))
cat("Synthetic Income Summary:\n"); print(summary(synthetic_income))

# d) One-sample t-test: mean income = 50000
print(t.test(analysis_data$Income, mu = 50000))

# e) Binomial test: purchase success rate differs from 50%
successes <- sum(analysis_data$Purchase == "Yes")
print(binom.test(successes, nrow(analysis_data), p = 0.5))


# Q2: Customer Segmentation Strategy
# a) Correlation matrix of Age, Income, SpendingScore
cor_matrix <- cor(analysis_data[, c("Age","Income","SpendingScore")])
cat("\n--- Correlation Matrix ---\n")
print(round(cor_matrix, 4))

# b) Identify strongest relationship
cat("Strongest pair (off-diagonal):", "\n")
print(which(abs(cor_matrix) == max(abs(cor_matrix[lower.tri(cor_matrix)])), arr.ind=TRUE))

# c) Normal distribution for SpendingScore
synth_score <- rnorm(100, mean(analysis_data$SpendingScore), sd(analysis_data$SpendingScore))
summary(synth_score)

# d) T-test: SpendingScore = 60
print(t.test(analysis_data$SpendingScore, mu = 60))

# e) Kruskal-Wallis: SpendingScore across regions
print(kruskal.test(SpendingScore ~ Region, data = analysis_data))


# Q3: Financial Risk Assessment
# a) Correlation Income vs SpendingScore
cat("Correlation (Income vs SpendingScore):", cor(analysis_data$Income, analysis_data$SpendingScore), "\n")

# b) Statistical significance
print(cor.test(analysis_data$Income, analysis_data$SpendingScore))

# c) Poisson distribution (e.g., avg 5 risky customers per day)
risky_sim <- rpois(50, lambda = 5)
cat("Poisson Sample:", risky_sim[1:10], "\n")

# d) T-test: Income = 40000
print(t.test(analysis_data$Income, mu = 40000))

# e) Binomial test: 60% safe (success prob = 0.6)
safe_customers <- sum(analysis_data$Purchase == "Yes")
print(binom.test(safe_customers, nrow(analysis_data), p = 0.6))


# Q4: Product Demand Forecasting
# a) Spearman correlation: Age vs Income
sp_cor <- cor(analysis_data$Age, analysis_data$Income, method = "spearman")
cat("Spearman Correlation (Age vs Income):", round(sp_cor, 4), "\n")

# b) Explanation of monotonic relationship
cat("Spearman measures monotonic (not just linear) relationship. ",
    "Value:", round(sp_cor, 4), "\n")

# c) Binomial distribution simulation (purchase events)
purchase_sim <- rbinom(50, size = 10, prob = 0.5)
cat("Binomial Simulation:", purchase_sim[1:10], "\n")

# d) T-test: Age = 35
print(t.test(analysis_data$Age, mu = 35))

# e) Chi-square goodness-of-fit for Region
print(chisq.test(table(analysis_data$Region)))


# Q5: Customer Satisfaction Modeling
# a) Pearson correlation: Income vs SpendingScore
cat("Pearson:", cor(analysis_data$Income, analysis_data$SpendingScore), "\n")

# b) Spearman validation
cat("Spearman:", cor(analysis_data$Income, analysis_data$SpendingScore, method="spearman"), "\n")

# c) Normal distribution for SpendingScore
ss_sim <- rnorm(100, mean(analysis_data$SpendingScore), sd(analysis_data$SpendingScore))
cat("Synthetic SpendingScore Mean:", mean(ss_sim), "\n")

# d) T-test: mean satisfaction = 55
print(t.test(analysis_data$SpendingScore, mu = 55))

# e) Wilcoxon test: Age vs SpendingScore
print(wilcox.test(analysis_data$Age, analysis_data$SpendingScore))


# Q6: Sales Probability Analysis
# a) Convert Purchase to binary (1=Yes, 0=No) and correlate with Income
analysis_data$PurchaseBin <- ifelse(analysis_data$Purchase == "Yes", 1, 0)
cat("Correlation (Income vs PurchaseBin):", cor(analysis_data$Income, analysis_data$PurchaseBin), "\n")

# b) Binomial simulation for purchase trials
purchase_trials <- rbinom(100, size = 1, prob = 0.5)
cat("Simulated Purchase Trials (first 10):", purchase_trials[1:10], "\n")

# c) Binomial test for observed success rate
print(binom.test(sum(analysis_data$PurchaseBin), nrow(analysis_data), p = 0.5))

# d) T-test: Income = 55000
print(t.test(analysis_data$Income, mu = 55000))

# e) Chi-square test for purchase distribution
print(chisq.test(table(analysis_data$Purchase)))


# Q7: Strategic Business Decision Model
# a) Correlation matrix of all numeric variables
num_vars <- analysis_data[, c("Age","Income","SpendingScore")]
print(round(cor(num_vars), 4))

# b) Strongest predictor of SpendingScore
age_corr    <- cor(analysis_data$Age, analysis_data$SpendingScore)
income_corr <- cor(analysis_data$Income, analysis_data$SpendingScore)
cat("Correlation Age-SpendingScore:", round(age_corr, 4), "\n")
cat("Correlation Income-SpendingScore:", round(income_corr, 4), "\n")
cat("Strongest predictor:", ifelse(abs(age_corr) > abs(income_corr), "Age", "Income"), "\n")

# c) Poisson distribution for simulated demand
demand_sim <- rpois(100, lambda = 8)
cat("Demand Simulation Mean:", mean(demand_sim), "\n")

# d) T-test: Income benchmark = 60000
print(t.test(analysis_data$Income, mu = 60000))

# e) Kruskal-Wallis: Age across regions
print(kruskal.test(Age ~ Region, data = analysis_data))
