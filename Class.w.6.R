# 1. Load Necessary Libraries
# If not installed: install.packages(c('flextable', 'tidyverse', 'boot'))
library(flextable)
library(tidyverse)
library(boot)

# 2. Load Data
# Note: Ensure your CSV has a column named "BMI"
data <- read.csv(file.choose())

# 3. Data Preview (First 25 rows)
h <- head(data, 25);h
flextable(h) %>% theme_box()

# --- MANUAL BOOTSTRAPPING APPROACH ---

# 4. Generate 1000 Bootstrap Means manually
set.seed(123)
B <- 1000
boot_means_manual <- replicate(
  B,
  mean(data$BMI[sample(nrow(data), replace = TRUE)], na.rm = TRUE)
)

# 5. Calculate Manual Confidence Interval (95%)
ci_manual <- quantile(boot_means_manual, c(0.025, 0.975))
print("Manual Bootstrap 95% CI:")
print(ci_manual)

# 6. Visualize the Distribution
hist(boot_means_manual, 
     main = "Distribution of Bootstrap Means", 
     xlab = "Mean BMI", 
     col = "skyblue", border = "white")
abline(v = ci_manual, col = "red", lwd = 2, lty = 2)

# --- OFFICIAL 'BOOT' PACKAGE APPROACH ---

# 7. Define the statistic function for the boot() package
# The function must take (data, indices) as arguments
mean_bmi_fn <- function(dataset, indices) {
  return(mean(dataset$BMI[indices], na.rm = TRUE))
}

# 8. Run the Bootstrap
set.seed(123)
results <- boot(data = data, statistic = mean_bmi_fn, R = 1000)

# 9. Output Results
print("Boot Package Results:")
print(results)

# 10. Get Bootstrapped Confidence Intervals
boot_ci <- boot.ci(results, type = "perc")
print(boot_ci)
