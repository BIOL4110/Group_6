### H1: One-sided Binomial Tests 


# 45 minute coral preference 
binom.test(x = 5,
           n = 11,
           p = 0.5,
           alternative = "greater")

# 17 hour coral preference
binom.test(x = 7,
           n = 17,
           p = 0.5,
           alternative = "greater")

### H2: Binary logistic regression 

library(dplyr)
library(broom)

# Load cleaned data
growth <- read.csv("Data/Clean Data/CleanGrowthData.csv")

# Keep only healthy and bleached rus treatments
# Remove individuals with missing mortality data
# Rename treatments and set healthy coral as the reference group
rus_data <- growth |>
  filter(Treatment %in% c("rus_healthy", "rus_bleached")) |>
  filter(!is.na(Mortality)) |>
  mutate(
    Treatment = factor(
      Treatment,
      levels = c("rus_healthy", "rus_bleached"),
      labels = c("Healthy", "Bleached")
    )
  )

# Run a binary logistic regression to test whether coral treatment affects nudibranch mortality (0 = alive, 1 = dead)
model_H2 <- glm(
  Mortality ~ Treatment,
  data = rus_data,
  family = binomial
)

# Obtain coefficients and p-values
summary(model_H2)

# Odds ratios and 95% confidence intervals
tidy(model_H2, conf.int = TRUE, exponentiate = TRUE)

# Calculate McFadden's pseudo-R-squared
1 - (model_H2$deviance / model_H2$null.deviance)

### H3: Linear regression 

# Load cleaned data
growth_H3 <- read.csv("Data/Clean Data/TotalGrowthData.csv")

# Set healthy rus as reference
growth_H3$Treatment <- relevel(factor(growth_H3$Treatment),
  ref = "rus_healthy")

# Test the effect of coral treatment on nudibranch growth
model_H3 <- lm(Total_Growth_mm ~ Treatment, data = growth_H3)

# Obtain coefficients, p-values, F-statistic and R-squared
summary(model_H3)

# Obtain coefficient estimates and 95% confidence intervals
tidy(model_H3, conf.int = TRUE)

# Check linear regression assumptions
plot(model_H3)

# Looking into if healthy pulchra has an effect

# Set healthy pulchra as the reference group
growth_H3$Treatment <- relevel(factor(growth_H3$Treatment),
                               ref = "pulchra_healthy")

# Run linear regression
model_H3_pulchra <- lm(Total_Growth_mm ~ Treatment, data = growth_H3)

# Obtain model results
summary(model_H3_pulchra)

# Obtain coefficient estimates and 95% confidence intervals
tidy(model_H3_pulchra, conf.int = TRUE)

