# Load and prepare data
library(ISLR)

data(Wage)

str(Wage)
summary(Wage)
colSums(is.na(Wage))

# Model 1 (Simple Model)
# Wage explained by age and education

mod1 <- lm(wage ~ age + education, data = Wage)
summary(mod1)

# Model 2 (Expanded Model)
# Adding more predictors

mod2 <- lm(
  wage ~ age + education + maritl + race + jobclass,
  data = Wage
)

summary(mod2)

# Compare Model 1 and Model 2

anova(mod1, mod2)

# Model 3 (Log Model)
# Transformed response

mod3 <- lm(
  log(wage) ~ age + education + maritl + race +
    jobclass + health + health_ins,
  data = Wage
)

summary(mod3)

# Compare all models

AIC(mod1, mod2, mod3)

# Diagnostic plots

par(mfrow = c(2, 2))
plot(mod1)

par(mfrow = c(2, 2))
plot(mod2)

par(mfrow = c(2, 2))
plot(mod3)

# Check leverage

lev <- hatvalues(mod2)

plot(lev, type = "h")

p <- length(coef(mod2))
n <- nrow(Wage)

2 * p / n

which(lev > (2 * p / n))

# Check outliers

out <- rstudent(mod2)

which(abs(out) > 2)

# Check influential points

cook <- cooks.distance(mod2)

plot(cook, type = "h")

4 / n

which(cook > (4 / n))