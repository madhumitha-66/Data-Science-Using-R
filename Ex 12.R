
# EXPERIMENT 12
# Maximum Likelihood and Statistical Tests

library(MASS)
library(fitdistrplus)
library(boot)

cat("EXPERIMENT 12 - STATISTICAL ANALYSIS\n")

# 1. Poisson Distribution

data(discoveries)

x <- as.vector(discoveries)
lambda <- mean(x)

cat("\nPOISSON DISTRIBUTION\n")
cat("Mean:", lambda, "\n")
cat("Variance:", var(x), "\n")

# Probability functions
cat("P(X = 0):", dpois(0, lambda), "\n")
cat("P(X <= 6):", ppois(6, lambda), "\n")
cat("P(X > 6):", ppois(6, lambda, lower.tail = FALSE), "\n")
cat("90% Quantile:", qpois(0.9, lambda), "\n")

set.seed(10)
random_values <- rpois(10, lambda)
cat("Random values:\n")
print(random_values)

# Chi-square goodness of fit
observed <- c(sum(x == 0), sum(x == 1),
              sum(x == 2), sum(x == 3),
              sum(x == 4), sum(x >= 5))

prob <- c(dpois(0:4, lambda),
          ppois(4, lambda, lower.tail = FALSE))

test <- chisq.test(observed, p = prob)

cat("Chi-square Test:\n")
print(test)

# 2. Gamma Distribution using Maximum Likelihood

data(groundbeef, package = "fitdistrplus")

s <- groundbeef$serving

start <- c(
  shape = mean(s)^2 / var(s),
  rate = mean(s) / var(s)
)

nll <- function(p) {
  -sum(dgamma(s, shape = p[1],
              rate = p[2], log = TRUE))
}

result <- optim(start, nll,
                method = "L-BFGS-B",
                lower = c(0.001, 0.001),
                hessian = TRUE)

cat("\nGAMMA DISTRIBUTION\n")
cat("Shape:", result$par[1], "\n")
cat("Rate:", result$par[2], "\n")
cat("Standard Errors:\n")
print(sqrt(diag(solve(result$hessian))))

# Compare with MASS fitdistr
print(fitdistr(s, "gamma"))

# 3. Compare distributions

g1 <- fitdist(s, "gamma")
g2 <- fitdist(s, "weibull")
g3 <- fitdist(s, "lnorm")

cat("\nAIC COMPARISON\n")
print(c(
  Gamma = g1$aic,
  Weibull = g2$aic,
  Lognormal = g3$aic
))

best <- c(g1$aic, g2$aic, g3$aic)
cat("Best distribution:",
    c("Gamma", "Weibull", "Lognormal")[which.min(best)],
    "\n")

# Q-Q plots
qqcomp(list(g1, g2, g3),
       legendtext = c("Gamma", "Weibull", "Lognormal"))

# 4. Bootstrap confidence interval

set.seed(10)

b <- boot(s,
          statistic = function(data, index)
            median(data[index]),
          R = 1000)

cat("\nBOOTSTRAP RESULTS\n")
cat("Median:", median(s), "\n")
print(boot.ci(b, type = "perc"))

# 5. ANOVA and statistical tests

data(chickwts)

cat("\nANOVA TEST\n")

model <- aov(weight ~ feed, data = chickwts)
print(summary(model))

# Check assumptions
cat("\nShapiro Test:\n")
print(shapiro.test(residuals(model)))

cat("\nBartlett Test:\n")
print(bartlett.test(weight ~ feed, data = chickwts))

# Tukey test
cat("\nTukey Test:\n")
print(TukeyHSD(model))

# Kruskal-Wallis test
cat("\nKruskal-Wallis Test:\n")
print(kruskal.test(weight ~ feed, data = chickwts))

# Graph
boxplot(weight ~ feed, data = chickwts,
        main = "Chick Weight by Feed",
        xlab = "Feed Type",
        ylab = "Weight")
