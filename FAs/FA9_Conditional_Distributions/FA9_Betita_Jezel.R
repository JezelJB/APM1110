
set.seed(123)

n <- 100

# I. Stochastic Independence

X <- rnorm(100, mean=70, sd=10)
Y <- rnorm(100, mean=5, sd=2)


cor(X, Y)


x <- 70
y <- 5

fx <- dnorm(x, mean = 70, sd = 10)
fy <- dnorm(y, mean = 5, sd = 2)

fxy <- fx * fy

cat("Marginal density of X:", fx, "\n")
cat("Marginal density of Y:", fy, "\n")
cat("Product of marginal densities:", fxy, "\n")
cat("Joint density of X and Y:", fxy, "\n")
cat("Factorization criterion:",
    isTRUE(all.equal(fxy, fx * fy)), "\n")



# II. Sums of Independent Random Variables

X2 <- rpois(5000, lambda = 4)
Y2 <- rbinom(5000, size = 10, prob = 0.3)

mean(X2)
var(X2)

mean(Y2)
var(Y2)

S <- X2 + Y2

theoretical_mean <- 4 + (10 * 0.3)
theoretical_variance <- 4 + (10 * 0.3 * (1 - 0.3))

simulated_mean <- mean(S)
simulated_variance <- var(S)

hist(S,
     probability = TRUE,
     breaks = seq(min(S)-0.5, max(S)+0.5, by = 1),
     main = "Distribution of S = X + Y",
     xlab = "Values of S",
     ylab = "Probability",
     col = "lightblue",
     border = "black")

abline(v = 7, col = "red", lwd = 2, lty = 2)

results <- data.frame(
  Measure = c("Expected Value", "Variance"),
  Theoretical = c(
    theoretical_mean,
    theoretical_variance
  ),
  Simulated = c(
    simulated_mean,
    simulated_variance
  )
)

results

# III. CONDITIONAL DISTRIBUTIONS - DISCRETE CASE

X3 <- rpois(n, lambda = 4)
Y3 <- rbinom(n, size = 10, prob = 0.3)

joint_freq <- table(X3, Y3)
joint_prob <- prop.table(joint_freq)
joint_prob

marginal_X <- margin.table(joint_prob, 1)
marginal_Y <- margin.table(joint_prob, 2)

marginal_X
marginal_Y

sum(marginal_X)
sum(marginal_Y)

selected_Y <- "3"
conditional_X <- joint_prob[, selected_Y] /
  marginal_Y[selected_Y]
conditional_X
sum(conditional_X)

# IV. CONTINUOUS CASE

X4 <- rnorm(n, mean = 70, sd = 10)
Y4<- rnorm(n, mean = 5, sd = 2)

continuous_summary <- data.frame(
  Variable = c("X", "Y"),
  Mean = c(mean(X4), mean(Y4)),
  Standard_Deviation = c(sd(X4), sd(Y4)),
  Variance = c(var(X4), var(Y4))
)
continuous_summary


par(mfrow = c(1, 2))

hist(X4, probability = TRUE,
     main = "Marginal Distribution of X",
     xlab = "Examination Scores (X)",
     col = "lightblue",
     breaks = 15)

curve(dnorm(x, mean = 70, sd = 10),
      add = TRUE, col = "red", lwd = 2)

hist(Y4, probability = TRUE,
     main = "Marginal Distribution of Y",
     xlab = "Study Hours (Y)",
     col = "lightgreen",
     breaks = 15)

curve(dnorm(x, mean = 5, sd = 2),
      add = TRUE, col = "blue", lwd = 2)

par(mfrow = c(1, 1))

plot(X4, Y4,
     main = "Joint Distribution of X and Y",
     xlab = "Examination Scores (X)",
     ylab = "Study Hours (Y)",
     col = "darkblue",
     pch = 16)


selected_X <- X4[Y4 >= 4 & Y4 <= 6]
length(selected_X)

cat("Conditional Mean of X:", mean(selected_X), "\n")
cat("Conditional Standard Deviation of X:",
    sd(selected_X), "\n")
cat("Conditional Variance of X:",
    var(selected_X), "\n")

hist(selected_X,
     probability = TRUE,
     main = "Conditional Distribution of X Given 4 <= Y <= 6",
     xlab = "Values of X",
     col = "lightblue",
     border = "white",
     breaks = 12)

lines(density(selected_X),
      col = "red",
      lwd = 2)

curve(dnorm(x, mean = 70, sd = 10),
      add = TRUE,
      col = "darkgreen",
      lwd = 2,
      lty = 2)
