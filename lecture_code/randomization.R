## ==================================================================
## Demo 1: Why randomization works
##
## Model:  Y_i = b0 + b1 x_i + b2 w_i + delta_i
##         delta_i ~ N(0, sigma^2)
##   y_i = change in BP over 12 weeks
##   x_i = 1 if drug, 0 if placebo (randomized)
##   w_i = baseline BP
## ==================================================================

set.seed(2030)

n  <- 200
b0 <- 70.5
b1 <- -10     # effect of the drug: the answer to the question
b2 <- -0.5
sigma <- 8

## --- Simulate one trial --------------------------------------------
x     <- sample(rep(c(1, 0), each = n / 2))   # randomize
w     <- rnorm(n, mean = 155, sd = 10)         # baseline BP
delta <- rnorm(n, sd = sigma)
y     <- b0 + b1 * x + b2 * w + delta          # observed change

## Before and after, by group
mean(y[x == 0])
mean(y[x == 1])
mean(y[x == 1]) - mean(y[x == 0])

## Ignore baseline
fit <- lm(y ~ x)
summary(fit)

### Baseline gap, and the decomposition
###   estimate = b1 + b2 * (gap in w) + (gap in delta)
#w_gap <- mean(w[x == 1]) - mean(w[x == 0])
#delta_gap <- mean(delta[x == 1]) - mean(delta[x == 0])
#c(w_gap = w_gap, estimate = unname(coef(fit)["x"]),
#  formula = b1 + b2 * w_gap + delta_gap)

## Adjust for baseline
fit_w <- lm(y ~ x + w)
summary(fit_w)

## --- Repeat the trial many times -----------------------------------
sim_trial <- function() {
  x <- sample(rep(c(1, 0), each = n / 2))
  w <- rnorm(n, mean = 155, sd = 10)
  y <- b0 + b1 * x + b2 * w + rnorm(n, sd = sigma)
  c(b1_hat   = unname(coef(lm(y ~ x))["x"]),
    b1_hat_w = unname(coef(lm(y ~ x + w))["x"]),
    w_gap    = mean(w[x == 1]) - mean(w[x == 0]))
}
sims <- as.data.frame(t(replicate(10000, sim_trial())))

colMeans(sims)                         # both centered on -10
#c(sd(sims$b1_hat), sd(sims$b1_hat_w))   # adjusting reduces the spread

par(mfrow = c(1, 2))
xx <- range( sims[,c("b1_hat","b1_hat_w")] )
hist(sims$b1_hat, breaks = 50, xlab = "b1 hat",xlim = xx, main = "" )
title( "Estimates of b1 (no baseline)" )
abline(v = b1, col = "red", lwd = 2)
hist(sims$b1_hat_w, breaks = 50, xlab = "b1 hat",xlim = xx, main = "" )
title( "Estimates of b1 (with baseline)" )
abline(v = b1, col = "red", lwd = 2)
