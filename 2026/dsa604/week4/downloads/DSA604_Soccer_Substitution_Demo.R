# Session 06 | Classroom simulation inspired by Silva and Swartz.
# The rows represent eligible goal events. No match histories are simulated.
set.seed(604)
minutes <- 46:90
n <- 2989
minute <- sample(minutes, n, replace = TRUE,
                 prob = seq(1, 1.6, length.out = length(minutes)))
z <- pmin(1.5, pmax(-1.5, rnorm(n, mean = -0.15, sd = 0.60)))

# Stronger trailing teams are more likely to have a substitution advantage.
# Time also affects the distribution of the substitution comparison.
late <- (minute - 68) / 22
choice <- cbind(exp(-0.65 * z + 0.45 * late),
                exp(-0.55 * late),
                exp(0.65 * z + 0.45 * late))
choice <- choice / rowSums(choice)
u <- runif(n)
s <- ifelse(u < choice[, 1], -1L,
            ifelse(u < choice[, 1] + choice[, 2], 0L, 1L))
beta0 <- 0.20 + 0.10 * cos(pi * (minute - 46) / 44)
beta1 <- 0                       # Change to 0.15 for a sensitivity exercise
y <- rbinom(n, size = 1, prob = plogis(z + beta0 + beta1 * s))
soccer <- data.frame(minute, z, s, y)
head(soccer)
print(with(soccer, tapply(y, s, mean)))

# Compare the crude and adjusted log odds ratios for a one-step change in s.
crude <- glm(y ~ s, data = soccer, family = binomial())
adjusted <- glm(y ~ s + z + late, data = soccer, family = binomial())
print(rbind(crude = coef(summary(crude))["s", ],
            adjusted = coef(summary(adjusted))["s", ]))

# Compare independent minute effects with a correlated prior.
# For this illustration, fix the strength coefficient at its generating value (1).
# Keep the same marginal prior SD at each minute in both fits.
# These are posterior modes at fixed hyperparameters, not posterior intervals.
k <- length(minutes)
time_index <- match(minute, minutes)
B <- diag(k)[time_index, , drop = FALSE]
X <- cbind(B, B * s)
distance <- abs(outer(minutes, minutes, "-"))

fit_modes <- function(rho, sigma = 0.23) {
  Q <- solve(sigma^2 * rho^distance)
  objective <- function(theta) {
    a <- theta[seq_len(k)]
    b <- theta[k + seq_len(k)]
    eta <- drop(z + X %*% theta)
    sum(pmax(eta, 0) + log1p(exp(-abs(eta))) - y * eta) +
      (sum(a * (Q %*% a)) + sum(b * (Q %*% b))) / 2
  }
  gradient <- function(theta) {
    eta <- drop(z + X %*% theta)
    penalty <- c(Q %*% theta[seq_len(k)], Q %*% theta[k + seq_len(k)])
    drop(crossprod(X, plogis(eta) - y)) + penalty
  }
  result <- optim(rep(0, 2 * k), objective, gradient, method = "BFGS",
                  control = list(maxit = 500, reltol = 1e-10))
  stopifnot(result$convergence == 0L)
  result$par
}

independent <- fit_modes(0)
smooth <- fit_modes(0.97)         # Try 0.8 to change the borrowing
draw_curves <- function(index, truth, label) {
  curves <- cbind(independent[index], smooth[index], truth)
  matplot(minutes, curves, type = "l", lty = c(1, 1, 2), lwd = 2,
          col = c("#66768A", "#087E83", "#B44F25"),
          xlab = "Match minute", ylab = label)
  legend("topright", c("Independent prior", "AR(1) prior", "Simulated truth"),
         col = c("#66768A", "#087E83", "#B44F25"),
         lty = c(1, 1, 2), lwd = 2, bty = "n", cex = 0.78)
}
local({
  old <- par(mfrow = c(1, 2))
  on.exit(par(old))
  draw_curves(seq_len(k), 0.20 + 0.10 * cos(pi * (minutes - 46) / 44),
              "Baseline log-odds")
  draw_curves(k + seq_len(k), rep(beta1, k),
              "Substitution coefficient")
})

# To save the generated data on your computer:
# write.csv(soccer, "DSA604_Soccer_Substitution_Simulated.csv", row.names = FALSE)
