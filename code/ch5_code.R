# Chapter 5: Convergence Concepts and Central Limit Theorem
# Statistical Fundamentals for Data Science Applications
# All R code blocks, in the order of the book.

## ---- Block 1 ----
# not run
f = function(z){}
curve(f(z), 0, 3)    # should be f(x), or only f

## ---- Block 2 ----
lambda = 2
f = function(x){
  lambda * exp(-lambda*x) * (x >= 0)     # PDF of Exponential(lambda)
}
curve(f(x), -0.5, 3, col = "red", lwd = 2,
      ylab = expression(f(x)),
      xlab = expression(x),
      main = expression(paste("Exponential(", lambda, " = 2)")))

## ---- Block 3 ----
n = 5                # shape parameter
lambda = 2
g = function(y){
  ((n*lambda)^n * exp(-n*lambda*y) * y^(n-1) / gamma(n)) * (y > 0)
}
curve(g, col = "red", lwd = 2, 0, 3,
      main = expression(Gamma(n, n*lambda)),
      ylab = expression(f[Y[n]]), xlab = expression(y))

## ---- Block 4 ----
n = 5                # shape parameter
lambda = 2
curve(dgamma(x, shape = n, rate = n*lambda), -0.5, 2,
      col = "red", lwd = 2, ylab = expression(g(y)),
      xlab = "y", main = expression(Gamma(n, n*lambda)))

## ---- Block 5 ----
n_vals = c(3, 5, 10, 20, 30, 50)
par(mfrow = c(2, 3))
for(n in n_vals){
  curve(dgamma(x, shape = n, rate = n*lambda), 0, 3,
        col = "red", lwd = 2, main = paste("n = ", n),
        cex.lab = 1.4, cex.main = 1.4, ylab = expression(f[Y[n]]),
        xlab = expression(y))
  points(1/lambda, 0, pch = 19, col = "blue")
}

## ---- Block 6 ----
par(mfrow = c(1,2))
eps = 0.1                        # value of epsilon
n = 100                          # change the values of n
curve(g(x), col = "red", lwd = 2, 0.2, 0.8, cex.lab = 1.4,
      main = expression(Gamma(n, n*lambda)),
      ylab = expression(f[Y[n]](y)), xlab = expression(y))
abline(v = 1/lambda - eps, col = "blue", lwd = 2, lty = 2)
abline(v = 1/lambda + eps, col = "blue", lwd = 2, lty = 2)
points(1/lambda, 0, pch = 19, col = "blue")

n_vals = 1:100                   # increase sample size
prob_vals = numeric(length = length(n_vals))
for(n in n_vals){
  prob_vals[n] = integrate(g, lower = 1/lambda - eps,
                   upper = 1/lambda + eps)$value
}
plot(n_vals, prob_vals, type = "l", col = "red", ylim = c(0, 1.1),
     cex.lab = 1.4, xlab = "Sample size (n)", lwd = 2,
     main = expression(P(abs(Y[n] - frac(1,lambda)) < epsilon)),
     ylab = "Probability")
abline(h = 1, col = "grey", lwd = 2, lty = 2)

## ---- Block 7 ----
M = 10^4                        # number of simulations
n = 5                           # sample size
y = numeric(M)                  # array of length M

for(i in 1:M){
  u = runif(n)                  # simulate from U(0,1)
  x = -1/lambda * log(1 - u)    # probability integral transform
  y[i] = mean(x)                # realization of Y_n
}

sum(abs(y - 1/lambda) < eps)/M  # approximate probability

## ---- Block 8 ----
par(mfrow = c(1,1))
M = 10^2                                   # number of replications
n_vals = seq(1, 500, by = 2)               # sample sizes
prob_vals = numeric(length = length(n_vals))
for(j in 1:length(n_vals)){
  n = n_vals[j]
  y = numeric(M)
  for(i in 1:M){
    u = runif(n)                           # simulate from U(0,1)
    x = -1/lambda * log(1 - u)             # inverse transformation
    y[i] = mean(x)                         # sample mean
  }
  prob_vals[j] = sum(abs(y - 1/lambda) < eps)/M  # estimated probability
}

plot(n_vals, prob_vals, type = "l", col = "red",
     lwd = 2, cex.lab = 1.4, xlab = "Sample size (n)",
     ylab = "Probability", main = expression(P(abs(Y[n] - frac(1,lambda)) < epsilon)))
abline(h = 1, col = "grey", lwd = 2, lty = 2)  # reference line at 1

## ---- Block 9 ----
n = 1000
a = 0
b = 1/(1:n)
x = sqrt(1:n)*runif(n = n, min = a, max = b)
plot(1:n, x, type = "l", col = "red", ylab = expression(X[n]),
     xlab = expression(n), cex.lab = 1.3, lwd = 2)
abline(h = 0, col = "blue", lwd = 3, lty = 2)

## ---- Block 10 ----
par(mfrow = c(1, 2))

n_values = c(1, 3, 5, 10)
colours = c("red", "blue", "magenta", "purple")
line_types = 1:4

for (i in seq_along(n_values)) {
  n <- n_values[i]
  curve(dnorm(x, mean = 0, sd = 1/sqrt(n)), from = -3, to = 3,
        col = colours[i], lwd = 2, lty = line_types[i], 
        ylim = c(0, 1.4), ylab = expression(f[n](x)), add = (i > 1))
}

legend("topright", legend = paste("n =", n_values),
       col = colours, lwd = 2, lty = line_types, bty = "n")

for (i in seq_along(n_values)) {
  n <- n_values[i]
  curve(pnorm(x, mean = 0, sd = 1/sqrt(n)), from = -3, to = 3,
        col = colours[i], lwd = 2, lty = line_types[i], 
        ylim = c(0, 1.2), ylab = expression(F[n](x)), add = (i > 1))
}

# Limiting CDF
F <- function(x) {1 * (x >= 0)}
curve(F(x), from = -3, to = 3, add = TRUE,
      col = "grey", lwd = 2)

legend("topleft", legend = paste("n =", n_values),
       col = colours, lwd = 2, lty = line_types, bty = "n")

## ---- Block 11 ----
par(mfrow = c(2,3))
p = 0.3                                    # true P(success)
n_vals = c(5, 10, 20, 50, 100, 500)        # sample sizes
M = 1000                                   # number of replications

for(n in n_vals){                          # loop over sample sizes
  p_hat = numeric(length = M)
  for(i in 1:M){                           # loop on replications
    x = rbinom(n = n, size = 1, prob = p)  # simulate coin tosses
    p_hat[i] = sum(x)/n                    # sample proportion
  }
  hist(p_hat, probability = TRUE,
       main = paste("n = ", n),
       xlab = expression(widehat(p[n])),
       xlim = c(0, 1), cex.lab = 1.3, cex.main = 1.3)
  abline(v = p, col = "blue", lwd = 2, lty = 2)
}

## ---- Block 12 ----
par(mfrow = c(2,3))
p = 0.3                                      # probability of head
n_vals = c(5, 10, 20, 50, 100, 500)          # sample sizes
M = 1000                                     # number of replications

for(n in n_vals){                            # loop over sample sizes
  p_hat = numeric(length = M)
  for(i in 1:M){                             # loop for repetitions
    x = rbinom(n = n, size = 1, prob = p)    # simulate coin tosses
    p_hat[i] = sum(x)/n                      # estimate of p
  }
  hist(p_hat, probability = TRUE,
       main = paste("n = ", n), xlab = expression(widehat(p[n])),
       cex.lab = 1.3, cex.main = 1.3)
  curve(dnorm(x, mean = p, sd = sqrt(p*(1-p)/n)),
        add = TRUE, col = "red", lwd = 2)    # overlay normal PDF
}

## ---- Block 13 ----
par(mfrow = c(1,3))
curve(dexp(x, rate = 1/1), col = "red", -1, 6, lwd = 2,
      main = expression(paste(beta, " = ", 1)),
      cex.main = 1.4, cex.lab = 1.3)
curve(dexp(x, rate = 1/2), col = "red", -1, 10, lwd = 2,
      main = expression(paste(beta, " = ", 2)),
      cex.main = 1.4, cex.lab = 1.3)
curve(dexp(x, rate = 1/0.5), col = "red", -1, 4, lwd = 2,
      main = expression(paste(beta, " = ", 0.5)),
      cex.main = 1.4, cex.lab = 1.3)

## ---- Block 14 ----
par(mfrow = c(2,3))
n_vals = c(5, 10, 20, 50, 100, 500)    # sample sizes
M = 1000                               # number of replications

for(n in n_vals){                      # loop over sample sizes
  sample_means = numeric(length = M)   # storage for sample means
  for(i in 1:M){                       # loop for replications
    x = rexp(n, rate = 1)              # simulate from Exponential(1)
    sample_means[i] = mean(x)          # compute sample mean
  }
  hist(sample_means, probability = TRUE,
       main = paste("n = ", n), xlab = expression(bar(X[n])),
       cex.lab = 1.3, cex.main = 1.3, breaks = 30)
  curve(dnorm(x, mean = 1, sd = 1/sqrt(n)),
        add = TRUE, col = "red", lwd = 2)
}

## ---- Block 15 ----
alpha_vals = c(0.5, 1, 1.5)            # different alpha values
n_vals = 1:1000                        # increasing sample size
par(mfrow = c(1,3))

for(alpha in alpha_vals){              # loop for different alpha
  sample_means = numeric(length = length(n_vals))
  for(n in n_vals){
    x = rcauchy(n = n, location = 0, scale = 1)
    sample_means[n] = mean(abs(x)^alpha) # sample mean of |X|^alpha
  }
  plot(n_vals, sample_means, xlab = "sample size (n)",
       main = bquote(paste(alpha, " = ", .(alpha))),
       cex.main = 1.5, type = "l", col = "red",
       ylab = expression(bar(X[n])), cex.lab = 1.3)
}

## ---- Block 16 ----
alpha = 0.5                                # order of the moment
h = function(x){
  abs(x)^alpha * (1/(pi*(1+x^2)))          # function to integrate
}
integrate(h, -Inf, Inf)                    # numerical integration
integrate(h, -Inf, Inf)$value              # value of the integral

## ---- Block 17 ----
f = function(x){
  (2/x^3) * (x >= 1)                        # PDF
}
F = function(x){
  (1 - 1/x^2) * (x >= 1)                    # CDF
}

# PDF and CDF plots are not shown
curve(f(x), col = "red", -0.5, 4, lwd = 2, cex.lab = 1.3)
curve(F(x), col = "red", -0.5, 4, lwd = 2, cex.lab = 1.3)

par(mfrow = c(2,3))
M = 1000                                # number of replications
n_vals = c(5, 10, 50, 100, 500, 1000)   # different sample sizes

for(n in n_vals){                       # loop over sample sizes
  sample_means = numeric(length = M)    # storage for sample means
  for(i in 1:M){                        # loop for replications
    u = runif(n = n)                    # simulate from U(0,1)
    x = (1 - u)^(-1/2)               # probability integral transform
    sample_means[i] = mean(x)           # compute sample mean
  }
  hist(sample_means, probability = TRUE, breaks = 30,
       xlab = expression(bar(x[n])), main = paste("n = ", n))
}

## ---- Block 18 ----
par(mfrow = c(1,1))
par(mfrow = c(1,1))
n_vals = 1:5000
sample_means = numeric(length = length(n_vals))
for(n in n_vals){
  u = runif(n = n)
  x = (1-u)^(-1/2)
  sample_means[n] = mean(x)
}
plot(n_vals, sample_means, type = "l", col = "magenta",
     xlab = "Sample Size (n)", cex.lab = 1.2, ylab = "")
abline(h = 2, col = "black", lty = 2, lwd = 3)
legend("topright", c("Sample mean", "True mean"), 
       bty = "n", lwd =c(3,3), col = c("magenta", "black"), 
       lty = c(1,2), cex = 1.3)
