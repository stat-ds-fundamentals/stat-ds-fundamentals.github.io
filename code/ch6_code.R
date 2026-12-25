# Chapter 6: Monte Carlo Approximations of Integrals
# Statistical Fundamentals for Data Science Applications
# All R code blocks, in the order of the book.

## ---- Block 1 ----
set.seed(42)
n_simulations = 10000
deadline = 55

# Simulate project phases
foundations = runif(n_simulations, min = 20, max = 30)
pillars     = runif(n_simulations, min = 15, max = 25)
asphalt     = runif(n_simulations, min = 5,  max = 10)

total_days = foundations + pillars + asphalt  # Total project duration
on_time_runs = sum(total_days <= deadline)    # Number of on-time projects
probability  = (on_time_runs / n_simulations) * 100  # Probability (%)

cat("Out of", n_simulations, "simulated projects,",
    on_time_runs, "finished on time.\n")

cat("Probability of finishing within", deadline,   # Print results
    "days is:", probability, "%\n\n")

hist(total_days,                                   # Histogram
     breaks = 40, col = "lightblue",
     main = "Monte Carlo Simulation: Bridge Project Duration",
     xlab = "Total Project Duration (Days)", ylab = "Frequency",
     font.lab = 2)

abline(v = deadline, col = "red", lwd = 3, lty = 2) # Deadline marker

## ---- Block 2 ----
a = 0                                      # lower limit
b = 3                                      # upper limit
g = function(x){
  3*x^2 + 2*x + 5                          # function definition
}
curve(g(x), col = "red", lwd = 2, -1, 4)  # plot function
abline(v = a, lwd = 2, col = "blue", lty = 2)
abline(v = b, lwd = 2, col = "blue", lty = 2)
integrate(g, lower = a, upper = b)         # numerical integration
exact_integral = 51                        # exact integral

## ---- Block 3 ----
n = 1000                                   # sample size
x = runif(n = n, min = a, max = b)        # simulate from Uniform(a,b)
g_vals = numeric(n)                        # array to store g values

for(i in 1:n){
  g_vals[i] = g(x[i])                     # evaluate g(.) at each x
}
print(g_vals)                              # print the values

approx_integral = (b-a) * mean(g_vals)    # approximate integral
print(approx_integral)

cat("The exact integral is ", exact_integral)      # print exact value
cat("Approximate integral is ", approx_integral)

## ---- Block 4 ----
a = 0                                # lower limit
b = 3                                # upper limit
par(mfrow = c(1,2))
curve(g(x), col = "red", lwd = 2, -1, 4)       # left panel: g(x)
abline(v = a, lwd = 2, col = "blue", lty = 2)
abline(v = b, lwd = 2, col = "blue", lty = 2)

n_vals = 1:5000                      # different sample sizes
approx_integral = numeric(length = length(n_vals))
for(n in n_vals){                    # loop over sample sizes
  x = runif(n = n, min = a, max = b) # simulate from Uniform(a,b)
  g_vals = numeric(n)
  for(i in 1:n){
    g_vals[i] = g(x[i])              # evaluate g(.) at each x
  }
  approx_integral[n] = (b-a) * mean(g_vals) # Monte Carlo estimate
}

plot(n_vals, approx_integral, col = "grey", lwd = 2, 
     type = "l", xlab = "Sample size (n)", ylab = " ") 
abline(h = exact_integral, lty = 2, 
       col = "blue", lwd = 2)
legend("bottomright", legend = c(expression(widehat(I[n])), 
                                 expression(I)), 
       col = c("grey", "blue"), lwd = 2, 
       lty = c(1,2), bty = "n")

## ---- Block 5 ----
g = function(x){
  abs(sin(100*x) + cos(200*x))          # function to integrate
}
curve(g(x), col = "red", lwd = 2, 0, 1) # plot function over [0,1]
integrate(g, 0, 1, subdivisions = 10000) # numerical integral using R

n = 10000                               # number of simulations
x = runif(n = n)                        # simulate from Uniform(0,1)
g_vals = numeric(length = n)            # storage for g values

for(i in 1:n){
  g_vals[i] = g(x[i])                   # evaluate g(.) at each x
}
mean(g_vals)                            # Monte Carlo estimate

## ---- Block 6 ----
Error in integrate(g, 0, 1) : maximum number of subdivisions reached

## ---- Block 7 ----
integrate(g, 0, 1, subdivisions = 10000)

## ---- Block 8 ----
g = function(x){
  exp(-2*x) * x^5 * (x >= 0)                # function to integrate
}
a = 0                                        # lower limit
b = +Inf                                     # upper limit
out = integrate(g, a, b)                     # numerical integration
print(out)                                   # print full output
exact_integral = out$value                   # extract value

## ---- Block 9 ----
psi_1 = function(x){
  exp(-x) * x^5 * (0 < x)                   # definition of psi_1
}
n = 1000                                    # number of random samples
x = rexp(n = n, rate = 1)                   # simulation from Exp(1)
psi_1_vals = numeric(length = n)            # storage for psi_1 values

for(i in 1:n){
  psi_1_vals[i] = psi_1(x[i])               # evaluate psi_1 at each x
}

I_1 = mean(psi_1_vals)                      # Monte Carlo estimate
print(I_1)                                  # print the estimate I_1

## ---- Block 10 ----
psi_2 = function(x){
  x^5/2                                     # definition of psi_2
}
x = rexp(n = n, rate = 2)                   # simulate from Exp(2)
psi_2_vals = numeric(length = n)            # storage for psi_2 values

for(i in 1:n){
  psi_2_vals[i] = psi_2(x[i])               # evaluate psi_2 at each x
}

I_2 = mean(psi_2_vals)                      # Monte Carlo estimate I_2
print(I_2)                                  # print the estimate

## ---- Block 11 ----
n_vals = 1:1000                             # varied sample sizes
I_1 = I_2 = numeric(length = length(n_vals)) # storage for estimates

for(n in n_vals){
  x = rexp(n = n, rate = 1)                 # simulate from Exp(1)
  psi_1_vals = numeric(length = n)
  for(i in 1:n){
    psi_1_vals[i] = psi_1(x[i])             # evaluate psi_1 at each x
  }
  I_1[n] = mean(psi_1_vals)                 # estimate I_1

  x = rexp(n = n, rate = 2)                 # simulate from Exp(2)
  psi_2_vals = numeric(length = n)
  for(i in 1:n){
    psi_2_vals[i] = psi_2(x[i])             # evaluate psi_2 at each x
  }
  I_2[n] = mean(psi_2_vals)                 # estimate I_2
}

par(mfrow = c(1,2))
plot(n_vals, I_1, col = "grey", lwd = 2, type = "l", cex.lab = 1.5,
     ylab = expression(italic(I)[1]), xlab = "Sample size (n)")
abline(h = exact_integral, col = "blue", lwd = 2, lty = 2)

plot(n_vals, I_2, col = "grey", lwd = 2, type = "l",
     ylab = expression(italic(I)[2]), xlab = "Sample size (n)", cex.lab = 1.5)
abline(h = exact_integral, col = "blue", lwd = 2, lty = 2)

## ---- Block 12 ----
n = 100                                     # number of simulations
M = 5000                                    # number of replications
I_1 = numeric(length = M)                   # storage for I_1 estimates
I_2 = numeric(length = M)                   # storage for I_2 estimates

for(m in 1:M){                              # loop on replications
  x = rexp(n = n, rate = 1)                 # simulate from Exp(1)
  psi_1_vals = numeric(length = n)
  for(i in 1:n){                            # loop on sample size
    psi_1_vals[i] = psi_1(x[i])             # evaluate psi_1 at each x
  }
  I_1[m] = mean(psi_1_vals)                 # Monte Carlo estimate I_1

  x = rexp(n = n, rate = 2)                 # simulate from Exp(2)
  psi_2_vals = numeric(length = n)
  for(i in 1:n){
    psi_2_vals[i] = psi_2(x[i])             # evaluate psi_2 at each x
  }
  I_2[m] = mean(psi_2_vals)                 # Monte Carlo estimate I_2
}

mean(I_1)                                   # expectation of I_1
sd(I_1)                                     # standard error of I_1
mean(I_2)                                   # expectation of I_2
sd(I_2)                                     # standard error of I_2

par(mfrow = c(1,2))
hist(I_1, probability = TRUE, main = paste("n = ", n),
     xlab = expression(widehat(I[1])), cex.lab = 1.4, breaks = 30)
points(exact_integral, 0, pch = 19, col = "red", cex = 1.5)

hist(I_2, probability = TRUE, main = paste("n = ", n),
     xlab = expression(widehat(I[2])),
     cex.lab = 1.4, breaks = 30, xlim = c(0, 25))
points(exact_integral, 0, pch = 19, col = "red", cex = 1.5)

## ---- Block 13 ----
set.seed(42)
N = 10000

# Reaction happens when X > 4
# X ~ N(0,1) so P(X > 4) is very small

p_true = pnorm(4, lower.tail = FALSE)
cat("True p =", p_true, "\n")

# Standard Monte Carlo
x_mc = rnorm(N, mean = 0, sd = 1)
p_mc = mean(x_mc > 4)
cat("Monte Carlo estimate =", p_mc, "\n")

# Importance Sampling
# Sample from N(4,1) instead -- right where reactions happen
x_is = rnorm(N, mean = 4, sd = 1)

# Compute weights: f(x)/g(x)
w = dnorm(x_is, mean = 0, sd = 1) /
    dnorm(x_is, mean = 4, sd = 1)

p_is = mean(w * (x_is > 4))
cat("Importance Sampling estimate =", p_is, "\n")

## ---- Block 14 ----
par(mfrow = c(1,1))
curve(dnorm(x), col = "red", lwd = 3, -5, 5,
      ylab = "f(x)")
curve(dcauchy(x), col = "purple", lwd = 3,
      add = TRUE, lty = 2)
legend("topright", legend = c("Standard Normal", "Standard Cauchy"),
       col = c("red", "purple"), lwd = c(3, 3),
       lty = c(1, 2), bty = "n", cex = 1.2)

## ---- Block 15 ----
par(mfrow = c(1,2))
set.seed(123)
h = function(x){
  sqrt(abs(x))                           # the integrand h(x)
}
f = function(x){
  dcauchy(x)                             # PDF f: standard Cauchy
}
g = function(x){
  dnorm(x)                               # candidate PDF g: N(0,1)
}
psi = function(x){
  h(x) * f(x) / g(x)                     # importance weights psi(x)
}

n_vals = 1:1000                          # increasing sample sizes
I_hat = numeric(length = length(n_vals)) # storage for estimates

for(n in n_vals){
  x = rnorm(n)                           # simulate from g = N(0,1)
  I_hat[n] = mean(psi(x))                # importance sampling estimate
}

plot(n_vals, I_hat, type = "l", col = "red",
     ylab = expression(italic(I[n])), xlab = "n", cex.lab = 1.5, main = "(a)")

## ---- Block 16 ----
h = function(x){
  sqrt(abs(x))                         # the integrand h(x)
}
f = function(x){
  dnorm(x)                             # PDF f: standard normal
}
g = function(x){
  dcauchy(x)                           # candidate PDF: standard Cauchy
}
psi = function(x){
  h(x) * f(x) / g(x)                   # importance weights psi(x)
}

n_vals = 1:1000                        # increasing sample sizes
I_hat = numeric(length = length(n_vals))

for(n in n_vals){
  x = rcauchy(n)                       # simulate from g: Cauchy
  I_hat[n] = mean(psi(x))            
}

plot(n_vals, I_hat, type = "l", col = "red",
     ylab = expression(italic(I[n])), xlab = "n", , main = "(b)")
