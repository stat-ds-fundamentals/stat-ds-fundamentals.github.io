# Chapter 9: Testing of Hypothesis and Power Curves
# Statistical Fundamentals for Data Science Applications
# All R code blocks, in the order of the book.

## ---- Block 1 ----
mu_0 = 4                      # H_0: mu <= mu_0
sigma2 = 1                    # known
n = 20                        # sample size

mu_true = 4                   # H_0 is actually true
x = rnorm(n = n, mean = mu_true, sd = sqrt(sigma2))
                              # we use the above H_0 true value
mean(x) > mu_0                # But if we get TRUE as the output: so
                              # according to the rule we wrote
                              # above, we end up rejecting H_0
                              # (Type - I error)

mu_true = mu_0 + 0.2          # H_0 is false
x = rnorm(n = n, mean = mu_true, sd = sqrt(sigma2))
mean(x) > mu_0                # output could be TRUE or FALSE

## ---- Block 2 ----
mu_true = 4                              # H_0 is true
rep = 10^5                               # number of replications
error_type_I = logical(length = rep)
for(i in 1:rep){
  x = rnorm(n = n, mean = mu_true, sd = sqrt(sigma2))
  error_type_I[i] = mean(x) > mu_0       # TRUE: Type - I error
}
sum(error_type_I)                        # number of Type - I errors
sum(error_type_I)/rep                    # proportion of Type - I errors

## ---- Block 3 ----
mu_vals_H0 = seq(0, mu_0, by = 0.05)     # values of mu under H_0
prob_type_I = numeric(length = length(mu_vals_H0))
for(j in 1:length(mu_vals_H0)){
  mu_true = mu_vals_H0[j]
  error_type_I = logical(length = rep)
  for(i in 1:rep){
    x = rnorm(n = n, mean = mu_true, sd = sqrt(sigma2))
    error_type_I[i] = mean(x) > mu_0
  }
  prob_type_I[j] = sum(error_type_I)/rep # estimated P(Type - I error)
}
plot(mu_vals_H0, prob_type_I, type = "b", col = "magenta3", 
     lwd = 2, pch = 16, cex = 0.7, xlab = expression(mu), 
     ylab = "Probability of Type-I Error") 

## ---- Block 4 ----
true_prob = 1 - pnorm((mu_0 - mu_vals_H0)/sqrt(sigma2/n))
lines(mu_vals_H0, true_prob, col = "blue",lwd = 2,lty = 2)

legend("topleft",
       legend = c("Simulated Probability",
                  "Theoretical Probability"),
                  col = c("magenta3", "blue"),
       lwd = 2, pch = c(16, NA), lty = c(1, 2), bty = "n",
       cex = 0.85)

## ---- Block 5 ----
mu_vals_H1 = seq(mu_0 + 0.01, 6, by = 0.01)   # values of mu under H_1
prob_correct = numeric(length = length(mu_vals_H1))
for(j in 1:length(mu_vals_H1)){
  mu_true = mu_vals_H1[j]
  reject = logical(length = rep)
  for(i in 1:rep){
    x = rnorm(n = n, mean = mu_true, sd = sqrt(sigma2))
    reject[i] = mean(x) > mu_0             # correct decision
  }
  prob_correct[j] = sum(reject)/rep        # 1 - P(Type - II error)
}

## ---- Block 6 ----
mu_0 = 4                # H_0: mu <= mu_0 (given)
sigma2 = 1              # known
n = 10
fun_beta = function(mu){
  1 - pnorm((mu_0 - mu)/(sqrt(sigma2/n)))   # power function
}

# empty frame first, so that the shading sits behind the curve
curve(fun_beta, xlim = c(2, 6), ylim = c(0, 1), col = NA,
      xlab = expression(mu), ylab = expression(beta(mu)))

mu_L = seq(2, mu_0, length.out = 300)       # Type-I error region
polygon(c(mu_L, rev(mu_L)), c(fun_beta(mu_L), rep(0, length(mu_L))),
        col = "red", density = 15, angle = 45, border = NA)  # hatched

mu_R = seq(mu_0, 6, length.out = 300)       # power region
polygon(c(mu_R, rev(mu_R)), c(fun_beta(mu_R), rep(0, length(mu_R))),
        col = rgb(0, 0.5, 0, 0.25), border = NA)

curve(fun_beta, col = "red", lwd = 2, add = TRUE)   # curve on top
abline(v = mu_0, col = "darkgrey", lwd = 3, lty = 2)
text(mu_0 - 1, 0.5, "P(Type - I Error)",
     col = "red", cex = 1.4)
text(mu_0 + 1, 0.3, "1 - P(Type - II Error)",
     col = "darkgreen", cex = 1.4)
points(mu_0, fun_beta(mu_0), col = "blue",
       cex = 1.5, pch = 19)                 # size of the rule

## ---- Block 7 ----
par(mfrow = c(1,1))
fun_beta_modified = function(mu){
  1 - pnorm((mu_0 - mu + eps)/(sqrt(sigma2/n)))
}

eps = 0
curve(fun_beta_modified, from = 3, to = 5, col = "red", lwd = 2,
      ylab = expression(beta(mu)),
      xlab = expression(mu), cex.lab = 1.4)
points(mu_0, 1 - pnorm(eps/(sqrt(sigma2/n))),
       col = "red", cex = 1.4, pch = 19)       # size for eps = 0
abline(v = mu_0, col = "darkgrey", lwd = 3, lty = 2)

eps = 0.1
curve(fun_beta_modified, from = 3, to = 5, add = TRUE, col = "blue",
      lwd = 2, lty = 2)
points(mu_0, 1 - pnorm(eps/(sqrt(sigma2/n))),
       col = "blue", cex = 1.4, pch = 19)

eps = 0.2
curve(fun_beta_modified, from = 3, to = 5, add = TRUE, col = "magenta",
      lwd = 3, lty = 3)
points(mu_0, 1 - pnorm(eps/(sqrt(sigma2/n))),
       col = "magenta", cex = 1.4, pch = 19)

eps = 0.3
curve(fun_beta_modified, from = 3, to = 5, add = TRUE, col = "darkgreen",
      lwd = 3, lty = 4)
points(mu_0, 1 - pnorm(eps/(sqrt(sigma2/n))),
       col = "darkgreen", cex = 1.4, pch = 19)

legend("topleft",
       legend = expression(epsilon == 0, epsilon == 0.1,
                           epsilon == 0.2, epsilon == 0.3),
       col = c("red", "blue", "magenta", "darkgreen"),
       lwd = c(2, 2, 3, 3), lty = c(1, 2, 3, 4),
       pch = 19, bty = "n", cex = 0.9)

## ---- Block 8 ----
par(mfrow = c(1,2))
alpha = 0.3
curve(dnorm(x), -4, 4, col = "red", lwd = 2,
      xlab = "x", ylab = expression(phi(x)))        # PDF
abline(v = 0, lwd = 2, lty = 2, col = "darkgrey")
curve(pnorm(x), -4, 4, col = "red", lwd = 2,
      xlab = "x", ylab = expression(Phi(x)))        # CDF
abline(v = 0, lwd = 2, lty = 2, col = "darkgrey")
points(0, 1-alpha, col = "darkgreen", pch = 17, cex = 1.5) # height 1 - alpha
points(qnorm(1-alpha), 0, pch = 19, col = "blue",
       cex = 1.5)                                   # Phi^{-1}(1 - alpha)
segments(x0 = 0, y0 = 1-alpha, x1 = qnorm(1-alpha),
         y1 = 1-alpha, col = "blue", lwd = 1.5)
segments(x0 = qnorm(1-alpha), y0 = 1-alpha,
         x1 = qnorm(1-alpha), y1 = 0, col = "blue", lwd = 1.5)

## ---- Block 9 ----
alpha = 0.05
n = 10                                   # original sample size
eps_alpha = qnorm(1-alpha)*sqrt(sigma2/n)
eps = eps_alpha
curve(fun_beta_modified, 3, 6, col = "darkgreen",
      lwd = 3, lty = 1, xlab = expression(mu),
      ylab = expression(beta(mu)), cex.lab = 1.4)
abline(v = mu_0, col = "darkgrey", lwd = 3, lty = 2)
Delta = 0.5
mu_1 = mu_0 + Delta
abline(h = 0, col = "darkgrey", lwd = 2)
points(mu_1, 0, pch = 19, col = "red", cex = 1.3)

fun_beta_modified(mu = mu_1)             # power at mu_1 for n = 10
1 - fun_beta_modified(mu = mu_1)         # Type - II error at mu_1
points(mu_1, fun_beta_modified(mu = mu_1),
       col = "red", pch = 19, cex = 1.3)
points(mu_1, 0.8, col = "royalblue",
       pch = 15, cex = 1.3)              # desired power 80%

## ---- Block 10 ----
n_vals = 10                              # sample sizes used
# desired power 80%
n_Delta = ((qnorm(1-alpha) - qnorm(0.2))*sqrt(sigma2)/Delta)^2
n = round(n_Delta); n_vals = c(n_vals, n)
eps_alpha = qnorm(1-alpha)*sqrt(sigma2/n)
eps = eps_alpha
curve(fun_beta_modified, 3, 6, col = "royalblue",
      lwd = 3, lty = 2, add = TRUE)

# desired power 95%
points(mu_1, 0.95, col = "coral", pch = 17, cex = 1.3)
n_Delta = ((qnorm(1-alpha) - qnorm(0.05))*sqrt(sigma2)/Delta)^2
n = round(n_Delta); n_vals = c(n_vals, n)
eps_alpha = qnorm(1-alpha)*sqrt(sigma2/n)
eps = eps_alpha
curve(fun_beta_modified, 3, 6, col = "coral",
      lwd = 3, lty = 4, add = TRUE)

# desired power 99%
points(mu_1, 0.99, col = "brown", pch = 18, cex = 1.5)
n_Delta = ((qnorm(1-alpha) - qnorm(0.01))*sqrt(sigma2)/Delta)^2
n = round(n_Delta); n_vals = c(n_vals, n)
eps_alpha = qnorm(1-alpha)*sqrt(sigma2/n)
eps = eps_alpha
curve(fun_beta_modified, 3, 6, col = "brown",
      lwd = 3, lty = 5, add = TRUE)
points(mu_0, alpha, pch = 19, col = "darkgrey",
       cex = 1.5)                            # size remains alpha
legend("bottomright", legend = paste("n =", n_vals),
       col = c("darkgreen", "royalblue", "coral", "brown"),
       lty = c(1, 2, 4, 5), lwd = 3, bty = "n")

## ---- Block 11 ----
mu_0 = 4
n = 10
mu_vals = seq(2.5, 5.5, by = 0.01)

mu = 4
x = rnorm(n = n, mean = mu, sd = sqrt(sigma2))
median(x) > mu_0                         # decision for one sample

rep = 1000
logical_reject = logical(length = rep)
for(i in 1:rep){
  x = rnorm(n = n, mean = mu, sd = sqrt(sigma2))
  logical_reject[i] = median(x) > mu_0
}
mean(logical_reject)                     # proportion of rejections

## ---- Block 12 ----
beta_vals_median = numeric(length = length(mu_vals))
for(j in 1:length(mu_vals)){
  mu = mu_vals[j]
  logical_reject = logical(length = rep)
  for(i in 1:rep){
    x = rnorm(n = n, mean = mu, sd = sqrt(sigma2))
    logical_reject[i] = median(x) > mu_0   # rule based on median
  }
  beta_vals_median[j] = mean(logical_reject)
}
plot(mu_vals, beta_vals_median, col = "red",
     lwd = 2, pch = 19, xlab = expression(mu),
     ylab = expression(beta(mu)), cex.lab = 1.3)
abline(v = mu_0, col = "darkgrey", lwd = 3, lty = 2)

beta_vals_mean = numeric(length = length(mu_vals))
for(j in 1:length(mu_vals)){
  mu = mu_vals[j]
  logical_reject = logical(length = rep)
  for(i in 1:rep){
    x = rnorm(n = n, mean = mu, sd = sqrt(sigma2))
    logical_reject[i] = mean(x) > mu_0     # rule based on mean
  }
  beta_vals_mean[j] = mean(logical_reject)
}
points(mu_vals, beta_vals_mean, col = "blue", pch = 1, lwd = 2)
legend("topleft", c("Sample Mean", "Sample Median"),
       col = c("blue", "red"), cex = c(1.3, 1.3),
       bty = "n", pch = c(1, 19))

## ---- Block 13 ----
k = 3:10                                   # absences observed
p_value = 1 - pbinom(k - 1, size = 10, prob = 0.25)
data.frame(k, p_value = round(p_value, 6))

## ---- Block 14 ----
   k  p_value
1  3 0.474407
2  4 0.224125
3  5 0.078127
4  6 0.019728
5  7 0.003506
6  8 0.000416
7  9 0.000030
8 10 0.000001

## ---- Block 15 ----
mu_0 = 2                      # H_0: mu <= mu_0 (hours per day)
sigma2 = 0.36                 # known (sigma = 0.6 hours)
n = 10                        # number of days checked
x = rnorm(n = n, mean = mu_0, sd = sqrt(sigma2))
round(x, 2)                   # daily screen time of an honest Tia
mean(x)                       # average over the 10 days

## ---- Block 16 ----
tia = c(2.1, 3.0, 2.4, 2.8, 1.9, 2.6, 2.2, 3.1, 2.5, 2.4)
x_bar_obs = mean(tia)                    # observed: 2.5 hours
rep = 10^4                               # number of replications
x_bar = numeric(length = rep)
for(i in 1:rep){
  x = rnorm(n = n, mean = mu_0, sd = sqrt(sigma2))
  x_bar[i] = mean(x)                     # average of an honest Tia
}
sum(x_bar >= x_bar_obs)                  # extreme averages
sum(x_bar >= x_bar_obs)/rep              # simulated p-value

## ---- Block 17 ----
1 - pnorm((x_bar_obs - mu_0)/sqrt(sigma2/n))   # exact p-value

## ---- Block 18 ----
hist(x_bar, probability = TRUE, breaks = 40, col = "grey90",
     main = "", xlab = "Average screen time over 10 days (hours)",
     xlim = c(1.3, 3), ylim = c(0, 2.5), cex.lab = 1.2)
curve(dnorm(x, mean = mu_0, sd = sqrt(sigma2/n)), add = TRUE,
      col = "red", lwd = 2)                   # exact density
abline(v = x_bar_obs, col = "blue", lwd = 2, lty = 2)
text(x_bar_obs, 1, "Tia: 2.5 hr", pos = 4, col = "blue")
legend("topleft", legend = c("simulated averages", "exact density",
       "observed average"), col = c("grey50", "red", "blue"),
       lwd = c(8, 2, 2), lty = c(1, 1, 2), bty = "n")

## ---- Block 19 ----
set.seed(3425)  # for reproducibility
lambda = 4      # known
# We are interested in testing only for theta
# H_0: theta <= 1
n = 30
theta = 1.1     # true value, known only to the computer
x = rgamma(n = n, shape = theta, rate = lambda)
hist(x, probability = TRUE, main = "")
curve(dgamma(x, shape = theta, rate = lambda), add = TRUE, col = "red")
legend("topright", legend = "true PDF", col = "red", lwd = 1,
       bty = "n")

## ---- Block 20 ----
# negative log-likelihood function
neg_log_lik = function(theta){
  -sum(dgamma(x, shape = theta, rate = lambda, log = TRUE))
}
# best point under H_0 (theta <= 1)
out_H0 = optim(par = 1, fn = neg_log_lik, method = "L-BFGS-B",
               lower = 0.001, upper = 1)
theta_hat_H0 = out_H0$par
theta_hat_H0
# top of the mountain (MLE)
out = optim(par = 1, fn = neg_log_lik, method = "L-BFGS-B",
            lower = 0.001, upper = 5)
theta_hat = out$par
theta_hat
# plot the negative log-likelihood function
theta_vals = seq(0.01, 5, by = 0.01)
lik_vals = numeric(length = length(theta_vals))
for(i in 1:length(theta_vals)){
  lik_vals[i] = neg_log_lik(theta = theta_vals[i])
}
plot(theta_vals, lik_vals, type = "l", lwd = 2, xlim = c(0.3, 2.5),
     ylim = c(min(lik_vals) - 1, min(lik_vals) + 12))
abline(v = 1, lty = 2)
points(theta_hat_H0, out_H0$value, pch = 21, bg = "white", cex = 1.8)
points(theta_hat, out$value, pch = 19, cex = 1.6)

## ---- Block 21 ----
c = 0.8         # fixed
lik_ratio = exp(-out_H0$value)/exp(-out$value)
lik_ratio
lik_ratio < c   # Reject H_0

## ---- Block 22 ----
# Repeat the above process M = 1000 times for different theta
set.seed(9)     # for reproducibility
theta_vals = seq(0.5, 2, by = 0.01)
power_vals = numeric(length = length(theta_vals))
for(j in 1:length(theta_vals)){
  theta = theta_vals[j]
  M = 1000
  counter_reject = numeric(length = M)
  for (i in 1:M) {
    x = rgamma(n = n, shape = theta, rate = lambda)
    out_H0 = optim(par = 1, fn = neg_log_lik, method = "L-BFGS-B",
                   lower = 0.001, upper = 1)
    out = optim(par = 1, fn = neg_log_lik, method = "L-BFGS-B",
                lower = 0.001, upper = +Inf)
    lik_ratio = exp(-out_H0$value)/exp(-out$value)
    counter_reject[i] = lik_ratio < c   # Reject H_0
  }
  power_vals[j] = mean(counter_reject)
}
plot(theta_vals, power_vals, col = "red", pch = 19,
     xlab = expression(theta), ylab = expression(beta(theta)),
     main = paste("c = ", c), cex.lab = 1.3)
abline(v = 1, col = "blue", lwd = 3, lty = 2)

## ---- Block 23 ----
set.seed(1)     # for reproducibility
theta = 1       # boundary of H_0
rep = 10^4      # number of replications
lik_ratio_vals = numeric(length = rep)
for(i in 1:rep){
  x = rgamma(n = n, shape = theta, rate = lambda)
  out_H0 = optim(par = 1, fn = neg_log_lik, method = "L-BFGS-B",
                 lower = 0.001, upper = 1)
  out = optim(par = 1, fn = neg_log_lik, method = "L-BFGS-B",
              lower = 0.001, upper = +Inf)
  lik_ratio_vals[i] = exp(-out_H0$value)/exp(-out$value)
}
c = quantile(lik_ratio_vals, 0.05)   # cut-off for size 0.05
c
sum(lik_ratio_vals > 0.9999)/rep     # proportion with Lambda = 1

## ---- Block 24 ----
set.seed(2757)   # for reproducibility
theta = 3
f = function(x){
  (3*theta^3/(x+theta)^4)*(x>0)
}
n = 100    # sample size
u = runif(n = n)
x = theta*((1-u)^(-1/3) - 1)   # probability integral transform
par(mfrow = c(1,1))
hist(x, probability = TRUE, breaks = 25, col = "grey85", border = "white",
     main = "", xlab = "x", cex.lab = 1.2)
curve(f, add = TRUE, lwd = 2, n = 400)          # true PDF

## ---- Block 25 ----
neg_logLik = function(theta){
  return(-(n*log(3) + 3*n*log(theta) - 4*sum(log(x+theta))))
}
theta_vals = seq(0.01, 20, by = 0.01)
neg_logLik_vals = numeric(length = length(theta_vals))
for(i in 1:length(theta_vals)){
  neg_logLik_vals[i] = neg_logLik(theta = theta_vals[i])
}
plot(theta_vals, neg_logLik_vals, type = "l", lwd = 2,
     xlim = c(0.5, 8), ylim = min(neg_logLik_vals) + c(-2, 25),
     xlab = expression(theta), ylab = expression(-log~L(theta)),
     cex.lab = 1.2)
out = optim(par = 1, fn = neg_logLik, method = "L-BFGS-B", lower = 0.01,
      upper = 20)
theta_hat = out$par
points(theta_hat, out$value, pch = 19, cex = 1.6)   # solid circle: MLE

## ---- Block 26 ----
c = 0.9               # choice of c (to be determined)
alpha = 0.05          # size of the test
theta_0 = 2           # H_0: theta <= theta_0
out_H0 = optim(par = 1, fn = neg_logLik, method = "L-BFGS-B", lower = 0.01,
               upper = theta_0)
theta_hat_H0 = out_H0$par
abline(v = theta_0, lty = 2, lwd = 2)  # boundary of Theta_0
points(theta_hat_H0, out_H0$value, pch = 21, bg = "white", cex = 1.8,
       lwd = 2)                       # hollow circle: best point under H_0
lik_ratio = exp(-(out_H0$value - out$value))
lik_ratio
lik_ratio < c         # if TRUE then reject H_0

## ---- Block 27 ----
set.seed(1)             # for reproducibility
M = 10000
theta_0 = 4
theta = 3.8 # theta is immaterial here, only for simulation purpose
reject_counter = numeric(length = M)
for(i in 1:M){
  u = runif(n = n)
  x = theta*((1-u)^(-1/3) - 1)
  neg_logLik = function(theta){
    return(-(n*log(3) + 3*n*log(theta) - 4*sum(log(x+theta))))
  }
  out = optim(par = 1, fn = neg_logLik, method = "L-BFGS-B", 
              lower = 0.01, upper = 20)
  out_H0 = optim(par = 1, fn = neg_logLik, method = "L-BFGS-B", 
                 lower = 0.01, upper = theta_0)
  lik_ratio = exp(-(out_H0$value - out$value))
  reject_counter[i] = lik_ratio < c
}
mean(reject_counter)

## ---- Block 28 ----
set.seed(9)             # for reproducibility
M = 5000
theta_vals = seq(3, 6, by = 0.05)
power_vals = numeric(length = length(theta_vals))
for(j in 1:length(theta_vals)){
  theta = theta_vals[j]
  reject_counter = numeric(length = M)
  for(i in 1:M){
    u = runif(n = n)
    x = theta*((1-u)^(-1/3) - 1)
    neg_logLik = function(theta){
      return(-(n*log(3) + 3*n*log(theta) - 4*sum(log(x+theta))))
    }
    # global optimization over H
    out = optim(par = 1, fn = neg_logLik, method = "L-BFGS-B",
                lower = 0.01, upper = 20)
    # local optimization under H0
    out_H0 = optim(par = 1, fn = neg_logLik, method = "L-BFGS-B",
                   lower = 0.01, upper = theta_0)
    lik_ratio = exp(-(out_H0$value - out$value))
    reject_counter[i] = lik_ratio < c
  }
  power_vals[j] = mean(reject_counter)
}
plot(theta_vals, power_vals, pch = 19, cex = 0.7, ylim = c(0, 1),
     xlab = expression(theta), ylab = expression(beta(theta)),
     cex.lab = 1.2, font.main = 1, main = paste("c = ", round(c, 3)))
abline(v = theta_0, lty = 2, lwd = 2)
abline(h = alpha, lty = 3)
text(3.4, 0.9, expression(H[0]), cex = 1.2)
text(5.5, 0.35, expression(H[1]), cex = 1.2)

## ---- Block 29 ----
approx_size = power_vals[which(theta_vals == theta_0)]
approx_size
points(theta_0, approx_size, pch = 21, bg = "white", cex = 2, lwd = 2)

## ---- Block 30 ----
set.seed(11)            # for reproducibility
M = 1000
lik_ratio = numeric(length = M)
for (i in 1:M) {
  u = runif(n = n)
  x = theta_0*((1-u)^(-1/3) - 1)          # simulate using theta = theta_0
  neg_logLik = function(theta){
    return(-(n*log(3) + 3*n*log(theta) - 4*sum(log(x+theta))))
  }
  out = optim(par = 1, fn = neg_logLik, method = "L-BFGS-B",
              lower = 0.01, upper = 20)
  out_H0 = optim(par = 1, fn = neg_logLik, method = "L-BFGS-B",
                 lower = 0.01, upper = theta_0)
  lik_ratio[i] = exp(-(out_H0$value - out$value))
}
c_alpha = quantile(lik_ratio, alpha)
c_alpha
brk = seq(0, 1, by = 0.025)
hist(lik_ratio, probability = TRUE, breaks = brk, ylim = c(0, 3),
     col = ifelse(brk[-1] <= c_alpha, "grey40", "grey85"), border = "white",
     main = "", xlab = expression(Lambda(x)), cex.lab = 1.2)
abline(v = c_alpha, lty = 2, lwd = 2)
text(c_alpha, 2.25, bquote(c[alpha] == .(round(c_alpha, 3))), pos = 4)
text(0.02, 1.05, "area 0.05", pos = 4)

## ---- Block 31 ----
set.seed(9)             # for reproducibility
c = c_alpha
M = 5000
theta_vals = seq(3, 6, by = 0.05)
power_vals = numeric(length = length(theta_vals))
for(j in 1:length(theta_vals)){
  theta = theta_vals[j]
  reject_counter = numeric(length = M)
  for(i in 1:M){
    u = runif(n = n)
    x = theta*((1-u)^(-1/3) - 1)
    neg_logLik = function(theta){
      return(-(n*log(3) + 3*n*log(theta) - 4*sum(log(x+theta))))
    }
    # global optimization over H
    out = optim(par = 1, fn = neg_logLik, method = "L-BFGS-B",
                lower = 0.01, upper = 20)
    # local optimization under H0
    out_H0 = optim(par = 1, fn = neg_logLik, method = "L-BFGS-B",
                   lower = 0.01, upper = theta_0)
    lik_ratio = exp(-(out_H0$value - out$value))
    reject_counter[i] = lik_ratio < c
  }
  power_vals[j] = mean(reject_counter)
}
plot(theta_vals, power_vals, pch = 19, cex = 0.7, ylim = c(0, 1),
     xlab = expression(theta), ylab = expression(beta(theta)),
     cex.lab = 1.2, font.main = 1, main = paste("c = ", round(c, 3)))
abline(v = theta_0, lty = 2, lwd = 2)
abline(h = alpha, lty = 3)
text(3.4, 0.9, expression(H[0]), cex = 1.2)
text(5.5, 0.35, expression(H[1]), cex = 1.2)
points(theta_0, power_vals[which(theta_vals == theta_0)], pch = 21,
       bg = "white", cex = 2, lwd = 2)
cat("the desired choice of c for given alpha is", c_alpha)

## ---- Block 32 ----
set.seed(21)            # for reproducibility
n_vals = c(50, 100)     # two sample sizes
theta_vals = seq(3, 6, by = 0.05)
M_c = 1000              # replications for c_alpha
M = 5000                # replications for the power function
c_alpha_n = numeric(length = length(n_vals))
power_n = matrix(NA, nrow = length(theta_vals), ncol = length(n_vals))
LRT = function(x){      # likelihood ratio for a sample x
  neg_logLik = function(theta){
    -(n*log(3) + 3*n*log(theta) - 4*sum(log(x+theta)))
  }
  out = optim(par = 1, fn = neg_logLik, method = "L-BFGS-B",
              lower = 0.01, upper = 20)
  out_H0 = optim(par = 1, fn = neg_logLik, method = "L-BFGS-B",
                 lower = 0.01, upper = theta_0)
  exp(-(out_H0$value - out$value))
}
for(k in 1:length(n_vals)){
  n = n_vals[k]
  lr = numeric(length = M_c)              # c_alpha for this n
  for(i in 1:M_c){
    u = runif(n = n)
    lr[i] = LRT(theta_0*((1-u)^(-1/3) - 1))
  }
  c_alpha_n[k] = quantile(lr, alpha)
  for(j in 1:length(theta_vals)){         # power for this n
    reject = numeric(length = M)
    for(i in 1:M){
      u = runif(n = n)
      reject[i] = LRT(theta_vals[j]*((1-u)^(-1/3) - 1)) < c_alpha_n[k]
    }
    power_n[j, k] = mean(reject)
  }
}
c_alpha_n
plot(theta_vals, power_n[,2], type = "l", lwd = 2, ylim = c(0, 1),
     xlab = expression(theta), ylab = expression(beta(theta)), cex.lab = 1.2)
lines(theta_vals, power_n[,1], lwd = 2, lty = 2)
abline(v = theta_0, lty = 3); abline(h = alpha, lty = 3)
points(theta_0, alpha, pch = 19, cex = 1.3)
legend("topleft", legend = c("n = 100", "n = 50"), lty = c(1, 2),
       lwd = 2, bty = "n")
n = 100                 # back to the original sample size

## ---- Block 33 ----
set.seed(100)           # a data set (treated as observed data)
u = runif(n = n)
x_obs = 5*((1-u)^(-1/3) - 1)    # we pretend not to know how it was generated
lik_ratio_obs = LRT(x_obs)      # step I: compute the likelihood ratio
lik_ratio_obs
lik_ratio_obs < c_alpha         # reject H_0 at the 5% level?

## ---- Block 34 ----
set.seed(7)             # for reproducibility
M = 10000               # choose M very large
lik_ratio_H0 = numeric(length = M)
for(i in 1:M){          # sampling distribution of Lambda under H_0
  u = runif(n = n)
  lik_ratio_H0[i] = LRT(theta_0*((1-u)^(-1/3) - 1))
}
p_value = sum(lik_ratio_H0 <= lik_ratio_obs)/M
p_value
brk = seq(0, 1, by = 0.02)
hist(lik_ratio_H0, probability = TRUE, breaks = brk, ylim = c(0, 3),
     col = ifelse(brk[-1] <= lik_ratio_obs, "grey30", "grey85"),
     border = "white", main = "", cex.lab = 1.2,
     xlab = expression(Lambda(x)~"under"~H[0]))
abline(v = lik_ratio_obs, lwd = 2)                        
abline(v = quantile(lik_ratio_H0, 0.05), lty = 2, lwd = 2)  # c_alpha
text(lik_ratio_obs, 2.9, expression(Lambda[obs]), pos = 2)
text(quantile(lik_ratio_H0, 0.05), 2.9, expression(c[alpha]), pos = 4)
arrows(0.45, 1.65, lik_ratio_obs - 0.02, 0.36, length = 0.08)
text(0.45, 1.8, paste("dark area = p-value =", round(p_value, 3)), pos = 4)

## ---- Block 35 ----
set.seed(3)             # for reproducibility
M = 1000
p_H0 = numeric(length = M)      # p-values when H_0 is true (theta = 4)
p_H1 = numeric(length = M)      # p-values when H_1 is true (theta = 5)
for(i in 1:M){
  u = runif(n = n)
  p_H0[i] = mean(lik_ratio_H0 <= LRT(4*((1-u)^(-1/3) - 1)))
  u = runif(n = n)
  p_H1[i] = mean(lik_ratio_H0 <= LRT(5*((1-u)^(-1/3) - 1)))
}
par(mfrow = c(1,2))
hist(p_H0, probability = TRUE, breaks = seq(0, 1, by = 0.05), col = "grey85",
     border = "white", main = expression(H[0]~"true"~(theta == 4)),
     xlab = "p-value", cex.lab = 1.2, font.main = 1)
abline(v = 0.05, lty = 2, lwd = 2)
hist(p_H1, probability = TRUE, breaks = seq(0, 1, by = 0.05), col = "grey85",
     border = "white", main = expression(H[1]~"true"~(theta == 5)),
     xlab = "p-value", cex.lab = 1.2, font.main = 1)
abline(v = 0.05, lty = 2, lwd = 2)
mean(p_H0 <= 0.05)              # should be close to 0.05
mean(p_H1 <= 0.05)              # power at theta = 5

## ---- Block 36 ----
lambda = 1.5        # used for simulation
lambda_H0 = 2       # maximum value under H0
n = 30              # sample size
f = function(x){
  lambda*exp(-lambda*x)*(x>=0)   # PDF
}
x = rexp(n = n, rate = lambda)   # simulation of the data
hist(x, probability = TRUE)
curve(f(x), add = TRUE, col = "red", lwd = 2)

## ---- Block 37 ----
Lik = function(param){   # likelihood function
  lambda = param
  return((lambda^n)*exp(-lambda*sum(x))*(lambda>0))
}
lambda_vals = seq(0.01, 5, by = 0.01)
vals = numeric(length = length(lambda_vals))
for(i in 1:length(lambda_vals)){
  vals[i] = Lik(param = lambda_vals[i])
}
plot(lambda_vals, vals, type = "l", lwd = 2, col = "red",
     xlab = expression(lambda), ylab = expression(L(lambda)),
     cex.lab = 1.2)

## ---- Block 38 ----
logLik = function(param){   # Log Likelihood function
  lambda = param
  return(n*log(lambda) - lambda*sum(x))
}
lambda_vals = seq(0.01, 5, by = 0.01) # mesh for lambda values
vals = numeric(length = length(lambda_vals))
for(i in 1:length(lambda_vals)){
  vals[i] = logLik(param = lambda_vals[i])
}
plot(lambda_vals, vals, type = "l", lwd = 2, col = "red",
     xlab = expression(lambda), ylab = expression(l(lambda)),
     cex.lab = 1.2)

## ---- Block 39 ----
neglogLik = function(param){  # negative Log Likelihood
  lambda = param
  return(-n*log(lambda) + lambda*sum(x))
}
lambda_vals = seq(0.01, 5, by = 0.01)
vals = numeric(length = length(lambda_vals))
for(i in 1:length(lambda_vals)){
  vals[i] = neglogLik(param = lambda_vals[i])
}
plot(lambda_vals, vals, type = "l", lwd = 2, col = "red",
     xlab = expression(lambda), ylab = expression(-l(lambda)),
     cex.lab = 1.2)

## ---- Block 40 ----
out_H = optim(par = 1, fn = neglogLik, method = "BFGS",
              hessian = TRUE)
lambda_MLE_H = out_H$par   # MLE

## ---- Block 41 ----
out_H0 = optim(par = 1, fn = neglogLik, method = "L-BFGS-B",
               hessian = TRUE, lower = 0.001, upper = lambda_H0)
lambda_MLE_H0 = out_H0$par   # Restricted MLE

## ---- Block 42 ----
LikRatio = Lik(param = lambda_MLE_H0)/Lik(param = lambda_MLE_H)
print(LikRatio)

## ---- Block 43 ----
c = 0.8                                      # cut-off
M = 1000                                     # number of replications
LikRatio = numeric(length = M)               # likelihood ratio values
for(m in 1:M){
  x = rexp(n = n, rate = lambda)             # simulation of data
  out_H = optim(par = 1, fn = neglogLik, method = "BFGS",
                hessian = TRUE)
  lambda_MLE_H = out_H$par                   # unrestricted MLE
  out_H0 = optim(par = 1, fn = neglogLik, method = "L-BFGS-B",
                 hessian = TRUE, lower = 0.001, upper = lambda_H0)
  lambda_MLE_H0 = out_H0$par                 # restricted MLE under H0
  LikRatio[m] = Lik(param = lambda_MLE_H0)/Lik(param = lambda_MLE_H)
}
prob_reject = sum(LikRatio <= c)/M           # proportion of rejections
print(prob_reject)

## ---- Block 44 ----
c = 0.8             # Reject if Likelihood Ratio <= 0.8
M = 1000
lambda_vals = seq(0.1, 5, by = 0.1)          # grid of lambda values
prob_reject = numeric(length = length(lambda_vals))
for(i in 1:length(lambda_vals)){
  lambda = lambda_vals[i]
  LikRatio = numeric(length = M)
  for(m in 1:M){
    x = rexp(n = n, rate = lambda)
    out_H = optim(par = 1, fn = neglogLik, method = "BFGS",
                  hessian = TRUE)
    lambda_MLE_H = out_H$par    # unrestricted MLE
    out_H0 = optim(par = 1, fn = neglogLik, method = "L-BFGS-B",
                   hessian = TRUE, lower = 0.001, upper = lambda_H0)
    lambda_MLE_H0 = out_H0$par  # restricted MLE
    LikRatio[m] = Lik(param = lambda_MLE_H0)/
                  Lik(param = lambda_MLE_H)
  }
  prob_reject[i] = sum(LikRatio <= c)/M  # proportion of rejection
}
print(prob_reject)
par(mfrow = c(1,1))
plot(lambda_vals, prob_reject, type = "p", pch = 19,
     col = "red", xlab = expression(lambda),
     ylab = expression(beta(lambda)))
abline(v = lambda_H0, col = "grey", lwd = 3, lty = 2)
text(1, 0.4, expression(H[0]), cex = 1.4)
text(4, 0.4, expression(H[1]), cex = 1.4)

## ---- Block 45 ----
c = 0.8
M = 1000
LikRatio = numeric(length = M)
for(m in 1:M){
  x = rexp(n = n, rate = lambda_H0) # simulation from lambda_0
  out_H = optim(par = 1, fn = neglogLik, method = "BFGS",
                hessian = TRUE)
  lambda_MLE_H = out_H$par
  out_H0 = optim(par = 1, fn = neglogLik, method = "L-BFGS-B",
                 hessian = TRUE, lower = 0.001, upper = lambda_H0)
  lambda_MLE_H0 = out_H0$par
  LikRatio[m] = Lik(param = lambda_MLE_H0)/Lik(param = lambda_MLE_H)
}
size = sum(LikRatio <= c)/M
cat("estimated size is ", size)

## ---- Block 46 ----
c_vals = c(0.7, 0.9)    # two different rules
lambda_vals = seq(0.1, 5, by = 0.1)
M = 1000
prob_reject = matrix(data = NA, nrow = length(lambda_vals),
                     ncol = length(c_vals))
for(j in 1:length(c_vals)){
  c = c_vals[j]
  for(i in 1:length(lambda_vals)){
    lambda = lambda_vals[i]
    LikRatio = numeric(length = M)
    for(m in 1:M){
      x = rexp(n = n, rate = lambda)  # simulation
      out_H = optim(par = 1, fn = neglogLik,
                    method = "BFGS", hessian = TRUE)
      lambda_MLE_H = out_H$par   # unrestricted MLE
      out_H0 = optim(par = 1, fn = neglogLik,
                     method = "L-BFGS-B",
                     hessian = TRUE, lower = 0.001,
                     upper = lambda_H0)
      lambda_MLE_H0 = out_H0$par   # restricted MLE
      LikRatio[m] =
        Lik(param=lambda_MLE_H0)/Lik(param=lambda_MLE_H)
    }
    prob_reject[i,j] = sum(LikRatio <= c)/M
  }
}
plot(lambda_vals, prob_reject[,1], type = "p", pch = 19,
     col = "red", xlab = expression(lambda),
     ylab = expression(beta(lambda)))
points(lambda_vals, prob_reject[,2], type = "p",
       col = "blue", lwd = 2, cex = 1.4)
abline(v = lambda_H0, col = "grey", lwd = 3, lty = 2)
text(1, 0.4, expression(H[0]), cex = 1.4)
text(4, 0.4, expression(H[1]), cex = 1.4)
legend("topleft", legend = c("c = 0.7", "c = 0.9"),
       pch = c(19,1), col = c("red", "blue"),
       bty = "n", cex = c(1.5,1.5))

## ---- Block 47 ----
par(mfrow = c(2,3)) 
lambda_vals = c(3, 5, 7, 10, 12, 15) # Poisson rate parameter 
for(lambda in lambda_vals){ 
  x = 0:25      # support of Poisson 
  probs = dpois(x = x, lambda = lambda) # Poisson PMF 
  plot(x, probs, type = "p", pch = 19, cex.lab = 1.2, 
       col = "red", ylab = "P(X=x)", cex.main = 1.4, 
       main = bquote(paste(lambda, " = ", .(lambda)))) 
  curve(dnorm(x, mean = lambda, sd = sqrt(lambda)),  
        add = TRUE, col = "blue", lwd = 2) 
} 

## ---- Block 48 ----
n_vals = c(3,5,10,20,30,50)  # varying sample size
par(mfrow = c(2,3))
lambda_0 = 3                 # parameter under H0
for(n in n_vals){
  rep = 10000                # number of replications
  test_stat = numeric(length = rep)  # test statistics
  for(i in 1:rep){
    x = rpois(n = n, lambda = lambda_0)  # Simulation
    test_stat[i] = (mean(x) - lambda_0)/sqrt(mean(x)/n)
  }
  hist(test_stat, probability = TRUE,
       main = paste("n = ", n), cex.main = 1.4,
       xlab = expression(W[n]), breaks = 20)
  curve(dnorm(x, mean = 0, sd = 1), add = TRUE,
        col = "red", lwd = 2)
}

## ---- Block 49 ----
n_vals = c(5, 10, 20, 30, 50, 100) # different sample size 
par(mfrow = c(2,3)) 
lambda_vals = seq(1, 5, by = 0.1) 
for(n in n_vals){ 
  power_vals = numeric(length = length(lambda_vals)) 
  for (j in 1:length(lambda_vals)) { 
    lambda = lambda_vals[j] 
    rep = 10000     # number of replications 
    test_stat = numeric(length = rep)
    for(i in 1:rep){ 
      x = rpois(n = n, lambda = lambda) 
      test_stat[i] = (mean(x) - lambda_0)/sqrt(mean(x)/n) 
    } 
    power_vals[j] = sum(abs(test_stat)>1.96)/rep 
  } 
  plot(lambda_vals, power_vals, col = "red",type = "l", xlab = expression(lambda),  
       ylab = expression(beta(lambda)), lwd = 2, 
       ylim = c(0,1), main = paste("n = ", n), 
       cex.main = 1.3, cex.lab = 1.4) 
  abline(v = lambda_0, col = "grey", lwd = 2, lty = 2) 
  abline(h = 0.05, lty = 2, col = "blue", lwd = 2) 
  points(lambda_0, 0, pch = 19, col = "magenta",  
         cex = 1.5) 
} 

## ---- Block 50 ----
delta = 1
lambda_0 = 6
alpha = 0.05
g = function(n){
  0.1 - pnorm(qnorm(1-alpha/2) - delta/sqrt((lambda_0+delta)/n)) +
    pnorm(-qnorm(1-alpha/2) - delta/sqrt((lambda_0+delta)/n))
}
par(mfrow = c(1,1))
curve(g, 40, 150, col = "red", lwd = 2, xlab = "n", ylab = "g(n)")
abline(h = 0, col = "blue", lwd = 2, lty = 2)
uniroot(g, c(40, 100))
points(uniroot(g, c(40, 100))$root, 0, pch = 19,
       col = "blue", cex = 2)
sample_size = ceiling(uniroot(g, c(40, 100))$root)

## ---- Block 51 ----
n = 50                       # sample size population 1
m = 50                       # sample size population 2
mu = 3                       # true parameter population 1
theta = 3                    # true parameter population 2
x = rbeta(n = n, shape1 = mu, shape2 = 1)
y = rbeta(n = m, shape1 = theta, shape2 = 1)

## ---- Block 52 ----
Lik = function(param){
  mu = param[1]
  theta = param[2]
  return(prod(dbeta(x, shape1 = mu, shape2 = 1))*
           prod(dbeta(y, shape1 = theta, shape2 = 1)))
}

## ---- Block 53 ----
mu_vals = seq(1, 5, by = 0.1)
theta_vals = seq(1, 5, by = 0.1)
vals = matrix(data = NA, nrow = length(mu_vals), 
              ncol = length(theta_vals))
for(i in 1:length(mu_vals)){
  for(j in 1:length(theta_vals)){
    vals[i,j] = Lik(c(mu_vals[i], theta_vals[j]))
  }
}
persp(mu_vals, theta_vals, vals, col = "yellow", xlab = '\U00B5', 
      ylab = '\U003B8', zlab = 'L(\U00B5,\U003B8)')

neg_LogLik = function(param){
  mu = param[1]
  theta = param[2]
  return(- log(prod(dbeta(x, shape1 = mu, shape2 = 1))*
                 prod(dbeta(y, shape1 = theta, shape2 = 1))))
}

mu_vals = seq(0.1, 20, by = 1)
theta_vals = seq(0.1, 20, by = 1)
vals = matrix(data = NA, nrow = length(mu_vals), 
              ncol = length(theta_vals))
for(i in 1:length(mu_vals)){
  for(j in 1:length(theta_vals)){
    vals[i,j] = neg_LogLik(c(mu_vals[i], theta_vals[j]))
  }
}
persp(mu_vals, theta_vals, vals, col="grey", theta = 30, xlab = '\U00B5', 
      ylab = '\U003B8', zlab = '-log(L(\U00B5,\U003B8))')

## ---- Block 54 ----
out = optim(par = c(2,2), fn = neg_LogLik, 
            method = "BFGS", hessian = TRUE)
mu_hat = out$par[1]
theta_hat = out$par[2]

## ---- Block 55 ----
neg_H0_LogLik = function(param){
  return(- log(prod(dbeta(x, shape1 = param, shape2 = 1))*
                 prod(dbeta(y, shape1 = param, shape2 = 1))))
}

## ---- Block 56 ----
M = 1000                        # number of replications
mu_hat = numeric(M)             # MLE of mu 
theta_hat = numeric(M)          # MLE of theta
param_H0 = numeric(M)           # MLE under H0
maxLik_H = numeric(M)           # Unrestricted MLE
maxLik_H0 = numeric(M)          # restricted MLE
for(j in 1:M){
  x = rbeta(n = n, shape1 = mu, shape2 = 1)
  y = rbeta(n = m, shape1 = theta, shape2 = 1)
  out = optim(par = c(2,2), fn = neg_LogLik, 
              method = "BFGS", hessian = TRUE) # global MLE
  mu_hat[j] = out$par[1]
  theta_hat[j] = out$par[2]
  
  out_H0 = optim(par = 2, fn = neg_H0_LogLik, # restricted MLE
                 method = "BFGS", hessian = TRUE) 
  param_H0[j] = out_H0$par
  
  maxLik_H[j] = Lik(param = c(mu_hat[j], theta_hat[j]))
  maxLik_H0[j] = Lik(param = c(param_H0[j], param_H0[j]))
}

## ---- Block 57 ----
par(mfrow = c(1,2))
hist(mu_hat, probability = TRUE, main = " ",
     xlab = expression(widehat(mu)), cex.lab = 1.4,
     breaks = 30)
hist(theta_hat, probability = TRUE, main = " ",
     xlab = expression(widehat(theta)), cex.lab = 1.4,
     breaks = 30)

## ---- Block 58 ----
par(mfrow = c(1,2))
Lambda = maxLik_H0/maxLik_H # likelihood ratio
Lambda = Lambda[Lambda <= 1]
hist(Lambda, probability = TRUE, xlab = expression(Lambda),
     main = "", breaks = 30, cex.lab = 1.4,
     col = "lightgrey")
title(bquote(paste("(n,m) = (", .(n), ",", .(m),")") ), 
      cex.main = 1.5)
W = -2*log(Lambda)
hist(W, probability = TRUE, col = "lightgrey", breaks = 30,
     xlab = expression(-2~log~(Lambda)), main = "",
     cex.lab = 1.4)
curve(dchisq(x, df = 1), col = "red", lwd = 2, add = TRUE)
title(bquote(paste("(n,m) = (", .(n), ",", .(m),")") ), 
      cex.main = 1.5)

## ---- Block 59 ----
par(mfrow = c(1,1))
n = 19                            # sample size from population 1
m = 19                            # sample size from population 2
p1 = 0.4                          # true proportion of population 1
p2 = 0.4                          # true proportion of population 2
alpha = 0.05                      # level of significance
rep = 500                         # number of replications
test_stat = numeric(length = rep) # test statistic
for(i in 1:rep){
  x = rbinom(n = 1, size = n, prob = p1) # successes out of n
  y = rbinom(n = 1, size = m, prob = p2) # successes out of m
  p1_hat = x/n; p2_hat = y/m             # sample proportion
  delta_hat = p1_hat - p2_hat            # difference
  se_delta_hat = sqrt(p1_hat*(1-p1_hat)/n + 
                        p2_hat*(1-p2_hat)/m)
  
  test_stat[i] = delta_hat/se_delta_hat  # test statistic
}
# null distribution of T
hist(test_stat, probability = TRUE, xlim = c(-6,6),
     xlab = expression(T[delta]), main = " ") 

## ---- Block 60 ----
p1_hat = 7/n                      # sample proportion for population 1
p2_hat = 5/m                      # sample proportion for population 2
delta_hat = p1_hat - p2_hat       # observed difference

se_delta_hat = sqrt(p1_hat*(1-p1_hat)/n + p2_hat*(1-p2_hat)/m)
test_stat = delta_hat/se_delta_hat # test statistic
print(test_stat)

par(mfrow = c(1,1))
curve(dnorm(x), -3, 3, col = "red", lwd = 2)
abline(v = qnorm(1-alpha/2), lwd = 2, col = "blue", lty = 2)
abline(v = qnorm(alpha/2), lwd = 2, col = "blue", lty = 2)
points(test_stat, 0, pch = 19, cex = 1.4, col = "magenta")
p_value = 2*(1 - pnorm(abs(test_stat)))     # two-sided p-value
print(p_value)
# help(prop.test)
prop.test(x = c(7, 5), n = c(19, 19), correct = FALSE)

## ---- Block 61 ----
n = 10                                  # sample size
rep = 100                               # number of replications
mu_vals = seq(-3, 3, length.out = 100) 
mu_0 = 0                                # null hypothesis
# true sigma (used only to simulate the data)
sigma = 1                               
alpha = 0.05                            # level of significance
power_vals = numeric(length = length(mu_vals))

for(i in 1:length(mu_vals)){
  counter = 0
  for(j in 1:rep){
    x = rnorm(n = n, mean = mu_vals[i], sd = sigma)
    w = abs((mean(x)- mu_0)/(sd(x)/sqrt(n)))
    if(w > qt(1-alpha/2, df = n-1))
      counter = counter + 1
  }
  power_vals[i] = counter/rep
}
plot(mu_vals, power_vals, type = "l", col = 'red', lwd = 2, 
     ylab = expression(beta(mu)), xlab = expression(mu))
abline(h = alpha, lty = 2, lwd = 3, col = "magenta")

## ---- Block 62 ----
par(mfrow = c(1,2))
alpha = 0.1
theta_null = 0
z_alpha = qnorm(1-alpha)
n = 30
sigma = 1

beta_1 = function(x){
  pnorm(-z_alpha + (theta_null-x)/(sigma/(sqrt(n))))
}
curve(beta_1(x), -1, 1, col = "red", lwd = 2, lty = 1,
      ylab = expression(beta(theta)), xlab = expression(theta),
      cex.lab = 1.4)
abline(v = 0, col = "black", lwd=2)

beta_2 = function(x){
  1- pnorm(+z_alpha + (theta_null-x)/(sigma/(sqrt(n))))
}
curve(beta_2(x), col = "blue", lwd = 2, lty = 2, add = TRUE)
z_alpha_by_2 = qnorm(1-alpha/2)

beta_3 = function(x){
  a = pnorm(-z_alpha_by_2 +(theta_null-x)/(sigma/sqrt(n)))
  b = 1- pnorm(z_alpha_by_2 + (theta_null-x)/(sigma/sqrt(n)))
  return(a+b)
}
curve(beta_3(x), col = "magenta", lty = 3,
      add = TRUE, lwd = 3)
legend(-1, 0.3, legend = c("test 1", "test 2", "test 3"),
       lwd = c(2,2,3), col = c("red","blue","magenta"), bty = "n",
       lty = c(1,2,3))

# Demonstration of tests by simulation
rep = 1000
theta_vals = seq(-1,1, length.out = 100)
power_vals = matrix(NA, nrow = length(theta_vals), ncol = 3)
for(i in 1:length(theta_vals)){
  counter = matrix(NA, nrow = rep, ncol = 3)
  for (j in 1:rep) {
    x = rnorm(n, mean = theta_vals[i], sd=sigma)
    x_bar = mean(x)
    if(x_bar< -z_alpha*sigma/sqrt(n) +theta_null)
      counter[j,1] = 1
    else
      counter[j,1] = 0
    
    if(x_bar > z_alpha*sigma/sqrt(n) +theta_null)
      counter[j,2] = 1
    else
      counter[j,2] = 0
    
    if(x_bar < -z_alpha_by_2*sigma/sqrt(n) + theta_null |
       x_bar > z_alpha_by_2*sigma/sqrt(n) + theta_null)
      counter[j,3] = 1
    else
      counter[j,3] = 0
  }
  power_vals[i,] = colMeans(counter)
}
matplot(theta_vals, power_vals,type = "l", lwd=3, 
        lty =c(2,3,4), col =2:4, 
        ylab = expression(beta(theta)), xlab = 
          expression(theta),
        cex.lab = 1.4)
legend(-1,0.35, legend = c("test 1", "test 2", "test 3"), 
       lwd=c(3,3,3), col = 2:4,lty=2:4,bty= "n")

## ---- Block 63 ----
p_seq = c(seq(0.001,0.999, length.out = 100))
n = 3                                        # sample size
alpha = 0.05                                 # level of the test
power = numeric(length = length(p_seq))
M = 1000                                     # number of replications

for (i in 1:length(p_seq)) {
  p = p_seq[i]                               # probability
  counter = 0 
  for (j in 1:M) {
    x = rbinom(n = n, size = 1, prob = p)
    p_hat = mean(x)                          # sample proportion
    se_hat = sqrt(p_hat*(1-p_hat)/n)
    w = abs((p_hat - 0.5)/se_hat)            # test statistic
    if(w > qnorm(1-alpha/2)){
      counter = counter + 1                  # rejected
    }
  }
  power[i] = counter/M                       # rejection proportion
  
}
plot(p_seq, power, type = "p", pch = 19, col="red",
     ylim = c(0,1), xlab = expression(italic(p)),
     ylab = expression(beta(italic(p))), cex.lab =1.5,
     main = paste("n = ", n), cex.main = 1.4)

## ---- Block 64 ----
p_seq = c(seq(0.001,0.999, length.out = 100))
M = 10000 
power = numeric(length = length(p_seq))
n_vals = c(3, 5, 10, 20, 25)
out = matrix(data = NA, nrow = length(p_seq),
             ncol = length(n_vals))

for(k in 1:length(n_vals)){
  n = n_vals[k]
  for (i in 1:length(p_seq)) {
    p = p_seq[i]
    counter = 0 
    for (j in 1:M) {
      x = rbinom(n = n, size = 1, prob = p)
      p_hat = mean(x)
      se_hat = sqrt(p_hat*(1-p_hat)/n)
      w = abs((p_hat - 1/2)/se_hat)
      if(w > qnorm(1-alpha/2)){
        counter = counter + 1
      }
    }
    power[i] = counter/M
    
  }
  out[,k] = power
}
head(out)
for(i in 1:ncol(out)){
  if(i<2){
    plot(p_seq, out[,i], col = i+1,type = "l", lwd = 2,
         ylab = expression(beta(italic(p))), 
         xlab = expression(italic(p)), cex.lab = 1.5,
         main = " ", ylim = c(0,1), lty = i+1)
  }
  
  else{
    lines(p_seq, out[,i], col = i+1, lty = i+1, lwd = 2)
  }
}
abline(h = alpha, col ="red", lwd= 2 , lty = 2)
legend(0.8, 0.4, legend = paste("n =", n_vals),
       col = 2:6, bty = "n", lty = 2:6, lwd = rep(2,5))
text(0.1, 0.1, labels = expression(paste(alpha, "= 0.05")), 
     cex = 1.2, col = "red")

## ---- Block 65 ----
M = 1000
n_vals = seq(2, 1000, by = 2)
size = numeric(length = length(n_vals))
for(k in 1:length(n_vals)){
  n = n_vals[k]
  counter = 0
  for(i in 1:M){
    x = rbinom(n = n, 1, prob = 0.5)
    p_hat = mean(x)
    se_hat = sqrt(p_hat*(1-p_hat)/n)
    w = abs((p_hat - 1/2)/se_hat)
    if(w > qnorm(1-alpha/2)){
      counter = counter + 1
    }
  }
  size[k] = counter/M
}
plot(n_vals, size, col = "grey", pch = 19, type = "l",
     xlab = "sample size (n)", ylab = "Size", 
     main = expression(widehat(P[H[0]])("Reject "~H[0])), 
     cex.lab = 1.5, lwd = 2)
abline(h = alpha, col = "red", lwd= 2, lty = 2)

## ---- Block 66 ----
theta_vals = c(1,3,5)                # different theta values
mu_vals = c(1,3,5)                   # different mu values
M = 1000                             # number of replications
n = 25                       # sample size of the first population
m = 15                       # sample size of the second population
par(mfrow = c(1,3))
for(j in 1:length(theta_vals)){
  theta = theta_vals[j]              # current value of theta
  mu = mu_vals[j]                    # current value of mu
  test_stat = numeric(M)
  for(i in 1:M){
    x = rexp(n = n, rate = 1/theta)       # simulation from X
    y = rexp(n = m, rate = 1/mu)          # simulation from Y
    test_stat[i] = sum(x)/(sum(x)+sum(y)) # test statistic
  }
  hist(test_stat, probability = TRUE, xlab = expression(T[0]),
       cex.lab = 1.4, breaks = 20, cex.main = 1.4, 
       main = bquote(paste("(", theta, ",", mu, ")", " = (", 
                           .(theta),",", .(mu), ")")))
}

## ---- Block 67 ----
par(mfrow = c(2,3))
theta = mu = 4                               # True null hypothesis 
n_vals = c(5, 10)
m_vals = c(5, 10, 25)
for(n in n_vals){
  for(m in m_vals){
    test_stat = numeric(length = M)
    for(i in 1:M){
      x = rexp(n = n, rate = 1/theta)       # simulation of x
      y = rexp(n = m, rate = 1/mu)          # simulation of y
      test_stat[i] = sum(x)/(sum(x)+sum(y)) # test statistic
    }
    hist(test_stat, probability = TRUE, xlab = 
           expression(T[0]),
         cex.lab = 1.4, breaks = 20, cex.main = 1.4, 
         main = bquote(paste("(", n, ",", m, ")", " = (", 
                             .(n),",", .(m), ")")))
    points(n/(n+m), 0, pch = 19, col = "red", lwd = 2, cex = 
             1.4)
    legend("topright", legend = expression(over(n,n+m)),
           pch = 19, cex = 1, bty = "n", col = "red")
  }
}

## ---- Block 68 ----
par(mfrow = c(1,3))
theta_vals = c(2,2,2)
mu_vals = c(3,4,5)
M = 1000    # number of replications for simulation
n = 15      # sample size of the first population
m = 25      # sample size of the second population
for(j in 1:length(theta_vals)){
  theta = theta_vals[j]
  mu = mu_vals[j]
  test_stat = numeric(M)
  for(i in 1:M){
    x = rexp(n = n, rate = 1/theta) # simulation from X
    y = rexp(n = m, rate = 1/mu) # simulation from Y
    test_stat[i] = sum(x)/(sum(x)+sum(y))
  }
  hist(test_stat, probability = TRUE, xlab = expression(T),
       cex.lab = 1.4, breaks = 20, cex.main = 1.4, 
       main = bquote(paste("(", theta, ",", mu, ")", " = (", 
                           .(theta),",", .(mu), ")")))
  points(n/(n+m), 0, pch = 19, col = "red", lwd = 2, cex = 
           1.4)
  legend("topright", legend = c(paste("n = ", n),
         paste("m = ", m)), cex = 1.4, bty = "n")
}

## ---- Block 69 ----
n = 25 # sample size from X
m = 30 # sample size from Y 
Lik = function(param){ # L(theta, mu)
  theta = param[1]
  mu = param[2]
  return(prod(dexp(x, rate = 1/theta))*prod(dexp(y, rate = 
                                                   1/mu)))
} 
neg_LogLik = function(param){ # -log(L(theta,mu))
  theta = param[1]
  mu = param[2]
  return(-log(prod(dexp(x, rate = 1/theta))*prod(dexp(y, rate 
                                                      = 1/mu))))
}
# Restricted -log(L(theta,mu))
neg_H0_LogLik = function(param){
  return(- log(prod(dexp(x, rate = 1/param))*prod(dexp(y, rate 
                                                       = 1/param))))
}
c = 0.9 # cut-off c
theta_vals = seq(1, 3, by = 0.2) # theta values
mu_vals = seq(1, 3, by = 0.2) # mu values
power_vals = matrix(data = NA, nrow = length(theta_vals), 
                    ncol = length(mu_vals))
for (i in 1:length(theta_vals)) {
  for(j in 1:length(mu_vals)){
    theta = theta_vals[i]
    mu = mu_vals[j]
    M = 1000
    theta_hat = numeric(length = M) # MLE of theta
    mu_hat = numeric(length = M) # MLE of mu
    param_H0 = numeric(length = M) # Restricted MLE
    
    maxLik_H = numeric(length = M) # MaxLik value
    maxLik_H0 = numeric(length = M) # MaxLik under H0
    LR = numeric(length = M) # Likelihood Ratio
    for(k in 1:M){
      x = rexp(n = n, rate = 1/theta)
      y = rexp(n = m, rate = 1/mu)
      out = optim(par = c(2,2), fn = neg_LogLik, 
                  method = "BFGS", hessian = TRUE)# global MLE
      theta_hat[k] = out$par[1] # MLE of theta 
      mu_hat[k] = out$par[2] # MLE of mu
      # restricted MLE
      out_H0 = optim(par = 2, fn = neg_H0_LogLik, 
                     method = "BFGS", hessian = TRUE)
      param_H0[k] = out_H0$par # MLE under H0
      
      maxLik_H[k] = Lik(param = c(theta_hat[k], mu_hat[k]))
      maxLik_H0[k] = Lik(param = c(param_H0[k], param_H0[k]))
      LR[k] = maxLik_H0[k]/maxLik_H[k] # Likelihood Ratio 
    }
    power_vals[i,j] = mean(LR <= c) # Estimated power
  }
}
persp(x = theta_vals, y = mu_vals, z = power_vals, 
      col = "grey", phi = 30, theta = 140, xlab = '\U003B8', 
      ylab = '\U00B5', zlab = '\U003B2(\U003B8,\U00B5)',
      cex.lab = 1.4, main = bquote(paste("c = ", .(c))),
      cex.main = 1.4)

## ---- Block 70 ----
c = 0.5                                      # cutoff value
theta_vals = seq(1, 3, by = 0.05)
mu_vals = seq(1, 3, by = 0.05)
rep = 1000                                   # replications
n = 25                                       # first population
m = 15                                       # second population
power_vals = matrix(data = NA, nrow = length(theta_vals), 
                    ncol = length(mu_vals))

for (i in 1:length(theta_vals)) {
  for(j in 1:length(mu_vals)){
    theta = theta_vals[i]                    # current value of theta
    mu = mu_vals[j]                          # current value of mu
    Ind=numeric(length = rep)                # storing rejections
    for(k in 1:rep){
      x = rexp(n = n, rate = 1/theta)        # simulation from X
      y = rexp(n = m, rate = 1/mu)           # simulation from Y
      Ind[k] = abs(mean(x) - mean(y)) > c
    }
    power_vals[i, j] = mean(Ind)
  }
}
library(plot3D)
ribbon3D(z = power_vals, contour = FALSE, phi = 30, 
         theta = 140,  main = bquote(paste("c = ", .(c))), 
         xlab = '\U003B8', ylab = '\U00B5', cex.main = 1.4,
         zlab = '\U003B2(\U003B8,\U00B5)')

## ---- Block 71 ----
theta = 1
x = rexp(n = 1, rate = theta)
x > 1
rep = 10000
counter_reject_H0 = numeric(length = rep)
for(i in 1:rep){
  theta = 1 # simulation under H0
  x = rexp(n = 1, rate = theta)
  counter_reject_H0[i] = x > 1
}
counter_reject_H0; mean(counter_reject_H0)

## ---- Block 72 ----
rep = 10000
counter_reject_H0 = numeric(length = rep)
for(i in 1:rep){
  theta = 2 # under H1
  x = rexp(n = 1, rate = theta)
  counter_reject_H0[i] = x > 1 # correct decision
}
1- mean(counter_reject_H0) # estimate of P(type - II error)

## ---- Block 73 ----
exp(-1)

## ---- Block 74 ----
1-exp(-2)
