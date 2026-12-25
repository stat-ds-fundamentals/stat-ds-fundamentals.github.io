# Chapter 10: Confidence Intervals and Coverage Probability
# Statistical Fundamentals for Data Science Applications
# All R code blocks, in the order of the book.

## ---- Block 1 ----
theta = 3                      # true value (known to the teacher)
n = 1                          # sample size
x = rnorm(n = n, mean = theta, sd = 1)
x_bar = mean(x)
c(x_bar - 2, x_bar + 2)        # the claimed interval
(x_bar - 2 < theta) & (theta < x_bar + 2)   # does it contain theta?

## ---- Block 2 ----
theta_vals = seq(-1, 1, by = 0.1)
M = 1000                           # number of replications
n = 10                             # sample size 
alpha = 0.05                       # 1 - confidence level
sigma = 1                          # population standard deviation
conf_prob = numeric(length = length(theta_vals))

for(i in 1:length(theta_vals)){
  theta = theta_vals[i]
  counter = 0
  for (j in 1:M) {
    x = rnorm(n = n, mean = theta, sd = sigma)
    lower_CI = mean(x) - qnorm(1-alpha/2)*sigma/sqrt(n)
    upper_CI = mean(x) + qnorm(1-alpha/2)*sigma/sqrt(n)
    if((lower_CI < theta) && (theta < upper_CI))
      counter = counter + 1
  }
  conf_prob[i] = counter/M         # proportion of containment
}
print(conf_prob)                   # coverage probabilities
par(mfrow = c(1,1))
plot(theta_vals, conf_prob, type = "p", col = "red",
     cex = 1.4, xlab = expression(theta), 
     ylab = 'Coverage Probability', pch = 19, 
     ylim = c(0.8, 1), cex.lab = 1.4)

## ---- Block 3 ----
rep = 100                              # number of replications
sigma2 = 1                             # population variance
alpha = 0.05
n = 20                                 # sample size

lower_CI = numeric(rep)                # initialization
upper_CI = numeric(rep)                # initialization

for(i in 1:rep){
  x = rnorm(n = n, mean = 0, sd = sqrt(sigma2))      # simulation
  lower_CI[i] = mean(x) - qnorm(1-alpha/2)*sqrt(sigma2/n)
  upper_CI[i] = mean(x) + qnorm(1-alpha/2)*sqrt(sigma2/n)
}
plot(1:rep, lower_CI, type = "p", pch = 19, 
     col = "grey", ylim = c(min(lower_CI), max(upper_CI)), 
     ylab = "95% CI", xlab = "replication")
points(1:rep, upper_CI, type = "p", pch = 19, col = "grey")

for(i in 1:rep){
  if((lower_CI[i]<0)*(0<upper_CI[i]) == 1)
    segments(i, lower_CI[i], i, upper_CI[i], col = "darkgrey", 
             lwd = 2)
  else{
    segments(i, lower_CI[i], i, upper_CI[i], col="red", lwd=2)
    points(i, lower_CI[i], type = "p", pch = 19, col = "red")
    points(i, upper_CI[i], type = "p", pch = 19, col = "red")
  }
}
abline(h = 0, lwd = 2, lty = 2, col = "blue")

## ---- Block 4 ----
n_vals = 1:500 # sample size
theta_0 = 0 # fixed value of theta
alpha = 0.05 # size of the test
sigma = 1 # population standard deviation
M = 1000 # number of replications
conf_prob = numeric(length = length(n_vals))
for(n in n_vals){
  counter = 0
  for (i in 1:M) {
    x = rnorm(n = n, mean = theta_0, sd = sigma)
    lower_CI = mean(x) - qnorm(1-alpha/2)*sigma/sqrt(n)
    upper_CI = mean(x) + qnorm(1-alpha/2)*sigma/sqrt(n)
    if((lower_CI < theta_0) & (theta_0 < upper_CI))
      counter = counter + 1
  }
  conf_prob[n] = counter/M
}
plot(n_vals, conf_prob, type = "l", col = "grey",
     xlab = "sample size (n)", cex.lab = 1.5,
     main = expression(P[theta[0]](CI[n])), lwd = 3,
     cex.main = 1.5, ylab = "Confidence Coefficient",
     ylim = c(0.5,1))
abline(h = 1-alpha, col = "red", lwd = 3, lty = 2)

## ---- Block 5 ----
alpha = 0.05
n = 10000                            # sample size
lambda_0 = 3                         # true value 
M = 1000                             # number of replications
counter = 0                          # increase if contains true value
for (i in 1:M) {
  x = rexp(n = n, rate = 1/lambda_0)
  lower_CI = mean(x) - qnorm(1-alpha/2)*mean(x)/sqrt(n)
  upper_CI = mean(x) + qnorm(1-alpha/2)*mean(x)/sqrt(n)
  if((lower_CI < lambda_0) & (lambda_0 < upper_CI))
    counter = counter + 1
}
conf_prob = counter/M
print(conf_prob)

## ---- Block 6 ----
n_vals = 1:500                 # varying sample size 
lambda_0 = 3                   # true value 
M = 1000                       # number of replications
conf_prob = numeric(length = length(n_vals))
for(n in n_vals){
  counter = 0
  for (i in 1:M) {
    x = rexp(n = n, rate = 1/lambda_0)
    lower_CI = mean(x) - qnorm(1-alpha/2)*mean(x)/sqrt(n)
    upper_CI = mean(x) + qnorm(1-alpha/2)*mean(x)/sqrt(n)
    if((lower_CI < lambda_0) & (lambda_0 < upper_CI))
      counter = counter + 1
  }
  conf_prob[n] = counter/M
}
plot(n_vals, conf_prob, type = "l", col = "grey",
     xlab = "sample size (n)", cex.lab = 1.5,
     main = expression(P[lambda[0]](CI[n])), lwd = 2,
     cex.main = 1.5, ylab = "Confidence Coefficient")
abline(h = 1-alpha, col = "red", lwd = 3, lty = 2)

## ---- Block 7 ----
par(mfrow = c(1,1))
n = 10                                  # sample size
theta_vals = seq(0.5, 3, by = 0.02)     # parameter space
M = 10000                               # number of replications
conf_prob = numeric(length = length(theta_vals))
a = 0.1
b = 0.2
for(i in 1:length(theta_vals)){
  theta = theta_vals[i]
  counter = 0
  for(j in 1:M){
    x = runif(n = n, min = 0, max = theta)
    lower_CI = a + max(x)
    upper_CI = b + max(x)
    if((lower_CI < theta) & (theta < upper_CI)){
      counter = counter + 1
    }
  }
  conf_prob[i] = counter/M
}
plot(theta_vals, conf_prob, type = "p", col = "red", 
     xlab = expression(theta), cex.lab = 1.5, lwd = 2,
     main = bquote(paste("(a,b)", " = (", .(a),",", .(b), ")")),
     cex.main = 1.4, cex = 1.2, 
     ylab = expression(P[theta](a+X[(n)],b+X[(n)])))

exact_prob = numeric(length = length(theta_vals))
for(i in 1:length(theta_vals)){
  exact_prob[i] = (1-a/theta_vals[i])^n - (1-b/theta_vals[i])^n
}
lines(theta_vals, exact_prob, type = "l", 
      col = "blue", lwd = 3, lty = 2)

## ---- Block 8 ----
n = 10 # sample size
theta_vals = seq(0.5, 3, by = 0.05) # different theta values
M = 5000 # number of replications
conf_prob = numeric(length = length(theta_vals))
c = 1 # value of c
d = 1.3 # value of d
for(i in 1:length(theta_vals)){
  theta = theta_vals[i]
  counter = 0
  for(j in 1:M){
    x = runif(n = n, min = 0, max = theta)
    lower_CI = c*max(x) # lower CI
    upper_CI = d*max(x) # upper CI
    if((lower_CI < theta) & (theta < upper_CI)){
      counter = counter + 1 # update the counter
    }
  }
  conf_prob[i] = counter/M # compute the proportion
}
plot(theta_vals, conf_prob, type = "p", pch = 19,
     col = "red", xlab = expression(theta), cex.lab = 1.2,
     main = bquote(paste("(c,d)", " = (", .(c),",", .(d), 
                         ")")),
     cex.main = 1.4, ylab = expression(P[theta](CI[n])),
     ylim = c(0, 1))

## ---- Block 9 ----
# Computation of Confidence Region
n = 500            # sample size
theta = 4          # true location parameter
sigma = 2          # true scale parameter

FI = (1/sigma^2)*diag(rep(0.5, 2), nrow = 2)
class(FI)

## ---- Block 10 ----
neg_loglik = function(beta){
  theta = beta[1]
  sigma = beta[2]
  
  n*log(sigma) + n*log(pi) + sum(log(1 + ((x-theta)/sigma)^2))
}

## ---- Block 11 ----
# Simulate random sample of size n
x = rcauchy(n = n, location = theta, scale = sigma)
out = optim(par = c(3,3), fn = neg_loglik, method = "L-BFGS-B",
            lower = c(-Inf, 0.01), upper = c(+Inf, Inf))
theta_hat = out$par[1]
sigma_hat = out$par[2]

## ---- Block 12 ----
rep = 10000
theta_hat = numeric(length = rep)
sigma_hat = numeric(length = rep)

CI_theta = matrix(data = NA, nrow = rep, ncol = 2)
CI_sigma = matrix(data = NA, nrow = rep, ncol = 2)

alpha = 0.05
z_alpha_by_2 = qnorm(1-alpha/2)
for(i in 1:rep){
  x = rcauchy(n = n, location = theta, 
              scale = sigma)
  neg_loglik = function(beta){
    theta = beta[1]
    sigma = beta[2]
    
    n*log(sigma) + n*log(pi) + sum(log(1 + ((x-theta)/sigma)^2))
  }
  
  out = optim(par = c(3,3), fn = neg_loglik,
              method = "L-BFGS-B",
              lower = c(-Inf, 0.01), 
              upper = c(+Inf, Inf))
  theta_hat[i] = out$par[1]
  sigma_hat[i] = out$par[2]
  
  CI_theta[i,1] = theta_hat[i] - z_alpha_by_2*sqrt(2)*sigma_hat[i]/sqrt(n)
  CI_theta[i,2] = theta_hat[i] + z_alpha_by_2*sqrt(2)*sigma_hat[i]/sqrt(n)

  CI_sigma[i,1] = sigma_hat[i] - z_alpha_by_2*sqrt(2)*sigma_hat[i]/sqrt(n)
  CI_sigma[i,2] = sigma_hat[i] + z_alpha_by_2*sqrt(2)*sigma_hat[i]/sqrt(n)
  
}

colnames(CI_theta) = c("Lower CI", "Upper CI")
head(CI_theta)

colnames(CI_sigma) = c("Lower CI", "Upper CI")
head(CI_sigma)

TF_theta = (CI_theta[,1] < theta)*(theta < CI_theta[,2])
TF_sigma = (CI_sigma[,1] < sigma)*(sigma < CI_sigma[,2])

mean(TF_theta)    # Coverage Probability of CI_n(theta)
mean(TF_sigma)    # Coverage Probability of CI_n(sigma)

## ---- Block 13 ----
k = 50                                         # show the first 50
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 2.5, 1))

# ---- left panel: intervals for theta ----
ylim_t = range(CI_theta[1:k, ])
ylim_t[2] = ylim_t[2] + 0.3*diff(ylim_t)       # room for the legend
plot(NA, xlim = c(1, k), ylim = ylim_t,        # an empty frame first
     xlab = "replication", ylab = expression(CI[n](theta)),
     main = expression("Intervals for " * theta))
segments(1:k, CI_theta[1:k,1], 1:k, CI_theta[1:k,2],
         col = ifelse(TF_theta[1:k] == 1, "grey60", "black"),
         lty = ifelse(TF_theta[1:k] == 1, 1, 2),
         lwd = ifelse(TF_theta[1:k] == 1, 2, 3))
abline(h = theta, lty = 3, lwd = 2)            # the true value
legend("top", legend = c("covers", "misses", "true value"),
       col = c("grey60", "black", "black"), lty = c(1, 2, 3),
       lwd = c(2, 3, 2), bty = "n", cex = 0.85, horiz = TRUE)

# ---- right panel: intervals for sigma ----
ylim_s = range(CI_sigma[1:k, ])
ylim_s[2] = ylim_s[2] + 0.3*diff(ylim_s)
plot(NA, xlim = c(1, k), ylim = ylim_s,
     xlab = "replication", ylab = expression(CI[n](sigma)),
     main = expression("Intervals for " * sigma))
segments(1:k, CI_sigma[1:k,1], 1:k, CI_sigma[1:k,2],
         col = ifelse(TF_sigma[1:k] == 1, "grey60", "black"),
         lty = ifelse(TF_sigma[1:k] == 1, 1, 2),
         lwd = ifelse(TF_sigma[1:k] == 1, 2, 3))
abline(h = sigma, lty = 3, lwd = 2)
legend("top", legend = c("covers", "misses", "true value"),
       col = c("grey60", "black", "black"), lty = c(1, 2, 3),
       lwd = c(2, 3, 2), bty = "n", cex = 0.85, horiz = TRUE)

## ---- Block 14 ----
k = 60                       # draw the first 60 rectangles
box_col = ifelse((TF_theta*TF_sigma)[1:k] == 1, "grey", "black")
box_lty = ifelse((TF_theta*TF_sigma)[1:k] == 1, 1, 2)

par(mfrow = c(1,1))
plot(0,0, xlim = c(min(CI_theta[1:k,1])-0.5,
                   max(CI_theta[1:k,2])+0.5),
     ylim = c(min(CI_sigma[1:k,1])-0.5,
              max(CI_sigma[1:k,2])+0.5),
     col = "white", asp = 1, xlab = expression(CI[n](theta)),
     ylab = expression(CI[n](sigma)),
     main = paste("n = ", n))

segments(CI_theta[1:k,1], CI_sigma[1:k,1],
         CI_theta[1:k,2], CI_sigma[1:k,1],
         col = box_col, lty = box_lty)    # bottom side
segments(CI_theta[1:k,1], CI_sigma[1:k,2],
         CI_theta[1:k,2], CI_sigma[1:k,2],
         col = box_col, lty = box_lty)    # top side
segments(CI_theta[1:k,1], CI_sigma[1:k,1],
         CI_theta[1:k,1], CI_sigma[1:k,2],
         col = box_col, lty = box_lty)    # left side
segments(CI_theta[1:k,2], CI_sigma[1:k,1],
         CI_theta[1:k,2], CI_sigma[1:k,2],
         col = box_col, lty = box_lty)    # right side
points(theta, sigma, pch = 19, col = "black",
       cex = 1.4)
legend("topright",
       legend = c("contains the true point", "misses",
                  "true value"),
       col = c("grey", "black", "black"), lty = c(1, 2, NA),
       pch = c(NA, NA, 19), bty = "n", cex = 0.85)

## ---- Block 15 ----
alpha = 0.05
cut_off = qchisq(1-alpha, df = 2)

radius = sqrt(2/n)*sigma_hat*sqrt(cut_off)

# Let us compute the coverage probability of C_n
mean(((theta - theta_hat)^2 + (sigma - sigma_hat)^2) < radius^2)

## ---- Block 16 ----
k = 60                                  # the same 60 samples
TF_circle = ((theta - theta_hat)^2 +
             (sigma - sigma_hat)^2) < radius^2  # TRUE: catches

# draw a circle with centre (cx, cy) and radius r
draw_circle = function(cx, cy, r, ...){
  angle = seq(0, 2*pi, length.out = 200)
  lines(cx + r*cos(angle), cy + r*sin(angle), ...)
}

ylim_c = range(sigma_hat[1:k] - radius[1:k],
               sigma_hat[1:k] + radius[1:k])
ylim_c[2] = ylim_c[2] + 0.25*diff(ylim_c)   # room for legend
plot(NA, xlim = range(theta_hat[1:k] - radius[1:k],
                      theta_hat[1:k] + radius[1:k]),
     ylim = ylim_c, asp = 1,
     xlab = expression(theta), ylab = expression(sigma),
     main = paste("n = ", n))
for(i in 1:k){
  if(TF_circle[i]){
    draw_circle(theta_hat[i], sigma_hat[i], radius[i],
                col = "grey70", lty = 1, lwd = 1)   # catches
  } else {
    draw_circle(theta_hat[i], sigma_hat[i], radius[i],
                col = "black", lty = 2, lwd = 2)    # misses
  }
}
points(theta, sigma, pch = 21, bg = "white",
       cex = 1.6, lwd = 2)
legend("topleft",
       legend = c("contains the true point", "misses",
                  expression("true " * (list(theta, sigma)))),
       col = c("grey70", "black", "black"), lty = c(1, 2, NA),
       lwd = c(1, 2, 2), pch = c(NA, NA, 21),
       pt.bg = "white", bty = "n", cex = 0.85)

## ---- Block 17 ----
# 1. type the equation
sum(x)/beta - (alpha-1)*sum(log(x)) + n*alpha*log(beta) + n*lgamma(alpha)
# 2. take the log of the density
-sum(log(dgamma(x, shape = alpha, scale = beta)))
# 3. let R take the log (the way we did)
-sum(dgamma(x, shape = alpha, scale = beta, log = TRUE))

## ---- Block 18 ----
# Experiment with the Gamma PDF
alpha = 2
beta = 3
n = 10

# Run the loop
rep = 500
alpha_hat = numeric(length = rep)
beta_hat = numeric(length = rep)
FI_hat = list()
Exponent = numeric(length = rep)

for(i in 1:rep){
  x = rgamma(n = n, shape = alpha, scale = beta)
  neg_loglik = function(theta){
    alpha = theta[1]
    beta = theta[2]
    
    return(-sum(dgamma(x, shape = alpha, scale = beta, log = TRUE)))
  }
  out = optim(par = c(3,3), fn = neg_loglik,
              method = "L-BFGS-B", lower = c(0.01, 0.01),
              upper = c(Inf, Inf), hessian = TRUE)
  alpha_hat[i] = out$par[1]
  beta_hat[i] = out$par[2]
  FI_hat[[i]] = out$hessian
  A = matrix(data = c(alpha_hat[i] - alpha, beta_hat[i] - beta), nrow = 2)
  Exponent[i] = t(A)%*%FI_hat[[i]]%*%A
}

## ---- Block 19 ----
par(mfrow = c(1,3), mar = c(4.5, 4.2, 2.5, 1))
xa = quantile(alpha_hat, c(0.005, 0.99))  # hide extremes
xb = quantile(beta_hat, c(0.005, 0.99))
keep_a = alpha_hat > xa[1] & alpha_hat < xa[2]
hist(alpha_hat[keep_a], probability = TRUE, breaks = 20,
     col = "grey85", border = "grey40", xlim = xa,
     xlab = expression(widehat(alpha)[n]), main = paste("n = ", n))
points(alpha, 0, pch = 17, cex = 1.6)          # true alpha
keep_b = beta_hat > xb[1] & beta_hat < xb[2]
hist(beta_hat[keep_b], probability = TRUE, breaks = 20,
     col = "grey85", border = "grey40", xlim = xb,
     xlab = expression(widehat(beta)[n]), main = paste("n = ", n))
points(beta, 0, pch = 17, cex = 1.6)           # true beta
plot(alpha_hat, beta_hat, pch = 16, cex = 0.6, col = "grey55",
     xlim = xa, ylim = xb,
     xlab = expression(widehat(alpha)[n]),
     ylab = expression(widehat(beta)[n]), main = "the pair")
points(alpha, beta, pch = 17, cex = 1.8)   # true pair

## ---- Block 20 ----
cut_off = qchisq(0.95, df = 2)                 # 5.991
hist(Exponent[Exponent < 15], probability = TRUE,
     breaks = seq(0, 15, by = 0.5), xlim = c(0, 15),
     col = "grey85", border = "grey40",
     xlab = "Exponent", main = paste("n = ", n))
curve(dchisq(x, df = 2), add = TRUE, lwd = 2)  # chi-square, 2 df
abline(v = cut_off, lty = 2, lwd = 2)          # 95% cut-off
legend("topright", bty = "n", lty = c(1, 2), lwd = 2,
       legend = c(expression(chi[2]^2 ~ "density"),
                  "cut-off 5.991"))

## ---- Block 21 ----
level = 0.05
mean(Exponent < qchisq(1-level, df = 2))

## ---- Block 22 ----
n = 1000
rep = 2000
alpha_hat = numeric(length = rep)
beta_hat = numeric(length = rep)
FI_hat = list()
Exponent = numeric(length = rep)

for(i in 1:rep){
  x = rgamma(n = n, shape = alpha, scale = beta)
  neg_loglik = function(theta){
    alpha = theta[1]
    beta = theta[2]
    
    return(-sum(dgamma(x, shape = alpha, scale = beta, log = TRUE)))
  }
  out = optim(par = c(3,3), fn = neg_loglik,
              method = "L-BFGS-B", lower = c(0.01, 0.01),
              upper = c(Inf, Inf), hessian = TRUE)
  alpha_hat[i] = out$par[1]
  beta_hat[i] = out$par[2]
  FI_hat[[i]] = out$hessian
  A = matrix(data = c(alpha_hat[i] - alpha, beta_hat[i] - beta), nrow = 2)
  Exponent[i] = t(A)%*%FI_hat[[i]]%*%A
}
mean(Exponent < qchisq(1-level, df = 2))     # coverage, n = 1000

## ---- Block 23 ----
k = 60                                       # the first 60 samples
cut_off = qchisq(1-level, df = 2)
angle = seq(0, 2*pi, length.out = 200)
circle = rbind(cos(angle), sin(angle))*sqrt(cut_off)

plot(NA, xlim = c(1.6, 2.5), ylim = c(2.3, 3.9),
     xlab = expression(alpha), ylab = expression(beta),
     main = paste("n = ", n))
for(i in 1:k){
  # the ellipse of sample i: centre at the MLE, shape from FI_hat[[i]]
  E = c(alpha_hat[i], beta_hat[i]) +
      t(chol(solve(FI_hat[[i]]))) %*% circle
  hit = Exponent[i] < cut_off                # TRUE if it catches
  lines(E[1,], E[2,], col = ifelse(hit, "grey60", "black"),
        lty = ifelse(hit, 1, 2), lwd = ifelse(hit, 1, 2))
}
points(alpha, beta, pch = 21, bg = "white", cex = 1.6, lwd = 2)
legend("topright", bty = "n", cex = 0.85,
       legend = c("contains the true point", "misses",
                  expression("true " * (list(alpha, beta)))),
       col = c("grey60", "black", "black"), lty = c(1, 2, NA),
       lwd = c(1, 2, 2), pch = c(NA, NA, 21), pt.bg = "white")

## ---- Block 24 ----
# For increasing sample size
n_vals = seq(5, 1000, by = 10)
coverage_prob = numeric(length = length(n_vals))
for(j in 1:length(n_vals)){
  n = n_vals[j]
  rep = 500
  alpha_hat = numeric(length = rep)
  beta_hat = numeric(length = rep)
  FI_hat = list()
  Exponent = numeric(length = rep)
  
  for(i in 1:rep){
    x = rgamma(n = n, shape = alpha, scale = beta)
    neg_loglik = function(theta){
      alpha = theta[1]
      beta = theta[2]
      
      return(-sum(dgamma(x, shape = alpha, scale = beta, log = TRUE)))
    }
    out = optim(par = c(3,3), fn = neg_loglik,
                method = "L-BFGS-B", lower = c(0.01, 0.01),
                upper = c(Inf, Inf), hessian = TRUE)
    alpha_hat[i] = out$par[1]
    beta_hat[i] = out$par[2]
    FI_hat[[i]] = out$hessian
    A = matrix(data = c(alpha_hat[i] - alpha, beta_hat[i] - beta), nrow = 2)
    Exponent[i] = t(A)%*%FI_hat[[i]]%*%A
  }
  coverage_prob[j] = mean(Exponent < qchisq(1-level, df = 2))
}

## ---- Block 25 ----
par(mfrow = c(1,1), mar = c(4.5, 4.5, 1, 1))
plot(n_vals, coverage_prob, type = "l", lwd = 2,
     xlab = "sample size (n)", ylab = "coverage probability",
     ylim = c(0.5, 1))
abline(h = 0.95, lty = 2, lwd = 2)              # the promised 95%
legend("bottomright", bty = "n", lty = c(1, 2), lwd = 2,
       legend = c("simulated coverage of the ellipse", "0.95"))

## ---- Block 26 ----
alpha = 0.05                                # size of the test
cut_off = qnorm(1 - alpha/2)                # z_{alpha/2} = 1.96
sigma = 2                                   # population sd (known)
n = 5                                       # sample size
mu_0 = 2                                    # null hypothesis value
plot(0,0, xlim = c(-2, 7), ylim = c(-1,6), cex = 0.2, 
     xlab = expression(mu), ylab = expression(bar(x)))
abline(h = 0, lwd = 3, col = "grey")
abline(v = 0, lwd = 3, col = "grey")
curve(x - cut_off*sigma/sqrt(n), add = TRUE, col = "red", 
      lwd = 3, lty = 1)
curve(x + cut_off*sigma/sqrt(n), add = TRUE, col = "red", 
      lwd = 3, lty = 1)
points(mu_0, 0, pch = 19, col = "magenta")
text(mu_0, -0.5, expression(mu[0]))
segments(mu_0, 0, mu_0, mu_0 + cut_off*sigma/sqrt(n), 
         lwd = 3, col = "magenta", lty = 2)
segments(mu_0, mu_0 + cut_off*sigma/sqrt(n), 0, 
         mu_0 + cut_off*sigma/sqrt(n), lwd = 3, 
         col = "magenta", lty = 2)
segments(mu_0, mu_0 - cut_off*sigma/sqrt(n), 0, 
         mu_0 - cut_off*sigma/sqrt(n), 
         lwd = 3, col = "magenta", lty = 2)
text(-0.5, mu_0, expression(A(mu[0])), col = "magenta")
x = rnorm(n = n, mean = 5, sd = sigma)
x_bar = mean(x)
text(-0.5, x_bar, expression(bar(X)))
points(0, x_bar, pch = 19, col = "blue")
segments(0, x_bar, x_bar + cut_off*sigma/sqrt(n), x_bar, 
         col = "blue", lwd = 4, lty = 3)
segments(x_bar - cut_off*sigma/sqrt(n), 0, 
         x_bar - cut_off*sigma/sqrt(n), x_bar, lwd = 4, 
         col = "blue", lty = 3)
segments(x_bar + cut_off*sigma/sqrt(n), 0, 
         x_bar + cut_off*sigma/sqrt(n), 
         x_bar, lwd = 4, col = "blue", lty = 3)
text(x_bar, -0.5, expression(C(bar(X))), col = "blue")
