# Chapter 9: Testing of Hypothesis and Power Curves
# All R code blocks, in the order of the book.

## ---- Block 1 (Step I) ----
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

## ---- Block 2 (Step II) ----
mu_true = 4                              # H_0 is true
rep = 10^5                               # number of replications
error_type_I = logical(length = rep)
for(i in 1:rep){
  x = rnorm(n = n, mean = mu_true, sd = sqrt(sigma2))
  error_type_I[i] = mean(x) > mu_0       # TRUE: Type - I error
}
sum(error_type_I)                        # number of Type - I errors
sum(error_type_I)/rep                    # proportion of Type - I errors

## ---- Block 3 (Step III) ----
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

## ---- Block 4 (Step IV) ----
true_prob = 1 - pnorm((mu_0 - mu_vals_H0)/sqrt(sigma2/n))
lines(mu_vals_H0, true_prob, col = "blue",lwd = 2,lty = 2)

legend("topleft",
       legend = c("Simulated Probability",
                  "Theoretical Probability"),
                  col = c("magenta3", "blue"),
       lwd = 2, pch = c(16, NA), lty = c(1, 2), bty = "n",
       cex = 0.85)

## ---- Block 5 (Step V) ----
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

## ---- Block 13 (Step I) ----
lambda = 1.5        # used for simulation
lambda_H0 = 2       # maximum value under H0
n = 30              # sample size
f = function(x){
  lambda*exp(-lambda*x)*(x>=0)   # PDF
}
x = rexp(n = n, rate = lambda)   # simulation of the data
hist(x, probability = TRUE)
curve(f(x), add = TRUE, col = "red", lwd = 2)

## ---- Block 14 (Step II) ----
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

## ---- Block 15 (Step III) ----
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

## ---- Block 16 (Step IV) ----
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

## ---- Block 17 (Step V) ----
out_H = optim(par = 1, fn = neglogLik, method = "BFGS",
              hessian = TRUE)
lambda_MLE_H = out_H$par   # MLE

## ---- Block 18 (Step VI) ----
out_H0 = optim(par = 1, fn = neglogLik, method = "L-BFGS-B",
               hessian = TRUE, lower = 0.001, upper = lambda_H0)
lambda_MLE_H0 = out_H0$par   # Restricted MLE

## ---- Block 19 (Step VII) ----
LikRatio = Lik(param = lambda_MLE_H0)/Lik(param = lambda_MLE_H)
print(LikRatio)

## ---- Block 20 ----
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

## ---- Block 21 ----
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

## ---- Block 22 ----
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

## ---- Block 23 ----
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

## ---- Block 24 ----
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

## ---- Block 25 ----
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

## ---- Block 26 ----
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

## ---- Block 27 ----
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

## ---- Block 28 (Step I) ----
n = 50 # sample size population 1
m = 50 # sample size population 2
mu = 3 # true parameter population 1
theta = 3 # true parameter population 2
x = rbeta(n = n, shape1 = mu, shape2 = 1)
y = rbeta(n = m, shape1 = theta, shape2 = 1)

## ---- Block 29 (Step II) ----
Lik = function(param){
 mu = param[1]
 theta = param[2]
 return(prod(dbeta(x, shape1 = mu, shape2 = 1))*prod(dbeta(y, 
shape1 = theta, shape2 = 1)))
}

## ---- Block 30 (Step III) ----
mu_vals = seq(1, 5, by = 0.1)
theta_vals = seq(1, 5, by = 0.1)
vals = matrix(data = NA, nrow = length(mu_vals), ncol = 
length(theta_vals))
for(i in 1:length(mu_vals)){
 for(j in 1:length(theta_vals)){
 vals[i,j] = Lik(c(mu_vals[i], theta_vals[j]))
 }
}
persp(mu_vals, theta_vals, vals, col = "yellow",
 xlab = '\U00B5', ylab = '\U003B8',
 zlab = 'L(\U00B5,\U003B8)')
neg_LogLik = function(param){
 mu = param[1]
 theta = param[2]
 return(- log(prod(dbeta(x, shape1 = mu, shape2 = 
1))*prod(dbeta(y, shape1 = theta, shape2 = 1))))
}
mu_vals = seq(0.1, 20, by = 1)
theta_vals = seq(0.1, 20, by = 1)
vals = matrix(data = NA, nrow = length(mu_vals), ncol = 
length(theta_vals))
for(i in 1:length(mu_vals)){
 for(j in 1:length(theta_vals)){
 vals[i,j] = neg_LogLik(c(mu_vals[i], theta_vals[j]))
 }
}
persp(mu_vals, theta_vals, vals, col = "grey", theta = 30,
 xlab = '\U00B5', ylab = '\U003B8' ,
 zlab = '-log(L(\U00B5,\U003B8))')

## ---- Block 31 (Step IV) ----
out = optim(par = c(2,2), fn = neg_LogLik, method = "BFGS",
 hessian = TRUE)
mu_hat = out$par[1]
theta_hat = out$par[2]

## ---- Block 32 ----
neg_H0_LogLik = function(param){
 return(- log(prod(dbeta(x, shape1 = param, shape2 = 
1))*prod(dbeta(y, shape1 = param, shape2 = 1))))
}

## ---- Block 33 (Step V) ----
M = 1000 # number of replications
mu_hat = numeric(M) # MLE of mu 
theta_hat = numeric(M) # MLE of theta
param_H0 = numeric(M) # MLE under H0
maxLik_H = numeric(M) # Unrestricted MLE
maxLik_H0 = numeric(M) # restricted MLE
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

## ---- Block 34 (Step VI) ----
par(mfrow = c(1,2))
hist(mu_hat, probability = TRUE, main = " ",
 xlab = expression(widehat(mu)), cex.lab = 1.4,
 breaks = 30)
hist(theta_hat, probability = TRUE, main = " ",
 xlab = expression(widehat(theta)), cex.lab = 1.4,
 breaks = 30)

## ---- Block 35 (Step VII) ----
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

## ---- Block 36 ----
par(mfrow = c(1,1))
n = 19 # sample size from population 1
m = 19 # sample size from population 2
p1 = 0.4 # true proportion of population 1
p2 = 0.4 # true proportion of population 2
alpha = 0.05 # level of significance
rep = 500 # number of replications
test_stat = numeric(length = rep) # test statistic
for(i in 1:rep){
 x = rbinom(n = 1, size = n, prob = p1) # successes out of n
 y = rbinom(n = 1, size = m, prob = p2) # successes out of m
 p1_hat = x/n; p2_hat = y/m # sample proportion
 delta_hat = p1_hat - p2_hat # difference
 se_delta_hat = sqrt(p1_hat*(1-p1_hat)/n +
                     p2_hat*(1-p2_hat)/m)
 
 test_stat[i] = delta_hat/se_delta_hat # test statistic
}
hist(test_stat, probability = TRUE, xlim = c(-6,6),
 xlab = expression(T[delta]), main = " ") # null distribution of T

## ---- Block 37 ----
p1_hat = 7/n # sample proportion for population 1
p2_hat = 5/m # sample proportion for population 2
delta_hat = p1_hat - p2_hat # observed difference
se_delta_hat = sqrt(p1_hat*(1-p1_hat)/n + p2_hat*(1-p2_hat)/m)
test_stat = delta_hat/se_delta_hat # test statistic
print(test_stat)
par(mfrow = c(1,1))
curve(dnorm(x), -3, 3, col = "red", lwd = 2)
abline(v = qnorm(1-alpha/2), lwd = 2, col = "blue", lty = 2)
abline(v = qnorm(alpha/2), lwd = 2, col = "blue", lty = 2)
points(test_stat, 0, pch = 19, cex = 1.4, col = "magenta")
p_value = 2*(1 - pnorm(abs(test_stat))) # two-sided p-value
print(p_value)
# help(prop.test)
prop.test(x = c(7, 5), n = c(19, 19), correct = FALSE)

## ---- Block 38 ----
n = 10 # sample size
rep = 100 # number of replications
mu_vals = seq(-3, 3, length.out = 100) # discretize mu range
mu_0 = 0 # H0
sigma = 1 # true sigma (used only to simulate the data)
alpha = 0.05 # level of significance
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
plot(mu_vals, power_vals, type = "l", col = 'red', 
 lwd = 2, ylab = expression(beta(mu)), xlab = 
expression(mu))
abline(h = alpha, lty = 2, lwd = 3, col = "magenta")

## ---- Block 39 ----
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

## ---- Block 40 ----
p_seq = c(seq(0.001,0.999, length.out = 100))
n = 3 # sample size
alpha = 0.05 # level of the test
power = numeric(length = length(p_seq))
M = 1000 # number of replications
for (i in 1:length(p_seq)) {
 p = p_seq[i] # probability
 counter = 0 
 for (j in 1:M) {
 x = rbinom(n = n, size = 1, prob = p)
 p_hat = mean(x) # sample proportion
 se_hat = sqrt(p_hat*(1-p_hat)/n)
 w = abs((p_hat - 0.5)/se_hat) # test statistic
 if(w > qnorm(1-alpha/2)){
 counter = counter + 1 # rejected
 }
 }
 power[i] = counter/M # rejection proportion
 
}
plot(p_seq, power, type = "p", pch = 19, col="red",
 ylim = c(0,1), xlab = expression(italic(p)),
 ylab = expression(beta(italic(p))), cex.lab =1.5,
 main = paste("n = ", n), cex.main = 1.4)

## ---- Block 41 ----
p_seq = c(seq(0.001,0.999, length.out = 100))
M = 10000 # number of replications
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

## ---- Block 42 ----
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

## ---- Block 43 ----
theta_vals = c(1,3,5) # different theta values
mu_vals = c(1,3,5) # different mu values
M = 1000 # number of replications
n = 25 # sample size of the first population
m = 15 # sample size of the second population
par(mfrow = c(1,3))
for(j in 1:length(theta_vals)){
  theta = theta_vals[j] # current value of theta
  mu = mu_vals[j] # current value of mu
  test_stat = numeric(M)
  for(i in 1:M){
    x = rexp(n = n, rate = 1/theta) # simulation from X
    y = rexp(n = m, rate = 1/mu) # simulation from Y
    test_stat[i] = sum(x)/(sum(x)+sum(y)) # test statistic
  }
  hist(test_stat, probability = TRUE, xlab = expression(T[0]),
       cex.lab = 1.4, breaks = 20, cex.main = 1.4, 
       main = bquote(paste("(", theta, ",", mu, ")", " = (", 
                           .(theta),",", .(mu), ")")))
}

## ---- Block 44 ----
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

## ---- Block 45 ----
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
  hist(test_stat, probability = TRUE, xlab = expression(T[0]),
       cex.lab = 1.4, breaks = 20, cex.main = 1.4, 
       main = bquote(paste("(", theta, ",", mu, ")", " = (", 
                           .(theta),",", .(mu), ")")))
  points(n/(n+m), 0, pch = 19, col = "red", lwd = 2, cex = 
           1.4)
  legend("topright", legend = c(paste("n = ", n),
         paste("m = ", m)), cex = 1.4, bty = "n")
}

## ---- Block 46 ----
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
      col = "grey", phi = 30, theta = 140, xlab = '\U00B5', 
      ylab = '\U003B8', zlab = '\U003B2(\U003B8,\U00B5)',
      cex.lab = 1.4, main = bquote(paste("c = ", .(c))),
      cex.main = 1.4)

## ---- Block 47 ----
c = 0.5 # cutoff value
theta_vals = seq(1, 3, by = 0.05)
mu_vals = seq(1, 3, by = 0.05)
rep = 1000 # number of replications for simulation
n = 25 # sample size of the first population
m = 15 # sample size of the second population
power_vals = matrix(data = NA, nrow = length(theta_vals), 
                    ncol = length(mu_vals))
for (i in 1:length(theta_vals)) {
  for(j in 1:length(mu_vals)){
    theta = theta_vals[i] # current value of theta
    mu = mu_vals[j] # current value of mu
    Ind=numeric(length = rep) # Indicator for storing rejections
    for(k in 1:rep){
      x = rexp(n = n, rate = 1/theta) # simulation from X
      y = rexp(n = m, rate = 1/mu) # simulation from Y
      Ind[k] = abs(mean(x) - mean(y)) > c
    }
    power_vals[i, j] = mean(Ind)
  }
}
library(plot3D)
ribbon3D(z = power_vals, contour = FALSE, phi = 30, theta = 
           140,
         main = bquote(paste("c = ", .(c))), xlab = '\U00B5', 
         ylab = '\U003B8', cex.main = 1.4,
         zlab = '\U003B2(\U003B8,\U00B5)')

## ---- Block 48 (Step III) ----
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

## ---- Block 49 (Step IV) ----
rep = 10000
counter_reject_H0 = numeric(length = rep)
for(i in 1:rep){
  theta = 2 # under H1
  x = rexp(n = 1, rate = theta)
  counter_reject_H0[i] = x > 1 # correct decision
}
1- mean(counter_reject_H0) # estimate of P(type - II error)

## ---- Block 50 (Step V) ----
exp(-1)

## ---- Block 51 ----
1-exp(-2)
