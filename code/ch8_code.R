# Chapter 8: The Loss Function and Risk Function
# Statistical Fundamentals for Data Science Applications
# All R code blocks, in the order of the book.

## ---- Block 1 ----
lambda = 2
f = function(x){
  lambda*exp(-lambda*x)*(x>=0) # PDF
}
n = 10  # sample size
u = runif(n = n)
x = (-1/lambda)*log(1-u) # probability integral transform
hist(x, probability = TRUE) # histogram of the data
curve(f(x), lwd =2, col = "red", add= TRUE)
lambda_hat = 1/mean(x)  # estimate of lambda

## ---- Block 2 ----
n_vals = 1:1000    # different sample size
lambda_hat = numeric(length = length(n_vals))
for(n in n_vals){   # loop for sample size
  u = runif(n = n)
  x = (-1/lambda)*log(1-u)       # prob integral transform
  lambda_hat[n] = 1/mean(x)      # MLE of lambda
}
plot(n_vals, lambda_hat, col = "grey", type = "l",
     ylab = "", cex.lab = 1.4,
     xlab = "Sample size (n)", lwd = 2)
abline(h = lambda, col = "blue", lty = 2, lwd = 2)
legend("topleft", legend = c(expression(widehat(lambda[n])),
                              expression(lambda)),
       lty = c(1,2), lwd = c(2,2), bty = "n",
       col = c("grey", "blue"), cex = 1.5)

## ---- Block 3 ----
lambda = 2        # true rate parameter
n = 100           # sample size
M = 10^4          # number of replications
lambda_hat = numeric(M)
for(i in 1:M){
  u = runif(n = n)
  x = -(1/lambda)*log(1-u)  # probability integral transform
  lambda_hat[i] = 1/mean(x) # estimate of lambda
}
f_lambda_hat = function(x){ # inverted gamma PDF
  (exp(-n*lambda/x)*(n*lambda)^n/(x^(n+1)*gamma(n)))*(x>=0)
}
hist(lambda_hat, probability = TRUE, breaks = 30,
     cex.main = 1.4, xlab = expression(x),
     main = paste("n = ", n), cex.lab = 1.4)
curve(f_lambda_hat(x), col = "red", lwd = 2, add = TRUE)
legend("topright", legend = expression(f[widehat(lambda[n])](x)),
       col = "red", lwd = 2, bty = "n", cex = 1.5)

## ---- Block 4 ----
n = 30               # sample size
lambda = 2           # rate parameter
M = 10^4             # number of replications
absolute_loss = numeric(length = M)
squared_loss = numeric(length = M)

for(i in 1:M){
  u = runif(n = n)
  x = (-1/lambda)*log(1-u)        # probability integral transform
  lambda_hat = 1/mean(x)          # MLE of lambda
  absolute_loss[i] = abs(lambda_hat - lambda)
  squared_loss[i] = (lambda_hat - lambda)^2
}
par(mfrow = c(1,2))
hist(absolute_loss, probability = TRUE,
     xlab = expression(abs(widehat(lambda[n])-lambda)),
     main = paste("n = ",n))
points(mean(absolute_loss), 0, pch = 19, col = "red",
       cex = 1.4)
hist(squared_loss, probability = TRUE,
     xlab = expression((widehat(lambda[n])-lambda)^2),
     main = paste("n = ",n))
points(mean(squared_loss), 0, pch = 19, col = "red",
       cex = 1.4)
absolute_risk = mean(absolute_loss)
squared_risk = mean(squared_loss)
print(absolute_risk)
print(squared_risk)

## ---- Block 5 ----
lambda_vals = seq(0.01, 2, by = 0.05)
absolute_risk = numeric(length = length(lambda_vals))
squared_risk = numeric(length = length(lambda_vals))
for(j in 1:length(lambda_vals)){      # different lambda values
  lambda = lambda_vals[j]
  for(i in 1:M){         # loop on replications
    u = runif(n = n)        # simulation from u(0,1)
    x = (-1/lambda)*log(1-u)        # prob integral transform
    lambda_hat = 1/mean(x)             # MLE of lambda
    absolute_loss[i] = abs(lambda_hat - lambda)
    squared_loss[i] = (lambda_hat - lambda)^2
  }
  absolute_risk[j] = mean(absolute_loss)
  squared_risk[j] = mean(squared_loss)
}
par(mfrow = c(1,2))
plot(lambda_vals, absolute_risk, type = "l", lwd = 2,
     col = "red", ylab = expression(E(abs(widehat(lambda[n])-lambda))),
     xlab = expression(lambda))
plot(lambda_vals, squared_risk, type = "l", lwd = 2,
     col = "red", ylab = expression(E(widehat(lambda[n])-lambda)^2),
     xlab = expression(lambda))

## ---- Block 6 ----
lambda = 2                                   # true lambda
psi = exp(-lambda)                           # true probability psi
print(psi)
par(mfrow = c(2,3))                          # six plots with two rows
n_vals = c(5, 10, 30, 50, 100, 200)          # varied sample size
M = 1000                                     # number of replications

for(n in n_vals){                            # loop on sample size
  psi_hat = numeric(M)                       # estimated probability
  for(i in 1:M){                             # loop on replications
    x = rexp(n = n, rate = lambda)           # simulate observations
    psi_hat[i] = exp(-1/mean(x))             # MLE of psi
  }
  hist(psi_hat, probability = TRUE,main = paste("n = ", n),
       xlab = expression(widehat(psi[n])),breaks = 30)
  points(psi, 0, pch = 19, col = "red", cex = 1.5)
  points(mean(psi_hat), 0, pch = 19,
         col = "blue", cex = 1)              # average estimated psi
  psi_mean = psi
  psi_sd = sqrt(lambda^2*exp(-2*lambda)/(n))
  curve(dnorm(x, mean = psi_mean, sd = psi_sd),
        add = TRUE, col = "red", lwd = 2,
        cex.lab = 1.4, cex.main = 1.5)
}

## ---- Block 7 ----
par(mfrow = c(1,1))
psi_vals = seq(0.01,0.99, by = 0.02) # discretization of (0,1)
M = 1000      # number of replications
n = 10      # sample size
psi_mse = numeric(length = length(psi_vals))
for(i in 1:length(psi_vals)){
  psi = psi_vals[i]
  lambda = -log(psi)    # true parameter
  psi_loss = numeric(M)
  for(m in 1:M){
    x = rexp(n = n, rate = lambda)
    psi_hat = exp(-1/mean(x))
    psi_loss[m] = (psi_hat - psi)^2  # compute loss
  }
  psi_mse[i] = mean(psi_loss)  # compute average loss
}
plot(psi_vals, psi_mse, col = "red", pch = 19,
     lwd = 2, xlab = expression(psi),
     ylab = expression(E(widehat(psi[n])-psi)^2),
     main = paste("n = ", n))
curve((-log(x))^2*x^2/n,add = TRUE,col = "blue",
lty = 2, lwd = 3)

## ---- Block 8 ----
psi_vals = seq(0.01,0.99, by = 0.02)
M = 1000      # number of replications
n_vals = c(5, 10, 30, 50, 100, 200) # different sample size
par(mfrow = c(2,3))
for(n in n_vals){
  psi_mse = numeric(length = length(psi_vals))
  for(i in 1:length(psi_vals)){
    psi = psi_vals[i]
    lambda = -log(psi)   # true lambda
    psi_loss = numeric(M)
    for(m in 1:M){    # loop over replications
      x = rexp(n = n, rate = lambda)
      psi_hat = exp(-1/mean(x)) # MLE of psi = exp(-lambda)
      psi_loss[m] = (psi_hat - psi)^2  # loss squared error
    }
    psi_mse[i] = mean(psi_loss)  # risk (average loss)
  }
  plot(psi_vals, psi_mse, col = "red", type = "l",
       lwd = 2, xlab = expression(psi),
       ylab = expression(E(widehat(psi[n])-psi)^2),
       main = paste("n = ", n))
  curve(((-log(x))^2*x^2/(n)), add =TRUE, lwd = 2, col = "blue",
        lty = 2)
}

## ---- Block 9 ----
psi_vals = seq(0.01,0.99, by = 0.02) 
M = 1000      # number of replications 
n_vals = c(5, 10, 30, 50, 100, 200) # different sample size 
par(mfrow = c(2,3)) 
for(n in n_vals){ 
  psi_mse = numeric(length = length(psi_vals)) 
  for(i in 1:length(psi_vals)){ 
    psi = psi_vals[i] 
    lambda = -log(psi) 
    psi_loss = numeric(M) 
    for(m in 1:M){ 
      x = rexp(n = n, rate = lambda) # simulation of data 
      psi_hat = exp(-1/mean(x)) 
      psi_loss[m] = (psi_hat - psi)^2  # loss of phi 
    } 
    psi_mse[i] = mean(psi_loss)  # risk of phi 
  } 
  plot(psi_vals, psi_mse, col = "red", type = "l", 
       lwd = 2, xlab = expression(psi),  
       ylab = expression(E(T-psi)^2), 
       main = paste("n = ", n), ylim =c(0,1/(4*n))) 
  # risk of Monte Carlo approximation 
  curve(x*(1-x)/n, add = TRUE, col = "blue", lwd = 2) 
  legend(0.6, 1/(4*n), legend = c(expression(psi[n]),  
                                  expression(I[n])), 
         col = c("red", "blue"), lwd = c(2,2), bty = "n") 
}

## ---- Block 10 ----
par(mfrow = c(1,3))
rep = 1000                 # number of replications
n_vals = c(5, 10, 20)     # different sample size
psi_1_vals = numeric(length = rep)
mu = 0.3                  # true value of mu
for (n in n_vals) {       # loop over sample size
  for(i in 1:rep){          # loop over replications
    x = rnorm(n = n, mean = mu, sd = 1)
    psi_1_vals[i] = (mean(x)+1)/(n+1)
  }
  hist(psi_1_vals, probability = TRUE, col = "grey",
       main = paste("n = ", n), xlim = c(0,0.5),
       xlab = expression(psi[1]), cex.lab = 1.3)
  points(mu,0,pch= 19,col="red",cex=1.4) # true value of mu
  points((mu+1)/(n+1), 0, pch = 19, col = "blue", cex = 1.5) # mean of psi
}

## ---- Block 11 ----
n_vals = 2:1000       # sample size
n_vals
psi_1_vals = numeric(length = length(n_vals))
psi_2_vals = numeric(length = length(n_vals))
mu_hat_vals = numeric(length = length(n_vals))

for(i in 1:length(n_vals)){
  n = n_vals[i]
  x = rnorm(n = n, mean = 1, sd = 1)
  psi_1_vals[i] = (mean(x)+1)/(n+1)
  psi_2_vals[i] = (x[1] + x[n])/2
  mu_hat_vals[i] = mean(x)
}
par(mfrow = c(1,3))
plot(n_vals, psi_1_vals, col = "red", lwd = 2,
     xlab = "sample size (n)", type = "l", cex.lab = 1.4,
     ylab = expression(psi[1]), ylim = c(0,1.2))
abline(h = 1, col = "blue", lwd = 3, lty = 2)

plot(n_vals, psi_2_vals, col = "red", lwd = 2,
     xlab = "sample size (n)", type = "l", cex.lab = 1.4,
     ylab = expression(psi[2]))
abline(h = 1, col = "blue", lwd = 3, lty = 2)

plot(n_vals, mu_hat_vals, col = "red", lwd = 2,
     xlab = "sample size (n)", type = "l", cex.lab = 1.4,
     ylab = expression(psi[3]), ylim = c(0,1.4))
abline(h = 1, col = "blue", lwd = 3, lty = 2)

## ---- Block 12 ----
p_seq = seq(0.01, 0.99, by = 0.1)
M = 10^6                     # number of replications
n = 100                      # sample size
mse_vals = numeric(length = length(p_seq))
for(i in 1:length(p_seq)){
  p = p_seq[i]
  loss_vals = numeric(length = M)
  for(j in 1:M){
    x = rgeom(n = n, prob = p)+1 # simulate from Geometric(p)
    loss_vals[j] = (1/mean(x) - p)^2 # squared error loss
  }
  mse_vals[i] = mean(loss_vals)  # risk at p
}
plot(p_seq, mse_vals, type = "l", lwd = 2, col = "red",
     xlab = expression(italic(p)), ylab = "Risk", cex.lab = 1.3)

## ---- Block 13 ----
theta = 3                              # parameter value
# Shifted exponential Population PDF
f = function(x){
  exp(-(x-theta))*(theta<x)
}
curve(f, lwd = 2, col = "red", 2, 8,
      main = bquote(theta == .(theta)))

## ---- Block 14 ----
# Simulate n random numbers from the given PDF
n = 10
x = rexp(n, rate = 1) + theta
hist(x, probability = TRUE, xlim = c(min(x)-1, max(x)+1),
     main = bquote(theta == .(theta)))
curve(f, add = TRUE, col = "red", lwd = 2)

## ---- Block 15 ----
# Sampling distribution of Method of Moment Estimator
rep = 1000
est_theta_mom = numeric(length = rep)
for (i in 1:rep) {
  x = rexp(n, rate = 1) + theta
  est_theta_mom[i] = mean(x)
}
hist(est_theta_mom, probability = TRUE,
     xlab = expression(bar(X)[n]),
     main = paste("n = ", n), breaks = 30)
f_mom = function(y){
  (y-theta)^(n-1)*exp(-n*(y-theta))*n^n*(theta <= y)/gamma(n)
}                                       # exact density function
curve(f_mom, add = TRUE, col = "blue", lwd = 2, lty = 2)

## ---- Block 16 ----
# Sampling distribution of Method of Maximum Likelihood
rep = 1000
est_theta_mle = numeric(length = rep)
for (i in 1:rep) {
  x = rexp(n, rate = 1) + theta
  est_theta_mle[i] = min(x)
}
hist(est_theta_mle, probability = TRUE,
     xlab = expression(widehat(theta)[MLE]),
     main = paste("n = ", n), breaks = 30)
f_mle = function(x){
  n*exp(-n*(x-theta))*(theta <= x)
}
curve(f_mle, add = TRUE, col = "blue", lwd = 2, lty = 2)

## ---- Block 17 ----
# Comparing estimators (MOM and MLE)
theta = 3
rep = 10000
sq_loss_mom = numeric(length = rep)
for(i in 1:rep){
  x = rexp(n = n, rate = 1) + theta
  sq_loss_mom[i] = (mean(x) - 1 - theta)^2
}
mean(sq_loss_mom)

## ---- Block 18 ----
# Approximating risk for different theta values
theta_vals = seq(0.1, 4, by = 0.1)
sq_risk_mom = numeric(length = length(theta_vals))
sq_risk_mle = numeric(length = length(theta_vals))
for(j in 1:length(theta_vals)){
  theta = theta_vals[j]
  rep = 1000
  sq_loss_mom = numeric(length = rep)
  sq_loss_mle = numeric(length = rep)

  for(i in 1:rep){
    x = rexp(n = n, rate = 1) + theta
    sq_loss_mom[i] = (mean(x) - 1 - theta)^2
    sq_loss_mle[i] = (min(x) - theta)^2
  }
  sq_risk_mom[j] = mean(sq_loss_mom)
  sq_risk_mle[j] = mean(sq_loss_mle)
}
sq_risk_mle
plot(theta_vals, sq_risk_mom, col = "red",
     type = "l", lty = 2, lwd = 3,
     ylim = c(0,max(sq_risk_mom)),
     xlab = expression(theta), ylab = "")
lines(theta_vals, sq_risk_mle, col = "blue", lwd = 3,
      lty = 3)
legend("right", c(expression(MSE[theta](widehat(theta)[MOM])),
                     expression(MSE[theta](widehat(theta)[MLE]))),
       col = c("red", "blue"), bty = "n", lwd = c(3,3),
       lty = c(2,3))

## ---- Block 19 ----
p = 0.1
n = 10
x = rbinom(n = n, size=1, prob = p)
head(x)
pn_hat = mean(x)
head(pn_hat)
(pn_hat - p)^2

## ---- Block 20 ----
M = 1000
pn_loss = numeric(length = M)
for(m in 1:M){
  x = rbinom(n = n, size=1, prob = p)
  pn_hat = mean(x)
  pn_loss[m] = (pn_hat - p)^2
}
head(pn_loss)
pn_risk = mean(pn_loss)
head(pn_risk)

## ---- Block 21 ----
prop_vals = seq(0.01, 0.99, by = 0.01)
pn_risk = numeric(length = length(prop_vals))

for(i in 1:length(prop_vals)){
  p = prop_vals[i]
  M = 1000      # number of repetitions
  pn_loss = numeric(length = M)
  for(m in 1:M){
    x = rbinom(n = n, size=1, prob = p)
    pn_hat = mean(x)
    pn_loss[m] = (pn_hat - p)^2
  }
  pn_risk[i] = mean(pn_loss) # average loss computation
}
print(pn_risk)     # checking the values
par(mfrow=c(1,1))
plot(prop_vals, pn_risk, col = "red",
     pch = 19, xlab = "p", ylab = expression(R(hat(p[n]),p)),
     main = paste("n = ", n))
curve(x*(1-x)/(n), add = TRUE, col = "blue", lty = 2,
      lwd = 3)

## ---- Block 22 ----
n_vals = c(5, 10, 20, 30, 50, 100)
par(mfrow = c(2,3))
for(n in n_vals){
  prop_vals = seq(0.01, 0.99, by = 0.01)
  pn_risk = numeric(length = length(prop_vals))
  for(i in 1:length(prop_vals)){
    p = prop_vals[i]
    M = 1000
    pn_loss = numeric(length = M)
    for(m in 1:M){
      x = rbinom(n = n, size=1, prob = p)
      pn_hat = mean(x)
      pn_loss[m] = (pn_hat - p)^2
    }
    pn_risk[i] = mean(pn_loss)
  }
  plot(prop_vals, pn_risk, col = "red",
       pch = 19, xlab = "p", ylab = expression(R(hat(p[n]),p)),
       main = paste("n = ", n), ylim = c(0,0.055))
}

## ---- Block 23 ----
par(mfrow=c(1,1))
n = 10
a = -1                 # lower limit for mu
b = 1                  # upper limit for mu
M = 1000
mu_vals = seq(a, b, by = 0.01) # discretize parameter space
risk_mean = numeric(length = length(mu_vals))
risk_median = numeric(length = length(mu_vals))
sigma = 1
for (i in 1:length(mu_vals)) {
  mu = mu_vals[i]
  sample_mean = numeric(length = M)
  sample_median = numeric(length = M)
  for(m in 1:M){
    x = rnorm(n = n, mean = mu, sd = sigma)
    sample_mean[m] = mean(x)
    sample_median[m] = median(x)
  }
  risk_mean[i] = mean((sample_mean - mu)^2)
  risk_median[i] = mean((sample_median - mu)^2)
}
plot(mu_vals, risk_median, type = "p", col = "red", lwd = 2,
     ylim = c(0,0.2), ylab = expression(R[T](mu)),
     xlab = expression(mu), pch = 19, cex = 1.2)
points(mu_vals, risk_mean, type = "p", col = "blue",
       lwd = 2, pch = 19, cex = 1.2)
legend("bottomleft",
       legend = c(expression(T[1]~"Sample Mean"),
                  expression(T[2]~"Sample Median")),
       col = c("blue", "red"),
       bty = "n",
       pch = c(19, 19))

## ---- Block 24 ----
n_vals = 1:1000    # different sample size
mu = 0
sigma = 1
sample_median = numeric(length = length(n_vals))
sample_mean = numeric(length = length(n_vals))
for(n in n_vals){
  x = rnorm(n = n, mean = mu, sd = sigma)
  sample_median[n] = median(x)
  sample_mean[n] = mean(x)
}
par(mfrow = c(1,2))
plot(n_vals, sample_median, type = "l", col = "grey", lwd =2,
     xlab = "sample size (n)", main = expression(Med(X[n])),
     ylab = "")
abline(h = mu, col = "blue", lwd = 3, lty = 2)
plot(n_vals, sample_mean, type = "l", col = "grey", lwd =2,
     xlab = "sample size (n)", main = expression(bar(X)[n]),
     ylab = "")
abline(h = mu, col = "blue", lwd = 3, lty = 2)

## ---- Block 25 ----
gamma = 1
f = function(x){
  2*gamma*sqrt(gamma/pi)*x^2*exp(-gamma*x^2)
}
curve(f(x), -4, 4, col = "red", lwd = 2)
