# Chapter 12: Nonlinear Regression Models and Inference Problems
# Statistical Fundamentals for Data Science Applications
# All R code blocks, in the order of the book.

## ---- Block 1 ----
b0 = 1
b1 = 0.5
b2 = 0.7
sigma = 1
n = 20 
x = seq(0,5, length.out = n)
y = b0 + b1*exp(b2*x) + rnorm(n, mean = 0, sd = sigma)
plot(x,y, pch = 19, col = "red")
data = data.frame(x,y)

## ---- Block 2 ----
SSE = function(beta){ 
 b0 = beta[1]
 b1 = beta[2]
 b2 = beta[3]
 return((sum(y - b0 - b1*exp(b2*x))^2)) # error sum of squares
}
out = optim(par = c(1,1,1), SSE) # minimization
out$par # parameter estimates
b0_hat = out$par[1] # estimate of b0
b1_hat = out$par[2] # estimate of b1
b2_hat = out$par[3] # estimate of b2
y_hat = b0_hat + b1_hat*exp(b2_hat*x) # predicted response
lines(x, y_hat, col = "blue", lwd = 2, lty = 2)
sigma_hat = sqrt((1/(n-3))*sum((y-y_hat)^2))# estimate of sigma

## ---- Block 3 ----
negLogLik = function(beta){
 b0 = beta[1]
 b1 = beta[2]
 b2 = beta[3]
 sigma = beta[4]
 -(n/2)*log(2*pi*sigma^2) - (1/(2*sigma^2))*
 sum((y - b0 -b1*exp(b2*x))^2)
}
b0_hat = out$par[1]
b1_hat = out$par[2]
b2_hat = out$par[3]
y_hat = b0_hat + b1_hat*exp(b2_hat*x)
sigma_hat = sqrt((1/(n-3))*sum((y-y_hat)^2))
lines(x, y_hat, col = "magenta", lwd = 2, lty = 2)

## ---- Block 4 ----
par(mfrow = c(1,1))
LogisticModel = function(t, x0, r, K){
  K/(1+(K/x0 - 1)*exp(-r*t))
}
x0 = 5; r = 0.8; K = 20; 
t = seq(0, 15, by = 0.3)
set.seed(12)
x = LogisticModel(t, x0 = 5, r = 0.8, K = 20) + 
  rnorm(length(t), 0, 2)
data = data.frame(t, x)
plot(t, x, type = "p", xlab = "time", ylab = "Size", 
     pch = 19, col = "darkgrey")
curve(K/(1+(K/x0 - 1)*exp(-r*x)), lwd = 3, col = "red", add = T)
fit = nls(x ~ LogisticModel(t, x0, r, K), 
          data = data, start = list(x0 = 6, r = 1, K = 20) )
summary(fit)
lines(t, fitted.values(fit), col = "blue", lwd = 3, lty = 2)
legend("bottomright", legend = c("Estimated mean function", "True mean function"), 
       col=c("red","blue"),lwd = c(3,3),bty = "n",lty = c(1,2))

## ---- Block 5 ----
> Summary(fit)
Formula: x ~ LogisticModel(t, x0, r, K)
Parameters:
 Estimate Std. Error t value Pr(>|t|) 
x0 5.4162 0.9836 5.507 1.41e-06 ***
r 0.8010 0.1368 5.854 4.18e-07 ***
K 19.6886 0.3843 51.229 < 2e-16 ***
---
Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

Residual standard error: 2.093 on 48 degrees of freedom

Number of iterations to convergence: 6 
Achieved convergence tolerance: 1.504e-06

## ---- Block 6 ----
M = 1000 # number of repetitions
age = seq(1, 10, by = 0.1) # age variable
a = 1 # true value of a
b = 0.4 # true value of b
a_hat = numeric(length = M)
b_hat = numeric(length = M)
for (i in 1:M) {
  set.seed(i)
  size = a*age^b + rnorm(n = length(age), 
                         mean = 0, sd = 0.2)
  data = data.frame(age, size)
  fit = nls(size ~ a*age^b, data = data,
            start = list(a = 0.5, b = 1))
  a_hat[i] = coefficients(fit)[1]
  b_hat[i] = coefficients(fit)[2]
}
par(mfrow = c(1,2))
hist(a_hat, probability = TRUE, xlab = expression(widehat(a)), 
     main = " ", breaks = 30)
points(a, 0, pch = 19, col = "red", cex = 1.5)
hist(b_hat, probability = TRUE, xlab = expression(widehat(b)),
     main = " ", breaks = 30)
points(b, 0, pch = 19, col = "red", cex = 1.5)

## ---- Block 7 ----
a = 1
b = 0.4
age = seq(1, 20, by = 0.1)
size = a*age^b + rnorm(n = length(age), mean = 0,  sd = 0.2)
data = data.frame(age, size)
fit = nls(size ~ a*age^b, data = data, start = list(a = 0.5, b = 1))

## ---- Block 8 ----
coefficients(fit)
 a b 
0.981298 0.407464

## ---- Block 9 ----
print(vcov(fit))
 a b
a 0.0006579434 -0.0002611200
b -0.0002611200 0.0001081991

## ---- Block 10 ----
a_hat = coefficients(fit)[1] # estimate of a
b_hat = coefficients(fit)[1] # estimate of b
psi_a = age^b_hat 
psi_b = a_hat*age^b_hat*log(age)
size_var = numeric(length = length(age))
for(i in 1:length(age)){
 size_var[i] = (psi_a[i])^2*vcov(fit)[1,1] +(psi_b[i])^2*vcov(fit)[2,2] + 2*psi_a[i]*psi_b[i]*vcov(fit)[1,2]
}

## ---- Block 11 ----
par(mfrow = c(1,2))
plot(age, size, pch = 19, col = "darkgrey", cex.lab = 1.5,
     main = "Confidence Interval")
lines(age, fitted.values(fit)+1.96*sqrt(size_var), 
      col = "blue", lwd = 2, lty = 2)
lines(age, fitted.values(fit)-1.96*sqrt(size_var), 
      col = "blue", lwd = 2, lty = 2)
plot(age, size, pch = 19, col = "darkgrey", cex.lab = 1.5,
     main = "Prediction Interval")
for(i in 1:length(age)){
  size_var[i] = (psi_a[i])^2*vcov(fit)[1,1] 
  + (psi_b[i])^2*vcov(fit)[2,2] 
  + 2*psi_a[i]*psi_b[i]*vcov(fit)[1,2]
  + var(residuals(fit))
}
lines(age, fitted.values(fit)+1.96*sqrt(size_var), 
      col = "red", lwd = 2, lty = 2)
lines(age, fitted.values(fit)-1.96*sqrt(size_var), 
      col = "red", lwd = 2, lty = 2)
