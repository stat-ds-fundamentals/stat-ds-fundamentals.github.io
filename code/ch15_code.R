# Chapter 15: Expectation Maximization
# Statistical Fundamentals for Data Science Applications
# All R code blocks, in the order of the book.

## ---- Block 1 ----
par(mfrow = c(1,1))
set.seed(12)
a = 4 # population parameter
b = 2 # population parameter
n = 10 # sample size
y = rbeta(n = n, shape1 = a, shape2 = b)
hist(y, probability = TRUE, xlab = expression(y), main = "")
curve(dbeta(x, shape1 = a, shape2 = b), add = TRUE, col = "red",
lwd = 2)
# Complete Data Likelihood
negLogLik = function(beta){
 a = beta[1]
 b = beta[2]

 -(a-1)*sum(log(y)) - (b-1)*sum(log(1-y)) + n*log(beta(a,b))
}
a_vals = seq(0.1, 10, by = 0.5)
b_vals = seq(0.1, 10, by = 0.5)
vals = matrix(data = NA, nrow = length(a_vals),
 ncol = length(b_vals))
for(i in 1:length(a_vals)){
 for(j in 1:length(b_vals)){
 vals[i,j] = negLogLik(c(a_vals[i], b_vals[j]))
 }
}
par(mfrow = c(1,2))
# Likelihood surface
persp(a_vals, b_vals, vals, xlab = expression(a),
 ylab = expression(b), zlab = expression(L(a,b)),
 theta = 30, col = "grey")

## ---- Block 2 ----
out = optim(par = c(2,2), fn = negLogLik, hessian = TRUE)
a_hat = out$par[1] # MLE of a
b_hat = out$par[2] # MLE of b
cat("The MLE of the parameters based on the complete data\n",
    c(a_hat,b_hat))
# Contour of the log likelihood
image(a_vals, b_vals, vals, xlab = expression(italic(a)),
      ylab = expression(italic(b)))
contour(a_vals, b_vals, vals, add = TRUE, nlevels = 10)
points(a_hat, b_hat, col = "blue", pch = 19, cex = 1.5)

## ---- Block 3 ----
a0 = 1
b0 = 1
Q = function(params){
 a = params[1]
 b = params[2]
 A = -(a-1)*sum(log(y[2:n]))-(b-1)*sum(log(1-y[2:n]))
 B = n*(log(gamma(a))+log(gamma(b))-log(gamma(a+b)))
 C = -(a-1)*(digamma(a0)-digamma(a0+b0))-(b-1)*(digamma(b0)-
digamma(a0+b0))
 return(A + B + C)
}
out = optim(par = c(1,1), fn = Q, hessian = TRUE)
a1 = out$par[1] # a1: second EM iteration
b1 = out$par[2] # b1: second EM iteration

## ---- Block 4 ----
iter = 10 # number of iterations
a_est_EM = numeric(length = iter)
b_est_EM = numeric(length = iter)
a_est_EM[1] = a0 # initial estimate
b_est_EM[1] = b0 # initial estimate
for (i in 1:(iter-1)) {
  out = optim(par = c(1,1), fn = Q, hessian = TRUE)
  a_est_EM[i+1] = out$par[1]
  b_est_EM[i+1] = out$par[2]
  
  a0 = a_est_EM[i+1]
  b0 = b_est_EM[i+1]
}
par(mfrow = c(1,2))
plot(1:iter, a_est_EM, type = "b", col = "red", lwd = 2,
     xlab = 'EM iteration (r)', ylab =expression(italic(a^(r))),pch = 19)
plot(1:iter, b_est_EM, type = "b", col = "red", lwd = 2,
     xlab = 'EM iteration (r)', ylab =expression(italic(b^(r))),pch = 19)
print(a_est_EM)
print(b_est_EM)

## ---- Block 5 ----
y = y[-1] # incomplete data
n = n - 1
out = optim(par = c(2,2), fn = negLogLik, hessian = TRUE)
cat("The MLE of a based on incomplete data ", out$par[1])
cat("The MLE of b based on incomplete data ", out$par[2])
