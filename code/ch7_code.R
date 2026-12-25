# Chapter 7: Analytical Computation of MLE (Discrete Probability Distribution)
# Statistical Fundamentals for Data Science Applications
# All R code blocks, in the order of the book.

## ---- Block 1 ----
par(mfrow = c(1,2))
x = c(2,0,2,4,7,0,1,1,3,10)
psi_lambda = function(lambda){
  exp(-10*lambda)*lambda^30*(0<lambda)
}
lambda_vals = seq(0.01,10, by = 0.1)
psi_vals = numeric(length = length(lambda_vals))
for(i in 1:length(lambda_vals)){
  psi_vals[i] = psi_lambda(lambda = lambda_vals[i])
}
plot(lambda_vals, psi_vals, type = "l", col = "red", lwd=2,
     xlab = expression(lambda), ylab=expression(psi(lambda)))
log_psi_vals = log(psi_vals)
plot(lambda_vals, log_psi_vals, type="l", col="red", lwd=2,
     xlab = expression(lambda),
     ylab = expression(log(psi(lambda))))

## ---- Block 2 ----
1 - sum(dpois(0:5, lambda = 3))

## ---- Block 3 ----
L=function(lambda){
  lambda^5 * exp(-lambda * 19.7) * (lambda > 0)
}

l=function(lambda){
  log(L(lambda))
}

curve(L(x), 0, 3, col="red", lwd=2,
      xlab=expression(lambda), ylab=expression(L(lambda)))

points(5/19.7, 0, pch=19, col="blue", cex=1.5)

curve(l(x), 0, 3, col="red", lwd=2, ylim=c(-50, 1),
      xlab=expression(lambda), ylab=expression(l(lambda)))

points(5/19.7, 0, pch=19, col="blue", cex=1.5)

## ---- Block 4 ----
par(mfrow=c(1,2))
n = 10                            # sample size
p_true = 0.4                      # true probability
x = sum(rbinom(n=n, size=1, prob=p_true))

Lik=function(p){                  # likelihood function
  p^x*(1-p)^(n-x)*(0<p)*(p<1)
}

logLik=function(p){               # log-likelihood function
  (x*log(p) + (n-x)*log(1-p))*(0<p)*(p<1)
}

seq_prob=seq(0.01, 0.99, by=0.001)
Lik_vals=numeric(length=length(seq_prob))
logLik_vals=numeric(length=length(seq_prob))

for(i in 1:length(seq_prob)){
  Lik_vals[i]=Lik(seq_prob[i])    # evaluate likelihood
  logLik_vals[i]=logLik(seq_prob[i])
}

plot(seq_prob, Lik_vals, type="l", col="red", lwd=2,
     ylab=expression(italic(L(p))), cex.lab=1.1,
     xlab=expression(italic(p)))                 

abline(v=p_true, col="magenta", lwd=2, lty=2)   # true parameter value

plot(seq_prob, logLik_vals, type="l", col="red", lwd=2,
     ylab=expression(italic(l(p))), cex.lab=1.1,
     xlab=expression(italic(p)))    

abline(v=p_true, col="magenta", lwd=2, lty=2) 

## ---- Block 5 ----
# Generate a random sample from Poisson distribution
n = 10
lambda_true = 4
x = rpois(n, lambda_true)

# Calculate likelihood and log-likelihood
Lik = function(lambda) {
  exp(-n * lambda + sum(x) * log(lambda) -
        sum(lgamma(x + 1)))
}

logLik = function(lambda) {
  -n * lambda + sum(x) * log(lambda) -
    sum(lgamma(x + 1))
}

# Evaluate over a range of parameter values
lambda_values = seq(1, 9, by = 0.001)

Lik_values = Lik(lambda_values)
logLik_values = logLik(lambda_values)

# Maximum likelihood estimate
lambda_hat = mean(x)

# Plot both functions
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1),
    cex.lab = 1.2, cex.axis = 1.05)

# Likelihood function
plot(lambda_values, Lik_values, type = "l", col = "red", 
     lwd = 2, xlab = expression(lambda),
     ylab = expression(L(lambda)), main = "Likelihood Function")

abline(v = lambda_hat, col = "blue", lty = 2, lwd = 2)

points(lambda_hat, Lik(lambda_hat), pch = 19, col = "blue")

# Log-likelihood function
plot(lambda_values, logLik_values, type = "l", col = "red", lwd = 2,
     xlab = expression(lambda), ylab = expression(italic(l)(lambda)),
     main = "Log-likelihood Function")

abline(v = lambda_hat, col = "blue", lty = 2, lwd = 2)

points(lambda_hat, logLik(lambda_hat), pch = 19, col = "blue")

## ---- Block 6 ----
n = 20      # sample size
mu_true = 1                   # true probability
x = rcauchy(n = n, location = mu_true, scale = 1)
Lik = function(mu){    # likelihood function
  prod(dcauchy(x, location = mu, scale = 1))
}
logLik = function(mu){   # Cauchy log likelihood
  -n*log(pi) - sum(log(1+(x-mu)^2))
}

seq_mu = seq(-4, 4, by = 0.1)  # discretize mu values
Lik_vals = numeric(length = length(seq_mu))
logLik_vals = numeric(length = length(seq_mu))
for (i in 1:length(seq_mu)) {
  Lik_vals[i] = Lik(seq_mu[i])
  logLik_vals[i] = logLik(seq_mu[i])
}
plot(seq_mu, Lik_vals, type = "l", col = "red", lwd = 2,
ylab = expression(italic(L(mu))),
xlab = expression(italic(mu)), cex.lab = 1.1)
abline(v = mu_true, col = "magenta", lwd = 2, lty = 2)

plot(seq_mu, logLik_vals, type = "l", col = "red", lwd = 2,
ylab = expression(italic(l(mu))),
xlab = expression(italic(mu)), cex.lab = 1.1)
abline(v = mu_true, col = "magenta", lwd = 2, lty = 2)

## ---- Block 7 ----
logLik_gradient=function(mu,x){
    sum(2*(x-mu)/(1+(x-mu)^2))
}

logLik_hessian=function(mu,x){
    -2*sum((1-(x-mu)^2)/(1+(x-mu)^2)^2)
}

## ---- Block 8 ----
mu = c()

MLE_cauchy=function(x, er = 0.000001, max_iter = 1000) {
    mu[1]=median(x)
    for (i in 2:max_iter) {
        gradient=logLik_gradient(mu[i-1], x)
        hessian=logLik_hessian(mu[i-1], x)
        mu[i]=mu[i-1] - gradient / hessian
        if (abs(mu[i] - mu[i-1]) < er) {
            return(mu[i])
        }
    }
    stop("Newton-Raphson did not converge")
}

## ---- Block 9 ----
set.seed(11)
x=rcauchy(16001, 2, 1)
hist(x, probability = TRUE,
     main = expression(Cauchy(2,1)), cex.lab = 1.2)
mu_mle=MLE_cauchy(x)
print(mu_mle)

## ---- Block 10 ----
n = length(x)

logLik_cauchy = function(mu, x) {
    -n * log(pi) - sum(log(1 + (x - mu)^2))
}

mu = seq(-8, 8, 0.001)
set.seed(120)
x = rcauchy(length(mu), 2, 1)

y = c()
for (i in 1:length(mu)) {
    y[i] = logLik_cauchy(mu[i], x)
}
plot(mu, y, type = "l", xlab=expression(italic(mu)),
     ylab=expression(italic(l(mu))), lwd=2, col="red", cex.lab=1.3)
points(mu[which.max(y)], y[which.max(y)], pch=19, cex=1.3, col="blue")
abline(v=mu[which.max(y)], lty=2, col="blue", lwd=2)

## ---- Block 11 ----
mu=3              # true mu
sigma2=2              # true variance
n=10             # sample size
x=rnorm(n=n, mean=mu, sd=sqrt(sigma2))

Lik=function(beta) {              # likelihood function
  mu=beta[1]
  sigma2=beta[2]
  prod(dnorm(x, mean=mu, sd=sqrt(sigma2)))
}

logLik=function(beta) {           # log-likelihood function
  mu=beta[1]
  sigma2=beta[2]
  -(n/2) * log(2 * pi * sigma2) - (1/(2 * sigma2)) * sum((x - mu)^2)
}

par(mfrow=c(1, 2))
mu_vals=seq(0, 6, by=0.3)        # discretisation of mu
sigma2_vals=seq(0.05, 4, by=0.1)     # discretisation of sigma2

Lik_vals=matrix(data=NA, nrow=length(mu_vals),
                ncol=length(sigma2_vals))
logLik_vals=matrix(data=NA, nrow=length(mu_vals),
                   ncol=length(sigma2_vals))

for (i in 1:length(mu_vals)) {
  for (j in 1:length(sigma2_vals)) {
    Lik_vals[i,j]=Lik(beta=c(mu_vals[i], sigma2_vals[j]))
    logLik_vals[i,j]=logLik(beta=c(mu_vals[i], sigma2_vals[j]))
  }
}

persp(mu_vals, sigma2_vals, Lik_vals,
      theta=30,  col="grey", xlab=expression(mu),
      ylab=expression(sigma^2), zlab=expression(L(mu, sigma^2)))

persp(mu_vals, sigma2_vals, logLik_vals, theta=-30, 
      col="grey", phi=30, xlab=expression(mu),
      ylab=expression(sigma^2), zlab=expression(l(mu, sigma^2)))

## ---- Block 12 ----
mu=3               # location parameter
sigma=2            # scale parameter
n=10               # sample size
x=rcauchy(n=n, location=mu, scale=sigma)

Lik=function(beta) {              # likelihood function
    mu = beta[1]
    sigma = beta[2]
    prod(dcauchy(x, location = mu, scale = sigma))
}

logLik=function(beta) {           # log-likelihood function
    mu = beta[1]
    sigma = beta[2]
    -(n) * log(pi * sigma) - sum(log(1 + ((x - mu)/sigma)^2))
}
par(mfrow = c(1, 2))
mu_vals = seq(-1, 8, by=0.5)     # mesh for location parameter
sigma_vals = seq(0.05, 10, by=0.5)  # mesh for scale parameter

Lik_vals = matrix(data=NA, nrow=length(mu_vals),
                      ncol=length(sigma_vals))
logLik_vals = matrix(data=NA, nrow=length(mu_vals),
                      ncol=length(sigma_vals))
for (i in 1:length(mu_vals)) {
    for (j in 1:length(sigma_vals)) {
        Lik_vals[i,j] = Lik(beta=c(mu_vals[i], sigma_vals[j]))
        logLik_vals[i,j] = logLik(beta=c(mu_vals[i], sigma_vals[j]))
    }
}
persp(mu_vals, sigma_vals, Lik_vals, theta=30,
      xlab=expression(mu), col="grey",
      ylab=expression(sigma), zlab=expression(L(mu,sigma)))
persp(mu_vals, sigma_vals, logLik_vals, theta=-30,
      xlab=expression(mu), col="grey", phi=30,
      ylab=expression(sigma), zlab=expression(L(mu,sigma)))

## ---- Block 13 ----
# Score function for Bernoulli distribution
par(mfrow = c(2,2))
z = 4
n = 10
curve(z/x-(n-z)/(1-x), 0.01, 0.99, col = "red",
      lwd = 2, ylab = expression(S(italic(p))),
      xlab = expression(italic(p)),
      main = expression(Binomial (1,p)))
abline(h = 0, col = "magenta", lty = 2, lwd = 2)

# Score function for the Poisson distribution
n = 10
z = sum(rpois(n = n, lambda = 4))
curve(-n+ z/x, col = "red", 1, 6, lwd = 2,
      xlab = expression(italic(lambda)),
      ylab = expression(S(italic(lambda))),
      main = expression(Poisson(italic(lambda))))
abline(h = 0, col = "magenta", lty = 2, lwd = 2)

# Score function for the Geometric distribution
n = 10
z = sum(rgeom(n = n, prob = 0.4) + 1)
curve(n/x+n/(1-x)-z/(1-x), 0.01, 0.99, col = "red", lwd = 2,
      xlab = expression(italic(p)), ylab =expression(S(italic(p))),
      main = expression(Geometric(p)))
abline(h = 0, col = "magenta", lty = 2, lwd = 2)

# Score function the Cauchy distribution
z = rcauchy(n = n, location = 1, scale = 1)
mu_vals = seq(-2,5, by = 0.01)
score_vals = numeric(length = length(mu_vals))
for(i in 1:length(mu_vals)){
  score_vals[i] = sum(2*(z-mu_vals[i])/(1+(z-mu_vals[i])^2))
}
plot(mu_vals, score_vals, col = "red", lwd = 2, type = "l",
     xlab = expression(mu), ylab = expression(S(italic(mu))),
     main = expression(Cauchy(mu,1)))
abline(h = 0, col = "magenta", lty = 2, lwd = 2)

## ---- Block 14 ----
par(mfrow = c(1,2))
rep = 10  # number of replications
lambda_true = 4   # true value of lambda
n = 20    # sample size

for(i in 1:rep){
  z = sum(rpois(n = n, lambda = lambda_true))
  if(i == 1)
    curve(-n+ z/x, col = "grey", 2, 6, lwd = 2,
          xlab = expression(italic(lambda)),
          ylab = expression(S(italic(lambda))),
          main = expression(Poisson(italic(lambda))))
  else
    curve(-n+ z/x, col = "grey", 1, 6, lwd = 2, add = TRUE)
}
abline(h = 0, col = "magenta", lty = 2, lwd = 2)
points(lambda_true, 0, pch = 19, col = "red", cex = 1.5)

## ---- Block 15 ----
rep=20
mu_true=3
n=10
for(j in 1:rep){
  z=rcauchy(n=n,location=mu_true,scale = 1)
  mu_vals=seq(-1,6,by=0.01)
  score_vals=numeric(length = length(mu_vals))
  for(i in 1:length(mu_vals)){
    score_vals[i]=sum(2*(z-mu_vals[i])/(1+(z-mu_vals[i])^2))
  }
  if(j==1)
    plot(mu_vals,score_vals,col="grey",lwd=2,type="l",xlab = expression(mu),
         ylab = expression(S(italic(mu))),main=expression((Cauchy(mu,1))))
  else
    lines(mu_vals,score_vals,col="grey",lwd=2,type="l")
}
abline(h=0,col="magenta",lty=2,lwd=2)
points(mu_true,0,pch=19,col="red",cex=1.5)

## ---- Block 16 ----
result = optim(par, fn, hessian = TRUE)
result$par        # extract the MLE estimate
result$hessian    # extract the Hessian matrix

## ---- Block 17 ----
a = 5
n = 50                                      # sample size
x = rbeta(n = n, shape1 = a, shape2 = 3)    # Simulate Beta PDF
par(mfrow = c(1,3))
hist(x, probability = TRUE, cex.lab = 1.4,
     xlim = c(0,1), main = paste("n = ", n), cex.main = 1.4)
f = function(x){                             # population PDF
  (x^(a-1)*(1-x)^(3-1)/beta(a,3))*(0 < x)*(x < 1)
}
curve(f(x), col = "red", lwd = 2, add = TRUE)

## ---- Block 18 ----
neglogLik = function(a){                    # negative log-likelihood
  -sum((a-1)*log(x) + 2*log(1-x) - log(beta(a,3)))
}
a_seq = seq(0.1, 10, by = 0.01)             # discretization
val_neglogLik = numeric(length = length(a_seq))

for(i in 1:length(a_seq)){
  val_neglogLik[i] = neglogLik(a_seq[i])
}

plot(a_seq, val_neglogLik, type = "l", col = "red", lwd = 2,
     xlab = expression(a), ylab = expression(-italic(l(a))),
     cex.lab = 1.4)

## ---- Block 19 ----
out = optim(2, neglogLik, method = "BFGS", hessian = TRUE)
a_hat = out$par                              # extract MLE estimate
out$hessian                                  # extract Hessian matrix
points(a_hat, out$value, pch = 19, col = "blue", cex = 1.5)
Fisher_Information = out$hessian             # observed FI
W = (a_hat - a)/sqrt(1/Fisher_Information)   # Wald statistic

## ---- Block 20 ----
n = 20; M = 1000
W = numeric(length = M)
for(m in 1:M){
  x = rbeta(n = n, shape1 = a, shape2 = 3)
  out = optim(2, neglogLik, method = "BFGS", hessian = TRUE)
  a_hat = out$par; out$hessian
  W[m] = (a_hat - a)/sqrt(1/out$hessian)
}
hist(W, probability = TRUE, breaks = 30, cex.lab = 1.4,
     main = paste("n = ",n))
curve(dnorm(x), col = "red", lwd = 2, add = TRUE)

## ---- Block 21 ----
n = 30                                       # sample size
a = 5                                        # shape parameter 1
b = 3                                        # shape parameter 2
set.seed(123)                                # reproducibility
x = rbeta(n = n, shape1 = a, shape2 = b)     # simulation of Beta
hist(x, probability = TRUE)                  # histogram of the data
curve(dbeta(x, shape1 = a, shape2 = b),
      col = "red", lwd = 2, add = TRUE)

## ---- Block 22 ----
Likelihood = function(a,b){                  # likelihood function
  (prod(x))^(a-1) * (prod(1-x))^(b-1) / beta(a,b)^n
}

seq_a = seq(0.01, 10, by = 0.1)             # grids for parameter a
seq_b = seq(0.01, 6, by = 0.1)              # grids for parameter b

vals = matrix(data = NA, nrow = length(seq_a), ncol = length(seq_b))
for(i in 1:length(seq_a)){
  for(j in 1:length(seq_b)){
    vals[i,j] = Likelihood(seq_a[i], seq_b[j])  # likelihood
  }
}
persp(seq_a, seq_b, vals, col = "yellow", theta = 0,
      xlab = expression(a), ylab = expression(b),
      zlab = expression(L(a,b)), main = expression(L(a,b)))

## ---- Block 23 ----
logLikelihood = function(a,b){               # log-likelihood function
  (a-1)*sum(log(x)) + (b-1)*sum(log(1-x)) - n*log(beta(a,b))
}
seq_a = seq(0.01, 10, by = 0.1)             # discretize range of a
seq_b = seq(0.01, 6, by = 0.1)              # discretize range of b

vals = matrix(data = NA, nrow = length(seq_a), ncol = length(seq_b))

for(i in 1:length(seq_a)){
  for(j in 1:length(seq_b)){
    vals[i,j] = logLikelihood(seq_a[i], seq_b[j])
  }
}
persp(seq_a, seq_b, vals, col = "magenta", theta = 0,
      xlab = expression(a), ylab = expression(b),
      zlab = expression(l(a,b)), main = expression(l(a,b)))

## ---- Block 24 ----
neg_logLikelihood = function(param){ # negative loglikelihood
  a = param[1]
  b = param[2]
  return(-((a-1)*sum(log(x)) + (b-1)*sum(log(1-x)) -
n*log(beta(a,b))))
}
seq_a = seq(0.01, 10, by = 0.3)
seq_b = seq(0.01, 6, by = 0.3)

vals = matrix(data = NA, nrow = length(seq_a),
                     ncol = length(seq_b))
for(i in 1:length(seq_a)){
  for(j in 1:length(seq_b)){
    vals[i,j] = neg_logLikelihood(c(seq_a[i], seq_b[j]))
  }
}
persp(seq_a, seq_b, vals, col = "lightgrey",
      theta = 0, xlab = expression(a),
      ylab = expression(b), zlab = expression(l(a,b)),
      main = expression(-l(a,b))) # negative log-lik

## ---- Block 25 ----
out = optim(c(5,5), neg_logLikelihood, method = "BFGS", hessian = TRUE)
out$par
a_hat = out$par[1]                           # estimate of a
b_hat = out$par[2]                           # estimate of b

## ---- Block 26 ----
Fisher_Information = out$hessian            # Observed FI
Var_Cov = solve(Fisher_Information)         # estimated vcov matrix
se_a_hat = sqrt(Var_Cov[1,1])               # standard error of a
se_b_hat = sqrt(Var_Cov[2,2])               # standard error of b

## ---- Block 27 ----
M = 1000                                     # number of replications
n = 30                                       # sample size
a = 5                                        # simulation set up
b = 3                                        # simulation set up
W_a = numeric(length = M)
W_b = numeric(length = M)

for(i in 1:M){
  x = rbeta(n = n, shape1 = a, shape2 = b)
  out = optim(c(5,5), neg_logLikelihood, method = "BFGS",
              hessian = TRUE)
  a_hat = out$par[1]                         # estimate of a
  b_hat = out$par[2]                         # estimate of b
  Var_Cov = solve(out$hessian)
  se_a_hat = sqrt(Var_Cov[1,1])   # standard error of a
  se_b_hat = sqrt(Var_Cov[2,2])   # standard error of b
  W_a[i] = (a_hat - a)/se_a_hat
  W_b[i] = (b_hat - b)/se_b_hat
}

hist(W_a, probability = TRUE, main = paste("n = ", n),
     breaks = 30, xlab = expression(W[a]))   # histogram of W_a
curve(dnorm(x), add = TRUE, col = "red", lwd = 2)
hist(W_b, probability = TRUE, main = paste("n = ", n),
     breaks = 30, xlab = expression(W[b]))   # histogram of W_b
curve(dnorm(x), add = TRUE, col = "red", lwd = 2)

## ---- Block 28 ----
n_vals = c(10, 30, 50, 100, 300, 500)
par(mfrow = c(2,3))
M = 1000                              # number of repetitions
for(n in n_vals){
  W_a = numeric(length = M)
  W_b = numeric(length = M)
  for(i in 1:M){
    x = rbeta(n = n, shape1 = a, shape2 = b)
    out = optim(c(5,5), neg_logLikelihood, method = "BFGS",
                hessian = TRUE, lower = c(0.01,0.01), 
                upper = c(15, 15))
    a_hat = out$par[1]                      # estimate of a
    b_hat = out$par[2]                      # estimate of b
    Var_Cov = solve(out$hessian)
    se_a_hat = sqrt(Var_Cov[1,1]) # std error of a
    se_b_hat = sqrt(Var_Cov[2,2]) # std error of b
    W_a[i] = (a_hat - a)/se_a_hat
    W_b[i] = (b_hat - b)/se_b_hat
  }
  hist(W_a, probability = TRUE, main = paste("n = ", n),
       breaks = 30, xlab = expression(W[a]), 
       cex.lab = 1.5, ylab = "")
  curve(dnorm(x), add = TRUE, col = "red", lwd = 2)
  hist(W_b, probability = TRUE, main = paste("n = ", n),
       breaks = 30, xlab = expression(W[b]), 
       cex.lab = 1.5, ylab = "")
  curve(dnorm(x), add = TRUE, col = "red", lwd = 2)

}

## ---- Block 29 ----
library(datasets)
faithful
help("faithful")
head(faithful)
dim(faithful)
names(faithful)

## ---- Block 30 ----
hist(faithful$eruptions, probability = TRUE,
     xlab = "Eruption time (in mins)", main = " ")

hist(faithful$waiting, probability = TRUE,
     xlab = "Waiting time to next eruption (in mins)", main = " ")

## ---- Block 31 ----
mean(faithful$waiting)      # average
var(faithful$waiting)       # variance
sd(faithful$waiting)        # standard deviation

## ---- Block 32 ----
p = 0.7
alpha = c(10, 50)
beta = c(5, 2)

f = function(x){
  p*dgamma(x, shape = alpha[1], scale = beta[1]) +
    (1-p)*dgamma(x, shape = alpha[2], scale = beta[2])
}
curve(f, 0, 120, col = "red", lwd = 2)

## ---- Block 33 ----
neg_log_L = function(theta){
  alpha_1 = theta[1]
  beta_1  = theta[2]
  alpha_2 = theta[3]
  beta_2  = theta[4]
  p       = theta[5]

  -sum(log(p*dgamma(x = faithful$waiting, shape = alpha_1,
                    scale = beta_1) +
           (1-p)*dgamma(x = faithful$waiting, shape = alpha_2,
                        scale = beta_2)))
}

theta_0 = c(15, 2, 25, 3, 0.4)
out = optim(par = theta_0, fn = neg_log_L,method = "L-BFGS-B",
            lower = c(0.1, 0.1, 0.1, 0.1, 0.001),
            upper = c(500, 10, 500, 10, 0.99), hessian = TRUE)
theta_star = out$par
theta_star

## ---- Block 34 ----
H = out$hessian
H[1,1] > 0
det(H[1:2, 1:2])
det(H[1:3, 1:3])
det(H[1:4, 1:4])
det(H[1:5, 1:5])

## ---- Block 35 ----
par(mfrow = c(1, 1))
hist(faithful$waiting, probability = TRUE,
     xlab = "Waiting time to next eruption (in mins)",
     main = " ")
p     = theta_star[5]
alpha = theta_star[c(1, 3)]
beta  = theta_star[c(2, 4)]
curve(f, add = TRUE, col = "red", lwd = 2)
abline(v = 80, col = "blue", lwd = 3, lty = 2)
integrate(f, 80, Inf)

## ---- Block 36 ----
n = 25
a = 4                           # parameters fixed for simulation
b = 3
par(mfrow = c(2,3))
x = rbeta(n = n, shape1 = a, shape2 = b)
hist(x, probability = TRUE, main = expression(Beta(4,3)))

## ---- Block 37 ----
Lik = function(param){              # likelihood function
    prod(dbeta(x, shape1 = param, shape2 = b))
}
a_vals = seq(0.01, 7, by = 0.01)  # discretize range of a
vals = numeric(length = length(a_vals))
for(i in 1:length(a_vals)){
    vals[i] = Lik(a_vals[i])   # likelihood values
}
plot(a_vals, vals, col = "red", lwd = 2, type = "l",
    xlab = expression(a), ylab = expression(L(a)))
abline(h = 0, col = "grey", lwd = 2)
points(a, 0, pch = 19, col = "blue", cex = 1.5)

## ---- Block 38 ----
LogLik = function(param){                    # log-likelihood function
  log(prod(dbeta(x, shape1 = param, shape2 = b)))
}
a_vals = seq(0.01, 7, by = 0.01)
vals = numeric(length = length(a_vals))
for(i in 1:length(a_vals)){
  vals[i] = LogLik(a_vals[i])
}
plot(a_vals, vals, col = "red", lwd = 2, type = "l",
     xlab = expression(a), ylab = expression(log(L(a))))
abline(h = 0, col = "grey", lwd = 2)
points(a, 0, pch = 19, col = "blue", cex = 1.5)

## ---- Block 39 ----
negLogLik = function(param){                 # negative log-likelihood
  -log(prod(dbeta(x, shape1 = param, shape2 = b)))
}
a_vals = seq(0.01, 7, by = 0.01)
vals = numeric(length = length(a_vals))
for(i in 1:length(a_vals)){
  vals[i] = negLogLik(a_vals[i])             # computing likelihood
}
plot(a_vals, vals, col = "red", lwd = 2, type = "l",
     xlab = expression(a), ylab = expression(-log(L(a))))
abline(h = 0, col = "grey", lwd = 2)
points(a, 0, pch = 19, col = "blue", cex = 1.5)

## ---- Block 40 ----
out = optim(par = 2, fn = negLogLik, method = "L-BFGS-B",
            hessian = TRUE, lower = 0.01, upper = 10)
a_hat = out$par                              # MLE of a

## ---- Block 41 ----
n_vals = c(3, 5, 10, 25, 50, 100)
M = 1000
par(mfrow = c(2,3))
for(n in n_vals){
  a_hat = numeric(length = M)
  for(i in 1:M){
    x = rbeta(n = n, shape1 = a, shape2 = b)
    out = optim(par = 2, fn = negLogLik, method = "L-BFGS-B",
                hessian = TRUE, lower = 0.01, upper = 10)
    a_hat[i] = out$par
  }
  hist(a_hat, probability = TRUE, main = paste("n = ", n),
       xlab = expression(widehat(a)), cex.lab = 1.5,
       cex.main = 1.5, breaks = 30)
  points(a, 0, pch = 19, cex = 2, col = "red")
}

## ---- Block 42 ----
n = 25
a = 4            # for simulation
b = 3
par(mfrow = c(2,3))
x = rbeta(n = n, shape1 = a, shape2 = b) # simulation from Beta(a,b)

new_Lik = function(param){   # combined likelihood
  n*(pbeta(max(x), shape1 = param, shape2 = b))^(n-1)*dbeta(max(x), shape1 = param, shape2 = b)
}
a_vals = seq(0.01, 10, by = 0.01) # discretization of a
vals = numeric(length = length(a_vals))
for(i in 1:length(a_vals)){
  vals[i] = new_Lik(a_vals[i])
}
plot(a_vals, vals, col = "red", lwd = 2, type = "l",
     xlab = expression(a), ylab = expression(L[1](a)))
abline(h = 0, col = "grey", lwd = 2)
points(a, 0, pch = 19, col = "blue", cex = 1.5)


new_LogLik = function(param){   # Log Likelihood
  log(n*(pbeta(max(x), shape1 = param, shape2 = b))^(n-1)*dbeta(max(x), shape1 = param, shape2 = b))
}
a_vals = seq(0.01, 10, by = 0.01)
vals = numeric(length = length(a_vals))
for(i in 1:length(a_vals)){
  vals[i] = new_LogLik(a_vals[i])
}
plot(a_vals, vals, col = "red", lwd = 2, type = "l",
     xlab = expression(a), ylab = expression(log(L[1](a))))
abline(h = 0, col = "grey", lwd = 2)
points(a, 0, pch = 19, col = "blue", cex = 1.5)
new_negLogLik = function(param){  # negative Log Likelihood
  -log(n*(pbeta(max(x), shape1 = param, shape2 = b))^(n- 1)*dbeta(max(x), shape1 = param, shape2 = b))
}
a_vals = seq(0.01, 10, by = 0.01)
vals = numeric(length = length(a_vals))
for(i in 1:length(a_vals)){
  vals[i] = new_negLogLik(a_vals[i])
}
plot(a_vals, vals, col = "red", lwd = 2, type = "l",
     xlab = expression(a), ylab = expression(-log(L[1](a))))
abline(h = 0, col = "grey", lwd = 2)
points(a, 0, pch = 19, col = "blue", cex = 1.5)

out = optim(par = 2, fn = new_negLogLik, method = "L-BFGS-B",
            hessian = TRUE, lower = 0.01, upper = 10)
a_hat = out$par
abline(v = a_hat, col = "magenta", lwd = 2, lty = 2)

## ---- Block 43 ----
par(mfrow = c(1,1))
n_vals = 1:10000
a_hat = numeric(length = length(n_vals))
for(n in n_vals){
  x = rbeta(n = n, shape1 = a, shape2 = b)
  out = optim(par = 2, fn = new_negLogLik, method = "L-BFGS-B",
              hessian = TRUE)
  a_hat[n] = out$par
}
plot(n_vals, a_hat, xlab = "sample size (n)",
     ylab = expression(widehat(a)), type = "l",
     col = "darkgrey")
abline(h = a, col = "red", lwd = 4, lty = 2)

## ---- Block 44 ----
n_vals = c(5, 10, 30, 50, 100, 200) # sample size
M = 1000     # number of replications

par(mfrow = c(2,3))
for(n in n_vals){
  a_hat = numeric(length = M)
  for(i in 1:M){
    x = rbeta(n = n, shape1 = a, shape2 = b)
    out = optim(par = 2, fn = new_negLogLik,
                method = "L-BFGS-B", hessian = TRUE)
    a_hat[i] = out$par
  }
  hist(a_hat, probability = TRUE,breaks = 30, main = paste("n = ",n),
       xlab = expression(widehat(a)), cex.main = 1.5,
       cex.lab = 1.4)
}

## ---- Block 45 ----
n = 20
x = rbeta(n = n, shape1 = a, shape2 = b)    # dataset 1
m = 20
y = rbeta(n = m, shape1 = a, shape2 = b)    # dataset 2

## ---- Block 46 ----
Lik_1 = function(param){                     # Likelihood Set I
  n*(pbeta(max(x), shape1 = param, shape2 = b))^(n-1) *
  dbeta(max(x), shape1 = param, shape2 = b)
}

Lik_2 = function(param){                     # Likelihood Set II
  m*(1 - pbeta(min(y), shape1 = param, shape2 = b))^(m-1) *
  dbeta(min(y), shape1 = param, shape2 = b)
}

## ---- Block 47 ----
Combined_Lik = function(param){  # Combined Likelihood
  L_1 = n*(pbeta(max(x), shape1 = param, shape2 = b))^(n-1)*dbeta(max(x), shape1 = param, shape2 = b)
  L_2 = m*(1 - pbeta(min(y), shape1 = param, shape2 = b))^(m-1)*dbeta(min(y), shape1 = param, shape2 = b)
  return(L_1*L_2)
}

## ---- Block 48 ----
par(mfrow = c(1,1))
a_vals = seq(0.01, 7, by = 0.01)
vals = numeric(length = length(a_vals))
for(i in 1:length(a_vals)){
    vals[i] = Combined_Lik(a_vals[i])
}
plot(a_vals, vals, col = "red", lwd = 2, type = "l",
xlab = expression(a), ylab = expression(italic(L(a))),
cex.lab = 1.5)
abline(h = 0, col = "grey", lwd = 2)
points(a, 0, pch = 19, col = "blue", cex = 1.5)

## ---- Block 49 ----
Combined_negLogLik = function(param){
  -log(n*(pbeta(max(x), shape1 = param, shape2 = b))^(n-1)*dbeta(max(x), shape1 = param, shape2 = b)) - log(m*(1 - pbeta(min(y),
   shape1 = param, shape2 = b))^(m-1)*dbeta(min(y),shape1 = param, shape2 = b))
}
out = optim(par = 2, fn = Combined_negLogLik, method = "L-BFGS-B", hessian = TRUE)
a_hat = out$par
print(a_hat)

## ---- Block 50 ----
M = 1000     # number of replications
a_hat = numeric(length = M)
for(i in 1:M){
  x = rbeta(n = n, shape1 = a, shape2 = b) # Set - I
  y = rbeta(n = m, shape1 = a, shape2 = b) # Set - II
  out = optim(par = 2, fn = Combined_negLogLik,
method = "L-BFGS-B", hessian = TRUE)
  a_hat[i] = out$par
}
hist(a_hat, probability = TRUE,
     main = bquote(paste("(n,m)=", "(",.(n),",",.(m),")")),
     xlab = expression(widehat(a)),cex.lab = 1.5,breaks = 30)
points(a, 0, pch = 19, col = "red", cex = 1.5)

## ---- Block 51 ----
par(mfrow = c(2,3))
n_vals = c(10, 20)                      # Size of Set - I
m_vals = c(5, 10, 20)                   # Size of Set - II
for(n in n_vals){
  for(m in m_vals){
    M = 1000                            # Number of replications
    a_hat = numeric(length = M)
    for(i in 1:M){
      x = rbeta(n = n, shape1 = a, shape2 = b)
      y = rbeta(n = m, shape1 = a, shape2 = b)
      out = optim(par = 2, fn = Combined_negLogLik, 
      method = "L-BFGS-B",hessian = TRUE) 
      a_hat[i] = out$par
    }
    hist(a_hat, probability = TRUE,
         main = bquote(paste("(n,m) = ", "(", .(n),",", .(m),")")),
         xlab = expression(widehat(a)), cex.lab = 1.5,
         breaks = 30, cex.main = 1.4)
    points(a, 0, pch = 19, col = "red", cex = 1.5)
  }
}

## ---- Block 52 ----
par(mfrow = c(1,2))
n = 100                    # sample size
mu_1 = 0                   # mean of first normal distribution
sigma_1 = 1                # sd of first normal distribution

mu_2 = 4                   # mean of second normal distribution
sigma_2 = 1                # sd of second normal distribution

p = 0.3                    # mixing proportion (for simulation)
x = numeric(length = n)
for (i in 1:n) {
  if(rbinom(n = 1, size = 1, prob = p) == 1)
    x[i] = rnorm(n = 1, mean = mu_1, sd = sigma_1)
  else
    x[i] = rnorm(n= 1, mean = mu_2, sd = sigma_2)
}
hist(x, probability = TRUE, breaks = 20, main = paste("p = ", p))

f_mix = function(x){       # mixture PDF
  p*dnorm(x, mean = mu_1,sd=sigma_1) + 
    (1-p)*dnorm(x,mean = mu_2, sd = sigma_2)
}
curve(f_mix, col = "red", lwd = 2, add = TRUE)

## ---- Block 53 ----
negloglik_p = function(p){
  -sum(log(p*dnorm(x, mean = mu_1, sd = sigma_1) + 
             (1-p)*dnorm(x, mean = mu_2, sd = sigma_2)))
}

p_vals = seq(0.01,0.99, by = 0.01)
loglik_vals = numeric(length = length(p_vals))
for(i in 1:length(p_vals)){
  loglik_vals[i] = -negloglik_p(p = p_vals[i])
}
plot(p_vals,loglik_vals,col="red",lwd = 2, 
     xlab = expression(p), ylab = expression(log~L[n](p)), 
     pch = 19, main = paste("n = ", n))

## ---- Block 54 ----
out = optim(par = 0.2, fn = negloglik_p, lower = 0.01,
            upper = 0.99, method = "L-BFGS-B", hessian = TRUE)
out$par       # parameter estimate

## ---- Block 55 ----
lambda = c(2,10)
par(mfrow = c(1,2))
plot(0:10, dpois(0:10, lambda = lambda[1]), type = "h", lwd =
2,
     lty = 2, col = "grey", main = expression(Pois(lambda[1])),
     ylab = "P(X=x)")
points(0:10, dpois(0:10, lambda = lambda[1]), pch = 19,
       cex = 1.2, col = "red", xlab = "x")

plot(0:20, dpois(0:20, lambda = lambda[2]), type = "h", lwd=2,
     lty=2, col="grey", main = expression(Pois(lambda[2])),
     ylab = "P(X=x)")
points(0:20, dpois(0:20, lambda=lambda[2]), pch=19, cex = 1.2,
       col = "red", xlab = "x")

## ---- Block 56 ----
p = 0.3      # mixing probability
mix_Poisson = function(x){
  p*dpois(x, lambda = lambda[1]) + (1-p)*dpois(x, lambda =
                                                 lambda[2])
}
x = seq(0,20, by = 1)
mix_Poisson(x)
plot(x, mix_Poisson(x), type = "h", pch = 19, col = "purple",
     lwd = 2, lty = 2, ylab = "P(X=x)",
     main = expression(p~Pois(lambda[1])+(1-p)~Pois(lambda[2])))
points(x, mix_Poisson(x), col = "red", cex = 1.2, pch = 19)
# simulation from the mixture of two Poisson
n = 200
x = numeric(n)
for (i in 1:n) {
  if(rbinom(n = 1, size = 1, prob = p) == 1)
    x[i] = rpois(n = 1, lambda = lambda[1])
  else
    x[i] = rpois(n = 1, lambda = lambda[2])
}
hist(x, probability = TRUE)

## ---- Block 57 ----
negloglik = function(beta){
  p = beta[1]
  lambda_1 = beta[2]
  lambda_2 = beta[3]
  return(-sum(log(p*dpois(x, lambda = lambda_1) + 
                    (1-p)*dpois(x, lambda = lambda_2))))
}

out = optim(par = c(0.3, 2,10), fn = negloglik, 
            hessian = TRUE, method = "L-BFGS-B", 
            lower = c(0.1, 0.1, 0.1), upper = c(0.9, 20, 20))
out

## ---- Block 58 ----
rep = 1000                                 # number of replications
p_hat = numeric(length = rep)
lambda_1_hat = numeric(length = rep)
lambda_2_hat = numeric(length = rep)
for (j in 1:rep) {
  n = 200                                  # sample size
  x = numeric(n)
  for (i in 1:n) {
    if(rbinom(n = 1, size = 1, prob = p) == 1)
      x[i] = rpois(n = 1, lambda = lambda[1])
    else
      x[i] = rpois(n = 1, lambda = lambda[2])
  }
  out = optim(par = c(0.3, 2,10), fn=negloglik, 
              hessian = TRUE, method="L-BFGS-B", 
              lower=c(0.1,0.1,0.1), upper = c(0.9, 20, 20))

  p_hat[j] = out$par[1]                    # mle of p
  lambda_1_hat[j] = out$par[2]             # mle of lambda_1
  lambda_2_hat[j] = out$par[3]             # mle of lambda_2
  
}
par(mfrow = c(1,3))
hist(p_hat, probability = TRUE, xlab = expression(widehat(p[n])),
     main = paste("n = ", n))
points(p, 0, pch = 19, col = "red", cex = 1.5)

hist(lambda_1_hat, probability = TRUE, main = paste("n = ", n),
     xlab = expression(widehat(lambda[1])))
points(lambda[1], 0, pch = 19, col = "red", cex = 1.5)

hist(lambda_2_hat, probability = TRUE, main = paste("n = ", n),
     xlab = expression(widehat(lambda[2])))
points(lambda[2], 0, pch = 19, col = "red", cex = 1.5)

## ---- Block 59 ----
pairs(data.frame(p_hat, lambda_1_hat,lambda_2_hat),col="red",
      labels = c(expression(widehat(p[n])),
                 expression(widehat(lambda[1])),
                 expression(widehat(lambda[2]))), cex = 1.2)
