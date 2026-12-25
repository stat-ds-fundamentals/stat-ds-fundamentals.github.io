# Chapter 4: Random Variable Generation and Applications
# Statistical Fundamentals for Data Science Applications
# All R code blocks, in the order of the book.

## ---- Block 1 ----
n = 10
x = 1:n                  # Number of hats
m = 1000                 # Number of experiments
set.seed(123)
out = matrix(data = NA, ncol = n, nrow = m)
for(i in 1:m){
  out[i, ] = sample(x, size = length(x), replace = FALSE)
}
s = numeric(m)           # Storing the number of success
for(i in 1:m){
  if(sum(x == out[i,]) > 0)   # if at least one hat assigned correctly
    s[i] = 1
}
prob = sum(s)/m
print(paste("Computed probability by simulation: ", prob))

## ---- Block 2 ----
n = seq(1, 70, by = 1)   # varying sample size 
m = 10000 
prob_sim = numeric(length = length(n)) 
prob_exact = 1-(1-1/n)^n 
 
for(j in 1:length(n)){ 
  x = 1:n[j] 
  out = matrix(data = NA, ncol = n[j], nrow = m)     
  for(i in 1:m){ 
    out[i, ] = sample(x, size = length(x), replace = FALSE) 
  }
  s = numeric(m)    # Storing the number of success 
  for(i in 1:m){ 
    if(sum(x==out[i,])>0) 
      s[i] = 1 
  } 
  prob_sim[j] = sum(s)/m 
} 
plot(n, prob_exact, col = "red", lwd = 3,  
     type = "l", ylim = c(0.5,0.8), ylab = "", lty = 2) 
lines(n, prob_sim, col = "blue", type = "l",  
      pch = 20, lwd=2, lty = 1) 
legend("topright", legend = c("Exact prob", "Simulation"),  
       lwd=c(3,2), col = c("red","blue"), bty = "n", lty = c(2,1))

## ---- Block 3 ----
f = function(x){                 # PDF (note the support of X)
  (3*x^2)*(0<x)*(x<=1) 
} 

F = function(x){                 # Define the CDF 
  (x^3)*(0<=x)*(x<1) + 1*(x>=1) 
} 

par(mfrow = c(2,2))              # four plots 
curve(f(x), col = "red", lwd = 2, -0.5, 1.5, main = "PDF", 
      cex.lab = 1.4) 
points(0, 0, pch = 19, col = "blue",cex = 1.2) 
points(1, 3, pch = 19, col = "blue",cex = 1.2) 
curve(F(x), col = "red", lwd = 2, -0.5, 1.5, main = "CDF", 
      cex.lab = 1.4) 
points(0, 0, pch = 19, col = "blue",cex = 1.2) 
points(1, 1, pch = 19, col = "blue",cex = 1.2) 

set.seed(1)
n = 10000                     # sample size  
u = runif(n = n)              # simulate from uniform (0,1) 
x = u^(1/3)                   # inverse transform 
hist(u, probability = TRUE, xlim = c(-0.1, 1.2), 
     breaks = 30, cex.lab = 1.4) 
curve(dunif(x), col = "red", lwd = 2, add= TRUE) 
hist(x, probability = TRUE, xlim = c(-0.1, 1.2),  
     ylim=c(0,3.1), breaks = 30, cex.lab = 1.4) 
curve(f(x), add = TRUE, col = "red", lwd = 2)

## ---- Block 4 ----
par(mfrow = c(1,1)) 
set.seed(1)
n = 5                     # number of values {0,...,n-1}
M = 100000                # number of replications 
x = numeric(length = M) 
for (i in 1:M) { 
  u = runif(n = 1, min = 0, max = 1) 
  x[i] = floor(n*u)       # simulation from target CDF 
} 
head(x)                   # first few simulated values
table(x)                  # frequency of events 
prob_vals = table(x)/M    # estimated proportion of events 
cat("The sample proportions are \n", table(x)/M) 
plot(0:(n-1), prob_vals, type = "h", col = "red", xlab = "x", 
     lwd = 2, ylim= c(0,0.5), ylab = "P(X=x)", cex.lab = 1.4) 
points(0:(n-1), prob_vals, col = "blue", pch =19,cex=1.4)
abline(h=0,lwd=2,col="grey",lty=2)

## ---- Block 5 ----
set.seed(1)
p = 0.3                               # probability of success
n = 20                                # number of throws
x = numeric(length = n)
for(i in 1:n){
  u = runif(n = 1, min = 0, max = 1)  # simulate from U(0,1)
  x[i] = (u <= p)                     # store 0 or 1
}
print(x)

## ---- Block 6 ----
n = 5                                      # number of throws
p = 0.3                                    # success probability
x = 0:n                                    # support of X
binom_prob = choose(n,x)*p^x*(1-p)^(n-x)   # exact probabilities
M = 10^4                                   # number of observations
set.seed(1)
obs = numeric(length = M)
for(i in 1:M){                             
  v = numeric(length = n)
  for(j in 1:n){
    u = runif(n = 1)                       # simulation from U(0,1)
    v[j] = as.numeric(u <= p)              # simulation: Bernoulli(p)
  }
  obs[i] = sum(v)                          # Summing n Bernoulli(p)
}
head(obs)
approx_prob = as.numeric(table(factor(obs, levels = x))/M) # proportion of {X=x}
plot(x, approx_prob, type = "h", col = "red", lty = 2, lwd = 3,
     cex.lab = 1.4, ylab = "P(X = x)",
     main = paste("n = ", n, ",", "p = ", p))
points(x, binom_prob, pch = 19, col = "blue", lwd = 2, cex = 2)
points(x, approx_prob, pch = 1, col = "red", lwd = 2, cex = 3)
legend("topright", c("exact probability", "sample proportion"),
       col = c("blue", "red"), pch = c(19, 1), bty = "n", 
       cex = 1.5)

## ---- Block 7 ----
n = 1000                        # sample size
p = 0.5                         # fix p
set.seed(1)
u = runif(n = n)                # simulation from U(0,1)
x = ceiling(log(1-u)/log(1-p))  # inverse transformation for x
head(x)

## ---- Block 8 ----
n = 5                           # shape parameter
beta = 3                        # scale parameter
m = 1000                        # number of samples
set.seed(1)

par(mfrow = c(1,1))
f = function(x){                # PDF
  dgamma(x, shape = n, rate = 1/beta)
}

x = numeric(length = m)
for( i in 1:m){
  u = runif(n = n)              # simulate from U(0,1)
  x[i] = sum(-beta*log(1-u))    # inverse transformation
}
hist(x, probability = TRUE, col = "lightgrey",
     breaks = 30, main = expression(Gamma(n,beta)), 
     cex.lab = 1.4)
curve(f(x), add = TRUE, col = "red", lwd = 2)
legend("topright", legend = c("n = 5", expression(beta==3)), 
       bty = "n", cex = c(2,2))

## ---- Block 9 ----
f = function(x){
  dexp(x)                             # Exponential(1) density
}
curve(f, -1, 5, col = "red", lwd = 2) # plot the target density

set.seed(1)
m = 1000                              # number of iterations
u = numeric(m)                        # storage for vertical samples
x = numeric(m)                        # storage for horizontal samples
x[1] = 4                              # initial value of x
u[1] = 0.3                            # initial value of u

for(i in 2:m){
  u[i] = runif(n = 1, min = 0, max = f(x[i-1]))  # vertical sampling
  x[i] = runif(n = 1, min = 0, max = -log(u[i])) # horizontal sampling from slice
}

x = x[(m/2):m]          # burn-in: discard first half of the chain
hist(x, probability = TRUE)           # histogram of retained samples
curve(f, add = TRUE, col = "red", lwd = 2)  # target PDF

## ---- Block 10 ----
f = function(x) sin(x)^2 *(x >= 0)*(x <= pi)  # target density

set.seed(1515)
m = 6                                         # number of iterations
par(mfrow = c(3, 2), mar = c(4, 4, 3, 1))

x = numeric(m + 1)
u = numeric(m)
x[1] = 0.5                                        # initial value

for(i in 1:m){
  u[i] = runif(1, 0, f(x[i]))                     # vertical sampling
  slice_x   = seq(0, pi, length = 10000)
  slice_set = slice_x[f(slice_x) >= u[i]]          # slice set
  x[i+1]   = sample(slice_set, 1)            # horizontal sampling
  curve(f(x), 0, pi, col = "red", lwd = 2, ylab = "f(x)",
        main = paste("Iteration", i))             # target density
  polygon(c(slice_set, rev(slice_set)),
          c(f(slice_set), rep(u[i], length(slice_set))),
          col = "yellow", border = NA)            # slice set
  curve(f(x), 0, pi, col = "red", lwd = 2, add = TRUE)
  abline(h = u[i], col = "purple", lty = 2, lwd = 2)       # level u_i
  points(x[i], f(x[i]), pch = 19, col = "blue", cex = 1.5)  # current x_i
  points(x[i+1], u[i], pch = 19, col = "darkgreen", cex = 1.5) # new x_(i+1)
}
round(u, 3); round(x, 3)

## ---- Block 11 ----
mu = 3                            # population mean
sigma = 1                         # population sd
f = function(x){                  # normal density function
  (1/(sqrt(2*pi*sigma^2)))*exp(-(x-mu)^2/(2*sigma^2))
}
a = 2; b = 8                      # f(x)>0 on [a,b]
n = 1000                          # sample to be simulated
set.seed(1)
x = rep(NA, n)                    # array for storing values
for (i in 1:n) {
  if(i == 1){                     # first step
    x[i] = runif(1, a, b)
  }
  y = runif(1, 0, f(x[i]))
  # simulation from pre-image
  x[i+1] = runif(1, mu - sqrt(-2*log(sqrt(2*pi)*y)),  
                 mu + sqrt(-2*log(sqrt(2*pi)*y)))
}
hist(x, probability = TRUE, col = "grey", 
     breaks = 40, main = " ")                 # draw histogram
curve(f(x), col = "red", add= TRUE, lwd=2)
legend("topright", legend = expression(N(3,1)), lwd=3, 
       col = "red", bty="n")

## ---- Block 12 ----

f_y1 = function(y1){
  2*y1*(0<y1)*(y1<1)
}
f_y2 = function(y2){
  4*y2^3*(0<y2)*(y2<1)
}
f_y3 = function(y3){
  6*y3^5*(0<y3)*(y3<1)
}

set.seed(1)
n = 10000
m = 2       # sample from Y1
u = runif(n = n)
y1 = u^(1/m)

m = 4       # sample from Y2
u = runif(n = n)
y2 = u^(1/m)

m = 6       # sample from Y3
u = runif(n = n)
y3 = u^(1/m)

par(mfrow = c(2,3))
hist(y1, probability = TRUE, xlab = expression(y[1]),
     main = expression(f[Y[1]](y[1])), breaks = 30, cex.main = 1.5)
curve(f_y1, add = TRUE, col = "red", lwd = 2)

hist(y2, probability = TRUE, xlab = expression(y[2]),
     main = expression(f[Y[2]](y[2])), breaks = 30, cex.main = 1.5)
curve(f_y2, add = TRUE, col = "red", lwd = 2)

hist(y3, probability = TRUE, xlab = expression(y[3]),
     main = expression(f[Y[3]](y[3])), breaks = 30, cex.main = 1.5)
curve(f_y3, add = TRUE, col = "red", lwd = 2)


x3 = y3
x2 = y2*y3
x1 = y1*y2*y3

f_x1 = function(x1){
  6*x1*(1-x1^2)^2*(0<x1)*(x1<1)
}

f_x2 = function(x2){
  12*x2^3*(1-x2^2)*(0<x2)*(x2<1)
}

f_x3 = function(x3){
  6*x3^5*(0<x3)*(x3<1)
}

hist(x1, probability = TRUE, main = expression(f[X[1]](x[1])),
     xlab = expression(x[1]), breaks = 30, cex.main = 1.5)
curve(f_x1, add = TRUE, col = "red", lwd = 2)

hist(x2, probability = TRUE, main = expression(f[X[2]](x[2])),
     xlab = expression(x[2]), breaks = 30, cex.main = 1.5)
curve(f_x2, add = TRUE, col = "red", lwd = 2)

hist(x3, probability = TRUE, main = expression(f[X[3]](x[3])),
     xlab = expression(x[3]), breaks = 30, cex.main = 1.5)
curve(f_x3, add = TRUE, col = "red", lwd = 2)

## ---- Block 13 ----
generate_log = function(n = 10, mu = 1, beta = 2){
  n = n                        # number of random values
  mu = mu                      # location parameter
  beta = beta                  # scale parameter
  
  if(beta <= 0){
    return("Invalid scale parameter")
  }
  u = runif(n, min = 0, max = 1)  # simulate from U(0,1)
  x = mu + beta * log(u/(1-u))    # probability integral transform
  return(x)
}
mu = 5                         # location parameter
beta = 3                       # scale parameter

set.seed(1)
par(mfrow = c(1,2))
x = generate_log(n = 10000, mu = 5, beta = 3)
hist(x, probability = TRUE, ylim = c(0,0.08), breaks = 30,
     main = "Probability Integral Transform", col = "lightblue")

logistic_pdf = function(x){
  (1/beta)*(exp(-(x-mu)/beta))/(1+exp(-(x-mu)/beta))^2
}
curve(logistic_pdf(x), -20, 30, lwd=3, col = "red", 
      add = TRUE, lty = 2)

y = rlogis(n = 10000, location = 5, scale = 3)  # using inbuilt fn
hist(y, probability = TRUE, main = "Generated using R",
     breaks = 30, col = "lightblue")
curve(logistic_pdf(x), -20, 30, lwd=3, lty = 2, 
      col = "red", add = TRUE)

## ---- Block 14 ----
par(mfrow = c(1,3))
f = function(x){
  exp(-x)*(x >= 0)                  # Exponential(1) density
}

curve(f(x), col = "red", lwd = 2, 0, 3, cex.lab = 1.5)
abline(v = 2, lwd = 2, lty = 2, col = "blue")
# exact probability P(X > 2), it is also numerically evaluated
exact_prob = 1 - integrate(f, 0, 2)$value
print(exact_prob)

set.seed(1)
M = 10000                           # number of replications
est_prob = numeric(length = M)      # storage for estimated prob
se_prob  = numeric(length = M)      # storage for estimated SE

for(m in 1:M){                      # loop on number of repetitions
  u = runif(n = m)                  # simulate from U(0,1)
  x = -log(1 - u)                   # simulate from Exponential(1)
  est_prob[m] = sum(x > 2)/m        # estimate of p
  se_prob[m]  = sqrt(est_prob[m]*
                       (1 - est_prob[m])/m)# estimated SE
}

plot(1:M, est_prob, type = "l", col = "darkgrey",
     ylab = "", cex.lab = 1.5)      # plot estimated probability
abline(h = exact_prob, col = "blue",
       lty = 2, lwd = 3)            # true probability
legend("topright",
       legend = c(expression(widehat(p[n])), "p"),
       col    = c("darkgrey", "blue"), lwd    = c(2, 2), 
       lty = c(1, 2), bty = "n", cex = c(2, 2))

plot(1:M, se_prob, type = "l", col = "red",
     ylab = "", cex.lab = 1.5)      # plot estimated SE
legend("topright",
       legend = expression(widehat(SE)~(widehat(p[n]))),
       col = "red", lwd = 2, bty = "n", cex = 2)

## ---- Block 15 ----
set.seed(1)
theta = 2                    # true parameter
n = 50                       # sample size
M = 10000                    # number of replications
z_min = numeric(M)
z_max = numeric(M)
for(i in 1:M){
  x = theta + rexp(n = n, rate = 1)   # first density, x > theta
  z_min[i] = n*(min(x) - theta)
  y = theta - rexp(n = n, rate = 1)   # second density, x < theta
  z_max[i] = n*(max(y) - theta)
}
par(mfrow = c(1, 2))
hist(z_min, probability = TRUE, breaks = 40, col = "grey90",
     main = expression(n(Y[1] - theta)), xlab = "z")
curve(exp(-x), 0, 10, add = TRUE, lwd = 2)  # Exp(1) density
hist(z_max, probability = TRUE, breaks = 40, col = "grey90",
     main = expression(n(Y[n] - theta)), xlab = "w")
curve(exp(x), -10, 0, add = TRUE, lwd = 2)   # density e^w, w < 0
mean(z_min); mean(z_max)

## ---- Block 16 ----
set.seed(123)
theta = 3
n_vals = seq(10, 200, by = 10)
y_1 = numeric(length = length(n_vals))

for(i in 1:length(n_vals)){
  n = n_vals[i]
  x = rexp(n = n, rate = 1) + theta
  y_1[i] = min(x)
}
par(mfrow = c(1,1))
plot(n_vals, y_1, xlab = "n", cex.lab = 1.5, type = "b",
     ylab = expression(Y[1]), col = "black", pch = 19)
abline(h = theta, lty = 2, lwd = 2)

# Y_1 is a random variable for every n. So, instead of looking
# at a single simulated realization for every n, we look at the
# sampling distribution of Y_1, which shrinks as n increases.

rep = 1000
y_1 = matrix(data = NA, nrow = rep, ncol = length(n_vals))
z = matrix(data = NA, nrow = rep, ncol = length(n_vals))
for(j in 1:length(n_vals)){
  n = n_vals[j]
  for(i in 1:rep){
    x = rexp(n = n, rate = 1) + theta
    y_1[i,j] = min(x)
    z[i,j] = n*(y_1[i,j] - theta)
  }
}
par(mfrow = c(1,2), mar = c(5, 5, 1, 1))
boxplot(y_1, col = "grey90", xlab = "n", ylab = expression(Y[1]), cex.lab = 1.5,
        names = n_vals, las = 2)
abline(h = theta, lty = 2, lwd = 2)
boxplot(z, col = "grey90", xlab = "n", ylab = expression(Z[n]), cex.lab = 1.5,
        names = n_vals, las = 2)

sel = c(1, 5, 10, 20)          # columns for n = 10, 50, 100, 200
par(mfrow = c(2,4), mar = c(4, 4, 2, 1))
for(j in sel){
  hist(y_1[,j], probability = TRUE, main = paste("n = ", n_vals[j]),
       xlim = c(3, 4), xlab = expression(y[1]), col = "grey90",
       breaks = seq(3, 4, by = 0.02))
  abline(v = theta, lty = 2, lwd = 2)
  legend("topright", legend = c(expression(paste("simulated ", Y[1])), expression(theta == 3)),
         fill = c("grey90", NA), border = c("black", NA),
         lty = c(NA, 2), lwd = c(NA, 2), bty = "n", cex = 1.1)
}
for(j in sel){
  hist(z[,j], probability = TRUE, main = paste("n = ", n_vals[j]),
       xlab = expression(z[n]), breaks = 30, col = "grey90")
  curve(exp(-x), from = 0, to = 10, add = TRUE, lwd = 2)  # Exp(1)
  legend("topright", legend = c(expression(paste("simulated ", Z[n])), "Exp(1) density"),
         fill = c("grey90", NA), border = c("black", NA),
         lty = c(NA, 1), lwd = c(NA, 2), bty = "n", cex = 1.1)
}
round(colMeans(z), 2)

## ---- Block 17 ----
set.seed(1)
x = rnorm(1); y = rnorm(1) 
x == y 
n = 1000 
TF = numeric(length = n) 
for(i in 1:n){ 
    x = rnorm(1) 
    y = rnorm(1) 
    TF[i] = (x == y)
} 
prob = mean(TF); print(prob) 
