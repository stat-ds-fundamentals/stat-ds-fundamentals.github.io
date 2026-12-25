# Chapter 3: Introduction to Probability Distributions
# Statistical Fundamentals for Data Science Applications
# All R code blocks, in the order of the book.

## ---- Block 1 ----
x = c(0,1,2)
p_x = c(0.25,0.5,0.25)

plot(x, p_x, type="h", col="red", lwd=2,
     ylab="P(X=x)", ylim=c(0,1))
points(x, p_x, col="blue", pch=19, cex=1.5)

## ---- Block 2 ----
# Binomial Distribution 
n = 6                    # number of throws 
p = 0.7                  # success probability 
x = 0:n                  # support of binomial distribution 
prob = choose(n,x)*p^x*(1-p)^(n-x)       # binomial probabilities 
print(prob) 
plot(x, prob, type = "h", col = "red", lwd = 2, 
     ylab = "P(X=x)", main = "Bin(n = 6,p=0.7)",  
     cex.lab = 1.5) 
points(x, prob, col = "blue", cex  = 2, pch = 19) 

# Using the inbuilt function dbinom(x, size, prob) 
plot(x, dbinom(x, size = n, prob = p), pch = 19, cex = 2, 
     col = "blue", ylab = "P(X=x)", cex.lab = 1.5, 
     main = "Bin(n=6, p = 0.7)") 

## ---- Block 3 ----
help("points")          # returns details about the function 
help("choose")          # returns details about the function 
help("dbinom")    # returns details about the function 
help("factorial") 
factorial(4) 
x = 1:10 
factorial(x)            # function can take an array as well. 

## ---- Block 4 ----
g = function(x){ 
    2*x*(0<x)*(x<1) 
} 
integrate(g, -Inf, Inf)

## ---- Block 5 ----
# Beta distribution 
m = 4                                 # first parameter 
n = 3                                 # second parameter 
f = function(x){     # beta PDF 
  (x^(m-1)*(1-x)^(n-1)/beta(m,n))*(x>0)*(x<1) 
} 
f(-1)       # function evaluation 
f(3)       # function evaluation 
f(0.5)      # function evaluation 
curve(f(x), -0.5, 1.5, lwd = 2, col = "red",  
      main = "Beta(m=4,n=3)")  # plot beta PDF

## ---- Block 6 ----
# Alternative way by writing explicit function evaluations 
x = seq(-0.5, 1.5, by = 0.01)
print(x) 
f_val = numeric(length = length(x)) 
for(i in 1:length(x)){ 
    f_val[i] = f(x[i]) 
} 
print(f_val) 
plot(x, f_val, col = "red", type = "l", lwd = 2) 
# Using inbuilt function dbeta(x, shape1, shape2) in R 
curve(dbeta(x, shape1 = m, shape2 = n), col = "red", lwd = 2,  
main = "Beta(m=4,n=3)")

## ---- Block 7 ----
par(mfrow = c(1,3))
# -------------------------------
# 1. Continuous CDF
# -------------------------------
curve(pnorm(x), -4, 4, col = "red", lwd = 2,
      xlab = expression(x), ylab = expression(F[X](x)),
      main = "(a)")

# -------------------------------
# 2. Discrete CDF 
# -------------------------------
x = 0:3
Fx = pbinom(x, size = 3, prob = 0.3)       # binomial CDF values

plot(NA, xlim = c(-1,4), ylim = c(0,1),
     xlab = "x", ylab = expression(F[X](x)), main = "(b)")

segments(-1, 0, 0, 0, col = "red", lwd = 2)    # F(x) = 0 for x < 0
for(i in 1:length(x)){
  segments(x[i], Fx[i], x[i]+1, Fx[i], col = "red", lwd = 2)
}
points(x, Fx, col = "blue", pch = 19, cex = 1.4)
# -------------------------------
# 3. Mixed CDF
# -------------------------------
p = 0.3
F = function(x){
  (p + (1-p)*(1-exp(-x)))*(x>=0)
}
curve(F(x), -1, 5, col = "red", lwd = 2, main = "(c)",
      ylab = expression(F[X](x)))
points(0, p, pch = 19, col = "blue", cex = 1.5)

## ---- Block 8 ----
# --------------------------------------------------
# Centre of Mass: Discrete and Continuous Examples
# --------------------------------------------------

# Discrete distribution
x = c(1, 3, 5, 7, 9)
m = c(2, 5, 3, 4, 1)

# Relative weights
p = m / sum(m)

# Centre of mass
m_bar_discrete = sum(x * p)

# Continuous distribution: Normal density
mu = 3
sigma = 1

# Centre of mass
m_bar_continuous = mu

# Set graphical parameters
par(mfrow = c(1, 2), mar = c(5, 5, 3.5, 1),  oma = c(0, 0, 1, 0),
    cex.axis = 1.1, cex.lab = 1.3, cex.main = 1.2)

# --------------------------------------------------
# Panel 1: Discrete Centre of Mass
# --------------------------------------------------

plot(x, p, type = "n", xlim = c(0, 10), ylim = c(0, 0.42),
     xlab = expression(x[i]), ylab = expression(p(x[i])),
     main = "Discrete: Centre of Mass", xaxt = "n", bty = "l")

axis(1, at = x,
     labels = expression(x[1], x[2], x[3], x[4], x[5]))

# Vertical stems
segments(x, 0, x, p, col = "firebrick", lwd = 2)

# Mass points
points(x, p, pch = 19, col = "firebrick", cex = 1.2)

# Labels for individual masses
mass_labels = as.expression(
  lapply(1:5, function(i) bquote(m[.(i)] == .(m[i])))
)
text(x, p + 0.035, labels = mass_labels, 
     col = "firebrick", cex = 0.95)

# Centre of mass
abline(v = m_bar_discrete, col = "blue", lty = 2, lwd = 2)

points(m_bar_discrete, 0, pch = 17, col = "blue", cex = 1.5)

text(m_bar_discrete, 0.045,
     labels = bquote(bar(m) == .(round(m_bar_discrete, 2))),
     col = "blue", pos = 4, cex = 0.9)

legend("topright",
       legend = c(expression(p(x[i]) == m[i]/sum(m[i])),
                  expression(bar(m) == sum(x[i]*p(x[i])))),
       col = c("firebrick", "blue"), lty = c(1, 2),
       pch = c(19, NA), bty = "n", cex = 0.85, lwd = c(2,2))

# --------------------------------------------------
# Panel 2: Continuous Centre of Mass
# --------------------------------------------------

f = function(x) {
  dnorm(x, mean = mu, sd = sigma)
}

curve(f(x),
      from = -0.5, to = 6.5, ylim = c(0, 0.45),
      xlab = expression(x), ylab = expression(f(x)),
      main = "Continuous: Centre of Mass", col = "firebrick",
      lwd = 2.5, bty = "l")

# Centre of mass
abline(v = m_bar_continuous, col = "blue", lty = 2, lwd = 2)

points(m_bar_continuous, 0, pch = 17, col = "blue", cex = 1.5)

text(m_bar_continuous, 0.035,
     labels = bquote(bar(m) == .(m_bar_continuous)),
     col = "blue", pos = 4, cex = 0.9)

legend("topright",
       legend = c(expression(f(x)),
                  expression(bar(m) == integral(x*f(x)*dx))),
       col = c("firebrick", "blue"), lty = c(1, 2),
       bty = "n", cex = 0.85, lwd = c(2,2))

## ---- Block 9 ----
f = function(x){ 
  4*x^3*(0<x)*(x<1)                  # PDF 
} 
# Computation of E(X) 
M = function(x){ 
  x*f(x)                             
}                                   #function inside a function 
integrate(M, -Inf, Inf) 
# Computation of E(X^2) 
M2 = function(x){ 
  x^2*f(x) 
} 
integrate(M2, -Inf, Inf)

## ---- Block 10 ----
f = function(x){            # Defines first PDF: f(x) = 3x^2 on [0,1]
  3*x^2*(x>=0)*(x<=1) 
} 
g = function(x){            # Defines second PDF: g(x) = 3(1-x)^2 on [0,1]
  3*(1-x)^2*(x>=0)*(x<=1) 
} 

integrate(f, 0, 1)          # Checks total area under f(x)=1
integrate(g, 0, 1)          # Checks total area under g(x)=1

curve(f(x), -0.5, 1.5, col = "red", lwd = 3,  
      lty = 1, ylab = "Density")   # Plots f(x)

curve(g(x), add = TRUE, col = "blue", lwd = 3, lty = 2)  # Adds g(x) to same plot

legend("topright", legend = c("f(x)", "g(x)"), 
       col = c("red", "blue"), lwd = c(3,3), cex = 1.5,  
       lty = c(1,2), bty = "n")   # Adds legend to distinguish curves

## ---- Block 11 ----
mu_f = function(x){         # Function for x*f(x) 
  x*f(x) 
} 
mu_g = function(x){         # Function for x*g(x) 
  x*g(x) 
} 

integrate(mu_f, 0, 1)       # Expectation of f 
integrate(mu_g, 0, 1)       # Expectation of g 

mu1_f = integrate(mu_f, 0, 1)$value   # Store E(X) for f 
mu1_g = integrate(mu_g, 0, 1)$value   # Store E(X) for g 

points(mu1_f, 0, pch = 18, col = "red", cex = 2)   # Mark mean of f 
points(mu1_g, 0, pch = 19, col = "blue", cex = 2)  # Mark mean of g 

## ---- Block 12 ----
mu2_f = function(x){   
    (x-mu1_f)^2*f(x) 
} 
mu2_g = function(x){   
    (x-mu1_g)^2*g(x) 
} 
integrate(mu2_f, 0, 1)  
integrate(mu2_g, 0, 1)  
var_f = integrate(mu2_f, 0, 1)$value # variance of PDF f 
var_g = integrate(mu2_g, 0, 1)$value # variance of PDF g
cat("Variances of f and g are:\n", c(var_f, var_g))

## ---- Block 13 ----
    
mu3_f = function(x){ # 3rd order central moment of f 
  (x - mu1_f)^3*f(x)  
} 
mu3_g = function(x){ # 3rd order central moment of g 
  (x - mu1_g)^3*g(x) 
} 
integrate(mu3_f, 0, 1) 
integrate(mu3_g, 0, 1) 
# Computing skewness 
skewness_f = integrate(mu3_f, 0, 1)$value/var_f^(3/2) 
skewness_g = integrate(mu3_g, 0, 1)$value/var_g^(3/2) 
cat("The skewness of f is: ", skewness_f, "\n") 
cat("The skewness of g is: ", skewness_g, "\n")

## ---- Block 14 ----
# par(mfrow = c(1, 2)) creates a plotting layout with one row and two columns
par(mfrow = c(1,2)) 
f = function(x){      
2*x*(0<x)*(x<1) # PDF of X 
} 
F = function(x){ 
x^2*(0<=x)*(x<1) + (x>=1)   # CDF of X 
} 
curve(f(x), col = "red", lwd = 2, -1, 2, main = "PDF") 
curve(F(x), col = "red", lwd = 2, -1, 2, main = "CDF") 

## ---- Block 15 ----
par(mfrow = c(1,2)) 
x = c(0,1,2) 
p_x = c(0.25, 0.5, 0.25) 
plot(x, p_x, type = "h", col = "red", lwd = 2,  
     ylab = "P(X=x)", ylim = c(0,1)) 
points(x, p_x, col = "blue", pch = 19, cex = 1.5) 

F = function(x){     # Defining the CDF 
  if(x<0) 
    return(0) 
  if(0 <= x & x<1) 
    return(p_x[1]) 
  if(1 <= x & x < 2) 
    return(p_x[1] + p_x[2]) 
  if(2 <= x ) 
    return(p_x[1] + p_x[2] + p_x[3]) 
} 
x = seq(-1, 3, by = 0.01) 
F_vals = numeric(length = length(x)) 
for(i in 1:length(x)){ 
  F_vals[i] = F(x[i]) 
} 
plot(x, F_vals, col = "red", ylab = expression(F[X](x)),  
     pch = 19, cex = 0.4) 
points(c(0,1,2),cumsum(p_x),col = "red", pch = 19,cex = 1.5)

## ---- Block 16 ----
alpha = 2     # try different values 
beta = 3      # try different values 
f = function(x){    
  x^(alpha-1)*exp(-x/beta)/(gamma(alpha)*beta^alpha)*(x>0) 
}
curve(f(x), -0.5, 20, col = "red", lwd = 2) 
abline(v = 5, col = "blue", lwd = 2, lty =2) 
abline(v = 10, col = "blue", lwd = 2, lty =2) 
text(8, 0.04, "P(5<X<10)") 
out = integrate(f, lower = 5, upper = 10) # computing probability 
out$value 
help("abline") 
integrate(f, 0, Inf)

## ---- Block 17 ----
par(mfrow = c(2,3)) 

n_vals = c(10, 20, 30)   # ascending order of n
p_vals = c(0.3, 0.1)     # descending order of p

for(n in n_vals){        # loop for n
  for(p in p_vals){      # loop for p

    x = 0:n 
    binom_prob = choose(n, x)*p^x*(1-p)^(n-x) 
    lambda = n*p 
    poisson_prob = exp(-lambda)*lambda^x/factorial(x) 
     
    plot(x, binom_prob, type = "p", col = "magenta",  
         pch = 19, ylab = "P(X=x)", cex.lab = 1.6,  
         cex = 1.6, main = paste("n = ",n, ",", "p = ",p)) 
    points(x, poisson_prob, type = "p", col = "blue",  
           pch = 8, cex = 1.2, lwd = 2) 
    legend("topright", c("binomial", "Poisson"),  
           col = c("magenta", "blue"), 
           pch = c(19, 8), bty = "n", cex = c(1.5, 1.5)) 
  } 
} 

## ---- Block 18 ----
library(scatterplot3d)
n = 3                       # number of tosses
x_vals = 0:n                # X values (heads)
y_vals = 0:n                # Y values (tails)
# PMF matrix
pmf_mat = matrix(0, nrow = (n+1), ncol = (n+1))
pmf_mat[1,] = c(0, 0, 0, 1/8)
pmf_mat[2,] = c(0, 0, 3/8, 0)
pmf_mat[3,] = c(0, 3/8, 0, 0)
pmf_mat[4,] = c(1/8, 0, 0, 0)
# Convert to data frame

pmf_data = expand.grid(x = x_vals, y = y_vals)
pmf_data$pmf = as.vector(pmf_mat)
pmf_data
# 3D scatter plot
scatterplot3d(pmf_data$x, pmf_data$y, pmf_data$pmf,
              grid = TRUE, box = FALSE, cex.lab = 1.2,
              color = "red", pch = 19, xlab = "No. of Heads",
              ylab = "No. of Tails", zlab = "P(X=x,Y=y)",
              type = "h", angle = 40, lty.hplot = 2, lwd = 2,
              cex.symbols = 1.4, zlim = c(0, 0.4))

## ---- Block 19 ----
par(mfrow = c(1, 2))

# Joint PDF
f = function(x, y){
  exp(-x - y) * (x > 0) * (y > 0)
}

# Joint CDF
F = function(x, y){
  (1 - exp(-x)) * (1 - exp(-y)) * (x > 0) * (y > 0)
}

# Grid values
x_vals = seq(-0.5, 4, by = 0.1)
y_vals = seq(-0.5, 4, by = 0.1)

# Initialize matrices
f_vals = matrix(NA, nrow = length(x_vals), ncol = length(y_vals))
F_vals = matrix(NA, nrow = length(x_vals), ncol = length(y_vals))

# Compute values
for(i in 1:length(x_vals)){
  for(j in 1:length(y_vals)){
    f_vals[i, j] = f(x_vals[i], y_vals[j])
    F_vals[i, j] = F(x_vals[i], y_vals[j])
  }
}

# 3D plot for PDF
persp(x_vals, y_vals, f_vals, col = "yellow", theta = 50,
      zlab = "f(x,y)", xlab = "x", ylab = "y")

# 3D plot for CDF
persp(x_vals, y_vals, F_vals, col = "yellow", theta = 50,
      zlab = "F(x,y)", xlab = "x", ylab = "y")

## ---- Block 20 ----
library(mvtnorm) 
set.seed(12)
rho_vals = c(0.8,0,-0.8)        # different correlations
mu = c(1,1)                     # mean vector

par(mfrow = c(1,3)) 
for(rho in rho_vals){ 
  Sigma = matrix(c(1,rho,rho,1), nrow = 2) # covariance matrix 
  data = rmvnorm(n = 100, mean = mu, sigma = Sigma) 
  x = data[,1]; y = data[,2] 
  plot(x,y,col="darkgrey",pch = 19,main = bquote(rho == .(rho)),
       cex.lab = 1.3, cex.main = 1.5) 
  points(mean(x), mean(y), col = "blue", pch = 19, cex = 1.5) 
  abline(v = mean(x), col = "purple", lty = 2, lwd = 2) 
  abline(h = mean(y), col = "purple", lty = 2, lwd = 2) 
} 

## ---- Block 21 ----
n = 500                                     # sample size 
set.seed(1)
x = rnorm(n = n, mean = 0, sd = 1)          # simulation of x 
y = 3*runif(n = n, min = 0, max = 1)+ 3*x^2 # simulation of y 
mu_x = mean(x)                              # sample mean of x 
mu_y = mean(y)                              # sample mean of y 
COV = sum((x - mu_x)*(y - mu_y))/n          # sample covariance 
print(COV) 
rho = COV/sqrt(var(x)*var(y))               # sample correlation 
print(rho) 
plot(x,y, pch = 19, col = "red", cex = 0.8, 
     cex.lab = 1.5, main = bquote(rho == .(rho)),
     cex.main = 1.5) 
abline(h = mu_y, col = "blue", lty = 2, lwd = 3) 
abline(v = mu_x, col = "blue", lty = 2, lwd = 3) 
points(mu_x, mu_y, col = "darkgrey", pch = 19, cex = 1.5) 

## ---- Block 22 ----
f = function(x,y){ 
  exp(-y)*(0<x)*(x<y)*(y<Inf)              # joint PDF 
} 
x_vals = seq(-0.5, 5, by = 0.1) 
y_vals = seq(-0.5, 5, by = 0.1) 
f_vals = matrix(data = NA, nrow = length(x_vals), 
                ncol = length(y_vals)) 
for(i in 1:length(x_vals)){ 
  for(j in 1:length(y_vals)){ 
    f_vals[i,j] = f(x_vals[i], y_vals[j]) 
  } 
} 
print(f_vals) 
dim(f_vals) 
persp(x_vals, y_vals, f_vals, theta = 70, col = "yellow") 

 

## ---- Block 23 ----
f_X = function(x){ 
    exp(-x)*(0<=x)                       # marginal PDF of X 
} 
f_Y = function(y){ 
    y*exp(-y)*(0<=y)                     # marginal PDF of Y 
} 
curve(f_X, -0.5, 5, col = "red", lwd = 2,  
    xlab = "x", ylab = expression(f[X](x)), cex.lab = 1.2) 
curve(f_Y, -0.5, 8, col = "red", lwd = 2, 
    xlab = "y", ylab = expression(f[Y](y)), cex.lab = 1.2)

## ---- Block 24 ----
par(mfrow = c(1,2)) 

f_Yx = function(y){ 
  exp(-(y-x))*(x<=y)*(0<x)           # conditional PDF f(y|x) 
} 
x = 0.5                              # condition on x 
curve(f_Yx(x), 0, 10, col = "red", lwd = 3,  
      ylab = expression(f(y~"|"~x)), 
      xlab = "y", lty = 1) 
x = 2                                  # condition on x 
curve(f_Yx(x), add = TRUE, col = "magenta", lwd = 3, lty = 2) 
x = 4.5                                # condition on x 
curve(f_Yx(x), add = TRUE, col = "blue", lwd = 3, lty = 3) 
legend("topright", legend = c("x = 0.5", "x = 2.0","x = 4.5"), 
       col = c("red", "magenta", "blue"), lwd = c(3,3,3), 
       bty = "n", lty = c(1,2,3)) 
f_Xy = function(x){ 
  (1/y)*(0<=x)*(x<=y) 
} 
y = 1                                     # condition on y 
curve(f_Xy(x), 0, 8, col = "red", lwd = 3,  
      ylab=expression(f(x~"|"~y)), xlab="x",lty = 1) 

y = 3                                     # condition on y 
curve(f_Xy(x), add = TRUE, col = "magenta", lwd = 3, lty = 2) 

y = 6                                     # condition on y 
curve(f_Xy(x), add = TRUE, col = "blue", lwd = 3, lty = 3) 
legend("topright", legend = c("y = 1", "y = 3", "y = 6"), 
       col = c("red", "magenta", "blue"),  
       lwd = c(3,3,3), bty = "n", lty = c(1,2,3)) 

## ---- Block 25 ----
par(mfrow = c(1,3))
plot(NA, xlim = c(0, 1), ylim = c(0, 1), xlab = "x", ylab = "y",
     main = "Support of the Joint Density")

polygon(c(0, 1, 0), c(0, 1, 1), col = "lightblue", border = "blue")

text(0.3, 0.7, "(0 < x < y < 1)")

f_xy = function(x,y){
  10*x*y^2*(0<x)*(x<y)*(y<1)
}
Fxy = function(x, y) {
  ifelse(x <= 0 | y <= 0, 0,
         ifelse(x >= 1 & y >= 1, 1,
                ifelse(x >= 1, y^5,
                       ifelse(y >= 1,
                              (5*x^2 - 2*x^5)/3,
                              ifelse(x < y,
                                     (5*x^2*y^3 - 2*x^5)/3,
                                     y^5)))))
}

# Create a grid
x = seq(-0.2, 1.2, length.out = 100)
y = seq(-0.2, 1.2, length.out = 100)
z = outer(x, y, f_xy)

persp(x, y, z, theta = 35, phi = 30, col = "lightblue",
      xlab = "x", ylab = "y", zlab = "f(x,y)", main = "Joint PDF",
      ticktype = "detailed", shade = 0.5, border = "grey",)

z = outer(x, y, Fxy)

persp(x, y, z, theta = 35, phi = 30, col = "lightblue",
      xlab = "x", ylab = "y", zlab = "F(x,y)", main = "Joint CDF",
      ticktype = "detailed", shade = 0.5, border = "grey",)

## ---- Block 26 ----
par(mfrow = c(1,2))
f_x = function(x){
  (10/3)*x*(1-x^3)*(0<x)*(x<1)
}
curve(f_x, -0.1, 1.1, col = "red", lwd = 2,
      ylab = expression(f[X](x)))
f_y = function(y){
  5*y^4*(0<y)*(y<1)
}
curve(f_y, -0.1, 1.1, col = "red", lwd = 2,
      ylab = expression(f[Y](y)), xlab = expression(y))

## ---- Block 27 ----
x = 0.5
f_y_given_x = function(y){
  3*y^2/(1-x^3)*(0<x)*(x<y)*(y<1)
}
curve(f_y_given_x, col = "red", lwd = 2,
      main = paste("x = ", x),
      ylab = paste("f(y|x)"))

## ---- Block 28 ----
x_vals = c(0.1, 0.3, 0.5, 0.6, 0.8, 0.9)
par(mfrow = c(2,3))
for(x in x_vals){
  curve(f_y_given_x, col = "red", lwd = 2,
        main = paste("x = ", x),
        ylab = paste("f(y|x)"))
  
  points((3/4)*(1-x^4)/(1-x^3), 0, pch = 19,
         col = "blue", cex = 1.3)
  
}

## ---- Block 29 ----
par(mfrow = c(1,2))
CM_y_given_x = function(x){
  (3/4)*(1-x^4)/(1-x^3)*(0<x)*(x<1)
}
curve(CM_y_given_x, -0.1, 1.1, col = "blue",
      lwd = 2, xlab = "x",
      ylab = "E(Y|X = x)")

Var_y_given_x = function(x){
  ((3/5)*(1-x^5)/(1-x^3) - (9/16)*((1-x^4)/(1-x^3))^2)*(0<x)*(x<1)
}
curve(Var_y_given_x, -0.1, 1.1, col = "blue",
      lwd = 2, xlab = "x",
      ylab = "Var(Y|X = x)")

## ---- Block 30 ----
par(mfrow = c(1,1))
y = 0.5
f_x_given_y = function(x){
  2*x/y^2*(0<x)*(x<y)*(y<1)
}
curve(f_x_given_y, col = "red", lwd = 2,
      main = paste("y = ", y), cex.lab = 1.4,
      ylab = paste("f(x|y)"))

par(mfrow =c (2,3))
y_vals = c(0.1, 0.25, 0.4, 0.5, 0.75, 0.8)
for(y in y_vals){
  curve(f_x_given_y, col = "red", lwd = 2,
        main = paste("y = ", y), cex.lab = 1.4,
        ylab = paste("f(x|y)"))
  
}
 

## ---- Block 31 ----
par(mfrow = c(2,3)) 
n_vals = c(5, 10, 30, 50, 100, 500) 
for(n in n_vals){ 
  curve(dnorm(x), col = "red" ,lwd = 2, -4,4,main = paste("n = ",n), ylab="f(x)", cex.lab=1.5) 
  x = rnorm(n = n) 
  points(x, rep(0, length(x)), ylim = c(-0.5, 1),  
         col = "blue", pch = 19, cex = 1.5) 
}

## ---- Block 32 ----
par(mfrow = c(1,3)) 
n = 500 
x = rnorm(n = n)
dx = seq(-4, 4, by = 0.5) 
count = numeric(length = length(dx)-1) 
for(i in 1:length(count)){ 
  count[i] = sum((x>dx[i])*(x<dx[i+1])) 
} 
print(count) 
mid_dx = numeric(length = length(count)) 
for(i in 1:length(mid_dx)){ 
  mid_dx[i] = (dx[i]+dx[i+1])/2 
} 
print(mid_dx) 
plot(mid_dx, count, pch = 19, col = "blue", cex = 1.5, 
     xlab = "x", cex.lab = 1.5, ylab = "Frequency", 
     main = "(a)", cex.lab = 1.3, cex.main = 1.5) 
curve(dnorm(x), col = "red", lwd = 2, -4, 4, add = TRUE) 

plot(mid_dx, count/500, pch = 19, col = "blue", cex = 1.5, 
     xlab = "x", cex.lab = 1.5, ylab = "Proportions", 
     main = "(b)", cex.lab = 1.3, cex.main = 1.5) 
curve(dnorm(x), col = "red", lwd = 2, -4, 4, add = TRUE) 

plot(mid_dx, (count/(sum(count)*diff(dx)[1])), pch = 19, col = "blue", 
     cex.lab = 1.5, ylab = "Proportion/h", cex = 1.5, 
     xlab = "x", main = "(c)", cex.lab = 1.3, cex.main = 1.5) 
curve(dnorm(x), col = "red", lwd = 2, -4, 4, add = TRUE)

## ---- Block 33 ----
f = function(x){     
    (4*x^3)*(0<x)*(x<1)    # function definition 
} 
curve(f(x), -1, 2, col = "red", lwd = 2, cex.lab = 1.5) 
integrate(f, lower = 0, upper = 1)  # numerical integration 
par(mfrow = c(1,2)) 
f = function(x){ 
    (3*x^2 + 2)*(x>0)*(x<1) 
} 
curve(f(x), -1 , 2, col = "red" , lwd = 2) 
integrate(f, 0, 1)  # numerical integration 
  

## ---- Block 34 ----
g = function(x){
  (3*x^2 + 2)/3*(x>0)*(x<1)   # new function f(x)/3
}
curve(g(x), -1, 2, col = "red", lwd = 2)
integrate(g, 0, 1)

## ---- Block 35 ----
f = function(x){
  (1/sqrt(2*pi))*exp(-x^2/2)
}
curve(f(x), -4, 4, col = "red", lwd = 2)

## ---- Block 36 ----
curve(dnorm(x), col = "red", lwd = 2, -4, 4)

## ---- Block 37 ----
x = rnorm(n = 1000)
hist(x, probability = TRUE)
curve(dnorm(x), col = "red", lwd = 2, -4, 4, add = TRUE)

## ---- Block 38 ----
x = rpois(n = 100, lambda = 4)
print(x)
mean(x)
var(x)
