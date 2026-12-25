# Chapter 11: Simple Linear Regression Through Simulation
# Statistical Fundamentals for Data Science Applications
# All R code blocks, in the order of the book.

## ---- Block 1 ----
n = 20 # sample size
x = seq(0, 5, length.out = n)
b0 = 1 # population intercept
b1 = 0.5 # population slope parameter
sigma = 0.5 # population variance of error
y = b0 + b1*x + rnorm(n = n, mean = 0, sd = sigma)
par(mfrow = c(1,3))
plot(x,y, pch = 19, col = "red", cex.lab = 1.2)
SSE = function(beta){ # Error sum of squares
  b0 = beta[1]
  b1 = beta[2]
  
  return(mean((y - b0 - b1*x)^2))
}
b0_vals = seq(-3, 8, by = 1)
b1_vals = seq(-2, 3, by = 1)
SSE_vals = matrix(data = NA, nrow = length(b0_vals), 
                  ncol = length(b1_vals))
for(i in 1:length(b0_vals)){
  for(j in 1:length(b1_vals)){
    SSE_vals[i,j] = SSE(c(b0_vals[i], b1_vals[j]))
  }
}
persp(b0_vals, b1_vals, SSE_vals, theta = 30,
      xlab = "b0", ylab = "b1", zlab = "SSE", col = "grey")
image(b0_vals, b1_vals, SSE_vals, xlab = expression(b[0]),
      ylab = expression(b[1]))
contour(b0_vals, b1_vals, SSE_vals, add = TRUE)

## ---- Block 2 ----
out = optim(par = c(1,1), fn = SSE)
est_b0 = out$par[1]
est_b1 = out$par[2]

## ---- Block 3 ----

b0 = 1 # population intercept
b1 = 0.5 # population slope parameter
sigma = 0.5 # variance of error
M = 10000 # number of replications
est_b0 = numeric(length = M)
est_b1 = numeric(length = M)
est_sigma2 = numeric(length = M)
n = 40 # sample size
x = seq(0, 5, length.out = n) # fix predictor x
for(i in 1:M){
  y = b0 + b1*x + rnorm(n = n, mean = 0, sd = sigma)
  est_b1[i] = sum((y - mean(y))*(x - mean(x)))/sum((x -
                                                      mean(x))^2)
  est_b0[i] = mean(y) - est_b1[i]*mean(x)
  est_sigma2[i] = (1/(n-2))*sum((y - est_b0[i] - est_b1[i]*x)^2)
}
s_xx = sum((x-mean(x))^2)
par(mfrow = c(2,2))
hist(est_b0, probability = TRUE, main = " ", breaks =30,
     xlab = expression(widehat(b[0])), cex.lab = 1.2)
curve(dnorm(x, mean = b0, sd = sqrt(sigma^2*(1/n + (mean(x)^2)/sum((x-mean(x))^2)))),
      add = TRUE, col = "red", lwd = 2)
points(b0, 0, pch = 19, col = "blue", cex = 1.4)
legend("topleft", "(a)", bty= "n", cex = 1.5)
hist(est_b1, probability = TRUE, main = " ", breaks = 30,
     xlab = expression(widehat(b[1])), cex.lab = 1.2)
curve(dnorm(x, mean = b1, sd = as.numeric(sqrt(sigma^2/s_xx))), add = TRUE,
      col = "red", lwd = 2)
points(b1, 0, pch = 19, col = "blue", cex = 1.4)
legend("topleft", "(b)", bty= "n", cex = 1.5)
hist(est_sigma2, probability = TRUE, main = " ", breaks = 30,
     xlab = expression(widehat(sigma^2)), cex.lab = 1.2)
points(sigma^2, 0, pch = 19, col = "blue", cex = 1.4)
legend("topleft", "(c)", bty= "n", cex = 1.5)
hist(((n-2)/sigma^2)*est_sigma2, probability = TRUE,
     main = expression(over(n-2,sigma^2)*widehat(sigma^2)), 
     cex.lab = 1.2, xlab = "", breaks = 30)
points(sigma^2, 0, pch = 19, col = "blue", cex = 1.4)
curve(dchisq(x, df = n-2), add = TRUE, col = "red",lwd = 2)
legend("topright", legend = expression(chi[n-2]^2),lwd = 2, col = "red", bty = "n")
legend("topleft", "(d)", bty= "n", cex = 1.5)

## ---- Block 4 ----
par(mfrow = c(1,3))
b0 = 1 # population intercept
b1 = 0.5 # population slope
sigma = 0.1 # standard deviation of error
n = 20 # sample size
x = seq(0, 1, length.out = n) # fixed predictor x
y = b0 + b1*x + rnorm(n = n, mean = 0, sd = sigma)
plot(x,y, pch = 19, col = "red", cex.lab = 1.3)
X = matrix(data = c(rep(1,n), x), nrow = n, ncol = 2)
b_hat = solve(t(X)%*%X)%*%t(X)%*%y # estimate of beta
sigma2_hat = (1/(n-2))*(t(y-X%*%b_hat))%*%(y-X%*%b_hat)
curve(b_hat[1]+b_hat[2]*x, add= TRUE, col = "blue", lwd = 2)
y_hat = X%*%b_hat # predicted response
error_hat = y - y_hat # computation of error
hist(error_hat, probability = T,
     xlab = expression(widehat(epsilon)), 
     main = "", cex.lab = 1.5, cex.lab = 1.3)
plot(y_hat, error_hat, col = "red",
     xlab = expression(widehat(y)), cex.lab = 1.3,
     ylab = expression(widehat(epsilon)), pch = 19)
abline(h = 0, lwd = 2, col = "blue", lty = 2)

## ---- Block 5 ----
n = 20 # sample size
x = seq(0, 5, length.out = n)
b0 = 1 # population intercept
b1 = 0.5 # population slope parameter
sigma = 0.5 # population variance of error
y = b0 + b1*x + rnorm(n = n, mean = 0, sd = sigma)
par(mfrow = c(1,3))
plot(x,y, pch = 19, col = "red", cex.lab = 1.2)
fit = lm(y ~ x) # linear regression
abline(fit, col = "blue", lwd = 2) # add fitted line 

## ---- Block 6 ----
par(mfrow = c(2,2))
plot(fit)

## ---- Block 7 ----
M = 10^4                     # number of replications
b0 = 1                       # population regression intercept
b1 = 1.5                     # population regression slope
sigma = 0.5                  # population error variance
x = seq(0,1,by = 0.2)        # fixed covariate
n = length(x)                # sample size
b0_hat = numeric(M)
b1_hat = numeric(M)
sigma2_hat = numeric(M)
for(i in 1:M){
  y = b0 + b1*x + rnorm(n = n, mean = 0, sd = sigma)
  b1_hat[i] = sum((y - mean(y))*(x - mean(x)))/sum((x -mean(x))^2)
  b0_hat[i] = mean(y) - b1_hat[i]*mean(x)
  sigma2_hat[i] = (1/(n-2))*sum((y - b0_hat[i] - b1_hat[i]*x)^2)
}
par(mfrow = c(1,3))
hist(b0_hat, probability = TRUE, main = " ", breaks = 30,
     xlab = expression(widehat(b[0])), cex.lab = 1.5)
points(b0, 0, pch = 19, col = "blue", cex = 1.4)
points(mean(b0_hat), 0, pch = 1, col = "red", cex = 2.5, lwd = 2)
legend("topright", legend = c(expression(italic(b)[0]),
                              expression(bar(bar(italic(b)))[0])),
       col = c("blue", "red"), pch = c(19,1),
       cex = c(1.4, 1.4), bty = "n")
hist(b1_hat, probability = TRUE, main = " ", breaks = 30,
     xlab = expression(widehat(b[1])), cex.lab = 1.5)
points(b1, 0, pch = 19, col = "blue", cex = 1.4)
points(mean(b1_hat), 0, pch = 1, col = "red", cex = 2.5, lwd = 2)
legend("topright", legend = c(expression(italic(b)[1]), 
                              expression(bar(bar(italic(b)))[1])),
       col = c("blue", "red"), pch = c(19,1), 
       cex = c(1.4, 1.4), bty = "n")
hist(sigma2_hat, probability = TRUE, main = " ", breaks = 30,
     xlab = expression(widehat(sigma^2)), cex.lab = 1.5)
points(sigma^2, 0, pch = 19, col = "blue", cex = 1.4)
points(mean(sigma2_hat), 0, pch = 1, col = "red", 
       cex = 2.5, lwd = 2)
legend("topright", legend = c(expression(italic(sigma^2)), 
                              expression(bar(bar(italic(sigma^2))))),
       col = c("blue", "red"), pch = c(19,1),
       cex = c(1.5, 1.5), bty = "n")

## ---- Block 8 ----
par(mfrow = c(1,3))
b0 = 1                           # true intercept
b1 = 0.5                         # true slope parameter
sigma = 0.1                      # population error sd
n = 200                          # sample size
x = seq(0, 1, length.out = n) # predictor values
y = b0 + b1*x + rnorm(n = n, mean = 0, sd = sigma)*sqrt(x)
plot(x,y, pch = 19, col = "red", cex.lab = 1.5)
X = matrix(data = c(rep(1,n), x), nrow = n, ncol = 2)
b_hat = solve(t(X)%*%X)%*%t(X)%*%y
sigma2_hat = (1/(n-2))*(t(y-X%*%b_hat))%*%(y-X%*%b_hat)
curve(b_hat[1]+b_hat[2]*x, add= TRUE, col = "blue", lwd = 2)
y_hat = X%*%b_hat
error_hat = y - y_hat
hist(error_hat, probability = T, breaks = 30,xlab = expression(widehat(epsilon)), 
     main = "", cex.lab = 1.5)
plot(y_hat, error_hat, col = "red", cex.lab = 1.5,xlab = expression(widehat(y)), pch = 19,
     ylab = expression(widehat(epsilon)))
abline(h = 0, lwd = 2, col = "blue", lty = 2)

## ---- Block 9 ----
b0 = 1                          # true intercept
b1 = 0.5                        # true slope parameter
sigma = 0.1                     # error standard deviation
par(mfrow = c(1,2))
x = rep(NA, 101)
x[1:100] = seq(0, 1, length.out = 100)
x[101] = 2                      # adding leverage point
y= b0 + b1 *x + rnorm(length(x), 0, sigma)
plot(x,y, col = "red", lwd=2)
fit = lm(y ~ x)                 # model fitting
abline(fit, lwd=2, col = "blue")
abline(lm(y[-101]~x[-101]), lwd=2, col = "magenta")
lever_stat = numeric(length = length(x))
for(i in 1:length(x)){          # leverage statistics
  lever_stat[i] = 1/length(x) + (x[i]-mean(x))^2/(sum((x[-i]- mean(x))^2 ))
}
studentized_resid = residuals(fit)/sd(residuals(fit))
plot(studentized_resid, lever_stat, col = "red", lwd=2, 
     xlab = "Studentized residuals", 
     ylab = "Leverage Statistics")
index = which.max(lever_stat)
points(studentized_resid[index], lever_stat[index], 
       col = "blue", lwd=2, cex= 2)
text(studentized_resid[index]+0.5, lever_stat[index], index)

## ---- Block 10 ----
head(datasets::faithful)

## ---- Block 11 ----
  eruptions waiting
1     3.600      79
2     1.800      54
3     3.333      74
4     2.283      62
5     4.533      85
6     2.883      55

## ---- Block 12 ----
# help("faithful")
plot(faithful, pch = 19, col = "grey",
     xlab = "Eruption time (min)",
     ylab = "Waiting time to next eruption (min)")

## ---- Block 13 ----
dim(faithful)

## ---- Block 14 ----
[1] 272   2

## ---- Block 15 ----
par(mfrow = c(1,2))
hist(faithful$eruptions, breaks = 30, main = " ",
     probability = TRUE, xlab = "Eruption time (min)" )
hist(faithful$waiting, breaks = 30, probability = TRUE,
     xlab = "Waiting time to next eruption (min)", main = " ")

## ---- Block 16 ----
plot(faithful, pch = 19, col = "grey",
     xlab = "Eruption time (min)",
     ylab = "Waiting time to next eruption (min)")
fit_1 = lm(waiting ~ eruptions, data = faithful)
cat("The coefficients of the estimates are: \n")

## ---- Block 17 ----
coefficients(fit_1)                    # coefficients of regression

## ---- Block 18 ----
(Intercept)   eruptions
   33.47440    10.72964

## ---- Block 19 ----
abline(fit_1, lwd = 2, col = "red")
waiting_pred = predict.lm(fit_1)       # prediction of the waiting time
cat("First few predicted values for given eruption times:\n")

## ---- Block 20 ----
head(waiting_pred)

## ---- Block 21 ----
        1         2         3         4         5         6
72.10111  52.78775  69.23629  57.97017  82.11186  64.40795

## ---- Block 22 ----
points(faithful$eruptions, predict.lm(fit_1),
       pch = 19, lwd = 2, col = "blue", cex = 0.5)

## ---- Block 23 ----
summary(fit_1)

## ---- Block 24 ----
Call:
lm(formula = waiting ~ eruptions, data = faithful)

Residuals:
     Min       1Q   Median       3Q      Max
-12.0796  -4.4831   0.2122   3.9246  15.9719

Coefficients:
            Estimate Std. Error t value Pr(>|t|)
(Intercept)  33.4744     1.1549   28.98   <2e-16 ***
eruptions    10.7296     0.3148   34.09   <2e-16 ***
---
Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

Residual standard error: 5.914 on 270 degrees of freedom
Multiple R-squared:  0.8115,    Adjusted R-squared:  0.8108
F-statistic:  1162 on 1 and 270 DF,  p-value: < 2.2e-16

## ---- Block 25 ----
par(mfrow = c(2,2))
plot(fit_1, lwd = 2, col = "darkgrey")

## ---- Block 26 ----
hist(residuals(fit_1), probability = TRUE,
     xlab = expression(widehat(epsilon)),
     breaks = 20, main = " ")

## ---- Block 27 ----
cat("Using Shapiro Wilk's test whether the errors \n are normally distributed:")

## ---- Block 28 ----
shapiro.test(residuals(fit_1))

## ---- Block 29 ----
plot(faithful$eruptions, faithful$waiting,
     pch = 19, ylab = "Waiting time to next eruption (in mins)",
     xlab = "Eruption time in mins", col = "darkgrey")
new = data.frame(eruptions = seq(1,6, by = 0.1))    # new points
head(new)
# only prediction at new input eruptions
waiting_hat = predict.lm(fit_1, newdata = new)
print(waiting_hat)
# prediction of waiting time with confidence limits
waiting_hat_conf = predict.lm(fit_1, newdata = new,
                              interval = "confidence")
head(waiting_hat_conf)
# prediction of waiting time with prediction limits
waiting_hat_pred = predict.lm(fit_1, newdata = new,
                              interval = "prediction")
head(waiting_hat_pred)
# predicted values
lines(new$eruptions, waiting_hat, col = "magenta", lwd = 2)
# Confidence band of waiting time (lower)
lines(new$eruptions, waiting_hat_conf[,2], col = "red",
      lty = 2, lwd = 2)
# Confidence band of waiting time (upper)
lines(new$eruptions, waiting_hat_conf[,3], col = "red",
      lty = 2, lwd = 2)
# Prediction band of waiting time (lower)
lines(new$eruptions, waiting_hat_pred[,2], col = "blue",
      lty = 2, lwd = 2)
# Prediction band of waiting time (upper)
lines(new$eruptions, waiting_hat_pred[,3], col = "blue",
      lty = 2, lwd = 2)
# add legend to the plot
legend("topleft", legend = c("confidence interval",
                             "prediction interval"),
       lwd = c(2,2), lty = c(2,2), col = c("red", "blue"), bty = "n")

## ---- Block 30 ----
p = 3                                           # degree of polynomial
fit = lm(waiting ~ poly(eruptions, degree = p, raw = TRUE),
         data = faithful)
summary(fit)
coef(fit)                                       # coefficients
waiting_hat = predict(fit)                      # predicted
head(waiting_hat)
plot(faithful, pch = 19, col = "grey",
     xlab = "Eruption time (min)",
     ylab = "Waiting time to next eruption (min)",
     main = "polynomial fit with degree,  p = 3")
new = data.frame(eruptions = seq(1,6, by = 0.1))
waiting_hat = predict.lm(fit, new)
lines(new$eruptions, waiting_hat, col = "magenta",
      lwd = 2)

## ---- Block 31 ----
install.packages("broom")
install.packages("knitr")
library(broom)
tidy_fit = tidy(fit)

# Display as a formal table in Quarto
library(knitr)
kable(tidy_fit,
      caption = "Cubic Polynomial Regression: Old Faithful Eruptions",
      digits = 3)

## ---- Block 32 ----
plot(faithful, pch = 19, col = "grey",
     xlab = "Eruption time (min)",
     ylab = "Waiting time to next eruption (min)")

new = data.frame(eruptions = seq(1,6, by = 0.1))    # new x values
waiting_hat = predict.lm(fit, new)                   # prediction
lines(new$eruptions, waiting_hat, col = "magenta",
      lwd = 2)
waiting_conf_interval = predict.lm(object = fit,
                          newdata = new, se.fit = TRUE,
                          interval = "confidence")    # confidence interval
head(waiting_conf_interval, n = 3)                   # estimated standard error
lines(new$eruptions, waiting_conf_interval$fit[,2],
      col = "red", lwd = 2, lty = 2)
lines(new$eruptions, waiting_conf_interval$fit[,3],
      col = "red", lwd = 2, lty = 2)

waiting_pred_interval = predict.lm(object = fit,
                          newdata = new, se.fit = TRUE,
                          interval = "prediction")
head(waiting_pred_interval, n = 3)
lines(new$eruptions, waiting_pred_interval$fit[,2],
      col = "blue", lwd = 2, lty = 2)
lines(new$eruptions, waiting_pred_interval$fit[,3],
      col = "blue", lwd = 2, lty = 2)
legend("topleft", legend = c("Confidence Interval",
                             "Prediction Interval"),
       lwd = c(2,2), lty = c(2,2), bty = "n",
       col = c("red", "blue"))

## ---- Block 33 ----
TSS = sum((faithful$waiting - mean(faithful$waiting))^2)
ESS = sum((faithful$waiting - predict.lm(fit))^2)
R2 = 1 - ESS/TSS
print(R2)

## ---- Block 34 ----
[1] 0.8271686

## ---- Block 35 ----
par(mfrow = c(2,3))
deg = c(1, 5, 8, 10, 15, 20)

for(p in deg){
  plot(faithful, pch = 19, col = "grey",
       xlab = "Eruption time (min)",
       ylab = "Waiting time to next \n eruption (min)",
       main = paste("p = ", p))
  fit = lm(waiting ~ poly(eruptions, deg = p), data = faithful)
  new = data.frame(eruptions = seq(1, 6, by = 0.01))
  waiting_hat = predict.lm(fit, new)
  lines(new$eruptions, waiting_hat, col = "red", lwd = 2)
}

## ---- Block 36 ----
deg = 1:20                                      # degree of polynomial
waiting_hat = matrix(data = NA, nrow = nrow(faithful),
                     ncol = length(deg))
rsquared_vals = numeric(length = length(deg))

for(p in deg){
  fit = lm(waiting ~ poly(eruptions, deg = p),
           data = faithful)
  # summary(fit)
  waiting_hat[ ,p] = predict(fit)

  TSS = sum((faithful$waiting - mean(faithful$waiting))^2)
  ESS = sum((faithful$waiting - waiting_hat[ ,p])^2)
  rsquared_vals[p] = 1 - ESS/TSS
}

plot(deg, rsquared_vals, pch = 19, col = "red",
     type = "b", lwd =2, xlab = "Degree of polynomial (p)",
     ylab = expression(R^2))

## ---- Block 37 ----
deg = 1:20                                      # degree of polynomial
waiting_hat = matrix(data = NA, nrow = nrow(faithful),
                     ncol = length(deg))
adj_rsquared_vals = numeric(length = length(deg))

for(p in deg){
  fit = lm(waiting ~ poly(eruptions, deg = p),
           data = faithful)
  # summary(fit)
  waiting_hat[ ,p] = predict(fit)

  TSS = sum((faithful$waiting - mean(faithful$waiting))^2)
  ESS = sum((faithful$waiting - waiting_hat[ ,p])^2)
  adj_rsquared_vals[p] = 1 - (ESS/(nrow(faithful)-p-1))/(TSS/(nrow(faithful)-1))
}

plot(deg, adj_rsquared_vals, pch = 19, col = "red",
     type = "b", lwd =2, xlab = "Degree of polynomial (p)",
     ylab = expression(Adjusted ~R^2))
points(4, adj_rsquared_vals[4], pch = 19, col = "blue",
       cex = 1.5)

## ---- Block 38 ----
p = 4
fit = lm(waiting ~ poly(eruptions, degree = p),
         data = faithful)
par(mfrow = c(1,1))
plot(faithful, pch = 19, col = "grey",
     xlab = "Eruption time (min)",
     ylab = "Waiting time to next eruption (min)",
     main = paste("degree = ", p))
new = data.frame(eruptions = seq(1,6, by = 0.1))
waiting_hat = predict.lm(fit, new)
lines(new$eruptions, waiting_hat, col = "magenta",
      lwd = 2)

waiting_hat = predict.lm(object = fit,
                         newdata = new, se.fit = TRUE)
lines(new$eruptions, waiting_hat$fit - 1.96*waiting_hat$se.fit,
      col = "red", lwd = 2, lty = 2)
lines(new$eruptions, waiting_hat$fit + 1.96*waiting_hat$se.fit,
      col = "red", lwd = 2, lty = 2)

# Computation of prediction interval
sigma2_hat = sum((faithful$waiting - predict(fit))^2/(nrow(faithful) - p - 1))
lines(new$eruptions, waiting_hat$fit - 1.96*sqrt(waiting_hat$se.fit^2 + sigma2_hat),
      col = "blue", lwd = 2, lty = 2)
lines(new$eruptions, waiting_hat$fit + 1.96*sqrt(waiting_hat$se.fit^2 + sigma2_hat),
      col = "blue", lwd = 2, lty = 2)

## ---- Block 39 ----
library(caret)

## ---- Block 40 ----
Loading required package: ggplot2
Loading required package: lattice

## ---- Block 41 ----
train = createDataPartition(y = faithful$waiting,
                            times = 1, p = 0.7)    # creating training indices
train$Resample1[1:10]                              # see the training indices

## ---- Block 42 ----
training_data = faithful[train$Resample1, ]
test_data = faithful[-train$Resample1, ]

# fitting of the simple linear regression
fit_1 = train(waiting ~ eruptions,
  data = training_data, method = "lm")
summary(fit_1)                                     # read the summary

## ---- Block 43 ----
waiting_pred_test = predict(fit_1, newdata = test_data) 
rmse_vals = RMSE(waiting_pred_test, test_data$waiting)  # test rmse
print(rmse_vals)

## ---- Block 44 ----
rep = 100
rmse_vals = numeric(length = rep)
for(i in 1:rep){
  train = createDataPartition(y = faithful$waiting,
                              times = 1, p = 0.7)    # training indices
  train_data = faithful[train$Resample1, ]
  test_data = faithful[-train$Resample1, ]
  
  # fitting of the simple linear regression
  fit_1 = train(waiting ~ eruptions,
                data = train_data, method = "lm")
  waiting_pred_test = predict(fit_1, newdata = test_data) 
  rmse_vals[i] = RMSE(waiting_pred_test, test_data$waiting)
}
hist(rmse_vals, probability = TRUE,
     breaks = 30, main = "waiting ~ eruptions", 
     xlab = "RMSE (500 train-test split, p = 0.7)")
cat("The average test MSE based on ", rep, 
    "repitions\n", mean(rmse_vals))

## ---- Block 45 ----
deg = 1:10                       # degree of polynomial
rep = 200                        # number of replications

rmse_mat = matrix(data =NA, nrow = rep, ncol = length(deg))
average_rmse_vals = numeric(length = length(deg))

for(j in deg){
  rmse_vals = numeric(length = rep)
  for(i in 1:rep){
    # set.seed(i*10)          # For reproducibility
    train = createDataPartition(y = faithful$waiting,
                                times = 1, p = 0.8) # creating training indices
    train_data = faithful[train$Resample1, ]
    test_data = faithful[-train$Resample1, ]

    # fitting of the simple linear regression
    fit = lm(waiting ~ poly(eruptions, degree = j, raw = TRUE),
             data = train_data)

    waiting_pred_test = predict(fit, newdata = test_data)      # predictions
    rmse_vals[i] = RMSE(waiting_pred_test, test_data$waiting)  # test root mean
  }
  rmse_mat[,j] = rmse_vals
  average_rmse_vals[j] = mean(rmse_vals)
}
par(mfrow = c(1,2))
boxplot(rmse_mat, lwd = 2, col = "darkgrey",
        xlab = "Degree of polynomial",
        ylba = "Distribution of test rmse")
plot(deg, average_rmse_vals, pch = 19, col = "blue",
     cex = 1.5, xlab = "Degree of polynomial",
     ylab = "average rmse", main = "",
     ylim = c(min(average_rmse_vals)-0.1, max(average_rmse_vals)+0.1 ))
points(which.min(average_rmse_vals),
       average_rmse_vals[which.min(average_rmse_vals)],
       pch = 19, col = "magenta", cex = 1.5)

## ---- Block 46 ----
library(AmesHousing)
data(AmesHousing::ames_raw)
y = ames_raw$SalePrice
x = log(ames_raw$`Lot Area`+1)

fit = lm(y ~ x)
summary(fit)

## ---- Block 47 ----
par(mfrow = c(1,2))
fit = lm(y ~ x)
plot(x, y, pch = 19, 
     col = "darkgrey",
     xlab = "log(Lot Area (Sq. ft.))",
     ylab = "Sales Price ($USD)")
abline(fit, lwd = 3, col = "red")
coefficients(fit)   # estimated coefficients
predict(fit) # predicted values
residuals(fit)  # residuals
hist(residuals(fit), probability = TRUE, breaks = 30,
     xlab = "residuals", main = "")
