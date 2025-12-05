library(tidyverse)
library(broom)
library(car)
library(readxl)

## Marketing example with transformed $X$
productRecall = read.delim("data/productrecall.txt")

## What's the data look like

ggplot(productRecall,aes(time,prop)) + 
  xlab("Time Since Viewing the Product (minutes)") + ylab("Proportion of Items Recalled") +
  geom_line() + theme_bw(15)

## Residuals vs. fitted shows nonlinearity
out = lm(prop~time,productRecall)
plot(out,which=1)

## Transforming $x$
productRecall = productRecall %>% 
  mutate(ltime = log(time))
out_logX = lm(prop~ltime,productRecall)

## $y \sim \ln(x)$ with best fit line
ggplot(productRecall,aes(log(time),prop)) + geom_point() + theme_bw(15) + 
  geom_smooth(method = "lm",se = FALSE)

## Recheck residuals vs. fitted
plot(out_logX,which=1)

## 2) Is there a relationship?
tidy(round(anova(out_logX),2))

## 3) What is $\mathbb{E}[y|x = 2 \text{ days}]$
predData = data.frame(ltime = log(2*24*60))
pred = predict(out_logX,predData,interval="predict")
round(pred,3)

## Build a 95% confidence interval for this prediction
n = 13
beta1 = tidy(out_logX)[2,2]
se1   = tidy(out_logX)[2,3]
tstar = qt(.975,n-2)

beta1*log(5) - tstar*se1
beta1*log(5) + tstar*se1

## Quadratic relationship: $y = x + x^2 + \varepsilon$
n = 100
x = runif(n,-5,5)
y2 = x + x^2 + rnorm(n)
ggDat = data.frame(x=x,y=y2)
ggplot(ggDat,aes(x,y)) + geom_point() + theme_bw(15)

## Scatterplot

quadspend = read.table("data/quadraticspend.txt",header=TRUE)
ggplot(quadspend,aes(years,spend)) + geom_point() + theme_bw(15)

## Linear regression results
out = lm(spend ~ years, quadspend)
glance(out) %>% mutate_all(.,round,3) %>% select(1:5)
tidy(out) %>% mutate_at(-1,round,3)

## Polynomial regression results
out2 = lm(spend ~ poly(years,2), quadspend)

glance(out2) %>% mutate_all(.,round,3) %>% select(1:5)
tidy(out2) %>% mutate_at(-1,round,3)

## Comparing the fit
ggplot(quadspend,aes(years,spend)) + geom_point() + theme_bw(15) + geom_smooth(method = "lm", se = FALSE, col = "dodgerblue") + 
  geom_smooth(method = "lm", formula = y ~ poly(x,2), se = FALSE , col = "red")

## Simple example: Income and Education Expenditures
data("Anscombe") #from the car package
out    = lm(education~income,Anscombe)

## Oftentimes the distribution of $y$ provides hints
ggplot(Anscombe,aes(x=education)) + geom_histogram(fill = "dodgerblue") + theme_bw(15)

## Heteroskedasticity in Residual vs. Fitted plot
plot(out,which=1)

## Let's try $\ln(y) ~ x$
outlny = lm(log(education)~income,Anscombe)
plot(outlny,which=1)

## Using the model
glance(outlny) %>% mutate_all(round,3)  %>% select(1:5)
tidy(outlny) %>% mutate_at(-1,round,4)

## Orange Juice Sales
juice = read_excel("data/juice.xlsx") %>% mutate(Sales=exp(LogSales), Price=exp(LogPrice))
out = lm(Sales~Price,juice)
ggplot(juice,aes(Price,Sales)) + geom_point() + theme_bw(15)

## Residuals vs. Fitted
plot(out,which = 1)

## Log-Log Transformation
ggplot(juice,aes(LogPrice,LogSales)) + geom_point() + theme_bw(15)

## Log-Log Residuals vs. Fitted
outloglog = lm(LogSales~LogPrice,juice)
plot(outloglog,which = 1)

## Using the model
tidy(outloglog) %>% mutate_at(-1,round,3)

## Let's try it in `R`
beta   = c(3,4) #population intercept and slope
sigma2 = 1.5    #population sigma squared
n = 1000
X = cbind(1,runif(n)) #simulated X
y = X%*%beta + rnorm(n,0,sqrt(sigma2))

## Closed form solution - you've already seen this
betahat    = solve(t(X)%*%X)%*%t(X)%*%y
round(betahat,2)

yhat  = X%*%betahat
ressq = sum((y - yhat)^2)
round(ressq/(n-ncol(X)),2)

## Setting up the likelihood function
#initial guesses of betahat and sigmasqhat
betahat    = c(0,0)
sigmasqhat = 1

#function to obtain negative log-likelihood
LogLik_reg = function(params,y,X){
  sigmasqhat = params[1]
  betahat    = params[-1]
  
  -sum(dnorm(x = y,
             mean = X%*%betahat,
             sd = sigmasqhat,
             log=TRUE))
}

## Maximize the Log-Likelihood

coefhat = c(1,0,0) #initialize parameters

out = optim(coefhat,LogLik_reg,y=y,X=X)
round(out$par,2)

## Back to Poisson regression
LogLik_pois = function(betahat,y,X){
  -sum(dpois(x = y, 
             lambda = exp(X%*%betahat),
             log=TRUE))}

## Example: Shark Attacks
sharks = read.table("data/sharkattacks.txt",
                    header = TRUE)

## Looks dangerous out there
ggplot(sharks,aes(Year,Attacks)) + geom_line() + theme_bw(15)

## Fitting in R
out = glm(Attacks ~ Year,data = sharks,
          family = poisson)

## Results
glance(out) %>% mutate_all(.,round,3) %>% select(1:5)
tidy(out) %>% mutate_at(-1,round,3)

## Actual vs. fitted
sharks$fitted = out$fitted.values
ggplot(sharks,aes(Year)) + 
  geom_line(data = sharks, aes(y = Attacks)) + 
  geom_line(data = sharks, aes(y = fitted),color="dodgerblue") + 
  theme_bw(15)

## Using the model
newdata = data.frame(Year = 2020)
predict(out,newdata,type="response")

## Verify manually if you want
X    = c(1,2020)
beta = out$coefficients
lambda = exp(X%*%beta)

lambda

## Verify in R
#intercept only model
out_int = glm(Attacks ~ 1,
data = sharks, family = poisson)

#test statistic
tstat = as.numeric(-2*(logLik(out_int)-logLik(out)))
#notice this is the same as:
#null deviance minus residual deviance

#Pr(X > t) in chi-squared distribution
1 - pchisq(tstat,1)

## Verify with R
out$aic
2*2 - 2*as.numeric(logLik(out))

library(stats4)
BIC(out)
log(nrow(sharks))*2 - 2*as.numeric(logLik(out))