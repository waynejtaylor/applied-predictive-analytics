library(tidyverse)
library(broom)
library(car)

## Simulate one sample from a uniform distribution

#single simulated sample
n  = 50
X1 = runif(n,1,10)

#sample statistics
xbar = mean(X1)
s    = sd(X1)

## Sampling variation in $\bar{x}$

CLT_dat = data.frame(x=rnorm(2000,xbar,s/sqrt(n)),
                     Category = rep("CLT",2000))
ggplot(CLT_dat,aes(x=x)) +
  geom_histogram(fill="dodgerblue") +
  xlab(expression(bar(x))) + ylab("") + 
  theme_bw(15)

## Confirm CLT by simulating many more samples

#confirm CLT
R    = 2000  #simulated samples
X    = matrix(runif(n*R,1,10),n,R)

#distribution of sample mean across simulations
xbar_R = colMeans(X)

## Looks close

SIM_dat = data.frame(x=xbar_R,
                     Category = rep("xbar_R",R))
ggDat = rbind(CLT_dat,SIM_dat)

ggplot(ggDat,aes(x=x,fill=Category)) +
  geom_histogram(alpha = .6,position = "identity") +
  xlab(expression(bar(x))) + ylab("") + 
  theme_bw(15) + 
  geom_vline(xintercept = (1+10)/2) + 
  geom_vline(xintercept = xbar,color="red",lty="dashed")

## Example: housing prices from Zillow
      
load("data/housing.Rdata")
nh = nrow(housing)
pricebar = mean(housing$Price)

ggplot(housing,aes(x=as.factor(Bedrooms), y=Price)) +
      geom_boxplot(outlier.size=.5, size=.3) +
      scale_x_discrete("Bedrooms") + theme_bw(15)

    
## Marginal distribution of price
    
ggplot(housing,aes(x=Price)) + 
  geom_histogram(binwidth = diff(range(housing$Price))/30) + theme_bw(15) +
  geom_vline(xintercept = pricebar) 

## Conditional distribution
    
ggplot(housing,aes(x=as.factor(Bedrooms), y=Price)) +
  geom_boxplot(outlier.size=.5, size=.3) +
  scale_x_discrete("Bedrooms") + theme_bw(15)

## Guassian Linear Regression
    
beta0 = 2
beta1 = 2.5
simreg = data.frame(x = 0:3,y=beta0+beta1*0:3)
ggplot(simreg,aes(x=x,y=y)) + geom_line() + 
  ylim(0,max(simreg$y)) + xlim(0,3) + theme_bw() + 
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_blank(),
        axis.line = element_line())+
  #  geom_segment(x=1,y=0,xend=1,yend=beta0+beta1*1,linetype ="dashed")+
  #  geom_segment(x=2,y=0,xend=2,yend=beta0+beta1*1,linetype ="dashed")+
  geom_segment(x=2,y=beta0+beta1*1,xend=2,yend=beta0+beta1*2,linetype ="dashed",color="red")+
  geom_segment(x=1,y=beta0+beta1*1,xend=2,yend=beta0+beta1*1,linetype ="dashed") +
  geom_segment(x=0,y=0,xend=0,yend=beta0,linetype ="dashed",color="red") + 
  geom_text(aes(x=.15,y = beta0/2),label ="beta[0]",parse = TRUE) + 
  geom_text(aes(x=2.15,y = beta0 + beta1*1+ +beta1/2),label ="beta[1]",parse = TRUE)


## Our regression

reg = glm(Price~Bedrooms,data=housing)
#preferred to summary(reg) for presentations 
tidy(reg) %>%
  select(-statistic) %>%
  mutate(estimate = round(estimate),
         std.error = round(std.error),
         p.value = round(p.value,4))

## Regression SE example
beta = c(2,6) #true int/slope
ssq  = 4      #true var
n   = 100     #sample size

#Make many samples and estimate slope
S = 1000
beta1hat = rep(NA,S)
for(s in 1:S){
  X = cbind(1,runif(n))
  y = X%*%beta + rnorm(n,0,sqrt(ssq))
  beta1hat[s] = (solve(t(X)%*%X)%*%t(X)%*%(y))[2]
}

## Compare SE($\beta_1$) with simulated SD($\beta_1$)
    
tidy(lm(y~X-1))[2,]
sd(beta1hat)

## Histogram of simulated $\beta_1$
hist(beta1hat)

## Our regression
tidy(reg) %>%
  select(-statistic) %>%
  mutate(estimate = round(estimate),
         std.error = round(std.error),
         p.value = round(p.value,4))

## Interactions in R: use *
regInt = glm(Price~Bedrooms*Area,data=housing)

tidy(regInt) %>%
  select(-statistic) %>%
  mutate(estimate = round(estimate,2),
         std.error = round(std.error,2),
         p.value = round(p.value,4))

## Explanation of interaction
    
plotData = data.frame(Bedrooms = quantile(housing$Bedrooms,c(.1,.1,.9,.9)),
                      Area    = quantile(housing$Area,c(.1,.9,.1,.9)))
plotData$Prediction = as.numeric(predict(regInt,plotData))
plotData$Bedrooms   = factor(plotData$Bedrooms)
ggplot(plotData,aes(x=Area,y=Prediction,color=Bedrooms)) + 
  geom_line() + theme_bw(15) + xlab("Area (sf)") + ylab("Predicted Price ($)")

## Simple Example: Regression
    
beta_0  = 3 #population intercept
beta_1  = 6 #population slope
sigmasq = 4 #dispersion around E[y|x]
n = 1000    #number of observations to simulate

#join the true intercept and slope
beta = c(beta_0,beta_1)

#simulated X and y data
X = cbind(1,runif(n))
y = X%*%beta + rnorm(n,0,sd=sqrt(sigmasq))

## See if you recovered the estimates
    
reg = lm(y~X - 1)
#subtract 1 since our X already has an intercept
tidy(reg) %>%
  mutate(estimate = round(estimate,2),
         std.error = round(std.error,2),
         statistic = round(statistic,2),
         p.value = round(p.value,4))

## Here's the estimated variance
    
glance(reg) %>% select(sigma) %>% 
  mutate(sigmasq = round(sigma^2,2)) %>% 
  select(sigmasq)


## Confirm in R
   
#betahat
betahat = solve(crossprod(X))%*%t(X)%*%y
round(betahat,2)

#sigma squared
yhat  = X%*%betahat
ressq = sum((y - yhat)^2)
round(ressq/(n-ncol(X)),2)

## An example

library(car)
out = lm(mpg~disp+hp+wt+drat, data=mtcars)

tidy(out) %>% mutate_at(-1,round,2)

## Checking linearity in R

#using functions
crPlots(out)

## Confirm first plot with R

df = data.frame(x = mtcars$disp,
                y=out$residuals + 
                  out$coefficients[2]*mtcars$disp)

prPlot1 = ggplot(df,aes(x,y)) + geom_point() + 
  geom_smooth(se=FALSE) + 
  geom_smooth(method ="lm",linetype="dashed",se=FALSE)

## Confirm first plot with R

prPlot1

## Definitely linear

n    = 1000
X    = cbind(1,runif(n))
beta = c(2,3)
y    = X%*%beta + rnorm(n)

out_l1 = lm(y~X-1)

## Linear residual plot

plot(out_l1,which = 1)


## Definitely non-linear

n    = 100
X    = cbind(1,runif(n))
beta = c(2,3)
y    = exp(X%*%beta) + rnorm(n)*X[,2]*10

out_nl = lm(y~X-1)

## Non-linear residual plot

plot(out_nl,which=1)

## Checking independence with autocorrelations

acf(out$residuals)

## Our example

durbinWatsonTest(out)


## From before:
  
plot(out_nl,which=1)

## Try a $\log(y)$ transformation

out_nl_trans = update(out_nl,log(y)~.)
plot(out_nl_trans,which=1)

## Plotting Cook's distances: `cooks.distance(out)`

n = nrow(mtcars)
k = length(out$coefficients)
barplot(cooks.distance(out),las=2)
abline(h = 4/n,lty=2)

## Confirm in R

vif(out) #from car package

#replicate first one
out_ex1 = lm(disp~hp+wt+drat,data=mtcars)
1/(1-summary(out_ex1)$r.squared)

## Check scatterplot between correlated variables: `disp ~ wt`

ggplot(mtcars,aes(wt,disp)) + geom_point() + theme_bw(15)


## Checking the Zillow Data

out = lm(Price~Bedrooms*Area,housing)

## Residual vs. Fitted

plot(out,which=1)

## Prices are right skewed

ggplot(housing,aes(x=Price)) + 
  geom_histogram(binwidth = diff(range(housing$Price))/30) + theme_bw(15) 

## Common solution is to take the natural log of $y$

ggplot(housing,aes(x=log(Price))) + geom_histogram() + theme_bw(15) + 
  xlab("log(Price)")

## Try the transformation

out2 = lm(log(Price)~Bedrooms*Area,housing)

## Looks a bit better

plot(out2,which=1)

## What about muticollinearity?

vif(out2)

## Relationship between bedrooms and area

ggplot(housing,aes(Bedrooms,Area)) + geom_point()

## Any outliers?

plot(out2,which=4)

## What do you think?

ind = c(103,719,786)
housing[ind,]


## Advertising data
Advertising = read.csv("data/Advertising.csv")