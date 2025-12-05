library(tidyverse)
library(broom)

## Generate multivariate data

library(mvtnorm)
n = 1000

#average hours played is 5, average age is 45
set.seed(1);xz = rmvnorm(n,mean = c(5,45),
                         sigma  = matrix(c(18,15,15,25),2))

#hours played cannot be negative
xz[xz[,1] < 0,1] = 0

#confirm positive correlation
cor(xz)

## Create $y$

#population intercept, hours effect, age effect
beta = c(-7,0,.12)

pr_y = 1/(1+exp(-(cbind(1,xz)%*%beta)))
y    = rbinom(n,1,pr_y) 

## Estimate the models

#separate out variables for the model estimation
hours = xz[,1] 
age   = xz[,2] 

#your biased model (notice age (z) is omitted)
reg_ovb = glm(y ~ hours,family=binomial)

#true model (but we don't observe age)
reg_true = glm(y ~ hours + age,family=binomial)

## Compare the impact
tidy(reg_ovb) %>% mutate_at(-1,round,3) %>% select(1,2,5)

tidy(reg_true) %>% mutate_at(-1,round,3) %>% select(1,2,5)

## Simulated data

library(mvtnorm) #to simulate correlated variables
n = 10000        #observations
z = rnorm(n,2,1) #made up data
errors = rmvnorm(n,c(0,0),
sigma = matrix(c(1,.8,.8,1),2))
#check correlation with cor(errors)

epsilon = errors[,1]
eta     = errors[,2]

beta = .5
x = z + eta
y = beta*x + epsilon

## OLS vs 2SLS

#Linear regression of y against x alone
ols = lm(y ~ x)

#2SLS using our instrument z
stage1 = lm(x ~ z)
xhat   = predict(stage1)

stage2 = lm(y ~ xhat)

## Compare estimates of $\hat{\beta}$

ols_out    = coef(summary(ols))[2,1:2]
stage2_out = coef(summary(stage2))[2,1:2]

data.frame(OLS = round(ols_out,3),
IV  = round(stage2_out,3))

## Load the data and investigate

load('data/election.rdata')

ggplot(election,aes(x=voteDiff)) + geom_histogram(fill="dodgerblue") + theme_bw(15) + 
  xlab("Candidate Votes Minus Opponent Votes") + ylab("")

## `voteDiff ~ adSpend`

ggplot(election,aes(x=adSpend,y=voteDiff)) + geom_point() + theme_bw(15)+
  xlab("Amount Spent on Ads (in hundreds of $)") + ylab("Candidate Votes - Opponent Votes") + 
  stat_smooth(method = "lm",se = FALSE)

## Best fit line

reg1 = lm(voteDiff ~ adSpend,election)

tidy(reg1) %>% mutate_at(-1,round,3) %>% select(1:3,5)

## Now do 2SLS using price information

#first stage of adSpend against last year's ad prices
fs   = lm(adSpend ~ lyprice,election)
election$adSpendHat = predict(fs)

ss = lm(voteDiff ~ adSpendHat,election)

tidy(ss) %>% mutate_at(-1,round,3) %>% select(1:3,5)

## Use the model

load("Data/poll.Rdata")
poll

round(coef(ss),2)

## Setting up the data

n           = 100 #points to predict
ind         = rep(1:3,each = n)
poll        = poll[ind,] #repeat rows for predictions
adSpendHat  = rep(seq(1,150,length.out = n),times=3)
regPred     = predict(ss,data.frame(adSpendHat),
                      interval = "prediction")

poll = poll %>% mutate(
  deltaSpend  = adSpendHat, 
  voteDiffHat = pollVoteDiff + regPred[,1],
  voteDiffLB  = pollVoteDiff + regPred[,2],
  voteDiffUB  = pollVoteDiff + regPred[,3])

## Without prediction intervals

ggLead = ggplot(poll,aes(x = deltaSpend,color=as.factor(county),fill=as.factor(county))) + theme_bw(15) +
  geom_line(aes(y=voteDiffHat),size = 1) +
  geom_hline(yintercept = 0,size = 1) +
  ylab("Predicted Candidate Advantage") +
  xlab("Additional Ad Spend (in Hundreds of Dollars)") + 
  ggtitle("Incremental Ad Spend by County to Gain Lead") +
  scale_color_discrete(name="County") + 
  coord_cartesian(xlim=c(1,150))
ggLead

## With prediction intervals...

#get first delta spend where the LB impact is greater than zero
LBcutoff = poll %>% group_by(county) %>% summarise(minInd = min(which(voteDiffLB > 0)))
LBcutoff$minInd = LBcutoff$minInd + c(0:2)*n

ggLead + geom_ribbon(aes(ymin = voteDiffLB,ymax = voteDiffUB),alpha = .2) +
  scale_fill_discrete(name="County") + 
  geom_vline(xintercept = poll[LBcutoff$minInd,"deltaSpend"],
             color = unique(ggplot_build(ggLead)$data[[1]]["fill"])[,1]) #needed to Google this one