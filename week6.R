library(tidyverse)
library(broom)

## Simulating and estimating in R
  
alpha = c(4,8,10,3)    #fixed effects
n     = length(alpha)  #individuals
t     = 10             #time periods/individual
beta  = 5
X     = matrix(runif(n*t),ncol=1) #data
sigma = .3

y  = rep(alpha,each=t)+X%*%beta+rnorm(n*t,0,sigma)
id = rep(1:n,each = t)  #ID of each individual

## Pooled estimation: `lm(y~X)`
  
reg_pooled = lm(y~X)

tidy(reg_pooled) %>% mutate_at(-1,round,3) %>% select(1:3,5)

## Fixed effects in R

reg_fe = lm(y ~ X + factor(id) - 1)
tidy(reg_fe) %>% mutate_at(-1,round,3) %>% select(1:3,5)

## Or use `plm` if you have a data frame
  
library(plm)
myData = data.frame(id,y,X)
reg_fe2 = plm(y ~ X, data = myData, 
              index = "id", model = "within")
tidy(reg_fe2) %>% mutate_at(-1,round,3) %>% 
  select(1:3,5)

fixef(reg_fe2)

summary(reg_fe2)

myData$pred = reg_fe2$model[[1]] - reg_fe2$residuals #messy, but yhat = y - residuals
ggplot(myData,aes(x=X,y=y)) + theme_bw(15) + geom_point(aes(color=factor(id))) + 
    stat_smooth(method="lm",se=FALSE,linetype = "dashed") + 
    geom_line(aes(x=X,y=pred,color=factor(id))) + 
    scale_color_discrete(name = "ID")

## Simulating and estimating in R
n           = 100   #individuals
alpha       = 5     #RE mean
alpha_sigma = 2     #RE sd
alpha_i = rnorm(n,alpha,alpha_sigma) #RE
t     = 10          #time periods per individual
beta  = c(5,7)
X     = matrix(runif(n*t*2),ncol=2) #data
sigma = .3

y  = rep(alpha_i,each=t)+X%*%beta+rnorm(n*t,0,sigma)
id = rep(1:n,each = t)  #ID of each individual

## Random effects in R: use `lmer`
library(lme4)
  
#Check the help file for how to set this up
#here: the intercept will be random by "id"
reg_re = lmer(y ~ X + (1 | id ))

summary(reg_re)

#individual level deviations from the mean
ranef(reg_re)

## Or use `plm` if you have a data frame
  
myData = data.frame(id,y,X)
  
reg_re2 = plm(y ~ X1 + X2, data = myData, 
                index = "id", model = "random")

## `plm` results
tidy(reg_re2) %>% mutate_at(-1,round,3) %>%
    select(1:3,5)
  
#vector of n random effects
ranef(reg_re2)

summary(reg_re2)


reg_fe3 = plm(y ~ X1 + X2, data = myData, 
                index = "id", model = "within")
  
phtest(reg_fe3,reg_re2)

## EVERLANE

load("data/everlane.Rdata")

## Distribution of transaction amounts

ggplot(everlane,aes(x=spend)) + theme_bw(15) + geom_histogram(fill = "dodgerblue") + xlab("Dollars Spent per Transaction") + ylab("")

## Spend by promotional value
  
ggplot(everlane,aes(x=factor(promo),y=spend)) + theme_bw(15) + geom_bar(stat = "summary",fun="mean",fill="seagreen",width = .6) + 
  xlab("Promotional Value (in $)") + ylab("Avg. Amount (in $)")

## Interaction effects with gender?

ggplot(everlane,aes(x=factor(promo),y=spend,fill=factor(female))) + theme_bw(15) + geom_bar(position = "dodge", stat = "summary",fun="mean") + 
  xlab("Promotional Value (in $)") + ylab("Avg. Amount (in $)") + 
  scale_fill_discrete(name = "Female?",labels=c("No","Yes"))
  
## Age interactions
  
ggplot(everlane,aes(x=age,y=spend,color=as.factor(promo))) + theme_bw(15) + geom_point() + scale_color_discrete(name="Promo value") + 
  ylab("Transaction Amount ($)") + xlab("Age") +
  stat_smooth(method="lm",se = FALSE)

## Pooled model
  
reg1 = lm(spend~age*promo+female*promo,everlane)

## Results

tidy(reg1) %>% mutate_at(-1,round,3) %>% select(1:3,5)

## Random Effects

# this notation adds a random intercept
# grouped by id: (1|id)
reg_re = lmer(spend~age*promo+female*promo + 
                (1|id),everlane)

## Results: See R

summary(reg_re)


## Distribution of customer intercepts

ggRE = data.frame(coef(reg_re)$id[1])
colnames(ggRE) = "re"
ggplot(ggRE,aes(x=re)) + geom_histogram() + theme_bw(15) +
  xlab("Customer Intercepts") + ylab("")

## Why not at a random effect on the promotional coefficient?

reg_re2 = lmer(spend~age*promo+female*promo + (1 + promo|id),everlane)

summary(reg_re2)

hist(ranef(reg_re2)$id$promo)

## Default: conditions on estimated random effects

newDat = data.frame(id = unique(everlane$id), 
age=25,female=1,promo=15)

pred_reg_re = predict(reg_re2,newDat)

## Distribution of `predict(reg_re2,newDat)`

ggDat = data.frame(pred = as.numeric(pred_reg_re))
ggplot(ggDat,aes(x=pred)) + theme_bw(15) + geom_histogram()

## Or, predict for the "average" customer

predict(reg_re2,newDat[1,],re.form = ~0)

#Same thing: X*Beta with fixed effects only
X    = c(1,25,15,1,25*15,15*1)
beta = fixef(reg_re2)
X%*%beta

load("data/everlane2.Rdata")
head(everlane2)


## Sales from SF customers before/after opening. What's wrong?

ggplot(everlane2 %>% filter(SF == 1),aes(x=factor(time),y=sales)) + theme_bw(15) +
  stat_summary(geom="bar",fun="mean",width = .5,fill="seagreen") +
  xlab("Time Period") + ylab("Average Monthly Sales") + scale_x_discrete(labels=c("Before Opening","After Opening")) + 
  ylab("Average Monthly Sales") + scale_y_continuous(labels = scales::dollar_format(accuracy = 1))

## Sales outside of SF before/after SF opening 

ggplot(everlane2 %>% filter(SF == 0),aes(x=factor(time),y=sales)) + theme_bw(15) +
  stat_summary(geom="bar",fun="mean",width = .5,fill="seagreen") +
  xlab("Time Period") + ylab("Average Monthly Sales") + scale_x_discrete(labels=c("Before Opening","After Opening")) + 
  ylab("Average Monthly Sales") + scale_y_continuous(labels = scales::dollar_format(accuracy = 1))

## Visual intuition

did = data.frame(time  = c(1,2,1,2,1,2),
                 group = c("Treated","Treated","Control","Control","Time Effect","Time Effect"),
                 y     = c(10,20,5,8,10,13))

ggDID = ggplot(did,aes(x=factor(time),y=y,group=group,color=group)) + geom_line(linetype=c(1,1,2,2,1,1),linewidth=1) + theme_bw(15) + xlab("Time Period") + ylab("Outcome") + scale_color_discrete(name = "")

ggDID

## The difference-in-difference is the treatment effect

ggDID+
  annotate("segment", x=2.1,xend=2.1,y=13,yend=20,color="seagreen",arrow=arrow(length=unit(0.2,"cm"),ends="both")) +  annotate("text",x=2.35,y=16.5,label="diff-in-diff",color="seagreen") +
  annotate("segment", x=.9,xend=.9,y=10,yend=20,color="blue",arrow=arrow(length=unit(0.2,"cm"),ends="both")) +  annotate("text",x=.7,y=15,label="treament diff",color="blue") +
  annotate("segment", x=.9,xend=.9,y=5,yend=8,color="red",arrow=arrow(length=unit(0.2,"cm"),ends="both"))   +  annotate("text",x=.7,y=6.5,label="control diff",color="red")

## For Everlane

ggEverlane = everlane2 %>% group_by(time,SF) %>% summarize(salesBar = mean(sales))

ggplot(ggEverlane,aes(x=factor(time),y=salesBar, group = factor(SF), color = factor(SF))) + theme_bw(15) +
  geom_line(linewidth = 1) + ylab("Average Monthly Sales") + scale_y_continuous(labels = scales::dollar_format(accuracy = 1)) + 
  scale_x_discrete(labels=c("Before Nov. 1","After Nov. 1")) + xlab("Time Period") + 
  scale_color_discrete(name = "In SF?",labels=c("No","Yes"))

## Estimating the impact

reg1 = lm(sales ~ time*SF,everlane2)

tidy(reg1) %>% mutate_at(-1,round,3) %>% select(1:3,5)

## If you are not convinced

did = everlane2 %>% group_by(time,SF) %>% 
  summarise(salesBar = mean(sales)); did

#Difference in difference
(did$salesBar[4] - did$salesBar[2]) -
  (did$salesBar[3] - did$salesBar[1])

## Performance before/after scholarships awarded

set.seed(1)
n = 100
gpa_pre = runif(n,2,4)
d = (gpa_pre >=3)
gpa_post = gpa_pre + .2*d + rnorm(n,sd=.1)
gpa_post[gpa_post >=4.3] = 4.3
rd_mbs = data.frame(gpa_pre,gpa_post,d)

ggplot(rd_mbs,aes(x=gpa_pre,y=gpa_post)) + geom_point() + 
  stat_smooth(method = "lm",se=FALSE) + 
  theme_bw(15) + xlab("Prior GPA") + ylab("Post GPA")

## Visually: look for the gap

ggplot(rd_mbs,aes(x=gpa_pre,y=gpa_post,color=d)) + geom_point() + 
  stat_smooth(method = "lm",se=FALSE) +
  theme_bw(15) + xlab("Prior GPA") + ylab("Post GPA") + 
  scale_color_discrete(name = "Qualified?",labels = c("No","Yes")) + 
  geom_vline(xintercept = 3.0,linetype="dashed")

## Naive estimate of the impact

reg1 = lm(gpa_post~gpa_pre + d)

tidy(reg1) %>% mutate_at(-1,round,3) %>% select(1:3,5)

## In R: use `rdd`

library(rdd)
reg_rd = RDestimate(gpa_post~gpa_pre,data=rd_mbs,cutpoint = 3.0)

summary(reg_rd)

plot(reg_rd)

## The data

load("data/everlane3.Rdata")
ggRD = ggplot(everlane3,aes(x=transactions,y=spend,color=d)) + theme_bw(15) + 
  geom_point() + xlab("# of Transactions") + ylab("Average Transaction Amount") + 
  scale_color_discrete(name = "Promotion?",labels=c("No","Yes")) + 
  geom_vline(xintercept = 9.5,linetype="dashed")
ggRD

## Does this make sense?

ggRD + stat_smooth(method = "lm", se = FALSE)

## What about a non-parametric approach?

ggRD + stat_smooth(se=FALSE)

## Try `rdd`

everlane_rd = RDestimate(spend~transactions,
                         data=everlane3,
                         cutpoint = 10)

summary(everlane_rd)
plot(everlane_rd)
