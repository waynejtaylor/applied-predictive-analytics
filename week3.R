# install.packages(c("tidyverse", "broom", "GGally","VGAM","sampleSelection"))
library(tidyverse)
library(broom)
library(GGally)
library(VGAM)
library(sampleSelection)

bank_train = read.csv2("data/bank_train.csv")
bank_test = read.csv2("data/bank_test.csv",header = FALSE)
colnames(bank_test) = colnames(bank_train)[-ncol(bank_train)]

bank_train$y = as.character(bank_train$y)
bank_train$y[bank_train$y == "yes"] = "1"
bank_train$y[bank_train$y == "no"] = "0"
bank_train$y = as.numeric(bank_train$y)

#Contact type
round(prop.table(table(bank_train$contact,
                       bank_train$y),margin = 1),2)

#Number of contacts performed
ggplot(bank_train,aes(campaign,y)) + 
  geom_point(position=position_jitter(height=0.03, width=0),alpha=.3) + theme_bw(15) + ylab("1 = subscribe")

#Potential interaction
ggplot(bank_train,aes(age,y,color=contact)) + geom_point(position=position_jitter(height=0.03, width=0)) + 
  stat_smooth(method="lm", formula=y~x,alpha=0.2, size=2, aes(fill=contact)) + theme_bw(15) + ylab("1 = subscribe")


#Estimate the model
regBank = glm(y~contact+campaign+poutcome+
                age+marital+age*contact,
              bank_train,family=binomial)
tidy(regBank) %>% mutate(estimate = round(estimate,2),
                         statistic = round(statistic,2),
                         p.value = round(p.value,3),
                         std.error = NULL)

#Predict the log-odds with some data
regdf = data.frame(contact='cellular',campaign=0,
                   poutcome='failure',age=0,
                   marital='divorced')

#predict the log-odds:
predict(regBank,regdf)

#predict the probability:
predict(regBank,regdf,type="response")


#Interpretting slopes
regdfAge = data.frame(contact='cellular',campaign=0,
                      poutcome='failure',age=c(30,31,50,51),
                      marital='divorced')

#log-odds prediction
predAge  = predict(regBank,regdfAge)
predAge

#Pr(y = 1) prediction
predAge_pr  = predict(regBank,regdfAge,type="response")
predAge_pr

#Campaign probabilities
campaign_range = seq(min(bank_train$campaign),max(bank_train$campaign))
regdfCampaign = data.frame(contact='cellular',campaign=campaign_range,
                           poutcome='failure',age=mean(bank_train$age),marital='divorced')
campaign_prob = predict(regBank,regdfCampaign,type="response")

qplot(campaign_range,campaign_prob) + theme_bw(15) + geom_line() + 
  xlab("Number of Contacts") + ylab("Probability of Conversion")

#Psuedo R-squared
p = predict(regBank,bank_train,type="response")
y = bank_train$y
ybar = mean(y)
N    = length(y)

1 - sum(y*log(p) + (1-y)*log(1-p))/
  (N*(ybar*log(ybar)+(1-ybar)*log(1-ybar)))

#Or use deviance directly
1 - regBank$deviance/regBank$null.deviance

#Classification matrix
predBank = predict(regBank,bank_train,type="response")
predBank[predBank>.5] = "yes"
predBank[predBank<=.5]  = "no"
accuracy = table(predBank,bank_train$y)
accuracy
sum(diag(accuracy))/sum(accuracy)


#One-to-one marketing
bank_train = bank_train %>%
  mutate(predResp =
           predict(regBank,bank_train,type="response")) %>%
  arrange(.,desc(predResp))

ggplot(bank_train,aes(1:nrow(bank_train),predResp)) + 
  geom_line() + theme_bw(15) + geom_hline(yintercept = 5/30,linetype = "dashed") + 
  xlab("Customer") + ylab("Pr(response)")

#Interaction example
regInt = glm(y~age*contact + campaign,bank_train,
             family='binomial')
summary(regInt)

b0       = as.numeric(regInt$coefficients[1])
b_age    = as.numeric(regInt$coefficients[2])
b_tel    = as.numeric(regInt$coefficients[3])
b_camp   = as.numeric(regInt$coefficients[4])
b_agetel = as.numeric(regInt$coefficients[5])

ageVec = seq(min(bank_train$age),max(bank_train$age))

ggDat = data.frame(
  logodds = c(b0 + b_age*ageVec,
              b0 + b_tel + b_age*ageVec + b_agetel*ageVec),
  contact = c(rep("cellular",length(ageVec)),
              rep("telephone",length(ageVec))),
  age     = rep(ageVec,2))

ggplot(ggDat,aes(age,logodds,linetype = contact)) + geom_line() + theme_bw(15)

ggDat = ggDat %>% mutate(logoddsc1 = logodds + b_camp*1,
                         logoddsc3 = logodds + b_camp*3,
                         logoddsc10 = logodds + b_camp*10,
                         logoddsc35 = logodds + b_camp*35)


ggDat = ggDat %>% mutate(prob = exp(logodds)/(1+exp(logodds)),
                         probc1 = exp(logoddsc1)/(1+exp(logoddsc1)),
                         probc3 = exp(logoddsc3)/(1+exp(logoddsc3)),
                         probc10 = exp(logoddsc10)/(1+exp(logoddsc10)),
                         probc35 = exp(logoddsc35)/(1+exp(logoddsc35)))

#Probabilities are non-linear
ggplot(ggDat,aes(age,probc1,color = contact)) + geom_line() +
  theme_bw(15) + ylim(c(0,.4)) + xlab('age') + 
  ylab('Pr(y=1)') + ggtitle("Campaign = 1")

ggplot(ggDat,aes(age,probc10,color = contact)) + geom_line() +
  theme_bw(15) + ylim(c(0,.4)) + xlab('age') + 
  ylab('Pr(y=1)') + ggtitle("Campaign = 10")

#Logit marginal effects
j       = 6 #beta of interest (age)
betahat = as.numeric(regBank$coefficients)
xi      = c(1,0,0,0,0,30,0,0,0,0)
logitfun = function(xb) {return(exp(xb)/(1+exp(xb)))}
yhat = t(xi)%*%betahat

logitfun(yhat) * (1 - logitfun(yhat)) * betahat[j]

#Probit
regBank_probit = 
  glm(y~contact+campaign+poutcome+
        age+marital+age*contact,
      bank_train,family=binomial(link='probit'))

tidy(regBank_probit) %>% mutate(estimate = round(estimate,2),
                                statistic = round(statistic,2),
                                p.value = round(p.value,3),
                                std.error = NULL)

#Probit marginal effects
betahat = as.numeric(regBank_probit$coefficients)

#close to logit
dnorm(t(xi)%*%betahat) * betahat[j]

## Sample selection example
data(Mroz87)
Mroz87 = Mroz87 %>% mutate(kids=(kids5 + kids618)>0)
                
h = heckit(lfp  ~ age+I(age^2)+faminc+kids+educ,
           wage ~ exper+I(exper^2)+educ+city,Mroz87)
                
## Output
summary(h)
                
## Confirm 'by hand'
fs = glm(lfp ~ age + I(age^2) + faminc + kids + educ,
                         family = binomial(link = 'probit'),
                         data = Mroz87)
                
yhat = predict(fs)
imr  = dnorm(yhat)/pnorm(yhat)
                
ss = lm(wage ~ exper + I(exper^2) + educ + city + imr,
                        data = Mroz87,
                        subset = lfp==1)
                
## Same as package
tidy(fs) %>% select(term,estimate,std.error) %>% mutate(estimate = round(estimate,4),std.error=round(std.error,4))
tidy(ss) %>% select(term,estimate,std.error) %>% mutate(estimate = round(estimate,4),std.error=round(std.error,4))

## Censored Example 1: impact on regression
set.seed(1)
n = 100
horsepower = runif(n,150,400)
beta0 = 45
beta1 = .13
ystar     = beta0 + beta1 * horsepower + rnorm(n) 
y         = ystar
y[y > 85] = 85

## Censored at 85
ggdat = data.frame(outcome=c(y,ystar),horsepower=c(horsepower,horsepower),
                   type=c(rep("censored",n),rep("uncensored",n)))
ggplot(ggdat,aes(x=horsepower,y=outcome,color=type)) + geom_point(alpha = .5) + 
  geom_smooth(method = "lm", fill = NA) + theme_bw(15) + geom_hline(yintercept = 85)

## OLS and Tobit estimates
speed_dat = data.frame(y=y,horsepower=horsepower)

#OLS
outlm  =   lm(y ~ horsepower,data=speed_dat)

#tobit
outtob = vglm(y ~ horsepower,tobit(Upper = 85),
              data=speed_dat,checkwz = FALSE)

data.frame(OLS = round(coef(outlm)[c(1,2)],2), 
           Tobit = round(coef(outtob)[c(1,3)],2),
           Truth = c(beta0,beta1))

## Example 3: academic aptitude
apt = read.csv("data/apt.csv")

## Censoring on the right    
ggplot(apt,aes(x=apt,fill=prog)) + stat_bin(alpha = .8,binwidth = 15) + theme_bw(15)

## Look into correlations using `GGally::ggpairs`
ggpairs(apt[, c("read", "math", "apt")])

## Run a tobit with model
tob1 = vglm(apt ~ read + math + prog, 
            tobit(Upper = 800), 
            data = apt)

## Coefficients
tob1sum = coef(summary(tob1))
round(cbind(tob1sum),2)

## Calculate 95% confidence intervals on the coefficients
betahat  = coef(tob1)
se       = sqrt(diag(vcov(tob1)))
round(cbind(LL = betahat - qnorm(0.975) * se, 
            UL = betahat + qnorm(0.975) * se),2)

## Why not just remove observations where `apt = 800`?

tob_naive = lm(apt ~ read + math + prog,
               data=apt,subset = apt < 800)

tidy(tob_naive) %>% mutate(LM = round(estimate,2),
                           estimate = NULL,
                           statistic = NULL,
                           p.value = NULL,
                           std.error = NULL,
                           Tobit = round(tob1sum[-2,1],2))


## Simulate with N(0,1) if you are lost on the third line
c = .4 #constant
#E[Z|Z > c]
dnorm(c)/(1-pnorm(c))

#E[Z|Z <= c]
-dnorm(c)/pnorm(c)

## Confirm with simulated data
z = rnorm(100000)
mean(z[z>c])
mean(z[z<=c])

## Convert to R and everything is clear...
yhat  = fitted(tob1)       #Xbeta
sigma = exp(coef(tob1)[2]) #(Intercept):2

ple800  = pnorm((800-yhat)/sigma)

Eyle800 = yhat - sigma*dnorm((800-yhat)/sigma)/
  pnorm((800-yhat)/sigma)

Ey      = Eyle800*ple800 + 800*(1-ple800)

## Visualizing
n = nrow(apt)
ggDat = data.frame(y = c(yhat,apt$apt,Ey),
                   label = c(
                     rep("E[y*]",n),
                     rep("y",n),
                     rep("E[y]",n)))
ggDat = ggDat %>% arrange(label,y) %>% mutate(obs = c(1:n,1:n,1:n))

ggplot(ggDat,aes(x=obs,y=y,color=label,group=label)) + 
  geom_point(alpha = .8) + theme_bw(15)