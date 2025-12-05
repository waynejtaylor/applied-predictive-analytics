library(tidyverse)
#Wait time (in minutes) at 1000 random points in time
#Binary indicator for weekend/weekday and whether the ride has fastpass or not

load("data/disney.Rdata")

#1) Histogram

hist(disney$waitMinutes)

#2) Poisson

p1 = glm(waitMinutes~.,disney,family="poisson")
summary(p1)

#similar, but won't be exact since glm uses MLE
coef(summary(lm(log(waitMinutes)~weekend+fastpass,disney)))

n = nrow(disney)
ggout = data.frame(y = c(disney$waitMinutes,p1$fitted.values),
                   cat = c(rep("actual",n),rep("fitted",n)),
                   obs = c(1:n,1:n))
ggout = ggout %>% arrange(y)

ggplot(ggout,aes(obs,y,color=cat)) + geom_line()


#3) Intepretation
#-significantly longer wait times on weekends
#-significantly shorter wait times with fastpass

#4) Prediction

#set up prediction data.frame
disney_pred1 = data.frame(weekend = c(1,1), fastpass = c(0,1))
disney_pred1

#predict
predict(p1,newdata = disney_pred1) #default is Xbeta, not exp(Xbeta)
predict(p1,newdata = disney_pred1,type="response")

#or do this manually
betahat = coef(p1)
X       = cbind(1,as.matrix(disney_pred1))
lambda  = exp(X%*%betahat) #predicted mean of the Poisson distribution
lambda

#5) Pr(y < 20|weekend & no fastpass)
betahat = coef(p1)
X       = cbind(1,1,0) #intercept/weekend/fastpass
lambda  = exp(X%*%betahat) #predicted mean of the Poisson distribution

#Add up all of the probabilities between 0 and 20
sum(dpois(0:20,lambda))

#Pr(y = 20|lambda)
dpois(20,lambda)

#Pr(y <= 20|lambda)
ppois(20,lambda)

#Point at which 80% of curve is to the left
qpois(.8,lambda)

dens = dpois(0:20,lambda)
plot(dens~c(0:20),type="l")

ppois(20,lambda)
qpois(.7,lambda)

#full distribution
plot(dpois(0:40,lambda=4)~c(0:40),type="l")
