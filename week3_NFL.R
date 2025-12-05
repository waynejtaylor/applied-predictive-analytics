library(dplyr)
load("data/NFLgames2009to2017.Rdata")

#1) What's the probability of a home team win?

#you don't need a model for this
mean(nfl$homeWin)

#but you can verify it with an intercept only model
out_int = glm(homeWin~1,nfl,family="binomial")

predict(out_int)                 #careful, this predicts the log-odds ratio
predict(out_int,type="response") #this predicts the pr(y = 1)

#try to convert the log-odds into the probability
logodds = mean(predict(out_int))
1/(1+exp(-logodds))
exp(logodds)/(1+exp(logodds))

mean(predict(out_int,type="response"))

#2) Day of week and month effects

out1 = glm(homeWin~dow+month,nfl,family = "binomial")
summary(out1)

#3) How do the NE Patriots do at home? What about the CLE Browns at home?

nfl = nfl %>% mutate(NEhome = (home == "NE")*1,
                     CLEhome = (home == "CLE")*1)

out2 = glm(homeWin ~ NEhome + CLEhome,nfl,family="binomial")
summary(out2)

NFLpred = data.frame(NEhome = c(0,1,0), CLEhome = c(0,0,1))
NFLpred

predict(out2,newdata = NFLpred,type="response")

#Or do it manually:
beta  = as.numeric(coef(out2))
X     = as.matrix(cbind(1,NFLpred))

#log-odds:
Xbeta = X%*%beta
predict(out2,newdata = NFLpred)

#convert to probabilities (these two are mathematically equivalent)
exp(Xbeta)/(1+exp(Xbeta))
#OR
1/(1+exp(-Xbeta))

predict(out2,newdata = NFLpred,type="response")


#4) Home spread

nfl = nfl %>% mutate(homeSpread = homeScore - awayScore) 

#looks normal
hist(nfl$homeSpread)

outSpread = glm(homeSpread ~ NEhome + CLEhome,data = nfl)
summary(outSpread)

#Why does this look strange?
plot(outSpread,which = 1)
