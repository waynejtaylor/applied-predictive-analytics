## LAS VEGAS REVIEWS --------------------------------------------------------

# http://archive.ics.uci.edu/ml/datasets/Las+Vegas+Strip

## STEP 0: LOAD DATA AND PACKAGES-------------------
library(tidyverse)
library(GGally)
library(lmtest)
library(stringr)

lvrev = read.csv2("data/LasVegasTripAdvisorReviews.csv")

## STEP 1: DATA CLEANING------------------------
head(lvrev)

lvrev = lvrev %>% 
  #fix error  on last column
  mutate(
    reviewWeekday = str_sub(reviewWeekday.,end=-2L),
    reviewWeekday. = NULL) %>%
  #convert YES/NO to binary 1/0 (my preference, not required)
  mutate_at(vars(pool:freeInternet),funs(if_else(. == "YES",1,0)))

#Always good to save data regularly
save(lvrev,file="data/LasVegasTripAdvisorReviews.Rdata")

head(lvrev)

## STEP 2: EXPLORATORY ANALYSIS -------------------------

#Our dependent variable of interest: score

#Distribution of 'score'

#quick and ugly (for the analyst)
hist(lvrev$score)
table(lvrev$score)
prop.table(table(lvrev$score))
lvrev %>% group_by(score) %>% summarise(count = n())
#Careful, is this the distribution across reviewers? Or hotels?
#What is your first impression? Can we use regression?

#slow and pretty (for the manager)
ggplot(lvrev,aes(x=score)) + geom_histogram(fill="dodgerblue") + theme_bw(15) + 
  xlab("Rating") + ylab("# of Reviews")
#Is this graph helpful? How else might it be displayed?

#How are the variables correlated with the rating?
ggcorr(bind_cols(lvrev %>% select(score),lvrev %>% select(-score)))
#some manipulation done to put score at the bottom

#Is this graph helpful? What is it telling you?

#How do ratings vary by amenity?
#one way to do this: create a summary table for ggPlot
ratingByAmenity = lvrev %>% select(score,pool:freeInternet) %>% 
  gather(amenity,offered,pool:freeInternet) %>% 
  group_by(amenity, offered) %>% summarise(avgRating = mean(score))
ratingByAmenity

#Notice how ggplot2 is layered to make a complete graph
ggRatings = ggplot(ratingByAmenity,aes(x=amenity,y=avgRating,fill=factor(offered))) + 
  geom_bar(stat="identity", position=position_dodge()) + theme_bw(15) +
  ylab("Avg. Rating") + xlab("Amenity") + coord_cartesian(ylim=c(1,5)) + #a quick google or ?ylim showed why coord_cartesian() vs ylim()
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_fill_discrete(name = "Amenity \nOffered?",labels = c("No","Yes")) +
  ggtitle("Average TripAdvisor Rating by Amenity")
ggRatings

#save graph as PDF
ggsave("data/ggRatings.pdf",height=5)
#Is this graph helpful? What is it telling us?
#What else could explain rating differences?

#Hotel specific effects?
hotelEffects = ggplot(lvrev,aes(x=hotelName,y=score)) + theme_bw(15) +
  stat_summary(position = "dodge", fill = "seagreen", geom = "bar", fun = "mean") + #no need for summary table this way 
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) + coord_cartesian(ylim=c(1,5)) +
  ylab("Avg. Rating") + xlab("Hotel") + ggtitle("Average Rating by Hotel")
hotelEffects
ggsave("data/hotelEffects.pdf",height=8)

#Type of reviewer?
ggplot(lvrev,aes(x=travelerType,y=score)) + theme_bw(15) +
  stat_summary(position = "dodge", fun = "mean", fill = "seagreen", geom = "bar") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) + coord_cartesian(ylim=c(1,5)) +
  ylab("Avg. Rating") + xlab("Type of Traveler") + ggtitle("Average Rating by Traveler Type")

#Size of hotel and hotel stars? not: this star is NOT the same as the reviews
sizeScore = lvrev %>% group_by(nRooms,hotelStars) %>% 
  summarise(scoreBar = mean(score))

sizeStar = ggplot(sizeScore,aes(x=nRooms,y=scoreBar,colour=factor(hotelStars))) + geom_point() + theme_bw(15) + 
  ylab("Avg. TripAdvisor Rating") + xlab("# of Rooms in Hotel") + 
  ggtitle("Average Rating by Hotel Size") + 
  scale_color_discrete(name="Hotel Stars")
sizeStar
#What does this graph say?

#what about now?
sizeStar + coord_cartesian(ylim=c(1,5))

#Are there any relationships here?
#Is rating correlated with the size of the hotel?
#Is that interacted with the star level of the hotel?

#Another view
ggplot(sizeScore,aes(x=hotelStars,y=scoreBar,size=nRooms)) + geom_point(color="seagreen",alpha = .6) + 
  ylab("Avg. TripAdvisor Rating") + xlab("Hotel Star Rating") + 
  ggtitle("Average Rating by Hotel Star Rating") + 
  scale_size_continuous(name = "# of Rooms") + theme_bw(15) + coord_cartesian(ylim=c(1,5))

#Month of review?
ggplot(lvrev,aes(x=reviewMonth,y=score)) + theme_bw(15) + #careful when laying components, +theme_bw(15) can change other options
  stat_summary(position = "dodge", geom = "bar", fun = "mean",fill="dodgerblue") + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) + 
  ylab("Avg. Rating") + xlab("Review Month") + ggtitle("Average Rating by Month of Review") +
  coord_cartesian(ylim=c(1,5))

#Back to PDF, slide 19

# STEP 3: ESTIMATE A MODEL ---------------------------

#Linear: treat rating as continuous?
hist(lvrev$score) #not normal
linReg1 = lm(score~pool + gym + tennis + spa + casino + freeInternet,lvrev)
plot(linReg1,which = 1)
#Not going to work here, even though you have "significant" coefficients
summary(linReg1)

#Logistic: What is associated with a "good" rating?
lvrev = lvrev %>% mutate(goodScore = (score >= 4)*1)

#How does model development proceed from here?

#Quick sidenote: an intercept only model
logReg1 = glm(goodScore~1,lvrev,family=binomial)
int     = coef(logReg1)[1]
exp(int)/(1+exp(int))
mean(lvrev$goodScore==1)
#In an intercept only model, the intercept will lead to the mean prediction

#What variables should we include? What is in our control?
logReg2 = glm(goodScore ~ pool + gym + tennis + spa + casino + freeInternet,lvrev,family=binomial)
summary(logReg2)

#Looks like pool and freeInternet can have the biggest impact on reviews
#Remember, these are all binary, so they are directly comparable

#But it also looks like just about everyone has a pool/internet
lvrev %>% 
  select(pool:freeInternet) %>% 
  summarise_all(mean)


#What is the average score with/without pool and with/without internet?
lvrev %>% select(score,pool,freeInternet) %>% group_by(pool,freeInternet) %>%
  summarise(count = n(),
            scoreBar = mean(score))

#Which hotels are we looking at?
lvrev %>% filter(pool == 0 | freeInternet == 0) %>% select(hotelName) %>% distinct()

#These are pretty rough hotels. Are they comparable to others?
#Maybe the problem is more than a missing pool or lack of free internet.
#These might be necessary amenities
#Also, there is no situation where someone does not either have a pool or freeInternet

#What about the size of the hotel?
logReg3 = update(logReg2,. ~ . + nRooms)
summary(logReg3)

#With one additional variable, just look at the p-value (here it is not significant)

#What about the traveler type and user continent?
logReg4 = update(logReg2,. ~ . + travelerType + userContinent)
summary(logReg4)

#AIC is higher in logReg4 vs logReg2. What does this mean?
#LR-test between logReg4 and logReg2

#make a function for LRtest:
LRtest = function(mod1,mod2){ #mod2 has more variables
  tstat = tstat = as.numeric(-2*(logLik(mod1)-logLik(mod2)))
  df    = length(coef(mod2)) - length(coef(mod1)) #how many extra variables?
  pchisq(tstat,df,lower.tail = FALSE)
}
LRtest(logReg2,logReg4)
#Remember, the null hypothesis is that likelihoods are the same
#So what does a low p-value mean from this test?

#Verify with package
lmtest::lrtest(logReg2,logReg4) 

LRtest(logReg2,logReg4) #significant, but do we know where our future guests will be coming from?

#This model has travelerType alone (which we have some information on)
logReg5 = update(logReg2,. ~ . + travelerType)
LRtest(logReg2,logReg5) #Significant improvement from amenities alone
summary(logReg5)

#Ok, what about controlling for hotel specific effects?
logReg6 = update(logReg5,. ~ . + hotelName)
LRtest(logReg5,logReg6) #not a significant improvement
summary(logReg6)        #not enough variation to estimate some of the effects

#If you are still concerned, how did the coefficients of interest change? (on amenities)
#No substantial differences, except for tennis
round(coef(logReg5)[2:7],3)
round(coef(logReg6)[2:7],3)
#So now what can we do?
#Is tennis important?

#Decide on a model:
logRegFin = logReg5 
#Pro tip: name the models this way you don't have to rename everything later if a different model is used later

#Psuedo R-squared
1 - logRegFin$deviance/logRegFin$null.deviance
#Is this good?

#What about predictive accuracy?
pred = predict(logRegFin,type="response") #This is the probability that the score is a "good score"
pred[pred>=.5] = "goodScore"
pred[pred!="goodScore"] = "badScore"

#classification matrix
classMatrix = table(pred,lvrev$goodScore) #first variable is by row, the second is by column
classMatrix
#Take a minute and interpret this table, what seems to be the problem?

#Interpret this, is it good?
sum(diag(classMatrix))/sum(classMatrix)

#What about this?
mean(lvrev$goodScore==1)

#In other words
naivePred = rep("goodScore",nrow(lvrev))
classMatrixNaive = table(factor(naivePred,levels=c("badScore","goodScore")),lvrev$goodScore)
classMatrixNaive
sum(diag(classMatrixNaive))/sum(classMatrixNaive)

# STEP 4: USE THE MODEL TO MAKE A DECISION -------------------------------

#Which amenties to offer or avoid?
summary(logRegFin)

#First, perhaps consider the competitive landscape to find the "essentials":
lvrev %>% summarise_at(vars(pool:freeInternet),mean)
#Careful, I can take the mean across observations only because each hotel has the same number of observations

#Spa is an interesting one: in the exploratory analysis it seemed like a positive effect,
#but after controlling for the other variables it actually seems to have a negative effect.

#It is correlated with pool, gym, and casino offerings, so take a subset of the 
lvrev %>% filter(pool == 1 & gym == 1 & casino == 1) %>% group_by(spa) %>% 
  summarise(casinos = n()/24,avgScore = mean(score))

#Who is the other casino?
lvrev %>% filter(pool == 1 & gym == 1 & casino == 1 & spa == 0) %>% select(hotelName) %>% distinct()

#Not a traditional casino, so what does that imply about spas?

#What about the gym? Should we get rid of it? What will the impact be?
#The proposed hotel has a pool, gym, casino, and freeInternet
#The marketing team projects the breakdown of traveler type to be 40% couples, 10% families, 20% friends, 5% solo travelers, and the remaining 25% business
betahat = coef(logRegFin)
logitFun = function(yhat) {1/(1+exp(-yhat))}

X_cur = c(1,1,1,0,0,1,1,.4,.1,.2,.05)

#Pr(y = 1|with gym)
logitFun(X_cur%*%betahat)   #96%

#Pr(y = 1|without gym)
X_nogym    = X_cur
X_nogym[3] = 0
phat_nogym = logitFun(X_nogym%*%betahat) 
phat_nogym #75%

#Estimate of the no gym marginal effect is much larger than 96% - 75%
phat_nogym * (1-phat_nogym) * betahat[3]
#same as logitFun(X_nogym%*%betahat) * (1-logitFun(X_nogym%*%betahat)) * betahat[3]

#Don't be alarmed, this is just because of the non-linear issues
phat_gym = logitFun(X_cur%*%betahat)
phat_gym * (1-phat_gym) * betahat[3]
#same as logitFun(X_cur%*%betahat) * (1-logitFun(X_cur%*%betahat)) * betahat[3]

#Difference in predicted probabilities
phat_gym - phat_nogym

# What to do now?

#First let's get a prediction interval so we have a range of the effect
#Since the model uses a binary indicator for travelerType, let's just pick the most common category
predData           = data.frame(t(X_cur[2:7]))
colnames(predData) = names(coef(logRegFin))[2:7]
predData$travelerType = "Couples"

#Now add the other prediction: without the gym
predData[2,] = predData[1,]
predData$gym[2] = 0

#Notice how the standard error of the log-odds depends on the predicted value 
predOut = predict(logRegFin,predData,se.fit = TRUE)[1:2]
predOut

#Now convert to probabilities, notice the transformation
predictions = data.frame(scenario     = c("gym","no gym"),
                         prGoodRating = logitFun(predOut$fit),
                         lowerBound   = logitFun(predOut$fit - 1.96*predOut$se.fit), #Use 1.96 as a close approximation
                         upperBound   = logitFun(predOut$fit + 1.96*predOut$se.fit))
predictions = predictions %>% mutate_at(vars(-1),round,2)
predictions

#Notice the confidence intervals overlap: it is possible that keeping or removing the gym will have no effect

#Back to slides

## IOWA HOUSING PRICES --------------------------------------------------------
#https://towardsdatascience.com/understanding-the-bias-variance-tradeoff-165e6942b229

house = read.csv("data/IowaHousing.csv",stringsAsFactors = FALSE)

#Check out dependent variable
hist(house$SalePrice)

#Try the log
hist(log(house$SalePrice))

#Some data cleaning (not too important for now)
house = house %>%
  mutate(
    logSalePrice = log(SalePrice),
    Alley        = replace_na(Alley,'None'),
    BsmtQual     = replace_na(BsmtQual,'NoBasement'),
    BsmtExposure = replace_na(BsmtExposure,'NoBasement'),
    PoolQC       = replace_na(PoolQC,'NoPool'),
    Fence        = replace_na(Fence,'NoFence'),
    GarageType   = replace_na(GarageType,'NoGarage'),
    GarageCond   = replace_na(GarageCond,'NoGarage'),
    GarageArea   = replace_na(GarageArea,0),
    GarageCars   = replace_na(GarageCars,0),
    LotFrontage  = replace_na(LotFrontage,0),
    GrLivArea    = NULL
    ) %>% 
  select(-c('SalePrice','MSSubClass','Id','MSZoning','MiscFeature'))

#Evaluating different methods

#For illustrative purposes, I'll only consider numerical columns without NA

house = select_if(house,is.numeric) %>% filter(complete.cases(.))

#OLS
ols = lm(logSalePrice ~ .,house)
mean(ols$residuals^2) #MSE

#Regression Tree
#see here for more information: https://www.statmethods.net/advstats/cart.html
library(rpart)
regTree = rpart(logSalePrice ~ .,house)
yhat    = predict(regTree)
mean((house$logSalePrice - yhat)^2)
summary(regTree)

#Random Forest
library(randomForest)
rndForest = randomForest(logSalePrice ~ .,house)
yhat =  predict(rndForest)
mean((house$logSalePrice - yhat)^2)

#Neural Nets
library(neuralnet)
nn = neuralnet(logSalePrice~.,data=house,hidden = 5)
plot(nn)
yhat = predict(nn,newdata = house)
mean((house$logSalePrice - yhat)^2)

#Extreme-Gradient Boosting
library(xgboost)
xgbX = as.matrix(house %>% select(-logSalePrice))
xgb = xgboost(data=xgbX,
              label = as.matrix(house$logSalePrice),
              nrounds = 25)
yhat = predict(xgb,newdata=xgbX)
mean((house$logSalePrice - yhat)^2)

#CROSS-VALIDATION APPROACHES ----------------------------

#Validation Set
n = nrow(house)
set.seed(1);train_ind = sample(1:n,size = round(n*.9)) #90% train, 10% test

house_train = house[train_ind,]
house_test  = house[-train_ind,]

#OLS
ols  = lm(logSalePrice ~ LotArea,house_train)
yhat = predict(ols,house_test)
mean((house_test$logSalePrice - yhat)^2)

# Leave-One-Out and K-Folds
library(boot)
ols_cv = glm(logSalePrice ~ LotArea,data=house)

#leave one out (default):
#delta is the cv estimate of prediction error
cv.glm(house,ols_cv)$delta[1]     

#K-Fold
cv.glm(house,ols_cv,K=5)$delta[1]
cv.glm(house,ols_cv,K=10)$delta[1]

