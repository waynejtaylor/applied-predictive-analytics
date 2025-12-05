Advertising = read.csv("data/Advertising.csv")

# 1) Is there a relationship between sales and budgets?

ad1 = lm(sales~.,Advertising)
summary(ad1)

#What does the F-stat test for?
#Yes, there is a relationship because the F-stat p-value is incredibly low

# 2) How strong is the overall relationship?

summary(ad1)
#What does the r-squared number mean?
#About 90% of the variation in sales is explained by ad spend
  
# 3) Which media is most important?
  
summary(ad1)

#TV and radio both influence sales
#The impact of an additional dollar of radio is more than 4 times effective than TV

# 4) Is the relationship linear?

library(car)
crPlots(ad1)
#X to y relationship seems pretty linear

plot(ad1,which = 1)
#But, residuals don't look great
#Answer: not really, look at residuals versus fitted values

#Maybe try log(sales)
hist(Advertising$sales)
hist(log(Advertising$sales))

ad2 = lm(log(sales)~.,Advertising)

summary(ad2)
plot(ad2,which=1) # a bit better

# 5) What about interactions?

ad3 = lm(sales~TV*radio*newspaper,Advertising)
summary(ad3)

#try a simpler model
ad4 = lm(sales~TV*radio,Advertising)
summary(ad4)

#Why is radio now significant? It's because it is highly correlated with newspaper
vif(ad3)
vif(ad4)

round(cor(Advertising),2)

# 6) Try to assess predictive accuracy using other metrics:
y    = Advertising$sales
yhat = predict(ad4)
n    = length(y)
p    = 3 #number of predictors in the model, besides the intercept

#RSS: residual sum of squares
RSS = sum((y-yhat)^2)
RSS

#note relation to r-squared
1-RSS/sum((y-mean(y))^2)

#RSE: residual standard error (same as summary(ad4))
sqrt(RSS/(n-p-1))

#MSE: mean squared error
mean((y-yhat)^2)
#or
mean(ad4$residuals^2)

#RMSE: root mean squared error
sqrt(mean((y-yhat)^2))
#or
sqrt(mean(ad4$residuals^2))

# 7) What is the problem with this data? Hint: this answer is hard.

#Endogeneity

