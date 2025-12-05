#Example of where imputation goes bad.

library(mvtnorm)
n = 10000
#Intercept, Age, and Income, with a decent correlation between age and income
X = cbind(1,rmvnorm(n,c(50,100000),sigma=matrix(c(10,10000,10000,1e8),nrow=2)))
cor(X[,-1]) #correlation between age and income

beta = c(1,2,5) #population intecept, age, and income coefficient
y = X%*%beta + rnorm(n)
summary(lm(y~X-1))

#Now assume that some of "income" is missing

#Option 1: Income Missing at Random

keep = sample(1:n,n*.5)
summary(lm(y[keep]~X[keep,]-1))
#You'll still get the same result by just leaving out the rows with missing income.

#now use mean imputation on income
income_mean = mean(X[keep,3])
X_meanimp1 = X
X_meanimp1[-keep,3] = income_mean #convert all missing incomes to the mean

#Income is biased down, age is biased up to offset mean imputation
summary(lm(y~X_meanimp1-1))


#Option 2: Income not Missing at Random: Higher Incomes More Likely to be Missing
#This is just me getting a higher probability of missing with higher incomes
xb = ((X[,3]-mean(X[,3]))/sd(X[,3]))
missingProb = exp(xb)/(1+exp(xb));summary(missingProb)
cor(X[,3],missingProb) #higher incomes have higher probability of missing

#Even when higher incomes are more likely to be missing
#the marginal effects are still fine by just removing the full row 
keep2 = rbinom(n,1,missingProb) == 0
summary(lm(y[keep2]~X[keep2,]-1))

#Now with mean imputation
income_mean2 = mean(X[keep2,3]) #Notice this is lower than before, since higher incomes tend to be missing
X_meanimp2 = X
X_meanimp2[-keep,3] = income_mean2

#Now the coefficients are even more biased
summary(lm(y~X_meanimp2-1))

