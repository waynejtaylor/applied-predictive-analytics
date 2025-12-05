n = 1000
#1=spring
seasons  = sample(1:4,n,replace=TRUE)     #randomly generate seasons
seasonsX = matrix(0,n,4)                  #create data matrix of dummy variables
for(i in 1:n) seasonsX[i,seasons[i]] = 1
X    = cbind(1,seasonsX)
beta = c(10,30,50,15,30)                  #true intercept and spring/summer/fall/winter effects   
y = X%*%beta + rnorm(n,0,1)               #note: to generate data can use all dummy variable columns


#your data:
mydata = data.frame(y=y,spring=seasonsX[,1],summer=seasonsX[,2],fall=seasonsX[,3],winter=seasonsX[,4])


#descriptive means for each season (should equal about intercept + coefficient)
mean(subset(mydata,spring==1)$y)
mean(subset(mydata,summer==1)$y)
mean(subset(mydata,fall==1)$y)
mean(subset(mydata,winter==1)$y)

#can't include k dummies for k variables
summary(lm(y~spring+summer+fall+winter,mydata)) 

#In this regression, the baseline is "winter", so the coefficients are all relative to spring
summary(lm(y~spring+summer+fall,mydata))

#Because it is relative to winter, it appears that "spring" doesn't matter, even though that is not true

#These are the "true" differences in the season betas (relative to "winter"), which should be close to our estimates
beta[2]-beta[5]
beta[3]-beta[5]
beta[4]-beta[5]

#Remove the "non-significant" spring season: note the other coefficients are still correct
summary(lm(y~summer+fall,mydata))

#Let's set a different baseline, say "summer"
summary(lm(y~spring+fall+winter,mydata))

#Notice how "spring" is now significant: that's only because we set a separate baseline

#Spring is significantly different from summer, but not winter, so it's p-value will change depending on what baseline you use