library(mvtnorm) #to simulate correlated variables
n = 10000         #observations
z1 = rnorm(n,2,1) #first instrument
z2 = rnorm(n,6,1) #second instrument
set.seed(1);errors = rmvnorm(n,c(0,0,0),
                 sigma = matrix(c(1,.8,-.2,
                                  .8,1,.4,
                                  -.2,.4,1),3))

#check correlation with cor(errors)
epsilon   = errors[,1]
eta       = errors[,2]
gamma     = errors[,3]

beta1 = .5
beta2 = 1.2
x1 = z1 + eta
x2 = z2 + gamma

y = beta1*x1 + beta2*x2 + epsilon

#Linear regression of y against x1 and x2 alone
ols = lm(y ~ x1 + x2)
summary(ols)

#2SLS using our instrument z
stage1_1 = lm(x1 ~ z1)
xhat1   = predict(stage1_1)

stage1_2 = lm(x2 ~ z2)
xhat2   = predict(stage1_2)

stage2 = lm(y ~ xhat1 + xhat2)
summary(stage2)

summary(lm(y~xhat1))

summary(lm(y~xhat2))
