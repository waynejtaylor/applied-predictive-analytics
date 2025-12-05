alpha = c(4,8,10,3)    #fixed effects
n     = length(alpha)  #individuals
t     = 10             #time periods/individual
beta  = c(10,25,35,50) #spring summer fall winter
X     = matrix(round(runif(n*t,1,4)),ncol=1) #data
sigma = .3

y  = rep(alpha,each=t)+beta[X[,1]]+rnorm(n*t,0,sigma)
id = rep(1:n,each = t)  #ID of each individual

## Fixed effects in R

reg_fe = lm(y ~ factor(id) + factor(X) - 1)
summary(reg_fe)
