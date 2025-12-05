set.seed(1)
n = 1000
beta = c(2.5,.5,-.3)
X    = cbind(1,round(runif(n)),round(runif(n)))
lambda = exp(X%*%beta)
y = rpois(n,lambda)
hist(y)

disney = data.frame(waitMinutes = y,weekend = X[,2],fastpass = X[,3])
save(disney,file="data/disney.Rdata")
