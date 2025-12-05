#population level
n_pop = 1000000
beta  = 4
X_pop = runif(n_pop) #population data
y_pop = exp(beta*X_pop + rnorm(n_pop)) 

#our sample
n = 1000
ind = sample(1:n_pop,n)
X = X_pop[ind]
y = y_pop[ind]

out1 = lm(y~X-1)
summary(out1)
plot(out1,which=1)

out2 = lm(log(y)~X-1)
summary(out2)
plot(out2,which=1)
