Advertising = read.csv("data/Advertising.csv")

adModel = lm(sales~TV+radio,Advertising[1:10,])
summary(adModel)

#Confirm with t-dist
radioStats = summary(adModel)$coefficients[3,] #pulls the third row of the summary
radioStats
radioEst   = radioStats[1]
radioSE    = radioStats[2]
radiotVal  = radioStats[3]
radiopVal  = radioStats[4]

#What is the probability of something more extreme than our estimate if the truth is 0:
(1-pt((radioEst-0)/radioSE,df=7))*2
(1-pt(radiotVal,df=7))*2

#If that line is confusing, build it up:
pt((radioEst-0)/radioSE,df=7)   #area to the LEFT of our point of interest in the standardized distribution
1-pt((radioEst-0)/radioSE,df=7) #area to the RIGHT of our point of interest in the standardized distribution (ie more extreme) 
(1-pt((radioEst-0)/radioSE,df=7))*2 #multiply by 2 to get both extremes (greater than or less than something more extreme than our estimate)

#This will be different from the normal distribution
(1-pnorm(radioEst/radioSE))*2
(1-pnorm(radioEst,mean=0,sd=radioSE))*2 #the normal distribution has a mean and sd parameter, this is the same thing

#But converges if the sample is large
(1-pt((radioEst-0)/radioSE,df=1000))*2   #Closer to pnorm
(1-pt((radioEst-0)/radioSE,df=100000))*2 #Closer still

#Now that you know the SE, you can do more interesting hypotheses:

#What is the probability that the population radio coefficient is greater than .10?
#Find the area to the right of .05 given our mean and SE estimate from the model:

#What is the null hypothesis: that the truth = .05
#What is the alternative hypothesis: that the estimate is greater than .05
1-pt((radioEst - .05)/radioSE,df=7)
