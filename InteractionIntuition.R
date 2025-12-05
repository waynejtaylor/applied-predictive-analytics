#y: sales, in dollars
#male: indicator for male
#discount: discount amount, in dollars

#Let's say you sell men's clothing
#You think that the effectiveness of discounts 
#is greater for males at your store (this is an interaction)

#Forget about the model or anything else for a minute
#If the interaction exists, what might your data look like?
#Here are 8 observations in the data, where each row is a sale:
salesData = data.frame(
  male     = c(1,1,1,1,0,0,0,0),   #4 males, 4 non-males
  discount = c(1,2,3,4,1,2,3,4),   #varying discounts presented, some are lower and some are higher 
  sales    = c(10,21,35,41,11,16,18,19)      #The tricky part: notice that sales increase with discount value, but at a faster rate for males
)

#Might be easier to see here:
#Sales increase as discounts increase (as expected)
#but increase at a FASTER rate for males (this is the interaction)
salesData
#   male discount sales
# 1    1        1    10
# 2    1        2    21
# 3    1        3    35
# 4    1        4    41
# 5    0        1    11
# 6    0        2    16
# 7    0        3    18
# 8    0        4    19

#Notice the coefficient on interaction is positive:
summary(lm(sales~discount*male,salesData))

#Interaction interpretation: the effectiveness of discounts is higher for males, versus non-males
