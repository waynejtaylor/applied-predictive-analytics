#This is ran in R first:
#https://rstudio.github.io/reticulate/
#install.packages("reticulate") ran in R first
#library('reticulate)
#py_install("pyreadr")
#py_install("numpy")
#py_install('sklearn',pip=TRUE) #didn't work
#py_install('pandas')
#py_install("scikit-learn")
#py_install('statsmodels')

#To read .Rdata files
import pyreadr

#From Google: how to import .rdata in R
result = pyreadr.read_r('data/NFLgames2009to2017.Rdata') # also works for Rds
print(result.keys()) # let's check what objects we got
nfl = result['nfl'] # extract the pandas data frame for object df1

import numpy as np
import pandas as pd
from sklearn import linear_model
import statsmodels.api as sm

#1: pr(homeWin)
np.mean(nfl.homeWin)

y = np.array(nfl.homeWin)
X = np.ones(y.size).reshape(-1,1)

log_int = linear_model.LogisticRegression(fit_intercept=False)
log_int.fit(X,y)
print(log_int.coef_)

logit_model = sm.Logit(y,X).fit()
logit_model.summary()
logit_model.predict()

betahat  = logit_model.params
xb       = np.multiply(X,betahat)
phat     = np.exp(xb)/(1+np.exp(xb))

#2: 
#https://www.w3schools.com/python/python_ml_logistic_regression.asp

y  = np.array(nfl.homeWin)
df = pd.DataFrame(nfl)
X  = pd.get_dummies(df[['dow','month']])
logit_dowmonth = sm.Logit(y,X).fit()
logit_dowmonth.summary()
logit_dowmonth.predict()

#3.

df = pd.DataFrame(nfl)
df['NEhome'] = df.home == 'NE'
df['CLEhome'] = df.home == 'CLE'
df['Int'] = True

X = df[['Int','NEhome','CLEhome']]

logit_teams = sm.Logit(y,X).fit()
logit_teams.summary()

predDF = {'Int': [True, True, True],
          'NEhome': [False,True,False],
          'CLEhome': [False,False,True]}

predDF = pd.DataFrame(predDF)

logit_teams.predict(predDF)

predDF = {'Int': [True, True],
          'NEhome': [False,True],
          'CLEhome': [False,False]}

betahat = logit_teams.params
xb      = np.multiply(predDF,np.transpose(betahat))
phat    = np.exp(xb)/(1+np.exp(xb))
