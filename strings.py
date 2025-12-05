import os
import pandas as pd
import re
import numpy as np

#os.chdir("C:\\Users\\wjtaylor\\Dropbox\\SMU\\MAST 6251 Applied Predictive Analytics I\\2019_Fall_B")

#movies = pd.read_csv("HW 2\\the-movies-dataset\\movies_metadata.csv")
movies = pd.read_csv("HW 2/the-movies-dataset/movies_metadata.csv")


gen = movies[["genres"]]

len(gen)

i = 1

geni = pd.Series.to_string(gen.iloc[i])

geni = gen.iloc[i]
matches = pd.str.findall("('name': ')(.*?)('\\})",geni)

geni.str.findall("id")



re.search("id",geni)
matches = re.findall("('name': ')(.*?)('\\})",geni)
print(matches)

len(geni)

iter = re.finditer("('name': ')(.*?)('\\})",geni)
iter = re.finditer("id",geni)
indices = [m.start(0) for m in iter]
indices


str = "The rain in Spain"
x = re.findall("ai", str)
print(x)

x = np.