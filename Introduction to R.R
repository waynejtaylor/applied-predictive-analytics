## INTRODUCTION TO R ##

# This program is meant to introduce some of the very basics of R to get you up and running for class examples
# You might be thinking: great, another obscure piece of software that I will never use in the real world
# But you are mistaken! Just Google it - many analysts and academics use R for their analysis needs
# As I will mention in class, the point of using R is two-fold:
  # 1) Give you a chance to develop a skill that can be remarkably valuable during job applications and your career
  # 2) Demonstrate the concepts from class in a different way - the best way to learn statistics is to put the equationst to work!
# So be patient, work slowly, and try to comfortable with the unknown

# USING THIS PROGRAM
# This is meant to be read from top to bottom, by "stepping through" each line of code
# To "step through the code", put the cursor at the start of the line click "Run"
# Or use "Ctrl+ENTER" in Windows or "Command+ENTER" in Mac.
# Note that this will run the next line of EXECUTABLE code, so it will skip the comments (the green lines with a "#" in front)
# To execute the entire program, click "Source" (not recommended right now until you understand what is happening)

# 0 STORING AND ACCESSING DATA ----------------------

# There are many ways that R stores data
# Two very common ones are "vectors" and "data frames"

#VECTORS
# A vector is simply a one-dimensional (think one column) of numbers
# Let's start by assigning a number to a variable

x = 4

# What we just did was store the value of 4 into a variable named "x"
# Now we can maniupulate that variable as if it were a number
# Check your Console for the output
x+2
x*2
x^2
x/2

# It is important to assign variables because it allows us to generalize the code
# For very complex code, rather than change out all of the numbers,
# just reassign different numbers to the variable and run the rest of the program as ususal

# To assign multiple numbers to a vector, use the c() function
x = c(4,5)

# If you ever want to know what a function does, just put a "?" in front
# of the function and a help file will open
# Obviously, this shouldn't be a part of your program, but rather it should
# be ran in the "Console" window during program development
?c()

#Think of the Console as where you go to double check things before adding it to your program
#It is kind of like a "rough draft" area to make sure a line of code will do what you think it should

# Now the variable "x" has two "elements": the number 4 and the number 5
# We can still do basic operators on this vector, it will simply
# perform the operations "element-wise", or each element at a time
x+2
x*2
x^2
x/2

# To access an individual element, use open brackets
x[1]
x[2]
x[3] #This element does not exist, so it returns NA

# To get rid of the x object, use rm()
rm(x)
#Now the "Environment" pane should be empty again
#The "Environment" pane stores all of the objects you created

# DATA FRAMES
# Oftentimes, data will be stored in a 2 dimensional table
# Each row is an observation and each column represents a different variable
# This is typically how Excel files are structured (if you are used to them)
# In R, that structure is referred to as a "data frame"

# Suppose we have data on two variables, called "x" and "y"
x = c(4,3,7,7,9,10,6)
y = c(20,12,12,56,86,78,45)

# We can consolidate the data into a data frame named df
df = data.frame(xCol=x,yCol=y)

# This says create a data frame called "df" with a column named "xCol" which has data "x" 
# and a column named "yCol" which has data "y"
df

#To access elements, we can still use brackets, this time with both a row and column reference
df[1,2] #1st row, 2nd column
df[5,1] #5th row, 1st column

# Note that for very large data frames (or vectors), sometimes we want to see just the top
# of the data frame to quickly spot check the column names or to make sure columns
# are calculating correctly. We can use head() or tail() to display the first or last few rows
head(df) #default is 6 rows, so in our data the last row is hidden
tail(df)
head(df,n=2) #Read the help file to see other options: ?head()

# We can also access the entire row or column by leaving that reference blank
df[1,] #first row, all columns
df[,2] #second column, all rows

# We can also use the name of the column too:
df$xCol    #Give the entire column named "xCol"
df$xCol[1] #Give the first element from the column named "xCol"

# To access many elements at a time, simply put the references in as a vector of numbers
x[c(1,5,6)] #accesses the 1st, 5th, and 6th elements of the object x

# Sometimes it is easier to create a vector that's sole purpose is to provide the index of another vector
ind = c(1,5,6) #a vector containing the numbers 1, 5, and 6
x[ind]         #x now returns the 1st, 5th, and 6th elements of x

# 1 SAVING R FILES AND WORKSPACES -------------------

# At this point, we will work through how to save your work
# IMPORTANT: while it may be slightly non-intuitive the first time you do this
# it is important to note that R treats the "R Script" (a ".R" extension) SEPARATELY from
# the "Workspace" (which has ".Rdata" extension).

# This keeps the "processing" of the data (the R Script) distinct from the data itself (the R Workspace)

# The R Script is what you are reading now - it is called "Introduction to R.R"
# To save any changes to this, simply click the "Save" icon at the top of the file (to the left of the "Source on Save" checkbox)
# This will save a copy into the current "working directory"
# This usually is the folder where you saved and opened the .R file
# You can find the working directory by running getwd()
getwd()

# The Workspace is the collection of all of the created objects in the "Environment" tab
# If no modifications have been done to the code, we should have df, ind, x, and y
# To save the workspace click on the "Save" icon under the "Environment" tab (usually at the top right of R Studio)
# Or, using code run save.image()
save.image("introductionData.Rdata")

# Now you have a snapshot of the Environment, so there is no need to rerun the code to get to this point
# This makes more sense if you have very complicated programs that take awhile to construct certain objects

# To load the data back in, open the file from within R Studio or run
load("introductionData.Rdata")

######################## CONGRATULATIONS! YOU ARE NOW AN R PROGRAMMER! ########################

# If you stuck with it this far, you are already leaps ahead of most other graduate students
# Just remember, start slowly and realize that it takes time and practice when learning something new
# If it doesn't make sense, start from where it did make sense and just keep working at it
# Of course, there is always your friends, Google, and me to assist too
# If it makes you feel any better, I still need to check Google on how to do certain things in R
# But for now just start getting used to the environment and get comfortable manipulating data
# R can do a million things, but we have to walk before we can run
# Great job!