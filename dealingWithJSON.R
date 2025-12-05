library(dplyr)
library(ggplot2)

movies = read.csv("HW 2/the-movies-dataset/movies_metadata.csv", stringsAsFactors = FALSE)
credits = read.csv("HW 2/the-movies-dataset/credits.csv", stringsAsFactors = FALSE)

#OPTION 0 -------
library(tidyjson)
#https://cran.r-project.org/web/packages/tidyjson/vignettes/introduction-to-tidyjson.html


crew_text = credits$crew[1]

parse_crew <- function(crew_text) {
  text <- 
    sub("\\?\\$\\?", "",    #drop the first one
        gsub("\'|\"|\\[|\\]|\\{|\\}|,", "",
             gsub("\'credit_id\':|\'department\':|\'gender\':|\'id\':|\'job\':|\'name\':|\'profile_path\':", 
                  "?$?", 
                  crew_text)
        )
    )
  
  data <- data.frame(matrix(
    trimws(unlist(
      strsplit(text, "\\?\\$\\?")
    )), 
    ncol = 7, byrow = TRUE), stringsAsFactors = FALSE)
  
  names(data) <- c("credit_id","department","gender", "id", "job", "name", "profile_path")
  
  return(data)
}


#OPTION 1 --------------
#from https://www.kaggle.com/martinellis/exploration-of-movie-roles-by-gender
#change some types 
movies$budget <- as.numeric(movies$budget)

cast_text = credits$cast[1]

#ugly code, but much faster than fromJSON
parse_cast <- function(cast_text) {
  text <- 
    sub("\\?\\$\\?", "",    #drop the first one
        gsub("\'|\"|\\[|\\]|\\{|\\}|,", "",
             gsub("\'cast_id\':|\'character\':|\'credit_id\':|\'gender\':|\'id\':|\'name\':|\'order\':|\'profile_path\':", 
                  "?$?", 
                  cast_text)
        )
    )
  
  data <- data.frame(matrix(
    trimws(unlist(
      strsplit(text, "\\?\\$\\?")
    )), 
    ncol = 8, byrow = TRUE), stringsAsFactors = FALSE)
  
  names(data) <- c("cast_id", "character", "credit_id", "gender", "id", "name", "order", "profile_path")
  data$order <- as.numeric(data$order)
  
  return(data %>% select(cast_id, gender, id, name, order))
}

num_batches <- 50
batch_interval <- ceiling(nrow(credits) / num_batches)
batch_brackets <- 0:num_batches * batch_interval
batch_brackets[num_batches+1] <- nrow(credits)
batch_brackets[1] <- 1

cast_data <- data.frame()
for(b_i in 1:num_batches){
  
  batch_data <- data.frame()
  for(b2_i in batch_brackets[b_i]:(batch_brackets[b_i+1]-1)){
    #print(b2_i)
    this_cast <- parse_cast(credits$cast[b2_i])
    if(nrow(this_cast) > 0){
      this_cast$movie_id <- as.character(credits$id[b2_i])
      batch_data <- rbind(batch_data, this_cast)
    }
  }
  cast_data <- rbind(cast_data, batch_data)
  #print(paste0("    done batch ", b_i))
}

cast_data_plus <- 
  left_join(cast_data, 
            movies %>% select(id, title, budget, revenue, vote_count, vote_average),
            by=c("movie_id" = "id"))


#OPTION 2------
library(stringr)

head(movies$genres)
gen = movies$genres

output = data.frame(row = NA, id = NA, genre = NA)

#for row i of the data
for(i in 1:length(gen)){ #length(gen) for full data
  
  geni = gen[i] #extract the i'th row and save as geni
  
  if(str_count(geni) != 2){
    matchi = str_locate_all(geni,"('name': ')(.*?)('\\})")[[1]] #find the start/stop points 
    matchiID = str_locate_all(geni,"('id':)(.*?)('name':)")[[1]] #find the start/stop points 
    
    if(nrow(matchi) != nrow(matchiID)){
      outputi$id    = -1
      outputi$genre = "error"
    } else {
      #within each row, look at the k'th match, of which there will be dim(matchi)[1] matches to consider
      K = dim(matchi)[1]
      outputi = data.frame(row = rep(i,K),id = rep(NA,K), genre = rep(NA,K))
      
      for(k in 1:K){
        # print(str_sub(geni,matchi[k,1]+9,matchi[k,2]-2))
        outputi$id[k]    = as.numeric(str_sub(geni,matchiID[k,1]+6,matchiID[k,2]-9))
        outputi$genre[k] = str_sub(geni,matchi[k,1]+9,matchi[k,2]-2)
      }
    }
    
    output = bind_rows(output,outputi)
  }
  print(i)
}
