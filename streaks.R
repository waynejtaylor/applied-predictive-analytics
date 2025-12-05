library(tidyverse)
games = data.frame(id = 1:5,
                   home = c("a","b","a","a","a"),
                   away = c("b","a","b","b","b"),
                   homeScore = c(1,2,3,5,6),
                   awayScore = c(10,6,2,7,8))

games = games %>% mutate(homeWin = if_else(homeScore > awayScore,1,0))

homegames = games %>% 
  select(id,home,homeWin) %>%
  rename(team  = home,win = homeWin)

awaygames = games %>% 
  mutate(awayWin = abs(1-homeWin)) %>%
  select(id,away,awayWin) %>%
  rename(team  = away, win = awayWin)

allgames = bind_rows(homegames,awaygames) %>% arrange(team,id)

allgames$streak    = NA
allgames$streak[1] = allgames$win[1]
for(i in 2:nrow(allgames)) {
  if(allgames$win[i] == 0 | (allgames$team[i] != allgames$team[i-1])) {
    allgames$streak[i] = 0
  } else {
    allgames$streak[i] = allgames$streak[i - 1] + 1
  }
}

allgames
