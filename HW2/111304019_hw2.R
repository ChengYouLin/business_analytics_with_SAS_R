# 1131 BusinessAnalythics_Homework 2
# 111304019 統計三 林承佑

# 1.籃球投籃命中率模擬


simple_shooting_simulation <- function(num_shots, hit_rate) {
  
  set.seed(123)
  # 產生 num_shots 次的投籃結果
  shots <- sample(0:1,size=num_shots,replace=TRUE,prob=c(1-hit_rate, hit_rate))
  # 計算命中次數
  total_hits <- sum(shots)
  # 計算實際命中率
  actual_hit_rate <- total_hits / num_shots
  return(c(total_hits = total_hits, actual_hit_rate = actual_hit_rate))
}

simple_shooting_simulation(10000, 0.75)


# 2.模擬籃球系列賽

basketball_series <- function(team1_name, team2_name) {
  
  team1_scores <- c()
  team2_scores <- c()
  
  set.seed(123)
  # 計算每隊的得分
  for(i in 1:7){
    team1_scores <- c(team1_scores, sample(80:120, 1, replace = TRUE))
    team2_scores <- c(team2_scores, sample(80:120, 1, replace = TRUE))
  }
  
  # 計算每隊的勝場數
  team1_wins <- sum(team1_scores > team2_scores)
  team2_wins <- sum(team1_scores < team2_scores)
  
  # 計算每場的比分 平手則各得一分
  team1 <- 0
  team2 <- 0
  scores_ratio <- c()
  for(i in 1:7){
    if(team1_scores[i] > team2_scores[i]){
      team1 <- team1 + 1
      scores_ratio <- c(scores_ratio, paste(team1,":",team2,sep=""))
    }else if(team1_scores[i] < team2_scores[i]){
      team2 <- team2 + 1
      scores_ratio <- c(scores_ratio, paste(team1,":",team2,sep=""))
    }else{
      team1 <- team1 + 1
      team2 <- team2 + 1
      scores_ratio <- c(scores_ratio, paste(team1,":",team2,sep=""))
    }
    
    if (team1 == 4 || team2 == 4) {
      break
    }
  }
  
  # 顯示每場比賽的得分
  result <- data.frame(Game = paste("Game", 1:i),
                       Team1 = team1_scores[1:i], 
                       Team2 = team2_scores[1:i], 
                       Winner = ifelse(team1_scores[1:i] > team2_scores[1:i], team1_name, team2_name),
                       v.s. = scores_ratio[1:i]
  )
  print(result)
  
  # 顯示最終結果
  if (team1> team2) {
    cat(paste("\n最終結果：", team1_name, "獲勝！\n \n"))
  } else if (team1_wins < team2_wins) {
    cat(paste("\n最終結果", team2_name, "獲勝！\n \n"))
  } else {
    cat("\n最終結果：平手！\n")
  }
}

basketball_series("Team1", "Team2")

