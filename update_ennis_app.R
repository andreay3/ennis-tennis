Sys.setenv(LANG = "en")
setwd("C:/Users/andreay/OneDrive - PennO365/SPR24/STAT 401/Tennis")
options(dplyr.summarise.inform = FALSE)
library(dplyr)
library(ggplot2)
library(stringr)
library(reshape2)
library(tidyverse)
library(tidyr)
library(corrplot)
library(car)
library(data.table)
library(lmtest)

# ggplots on or not?
ggplots_on <- FALSE
# Switch to turn on/off using whole dataset
include_all_years <- TRUE
# Surface type: only 1 on at a time, otherwise default all in use
carpet <- FALSE
clay <- FALSE
grass <- FALSE
hard <- FALSE
# Player of interest: show player improvement over time, otherwise set to ""
player_of_interest <- "" # Needs to be empty if agg==TRUE
# Aggregate players? Show ATP league aggregate improvement over time (TRUE), or rank players (FALSE)
agg <- FALSE
# Do TTM calcs?
do_TTM_calcs <- FALSE

##### SHINY CONTROLS #####
shiny_skills <- FALSE
shiny_improvement <- FALSE
shiny_rally <- FALSE

# Import match-by-match data
df=read.csv("atp_matches_2020_v1.csv", header=TRUE)

# Winner serve skill  = (w_1stWon + w_2ndWon) / w_svpt
# Winner return skill = Pts won not on serve / Pts not played on serve
#                     = Loser's points lost while on serve / l_svpt
#                     = (l_svpt - l_1stWon - l_2ndWon) / l_svpt
# Winner return skill + Loser serve skill = 1
# Loser return skill + winner serve skill = 1
df=df %>% select(c(winner_id, winner_name, w_svpt, w_1stWon, w_2ndWon, 
                   loser_id, loser_name, l_svpt, l_1stWon, l_2ndWon))

# Calculate serve/return skill for both winners and losers of each match
df$wss=(df$w_1stWon + df$w_2ndWon) / df$w_svpt
df$wrs=(df$l_svpt - df$l_1stWon - df$l_2ndWon)/ df$l_svpt
df$lss=(df$l_1stWon + df$l_2ndWon) / df$l_svpt
df$lrs=(df$w_svpt - df$w_1stWon - df$w_2ndWon)/ df$w_svpt

# Split df into winners and losers df's, rename columns to be generic
df_winners=df %>% select(c(winner_id, winner_name, wss, wrs))
df_losers=df %>% select(c(loser_id, loser_name, lss, lrs))
colnames(df_winners)=c("player_id", "player_name", "ss", "rs")
colnames(df_losers)=c("player_id", "player_name", "ss", "rs")

# Vertically concatenate winner/loser df's into 1 dataset
df_sr=rbind(df_winners[, c("player_id", "player_name", "ss", "rs")], df_losers[, c("player_id", "player_name", "ss", "rs")])

# Compute average serve/return skill per player (across all matches in the 2020 season - surfaces, tournaments, etc.)
ss_avg=df_sr %>%
  group_by(player_name) %>%
  summarise(ss_avg = mean(ss, na.rm = TRUE))
rs_avg=df_sr %>%
  group_by(player_name) %>%
  summarise(rs_avg = mean(rs, na.rm = TRUE))

player_appearances=df_sr %>%
  filter(!is.na(ss) & !is.na(rs)) %>%
  group_by(player_name) %>%
  summarise(count = n())
colnames(player_appearances)=c("player_name", "appearances")

# Merge serve/return skill by player name, compute total skill = serve skill + return skill
sr=merge(ss_avg, rs_avg, by = "player_name")
sr=merge(sr, player_appearances, by = "player_name")
sr=na.omit(sr)
sr$tot=sr$ss_avg + sr$rs_avg
sr=sr[order(-sr$tot), ]
sr=sr %>% filter(appearances >= 30)

# Plot avg serve/return skill of top 50 players(by total skill) in 2020
ggplot(sr[1:50, ], aes(x = ss_avg, y = rs_avg, label = player_name, size=appearances)) +
  geom_point(color = "lightblue", alpha = 0.7) +
  geom_text(vjust = 1, hjust = 1, color="black") +  # Adjust label position
  labs(title = "Average serve/return skill of top 50 players in 2020",
       x = "avg serve skill",
       y = "avg return skill",
       size = "num appearances")

# Import point-by-point data
df_pts=read.csv("charting-m-points-2020s_v1.csv", header=TRUE)
df_pts2=read.csv("charting-m-points-2010s_v1.csv", header=TRUE)
df_pts3=read.csv("charting-m-points-to-2009_v1.csv", header=TRUE)
df_pts <- df_pts %>% mutate(TbSet = as.integer(TbSet)) %>% mutate(rallyCount = as.integer(rallyCount))
df_pts2 <- df_pts2 %>% mutate(TbSet = as.integer(TbSet)) %>% mutate(rallyCount = as.integer(rallyCount))
df_pts3 <- df_pts3 %>% mutate(TbSet = as.integer(TbSet)) %>% mutate(rallyCount = as.integer(rallyCount))
if (include_all_years) { # Switch to turn on/off using whole dataset
  df_pts <- bind_rows(df_pts, df_pts2, df_pts3)
}
df_metadata=read.csv("charting-m-matches_v1.csv", header=TRUE)

# Clean Player names for trailing spaces and <a0>
df_metadata$Player.1 <- iconv(df_metadata$Player.1, from = "ISO-8859-1", to = "UTF-8") # https://stackoverflow.com/questions/76680882/unable-to-translate-to-a-wide-string
df_metadata$Player.2 <- iconv(df_metadata$Player.2, from = "ISO-8859-1", to = "UTF-8") # ERROR FIX: unable to translate '...' to a wide string; cleans "Alexander Shevchenko<a0><a0>"
df_metadata$Player.1 <- gsub("<a0><a0>", "", df_metadata$Player.1)
df_metadata$Player.2 <- gsub("<a0><a0>", "", df_metadata$Player.2)
df_metadata$Player.1 <- sub("\\s+$", "", df_metadata$Player.1) # Clean trailing spaces from string
df_metadata$Player.2 <- sub("\\s+$", "", df_metadata$Player.2)

df_pts=merge(df_pts, df_metadata, by="match_id")
df_pts=df_pts %>%
  filter(!is.nan(rallyCount))
df_pts$rallyCount=as.numeric(df_pts$rallyCount)
df_pts=df_pts %>%
  mutate(X2ndIn = ifelse(is.na(X2ndIn), 0, X2ndIn))
hist(df_pts$rallyCount, xlim = c(0, 15), breaks=30)

# Clean surface types
df_pts$Surface <- tolower(df_pts$Surface)
df_pts$Surface <- str_replace(df_pts$Surface, ".*clay.*", "clay")
df_pts$Surface <- str_replace(df_pts$Surface, ".*carpet.*", "carpet")
df_pts$Surface <- str_replace(df_pts$Surface, ".*grass.*", "grass")
df_pts$Surface <- str_replace(df_pts$Surface, ".*hard.*", "hard")
df_pts <- df_pts %>%
  filter(!grepl("indoor", Surface, ignore.case = TRUE) & Surface != "")

# Filter by surface if needed
if (sum(carpet, clay, grass, hard) > 1) {
  stop("Error: Only 1 surface can be TRUE at a time. Set everything FALSE to inclue all surfaces.")
}
if (carpet) {
  df_pts=df_pts %>% filter(Surface == "carpet")
} else if (clay) {
  df_pts=df_pts %>% filter(Surface == "clay")
} else if (grass) {
  df_pts=df_pts %>% filter(Surface == "grass")
} else if (hard) {
  df_pts=df_pts %>% filter(Surface == "hard")
}

# Assign one-hot encoding for point type
df_pts=df_pts %>%
  mutate(a=ifelse((X1stIn == 1 & isAce == TRUE) | (X1stIn == 1 & rallyCount == 1), 1, 0)) %>%
  mutate(b=ifelse(X1stIn == 1 & rallyCount == 2, 1, 0)) %>%
  mutate(c=ifelse(X1stIn == 1 & rallyCount >= 3 & (rallyCount %% 2) == 1, 1, 0)) %>%
  mutate(d=ifelse(X1stIn == 1 & rallyCount >= 4 & (rallyCount %% 2) == 0, 1, 0)) %>%
  mutate(e=ifelse((X2ndIn == 1 & isAce == TRUE) | (X2ndIn == 1 & rallyCount == 1), 1, 0)) %>%
  mutate(f=ifelse(X2ndIn == 1 & rallyCount == 2, 1, 0)) %>%
  mutate(g=ifelse(X2ndIn == 1 & rallyCount >= 3 & (rallyCount %% 2) == 1, 1, 0)) %>%
  mutate(h=ifelse(X2ndIn == 1 & rallyCount >= 4 & (rallyCount %% 2) == 0, 1, 0)) %>%
  mutate(i=ifelse((isDouble == TRUE) | (X1stIn == 0 & X2ndIn == 0), 1, 0))

# Check if all point types accounted for  
df_pts$check=df_pts$a + df_pts$b + df_pts$c + df_pts$d + df_pts$e + df_pts$f + df_pts$g + df_pts$h + df_pts$i
sum(df_pts$check, na.rm=TRUE)

print_rows=df_pts %>%
  filter(check != 1) %>%
  select(X1stIn, X2ndIn, isAce, rallyCount, isDouble, check)
print(print_rows)

df_pts=df_pts %>%
  filter(check == 1) # Omit bad rows (16 total)

# Set server and returner names
df_pts=df_pts %>%
  mutate(server_name = ifelse(Svr == 1, Player.1, Player.2)) %>%
  mutate(returner_name = ifelse(Svr == 1, Player.2, Player.1))

# Assign one-hot encodings per server and returner
df_pts=df_pts %>%
  mutate(server.a = ifelse(a == 1, 1, 0)) %>%
  mutate(server.c = ifelse(c == 1, 1, 0)) %>%
  mutate(server.e = ifelse(e == 1, 1, 0)) %>%
  mutate(server.g = ifelse(g == 1, 1, 0)) %>%
  mutate(returner.b = ifelse(b == 1, 1, 0)) %>%
  mutate(returner.d = ifelse(d == 1, 1, 0)) %>%
  mutate(returner.f = ifelse(f == 1, 1, 0)) %>%
  mutate(returner.h = ifelse(h == 1, 1, 0)) %>%
  mutate(returner.i = ifelse(i == 1, 1, 0))

# Calculate total points available to be earned per player (similar to match appearances but at point level)
total_pts=c(df_pts$Player.1, df_pts$Player.2)
total_pts=table(total_pts)
total_pts=as.data.frame(total_pts)
colnames(total_pts)=c("player_name", "total_pts")

# Aggregate encodings per player
df_server_pts=df_pts %>%
  group_by(server_name) %>%
  summarize(
    sum_a = sum(server.a, na.rm = TRUE),
    sum_c = sum(server.c, na.rm = TRUE),
    sum_e = sum(server.e, na.rm = TRUE),
    sum_g = sum(server.g, na.rm = TRUE)
  )
df_returner_pts=df_pts %>%
  group_by(returner_name) %>%
  summarize(
    sum_b = sum(returner.b, na.rm = TRUE),
    sum_d = sum(returner.d, na.rm = TRUE),
    sum_f = sum(returner.f, na.rm = TRUE),
    sum_h = sum(returner.h, na.rm = TRUE),
    sum_i = sum(returner.i, na.rm = TRUE)
  )

df_server_pts=df_server_pts %>%
  rename(player_name = server_name)
df_returner_pts=df_returner_pts %>%
  rename(player_name = returner_name)

df_summary_pts=merge(df_server_pts, df_returner_pts, by="player_name")
df_summary_pts=df_summary_pts %>%
  select(player_name, sum_a, sum_b, sum_c, sum_d, sum_e, sum_f, sum_g, sum_h, sum_i)
df_summary_pts=merge(df_summary_pts, total_pts, by="player_name")
df_summary_pts=df_summary_pts %>%
  mutate(pts_earned = rowSums(select(., -player_name, -total_pts), na.rm = TRUE))

# Calculate and plot overall skill = earned pts / available pts
df_summary_pts$pts_earned_pct=df_summary_pts$pts_earned / df_summary_pts$total_pts
mean(df_summary_pts$pts_earned_pct)
median(df_summary_pts$pts_earned_pct)
hist(df_summary_pts$pts_earned_pct)
abline(v = mean(df_summary_pts$pts_earned_pct), col = "red", lwd = 2)
abline(v = median(df_summary_pts$pts_earned_pct), col = "blue", lwd = 2)

# Calculate summary statistics per player (SSS, RRR, SRA, RRA, DF)
df_summary_pts_pct <- df_summary_pts %>%
  mutate(across(starts_with("sum_"), ~./total_pts, .names = "pct_{.col}"))
df_summary_pts_pct <- df_summary_pts_pct %>%
  select(player_name,
    pct_sum_a, pct_sum_b, pct_sum_c, pct_sum_d, pct_sum_e,
    pct_sum_f, pct_sum_g, pct_sum_h, pct_sum_i, 
    pts_earned_pct, total_pts)
df_summary_pts_pct$SSS=df_summary_pts_pct$pct_sum_a + df_summary_pts_pct$pct_sum_e
df_summary_pts_pct$RRR=df_summary_pts_pct$pct_sum_b + df_summary_pts_pct$pct_sum_f
df_summary_pts_pct$SRA=df_summary_pts_pct$pct_sum_c + df_summary_pts_pct$pct_sum_g
df_summary_pts_pct$RRA=df_summary_pts_pct$pct_sum_d + df_summary_pts_pct$pct_sum_h
df_summary_pts_pct$DF=df_summary_pts_pct$pct_sum_i
df_skills=df_summary_pts_pct %>% 
  select(player_name, SSS, RRR, SRA, RRA, DF, pts_earned_pct, total_pts)
df_skills=df_skills %>%
  rename(overall_skill = pts_earned_pct)
df_skills=df_skills[order(-(df_skills$overall_skill*df_skills$total_pts)), ] # Order players by career earned pts, descending
top10byskill=head(df_skills$player_name, 10)
top100byskill=head(df_skills$player_name, 100)
top200byskill=head(df_skills$player_name, 200)
top_players_SSS <- df_skills %>%
  filter(total_pts > 1000) %>%
  arrange(desc(SSS)) %>%
  top_n(10, SSS) %>%
  select(SSS = player_name)
top_players_RRR <- df_skills %>%
  filter(total_pts > 1000) %>%
  arrange(desc(RRR)) %>%
  top_n(10, RRR) %>%
  select(RRR = player_name)
top_players_SRA <- df_skills %>%
  filter(total_pts > 1000) %>%
  arrange(desc(SRA)) %>%
  top_n(10, SRA) %>%
  select(SRA = player_name)
top_players_RRA <- df_skills %>%
  filter(total_pts > 1000) %>%
  arrange(desc(RRA)) %>%
  top_n(10, RRA) %>%
  select(RRA = player_name)
# Combine top players from all ranking methods
combined_top_players <- cbind(top_players_SSS, top_players_RRR, top_players_SRA, top_players_RRA)
# Export the combined dataframe to a CSV file
write.csv(combined_top_players, "combined_top_players.csv", row.names = FALSE)

# Plot serve/return skills; serve-serve/serve-rally skills, etc.
corrplot(cor(df_skills[, c("SSS", "RRR", "SRA", "RRA", "DF")]), method = "color", addCoef.col = "black")
write.csv(df_skills, "df_skills.csv", row.names = FALSE)

# Plots with all players, with line of best fit
if(ggplots_on) {
  ggplot(df_skills, aes(x = SSS, y = RRR, size = total_pts)) +
    geom_point(color = "blue", alpha = 0.7) +
    geom_smooth(method = "lm", se = TRUE, color = "red", size = 1) +
    #geom_text(aes(label = player_name), vjust = 1, hjust = 1, color = "black") +
    labs(title = "SSS vs. RRR all-time",
         x = "SSS",
         y = "RRR",
         size = "total pts played")
  
  ggplot(df_skills, aes(x = SRA, y = RRA, size = total_pts)) +
    geom_point(color = "blue", alpha = 0.7) +
    geom_smooth(method = "lm", se = TRUE, color = "red", size = 1) +
    #geom_text(aes(label = player_name), vjust = 1, hjust = 1, color = "black") +
    labs(title = "SRA vs. RRA all-time",
         x = "SRA",
         y = "RRA",
         size = "total pts played")
  
  ggplot(df_skills, aes(x = SSS, y = SRA, size = total_pts)) +
    geom_point(color = "blue", alpha = 0.7) +
    geom_smooth(method = "lm", se = TRUE, color = "red", size = 1) +
    #geom_text(aes(label = player_name), vjust = 1, hjust = 1, color = "black") +
    labs(title = "SSS vs. SRA all-time",
         x = "SSS",
         y = "SRA",
         size = "total pts played")
  
  ggplot(df_skills, aes(x = RRR, y = RRA, size = total_pts)) +
    geom_point(color = "blue", alpha = 0.7) +
    geom_smooth(method = "lm", se = TRUE, color = "red", size = 1) +
    #geom_text(aes(label = player_name), vjust = 1, hjust = 1, color = "black") +
    labs(title = "RRR vs. RRA all-time",
         x = "RRR",
         y = "RRA",
         size = "total pts played")
  
  # Original plots of top 100 players
  
  ggplot(df_skills[1:100, ], aes(x = SSS, y = RRR, label = player_name, size=total_pts)) +
    geom_point(color = "skyblue", alpha = 0.7) +
    geom_text(vjust = 1, hjust = 1, color="black") +  # Adjust label position
    labs(title = "SSS vs. RRR of top 50 players all-time",
         x = "SSS",
         y = "RRR",
         size = "total pts played")
  
  ggplot(df_skills[1:100, ], aes(x = SRA, y = RRA, label = player_name, size=total_pts)) +
    geom_point(color = "skyblue", alpha = 0.7) +
    geom_text(vjust = 1, hjust = 1, color="black") +  # Adjust label position
    labs(title = "SRA vs. RRA of top 50 players all-time",
         x = "SRA",
         y = "RRA",
         size = "total pts played")
  
  ggplot(df_skills[1:100, ], aes(x = SSS, y = SRA, label = player_name, size=total_pts)) +
    geom_point(color = "skyblue", alpha = 0.7) +
    geom_text(vjust = 1, hjust = 1, color="black") +  # Adjust label position
    labs(title = "SSS vs. SRA of top 50 players all-time",
         x = "SSS",
         y = "SRA",
         size = "total pts played")
  
  ggplot(df_skills[1:100, ], aes(x = RRR, y = RRA, label = player_name, size=total_pts)) +
    geom_point(color = "skyblue", alpha = 0.7) +
    geom_text(vjust = 1, hjust = 1, color="black") +  # Adjust label position
    labs(title = "RRR vs. RRA of top 50 players all-time",
         x = "RRR",
         y = "RRA",
         size = "total pts played")
  
  # Graph stacked barcharts of skill breakdowns of best players in 2020s, total and normalized to 100%
  df_skills_barchart=df_skills[1:50, ] %>% 
    select(c(player_name, SSS, RRR, SRA, RRA))
  df_skills_barchart_1=reshape2::melt(df_skills_barchart, id.vars = "player_name")
  
  ggplot(df_skills_barchart_1, aes(x = player_name, y = value, fill = variable)) +
    geom_bar(stat = "identity") +
    labs(title = "Skill breakdown of top 50 players all-time, by pts earned %",
         x = "Player",
         y = "Skill") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))
  
  df_skills_barchart_2=df_skills_barchart
  df_skills_barchart_2$sum=df_skills_barchart_2$SSS + df_skills_barchart_2$RRR + df_skills_barchart_2$SRA + df_skills_barchart_2$RRA
  df_skills_barchart_2$SSS=df_skills_barchart_2$SSS / df_skills_barchart_2$sum
  df_skills_barchart_2$RRR=df_skills_barchart_2$RRR / df_skills_barchart_2$sum
  df_skills_barchart_2$SRA=df_skills_barchart_2$SRA / df_skills_barchart_2$sum
  df_skills_barchart_2$RRA=df_skills_barchart_2$RRA / df_skills_barchart_2$sum
  df_skills_barchart_2=df_skills_barchart_2 %>% 
    select(c(-sum))
  
  df_skills_barchart_2=reshape2::melt(df_skills_barchart_2, id.vars = "player_name")
  
  ggplot(df_skills_barchart_2, aes(x = player_name, y = value, fill = variable)) +
    geom_bar(stat = "identity") +
    labs(title = "Skill breakdown of top 50 players all-time, out of 100%",
         x = "Player",
         y = "Skill") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))
}


# Function: Calculates server advantage when serving from rallyCount data
#   Input:  df with columns server_name, rallyCount, Date (haven't grouped by rallyCount yet, still raw point data)
#           sr = s if server, r if returner
#   Output: df with columns server_name, sa_server_total  (scaled server advantage when serving, summed over all rallyCounts over the year)
sa_scaled_process <- function(df) {
  if (agg) {
    df <- df %>%
      group_by(rallyCount) %>% 
      summarize(count = n()) %>% 
      complete(rallyCount = 0:40, fill = list(count = 0)) %>% # Fill missing rallyCount counts with 0
      mutate(proportion = count / sum(count), # Calculate the prob of each rallyCount per player
             cdf_leq = cumsum(proportion)) %>% # Calculate the cdf of rallyCount per player
      mutate(cdf_l = lag(cdf_leq, default = 0)) %>% 
      mutate(proportion_lag = lag(proportion, default = 0)) %>% 
      mutate(win_lose = proportion / (1-cdf_l + proportion_lag)) %>% # Calculate Pr(Win/lose next shot | Made it to current shot)
      mutate(win_lose_diff = win_lose - lead(win_lose, default=0)) %>% # Calculate deltas in win-loss probability between adjacent shots
      mutate(sa = ifelse(rallyCount %% 2 != 0, win_lose_diff, win_lose_diff * -1)) %>%  # Calculate server advantage
      mutate(sa_scaled = sa * proportion) %>% 
      filter(count >= 30) %>% 
      summarize(sa_total = sum(sa_scaled, na.rm = TRUE))
    
    return(df)
  }
  
  df <- df %>%
    group_by(name, rallyCount) %>% 
    summarize(count = n())
  
  # Make the cdf
  df <- df %>%
    group_by(name) %>% 
    complete(rallyCount = 0:40, fill = list(count = 0)) %>% # Fill missing rallyCount counts with 0
    mutate(proportion = count / sum(count), # Calculate the prob of each rallyCount per player
           cdf_leq = cumsum(proportion)) %>% # Calculate the cdf of rallyCount per player
    mutate(cdf_l = lag(cdf_leq, default = 0)) %>% 
    mutate(proportion_lag = lag(proportion, default = 0)) %>% 
    mutate(win_lose = proportion / (1-cdf_l)) %>% # Calculate Pr(Win/lose next shot | Made it to current shot)
    mutate(win_lose_diff = win_lose - lead(win_lose, default=0)) %>% # Calculate deltas in win-loss probability between adjacent shots
    mutate(sa = ifelse(rallyCount %% 2 != 0, win_lose_diff, win_lose_diff * -1)) %>%  # Calculate server advantage
    mutate(sa_scaled = sa * proportion)
  
  if (player_of_interest != "" | do_TTM_calcs) {
    df <- df %>% 
      filter(count >= 30) %>% 
      summarize(sa_total = sum(sa_scaled, na.rm = TRUE), .groups = "drop")
  }
  
  df <- df[df$name != "", ]
  
  return(df)
}

# Clean rallyCount data for servers
df_server_rally01 <- df_pts %>% # Select only pts where server won on rallyCount == 1 (otherwise, includes DF - Returner can win on rallyCount == 0, 1 technically)
  filter(rallyCount %in% c(0, 1)) %>% 
  filter((rallyCount == 1 & (X1stIn == 1 | X2ndIn == 1)) | (isAce == 1)) %>%
  select(server_name, rallyCount, Date)
df_server_rally01$rallyCount <- 1
df_server_rally_DF <- df_pts %>% # Select pts where server committed a DF
  filter(rallyCount %in% c(0, 1)) %>% 
  filter(isDouble == TRUE) %>% 
  select(server_name, rallyCount, Date)
df_server_rally_DF$rallyCount <- 0 # Categorize all DFs as having rallyCount == 0
df_server_rally <- df_pts %>% # Rest of df where rallyCount != 0, 1
  filter(!rallyCount %in% c(0, 1)) %>% 
  select(server_name, rallyCount, Date)
df_server_rally <- bind_rows(df_server_rally_DF, df_server_rally01, df_server_rally) # Concatenate 3 dfs
colnames(df_server_rally) <- c("name", "rallyCount", "Date")
df_server_rally <- subset(df_server_rally, rallyCount <= 40)

##### SHINY: PLAYER IMPROVEMENT SERVING #####
if (shiny_improvement) {
  server_improvement <- list()
  for (unique_name in unique(df_server_rally$name)) {
    df_filtered <- df_server_rally %>% filter(name == unique_name)
    df_filtered$Date <- as.Date(as.character(df_filtered$Date), format = "%Y%m%d")
    df_filtered$Year <- format(df_filtered$Date, "%Y")
    df_server_rally_list <- split(df_filtered, df_filtered$Year)
    Years <- names(df_server_rally_list)
    df_sa_scaled_list <- lapply(df_server_rally_list, sa_scaled_process)
    for (i in seq_along(Years)) {
      # Add a new column 'Year' to each data frame, set to the corresponding Year
      df_sa_scaled_list[[i]]$Year <- Years[i]
    }
    df_sa_scaled_server <- do.call(rbind, df_sa_scaled_list)
    df_summary <- df_sa_scaled_server %>% 
      group_by(Year, name) %>%
      summarize(sa_server_total = sum(sa_scaled, na.rm = TRUE), .groups = 'drop')
    if (nrow(df_summary) >= 5) { # !!! Only add this player's history if they have >= 5 historical datapoints
      server_improvement[[unique_name]] <- df_summary
      print(unique_name)
    }
  }
  server_improvement <- server_improvement[sort(names(server_improvement))]
  saveRDS(server_improvement, "ennis-tennis/server_improvement.RDS")
}


# Filter rally data by player of interest if needed
if (player_of_interest != "") {
  df_server_rally <- df_server_rally %>% filter(name == player_of_interest)
}

# Convert date column into dates
df_server_rally$Date <- as.Date(as.character(df_server_rally$Date), format = "%Y%m%d")
# Extract Year and Month from Date
df_server_rally$Year <- format(df_server_rally$Date, "%Y")
# Split the df into a list of dfs based on the Year
df_server_rally_list <- split(df_server_rally, df_server_rally$Year)

# Prep for TTM calcs - split the server rally data by player name and then by year for each player
# NOTE: player_of_interest needs to be EMPTY for this to aggregate for all players
df_server_rally_all_players <- split(df_server_rally, df_server_rally$name)
df_server_rally_all_players <- lapply(df_server_rally_all_players, function(player_df) split(player_df, player_df$Year))



# df_server_rally <- df_server_rally %>% arrange(Date)
# df_list <- list()
# 
# # Loop through the DataFrame to create trailing 12-month DataFrames
# for (i in 1:(nrow(df_server_rally) - 11)) {
#   start_date <- df_server_rally$Date[i]
#   end_date <- df_server_rally$Date[i + 11]
#   print(start_date)
#   print(end_date)
#   
#   # Filter the DataFrame for the 12-month period
#   df_subset <- df_server_rally[df_server_rally$Date >= start_date & df_server_rally$Date <= end_date, ]
#   
#   # Add the subset to the list
#   df_list[[i]] <- df_subset
# }


# Create a new column representing the 12-month period
# df_server_rally$Period <- sprintf("%s-%02d", df_server_rally$Year, as.numeric(df_server_rally$Month))



# Clean rallyCount data for returners
df_returner_rally01 <- df_pts %>%
  filter(rallyCount %in% c(0, 1)) %>% 
  filter((rallyCount == 1 & (X1stIn == 1 | X2ndIn == 1)) | (isAce == 1)) %>%
  select(returner_name, rallyCount, Date)
df_returner_rally01$rallyCount <- 1
df_returner_rally_DF <- df_pts %>%
  filter(rallyCount %in% c(0, 1)) %>% 
  filter(isDouble == TRUE) %>% 
  select(returner_name, rallyCount, Date)
df_returner_rally_DF$rallyCount <- 0
df_returner_rally <- df_pts %>% 
  filter(!rallyCount %in% c(0, 1)) %>% 
  select(returner_name, rallyCount, Date)
df_returner_rally <- bind_rows(df_returner_rally_DF, df_returner_rally01, df_returner_rally)
colnames(df_returner_rally) <- c("name", "rallyCount", "Date")
df_returner_rally <- subset(df_returner_rally, rallyCount <= 40)
if (player_of_interest != "") {
  df_returner_rally <- df_returner_rally %>% filter(name == player_of_interest)
}

##### SHINY: PLAYER IMPROVEMENT RETURNING #####
if (shiny_improvement) {
  returner_improvement <- list()
  for (unique_name in unique(df_returner_rally$name)) {
    df_filtered <- df_returner_rally %>% filter(name == unique_name)
    df_filtered$Date <- as.Date(as.character(df_filtered$Date), format = "%Y%m%d")
    df_filtered$Year <- format(df_filtered$Date, "%Y")
    df_returner_rally_list <- split(df_filtered, df_filtered$Year)
    Years <- names(df_returner_rally_list)
    df_sa_scaled_list <- lapply(df_returner_rally_list, sa_scaled_process)
    for (i in seq_along(Years)) {
      # Add a new column 'Year' to each data frame, set to the corresponding Year
      df_sa_scaled_list[[i]]$Year <- Years[i]
    }
    df_sa_scaled_returner <- do.call(rbind, df_sa_scaled_list)
    df_summary <- df_sa_scaled_returner %>% 
      group_by(Year, name) %>%
      summarize(sa_returner_total = -sum(sa_scaled, na.rm = TRUE), .groups = 'drop')
    if (nrow(df_summary) >= 5) { # !!! Only add this player's history if they have >= 5 historical datapoints
      returner_improvement[[unique_name]] <- df_summary
      print(unique_name)
    }
  }
  returner_improvement <- returner_improvement[sort(names(returner_improvement))]
  saveRDS(returner_improvement, "ennis-tennis/returner_improvement.RDS")
}

df_returner_rally$Date <- as.Date(as.character(df_returner_rally$Date), format = "%Y%m%d")
df_returner_rally$Year <- format(df_returner_rally$Date, "%Y")
df_returner_rally_list <- split(df_returner_rally, df_returner_rally$Year)
df_returner_rally_all_players <- split(df_returner_rally, df_returner_rally$name)
df_returner_rally_all_players <- lapply(df_returner_rally_all_players, function(player_df) split(player_df, player_df$Year))


# Show player improvement over time
if (agg | (player_of_interest != "")) {
  # Apply the function to each dataframe in df_list
  df_sa_scaled_list <- lapply(df_server_rally_list, sa_scaled_process)
  # Combine the results into a single dataframe
  df_sa_scaled_server <- do.call(rbind, df_sa_scaled_list)
  df_sa_scaled_server <- rownames_to_column(df_sa_scaled_server, var = "year")
  # Plot barchart of server advantage when serving over the years
  ggplot(df_sa_scaled_server, aes(x = year, y = sa_total)) +
    geom_bar(stat = "identity", fill = "skyblue") +
    labs(title = "sa scaled when serving by year",
         x = "year",
         y = "sa scaled") +
    theme_minimal()
  
  # Apply the function to each dataframe in df_list
  df_sa_scaled_list <- lapply(df_returner_rally_list, sa_scaled_process)
  # Combine the results into a single dataframe
  df_sa_scaled_returner <- do.call(rbind, df_sa_scaled_list)
  df_sa_scaled_returner <- rownames_to_column(df_sa_scaled_returner, var = "year")
  # Plot barchart of server advantage when serving over the years
  ggplot(df_sa_scaled_returner, aes(x = year, y = sa_total)) +
    geom_bar(stat = "identity", fill = "skyblue") +
    labs(title = "sa scaled when returning by year",
         x = "year",
         y = "sa scaled") +
    theme_minimal()
}

if (do_TTM_calcs) {
  
  players_of_interest <- as.list(unique(df_skills$player_name))
  
  # Do TTM calculations - Server
  TTM_server_results <- list()
  
  # Iterate over each player of interest
  for (player in players_of_interest) {
    # Extract the player's data from the list
    player_rally_years <- df_server_rally_all_players[[player]]
    
    # Apply sa_scaled_process to each DataFrame in the player's data list
    sa_scaled_by_year <- lapply(player_rally_years, sa_scaled_process)
    
    # Combine the results into a single DataFrame
    df_sa_scaled_player <- do.call(rbind, sa_scaled_by_year)
    if (!is.data.frame(df_sa_scaled_player)) {
      df_sa_scaled_player <- as.data.frame(df_sa_scaled_player)
    }
    if (nrow(df_sa_scaled_player) > 0) {
      df_sa_scaled_player <- rownames_to_column(df_sa_scaled_player, var = "year")
      df_sa_scaled_player$name <- player  # Add a column for player's name
      TTM_server_results[[player]] <- df_sa_scaled_player
      print(player)
    } else {
      # Skip if there's no data for the player
      cat("Skipping player:", player, "due to no data\n")
    }
  }
  TTM_server_results_combined <- bind_rows(TTM_server_results)
  write.csv(TTM_server_results_combined, "TTM_server_results_combined.csv", row.names=FALSE)
  # TTM_server_results_combined <- read.csv("TTM_server_results_combined.csv")
  saveRDS(TTM_server_results, file = "TTM_server_results.rds")
  # TTM_server_results <- readRDS("TTM_server_results.rds")
  
  # Do TTM calculations - Returner
  TTM_returner_results <- list()
  
  for (player in players_of_interest) {
    # Extract the player's data from the list
    player_rally_years <- df_returner_rally_all_players[[player]]
    
    # Apply sa_scaled_process to each DataFrame in the player's data list
    sa_scaled_by_year <- lapply(player_rally_years, sa_scaled_process)
    
    # Combine the results into a single DataFrame
    df_sa_scaled_player <- do.call(rbind, sa_scaled_by_year)
    if (!is.data.frame(df_sa_scaled_player)) {
      df_sa_scaled_player <- as.data.frame(df_sa_scaled_player)
    }
    if (nrow(df_sa_scaled_player) > 0) {
      df_sa_scaled_player <- rownames_to_column(df_sa_scaled_player, var = "year")
      df_sa_scaled_player$name <- player  # Add a column for player's name
      TTM_returner_results[[player]] <- df_sa_scaled_player
      print(player)
    } else {
      # Skip if there's no data for the player
      cat("Skipping player:", player, "due to no data\n")
    }
  }
  TTM_returner_results_combined <- bind_rows(TTM_returner_results)
  write.csv(TTM_returner_results_combined, "TTM_returner_results_combined.csv", row.names=FALSE)
  TTM_returner_results_combined <- read.csv("TTM_returner_results_combined.csv")
  saveRDS(TTM_returner_results, file = "TTM_returner_results.rds")
  # TTM_returner_results <- readRDS("TTM_returner_results.rds")
  
  colnames(TTM_server_results_combined) <- c("year", "name", "server_sa_skill")
  colnames(TTM_returner_results_combined) <- c("year", "name", "returner_sa_skill")
  
  TTM_net_sa_skills <- merge(
    TTM_server_results_combined, 
    TTM_returner_results_combined,
    by=c("year", "name"))
  
  TTM_net_sa_skills$net_sa_skill <- TTM_net_sa_skills$server_sa_skill - TTM_net_sa_skills$returner_sa_skill
  write.csv(TTM_net_sa_skills, "TTM_net_sa_skills.csv", row.names=FALSE)
  # TTM_net_sa_skills <- read.csv("TTM_net_sa_skills.csv")
}

TTM_net_sa_skills <- read.csv("TTM_net_sa_skills.csv")

# Create the cdf per player (if agg == FALSE & player_of_interest == "")
df_server_rally <- sa_scaled_process(df_server_rally)
df_returner_rally <- sa_scaled_process(df_returner_rally)

# Rank individual players by server/returner advantage when serving
df_server_skills <- df_server_rally %>% 
  filter(count >= 30) %>% 
  summarize(sa_total = sum(sa_scaled, na.rm = TRUE))
df_returner_skills <- df_returner_rally %>% 
  filter(count >= 30) %>% 
  summarize(sa_total = sum(sa_scaled, na.rm = TRUE))
colnames(df_server_skills) = c("player_name", "sa_server_total")
colnames(df_returner_skills) = c("player_name", "sa_returner_total")
df_pts_skills <- merge(df_server_skills, df_returner_skills, by="player_name")
df_pts_skills$net_sa_skill=df_pts_skills$sa_server_total - df_pts_skills$sa_returner_total
# df_pts_skills$net_sa_skill_ratio=df_pts_skills$sa_server_total / df_pts_skills$sa_returner_total
df_skills=merge(df_skills, df_pts_skills, by="player_name")


##### SHINY: Skills Datatable #####
if (shiny_skills) {
  skills_output <- df_skills %>% 
    select(c(player_name, sa_server_total, sa_returner_total, net_sa_skill, total_pts)) %>% 
    mutate(across(c(sa_server_total, sa_returner_total, net_sa_skill), ~round(., digits = 3)))
  colnames(skills_output) <- c("player_name", "adv_serving", "adv_returning", "net_adv", "total_pts")
  skills_output$adv_returning <- -skills_output$adv_returning
  
  ATP_ranks <- read.csv("ennis-tennis/scraped_atp_ranks_20240427.csv")
  colnames(ATP_ranks) <- c("ATP_rank", "player_name", "ATP_pts")
  merged_skills_output <- merge(skills_output, ATP_ranks, by="player_name", all.x=TRUE)
  merged_skills_output$ATP_pts <- as.numeric(gsub(",", "", merged_skills_output$ATP_pts))
  merged_skills_output$ATP_rank <- as.numeric(merged_skills_output$ATP_rank)
  merged_skills_output <- merged_skills_output[order(-merged_skills_output$net_adv), ]
  
  write.csv(merged_skills_output, "ennis-tennis/skills.csv", row.names=FALSE)
}


# Add current ATP rankings
current_ATP_rankings <- read.csv("scraped_atp_ranks_20240427.csv")
colnames(current_ATP_rankings) <- c("rank", "player_name", "pts")
df_skills <- merge(df_skills, current_ATP_rankings, by="player_name", all.x=TRUE)

if (ggplots_on) {
  # Plot "efficient frontier" (bottom right is better)
  ggplot(df_pts_skills, aes(x = sa_server_total, y = sa_returner_total)) +
    geom_point(color = "blue", alpha = 0.7) +
    geom_smooth(method = "lm", se = TRUE, color = "red") +  # Add fitted line with confidence interval in red
    labs(title = "sa advantage scaled, serving vs. returning",
         x = "sa_server_total",
         y = "sa_returner_total")
  df_pts_skills$position_in_top200 <- match(df_pts_skills$player_name, top200byskill)
  ggplot(df_pts_skills[df_pts_skills$player_name %in% top200byskill, ], aes(x = sa_server_total, y = sa_returner_total, label = player_name, color=position_in_top200)) +
    geom_point(alpha = 0.7) +
    geom_text(vjust = 1, hjust = 1, color="black", size=3) +  # Adjust label position
    labs(title = "sa advantage scaled, serving vs. returning - only top 200 players",
         x = "sa_server_total",
         y = "sa_returner_total") +
    scale_color_gradient(low = "blue", high = "red", guide = "legend")
  # Only show labels on players that I pick
  ggplot(df_pts_skills[df_pts_skills$player_name %in% top200byskill, ], 
         aes(x = sa_server_total, y = sa_returner_total, label = player_name, color = position_in_top200)) +
    geom_point(alpha = 0.7) +
    geom_text(aes(label = ifelse(player_name %in% c("Roger Federer", "Pete Sampras", "Maxime Cressy", "John Isner", "Ivo Karlovic", "Carlos Alcaraz", "Novak Djokovic", "Jiri Vesely", "Sebastian Baez", "Goran Ivanisevic"), player_name, "")),
              vjust = 1, hjust = 1, color = "black", size = 3) +
    labs(title = "sa advantage scaled, serving vs. returning - only top 200 players",
         x = "sa_server_total",
         y = "sa_returner_total") +
    scale_color_gradient(low = "blue", high = "red", guide = "legend")
}

# How well does net SA skill predict pct pts earned?
plot(df_skills$net_sa_skill, df_skills$overall_skill)
ggplot(df_skills, aes(x = net_sa_skill, y = overall_skill)) +
  geom_point(color = "blue", alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  labs(title = "Net SA Skill vs. Pct Pts Earned",
       x = "Net SA Skill",
       y = "Pct Pts Earned")
# plot(df_skills$net_sa_skill_ratio, df_skills$overall_skill)
summary(lm(overall_skill ~ net_sa_skill, data=df_skills)) # Improving net_sa_skill by 1% => win_pts_percentage increases by 0.43%

# Run a naive model using ATP serve/return rankings
df_ATP_serve_ratings <- read.csv("ATP_serve_ratings.csv")
df_ATP_serve_ratings$player_name <- ifelse(df_ATP_serve_ratings$player_name == "Player Photo", lead(df_ATP_serve_ratings$player_name, n = 2), df_ATP_serve_ratings$player_name)
df_ATP_serve_ratings <- df_ATP_serve_ratings[!(seq_len(nrow(df_ATP_serve_ratings)) %% 3 == 2 | seq_len(nrow(df_ATP_serve_ratings)) %% 3 == 0), ]
df_skills <- merge(df_skills, df_ATP_serve_ratings, by="player_name")
df_ATP_return_ratings <- read.csv("ATP_return_ratings.csv")
df_ATP_return_ratings$player_name <- ifelse(df_ATP_return_ratings$player_name == "Player Photo", lead(df_ATP_return_ratings$player_name, n = 2), df_ATP_return_ratings$player_name)
df_ATP_return_ratings <- df_ATP_return_ratings[!(seq_len(nrow(df_ATP_return_ratings)) %% 3 == 2 | seq_len(nrow(df_ATP_return_ratings)) %% 3 == 0), ]
df_skills <- merge(df_skills, df_ATP_return_ratings, by="player_name")
df_ATP_up_ratings <- read.csv("ATP_under_pressure_ratings.csv")
df_ATP_up_ratings$player_name <- ifelse(df_ATP_up_ratings$player_name == "Player Photo", lead(df_ATP_up_ratings$player_name, n = 2), df_ATP_up_ratings$player_name)
df_ATP_up_ratings <- df_ATP_up_ratings[!(seq_len(nrow(df_ATP_up_ratings)) %% 3 == 2 | seq_len(nrow(df_ATP_up_ratings)) %% 3 == 0), ]
df_skills <- merge(df_skills, df_ATP_up_ratings, by="player_name")

# Convert all character string percentages to numeric form
percentage_to_numeric <- function(percentage_string) {
  as.numeric(sub("%", "", percentage_string)) / 100
}
# Apply the function to all columns in the dataframe
df_skills <- df_skills %>%
  mutate_all(~ifelse(grepl("%", .), percentage_to_numeric(.), .))

# How correlated are my advantage skill metrics vs. ATP ratings?
plot(df_skills$sa_server_total, df_skills$serve_rating)
plot(df_skills$sa_returner_total, df_skills$return_rating)

# How much better is my model at predicting win prob on a player's avg point vs. the naive ATP model?
summary(lm(overall_skill ~ serve_rating + return_rating, data=df_skills))
summary(lm(overall_skill ~ serve_rating + return_rating + net_sa_skill, data=df_skills))
summary(lm(overall_skill ~ serve_rating + return_rating + under_pressure_rating, data=df_skills))
summary(lm(overall_skill ~ serve_rating + return_rating + under_pressure_rating + net_sa_skill, data=df_skills))
# Kitchen sink approach (excludes pct_service_games_won and pct_return_games_won since multicollinear)
summary(lm(overall_skill ~ pct_1st_serve + pct_1st_serve_pts_won + pct_2nd_serve_pts_won +
             avg_aces_per_match + avg_df_per_match +
             pct_1st_serve_return_pts_won + pct_2nd_serve_return_pts_won +
             pct_break_pts_converted + pct_break_pts_saved +
             pct_tie_breaks_won + pct_deciding_sets_won, data=df_skills))
summary(lm(overall_skill ~ pct_1st_serve + pct_1st_serve_pts_won + pct_2nd_serve_pts_won +
             avg_aces_per_match + avg_df_per_match +
             pct_1st_serve_return_pts_won + pct_2nd_serve_return_pts_won +
             pct_break_pts_converted + pct_break_pts_saved +
             pct_tie_breaks_won + pct_deciding_sets_won +
             net_sa_skill, data=df_skills))

# How well does P(win pt) translate to P(win game)?
df_skills$pct_service_pts_won <- df_skills$SSS + df_skills$SRA
df_skills$pct_return_pts_won <- df_skills$RRR + df_skills$RRA + df_skills$DF
plot(df_skills$pct_service_pts_won, df_skills$pct_service_games_won)
plot(df_skills$pct_return_pts_won, df_skills$pct_return_games_won)
summary(lm(pct_service_games_won ~ pct_service_pts_won, data=df_skills))
summary(lm(pct_return_games_won ~ pct_return_pts_won, data=df_skills))

# Examine correlations in skill metrics
corrplot(cor(df_skills[, c("SSS", "RRR", "SRA", "RRA", "DF", "overall_skill", "net_sa_skill", "sa_server_total", "sa_returner_total")]), method = "color")

# Example rally statistics
df_ND_server_rally <- df_server_rally %>%
  filter(name == "Novak Djokovic")
df_JI_server_rally <- df_server_rally %>%
  filter(name == "John Isner")
df_SB_server_rally <- df_server_rally %>%
  filter(name == "Sebastian Baez")
df_ND_returner_rally <- df_returner_rally %>%
  filter(name == "Novak Djokovic")
df_JI_returner_rally <- df_returner_rally %>%
  filter(name == "John Isner")
df_SB_returner_rally <- df_returner_rally %>%
  filter(name == "Sebastian Baez")
write.csv(df_ND_server_rally, "df_ND_server_rally.csv", row.names=FALSE)

##### SHINY: RALLY STRENGTH #####
if (shiny_rally) {
  write.csv(df_server_rally, "ennis-tennis/server_rally.csv", row.names=FALSE)
  write.csv(df_returner_rally, "ennis-tennis/returner_rally.csv", row.names=FALSE)
}

if (ggplots_on) {
  # Plot prob of making it to a rallyCount (ND, JI, SB)
  ggplot() +
    geom_line(data = df_ND_server_rally, aes(x = rallyCount, y = proportion, color = "Novak Djokovic"), size = 1) +
    geom_line(data = df_JI_server_rally, aes(x = rallyCount, y = proportion, color = "John Isner"), size = 1) +
    geom_line(data = df_SB_server_rally, aes(x = rallyCount, y = proportion, color = "Sebastian Baez"), size = 1) +
    labs(title = "Pr(rallyCount == x) for Djokovic vs. Isner vs. Baez, Serving",
         x = "rallyCount",
         y = "Pr(rallyCount)",
         color = "server") +
    scale_color_manual(values = c("Novak Djokovic" = "blue", "John Isner" = "red", "Sebastian Baez" = "green")) +
    xlim(1, 15)
  ggplot() +
    geom_line(data = df_ND_returner_rally, aes(x = rallyCount, y = proportion, color = "Novak Djokovic"), size = 1) +
    geom_line(data = df_JI_returner_rally, aes(x = rallyCount, y = proportion, color = "John Isner"), size = 1) +
    geom_line(data = df_SB_returner_rally, aes(x = rallyCount, y = proportion, color = "Sebastian Baez"), size = 1) +
    labs(title = "Pr(rallyCount == x) for Djokovic vs. Isner vs. Baez, Returning",
         x = "rallyCount",
         y = "Pr(rallyCount)",
         color = "server") +
    scale_color_manual(values = c("Novak Djokovic" = "blue", "John Isner" = "red", "Sebastian Baez" = "green")) +
    xlim(1, 15)
  
  # Plot win_lose (ND, JI, SB)
  ggplot() +
    geom_line(data = df_ND_server_rally, aes(x = rallyCount, y = win_lose, color = "Novak Djokovic"), size = 1) +
    geom_line(data = df_JI_server_rally, aes(x = rallyCount, y = win_lose, color = "John Isner"), size = 1) +
    geom_line(data = df_SB_server_rally, aes(x = rallyCount, y = win_lose, color = "Sebastian Baez"), size = 1) +
    labs(title = "Pr(win_lose) for Djokovic vs. Isner vs. Baez, Serving",
         x = "rallyCount",
         y = "Pr(win_lose) = Pr(rallyCount == x) / 1-Pr(rallyCount < x)",
         color = "server") +
    scale_color_manual(values = c("Novak Djokovic" = "blue", "John Isner" = "red", "Sebastian Baez" = "green")) +
    xlim(1, 15)
  ggplot() +
    geom_line(data = df_ND_returner_rally, aes(x = rallyCount, y = win_lose, color = "Novak Djokovic"), size = 1) +
    geom_line(data = df_JI_returner_rally, aes(x = rallyCount, y = win_lose, color = "John Isner"), size = 1) +
    geom_line(data = df_SB_returner_rally, aes(x = rallyCount, y = win_lose, color = "Sebastian Baez"), size = 1) +
    labs(title = "Pr(win_lose) for Djokovic vs. Isner vs. Baez, Returning",
         x = "rallyCount",
         y = "Pr(win_lose) = Pr(rallyCount == x) / 1-Pr(rallyCount < x)",
         color = "server") +
    scale_color_manual(values = c("Novak Djokovic" = "blue", "John Isner" = "red", "Sebastian Baez" = "green")) +
    xlim(1, 15)
  
  # Plot server advantage (ND, JI, SB)
  ggplot() +
    geom_line(data = df_ND_server_rally, aes(x = rallyCount, y = sa, color = "Novak Djokovic"), size = 1) +
    geom_line(data = df_JI_server_rally, aes(x = rallyCount, y = sa, color = "John Isner"), size = 1) +
    geom_line(data = df_SB_server_rally, aes(x = rallyCount, y = sa, color = "Sebastian Baez"), size = 1) +
    labs(title = "SA for Djokovic vs. Isner vs. Baez, Serving",
         x = "rallyCount",
         y = "server advantage",
         color = "server") +
    scale_color_manual(values = c("Novak Djokovic" = "blue", "John Isner" = "red", "Sebastian Baez" = "green")) +
    xlim(1, 15)
  ggplot() +
    geom_line(data = df_ND_returner_rally, aes(x = rallyCount, y = sa, color = "Novak Djokovic"), size = 1) +
    geom_line(data = df_JI_returner_rally, aes(x = rallyCount, y = sa, color = "John Isner"), size = 1) +
    geom_line(data = df_SB_returner_rally, aes(x = rallyCount, y = sa, color = "Sebastian Baez"), size = 1) +
    labs(title = "SA for Djokovic vs. Isner vs. Baez, Returning",
         x = "rallyCount",
         y = "server advantage",
         color = "returner") +
    scale_color_manual(values = c("Novak Djokovic" = "blue", "John Isner" = "red", "Sebastian Baez" = "green")) +
    xlim(1, 15)
  
  # Plot scaled server advantage (ND, JI, SB)
  ggplot() +
    geom_line(data = df_ND_server_rally, aes(x = rallyCount, y = sa_scaled, color = "Novak Djokovic"), size = 1) +
    geom_line(data = df_JI_server_rally, aes(x = rallyCount, y = sa_scaled, color = "John Isner"), size = 1) +
    geom_line(data = df_SB_server_rally, aes(x = rallyCount, y = sa_scaled, color = "Sebastian Baez"), size = 1) +
    labs(title = "Scaled SA for Djokovic vs. Isner vs. Baez, Serving",
         x = "rallyCount",
         y = "server advantage, scaled",
         color = "server") +
    scale_color_manual(values = c("Novak Djokovic" = "blue", "John Isner" = "red", "Sebastian Baez" = "green")) +
    xlim(1, 15)
  ggplot() +
    geom_line(data = df_ND_returner_rally, aes(x = rallyCount, y = sa_scaled, color = "Novak Djokovic"), size = 1) +
    geom_line(data = df_JI_returner_rally, aes(x = rallyCount, y = sa_scaled, color = "John Isner"), size = 1) +
    geom_line(data = df_SB_returner_rally, aes(x = rallyCount, y = sa_scaled, color = "Sebastian Baez"), size = 1) +
    labs(title = "Scaled SA for Djokovic vs. Isner vs. Baez, Returning",
         x = "rallyCount",
         y = "server advantage, scaled",
         color = "server") +
    scale_color_manual(values = c("Novak Djokovic" = "blue", "John Isner" = "red", "Sebastian Baez" = "green")) +
    xlim(1, 15)
  
  # Plot rallyCount counts ND vs. JI
  ggplot() +
    geom_line(data=df_ND_returner_rally, aes(x=rallyCount, y=count, color="ND"), size=1) +
    geom_line(data=df_JI_server_rally, aes(x=rallyCount, y=count, color="JI"), size=1) +
    scale_y_log10()
  
  # Server advantage when serving: want to preserve delta and prevent inversion by opponent
  ggplot() +
    geom_line(data = df_ND_server_rally, aes(x = rallyCount, y = win_lose_diff, color = "Novak Djokovic"), size = 1) +
    geom_line(data = df_JI_server_rally, aes(x = rallyCount, y = win_lose_diff, color = "John Isner"), size = 1) +
    geom_line(data = df_SB_server_rally, aes(x = rallyCount, y = win_lose_diff, color = "Sebastian Baez"), size = 1) +
    labs(title = "Server advantage for Djokovic vs. Isner vs. Baez, Serving",
         x = "rallyCount",
         y = "Pr(rallyCount)",
         color = "server") +
    scale_color_manual(values = c("Novak Djokovic" = "blue", "John Isner" = "red", "Sebastian Baez" = "green")) +
    xlim(1, 8)
  # Server advantage when returning: want to flatten delta and invert against opponent
  ggplot() +
    geom_line(data = df_ND_returner_rally, aes(x = rallyCount, y = win_lose_diff, color = "Novak Djokovic"), size = 1) +
    geom_line(data = df_JI_returner_rally, aes(x = rallyCount, y = win_lose_diff, color = "John Isner"), size = 1) +
    geom_line(data = df_SB_returner_rally, aes(x = rallyCount, y = win_lose_diff, color = "Sebastian Baez"), size = 1) +
    labs(title = "Server advantage for Djokovic vs. Isner vs. Baez, Returning",
         x = "rallyCount",
         y = "Pr(rallyCount)",
         color = "server") +
    scale_color_manual(values = c("Novak Djokovic" = "blue", "John Isner" = "red", "Sebastian Baez" = "green")) +
    xlim(1, 8)
  
  
  # Plot win-loss difference when serving/returning amongst top 200 players
  df_server_win_lose_diff <- df_server_rally[df_server_rally$name %in% top200byskill, ] %>%
    pivot_wider(id_cols = rallyCount, names_from = name, values_from = win_lose_diff)
  df_returner_win_lose_diff <- df_returner_rally[df_returner_rally$name %in% top200byskill, ] %>%
    pivot_wider(id_cols = rallyCount, names_from = name, values_from = win_lose_diff)
  
  ggplot(reshape2::melt(df_server_win_lose_diff, id.vars = "rallyCount"), aes(x = rallyCount, y = value, color = variable)) +
    geom_line() +
    labs(title = "Line Plot of Win-Lose Difference by Player",
         x = "Rally Count",
         y = "Win-Lose Difference",
         color = "Player Name") +
    theme_minimal() +
    xlim(1,12) +
    guides(color=FALSE)
  ggplot(reshape2::melt(df_returner_win_lose_diff, id.vars = "rallyCount"), aes(x = rallyCount, y = value, color = variable)) +
    geom_line() +
    labs(title = "Line Plot of Win-Lose Difference by Player",
         x = "Rally Count",
         y = "Win-Lose Difference",
         color = "Player Name") +
    theme_minimal() +
    xlim(1,12) +
    guides(color=FALSE)
  
  # Plot server advantage when serving/returning amongst top 200 players
  df_server_sa <- df_server_rally[df_server_rally$name %in% top200byskill, ] %>%
    pivot_wider(id_cols = rallyCount, names_from = name, values_from = sa)
  df_returner_sa <- df_returner_rally[df_returner_rally$name %in% top200byskill, ] %>%
    pivot_wider(id_cols = rallyCount, names_from = name, values_from = sa)
  
  ggplot(reshape2::melt(df_server_sa, id.vars = "rallyCount"), aes(x = rallyCount, y = value, color = variable)) +
    geom_line() +
    labs(title = "sa when serving, top 200 players",
         x = "Rally Count",
         y = "sa",
         color = "Player Name") +
    theme_minimal() +
    xlim(1,8) +
    guides(color=FALSE)
  ggplot(reshape2::melt(df_returner_sa, id.vars = "rallyCount"), aes(x = rallyCount, y = value, color = variable)) +
    geom_line() +
    labs(title = "sa when returning, top 200 players",
         x = "Rally Count",
         y = "sa",
         color = "Player Name") +
    theme_minimal() +
    xlim(1,8) +
    guides(color=FALSE)
}


# Attempt to classify players by win_lose_diff using kmeans
calc_wcss=function(data, k) {
  kmeans_result=kmeans(data, centers=k)
  return(kmeans_result$tot.withinss)
}

df_server_win_lose_diff=t(df_server_win_lose_diff[, -1])
df_server_win_lose_diff=df_server_win_lose_diff[, 1:15]
df_server_win_lose_diff=na.omit(df_server_win_lose_diff)
k_values <- 2:100
wcss_server_values <- sapply(k_values, function(k) calc_wcss(df_server_win_lose_diff, k))
df_returner_win_lose_diff=t(df_returner_win_lose_diff[, -1])
df_returner_win_lose_diff=df_returner_win_lose_diff[, 1:15]
df_returner_win_lose_diff=na.omit(df_returner_win_lose_diff)
k_values <- 2:100
wcss_returner_values <- sapply(k_values, function(k) calc_wcss(df_returner_win_lose_diff, k))

plot(k_values, wcss_server_values, type = "b", pch = 19, frame = FALSE, 
     xlab = "Number of Clusters (k)", ylab = "Within-Cluster Sum of Squares (WCSS)",
     main = "Elbow Method for Optimal k")
plot(k_values, wcss_returner_values, type = "b", pch = 19, frame = FALSE, 
     xlab = "Number of Clusters (k)", ylab = "Within-Cluster Sum of Squares (WCSS)",
     main = "Elbow Method for Optimal k")

# Import all matches data
folder_path <- "tennis_atp-master/atp_matches/"
file_names <- list.files(folder_path, pattern = "atp_matches_.*\\.csv", full.names = TRUE)
file_names <- file_names[!file.info(file_names)$isdir]
df_matches <- rbindlist(lapply(file_names, fread))
df_matches$tourney_name <- gsub("^Davis Cup.*", "Davis Cup", df_matches$tourney_name)
df_matches$name_comb_1 <- paste(df_matches$winner_name, df_matches$loser_name, sep = "_")
df_matches$name_comb_2 <- paste(df_matches$loser_name, df_matches$winner_name, sep = "_")
df_metadata$name_comb_a <- paste(df_metadata$Player.1, df_metadata$Player.2, sep = "_")
df_metadata$name_comb_b <- paste(df_metadata$Player.2, df_metadata$Player.1, sep = "_")

# Don't know who's the winner in Player.1 vs. Player.2, so need to match both ways
merge_matches1 <- merge(
  df_matches,
  select(df_metadata, match_id, Date, Round, name_comb_a, name_comb_b),
  by.x = c("tourney_date", "round", "name_comb_1", "name_comb_2"),
  by.y = c("Date", "Round", "name_comb_a", "name_comb_b"),
  all.x = TRUE
)
merge_matches2 <- merge(
  df_matches,
  select(df_metadata, match_id, Date, Round, name_comb_a, name_comb_b),
  by.x = c("tourney_date", "round", "name_comb_1", "name_comb_2"),
  by.y = c("Date", "Round", "name_comb_b", "name_comb_a"),
  all.x = TRUE
)
df_matches <- distinct(rbind(merge_matches1, merge_matches2)) # Combine the results without duplicates
num_matched_metadata <- sum(!is.na(df_matches$match_id))
num_matched_metadata # How many charted matches (in the MCP) are in the total matches dataset

# Remove charted matches from the total matches dataset to prevent snooping
df_uncharted_matches <- df_matches %>% filter(is.na(match_id)) %>% select(-c(match_id, name_comb_1, name_comb_2))
df_uncharted_matches$year <- as.numeric(substr(df_uncharted_matches$tourney_date, 1, 4))
df_uncharted_matches <- df_uncharted_matches %>% 
  select(c(year, tourney_date, round, surface, winner_name, loser_name, best_of, winner_rank, winner_rank_points, loser_rank, loser_rank_points))

df_uncharted_matches_TTM <- merge(
  df_uncharted_matches,
  select(TTM_net_sa_skills, year, name, net_sa_skill),
  by.x=c("year", "winner_name"),
  by.y=c("year", "name")
)
colnames(df_uncharted_matches_TTM)[colnames(df_uncharted_matches_TTM) == "net_sa_skill"] <- "winner_net_sa_skill"
df_uncharted_matches_TTM <- merge(
  df_uncharted_matches_TTM,
  select(TTM_net_sa_skills, year, name, net_sa_skill),
  by.x=c("year", "loser_name"),
  by.y=c("year", "name")
)
colnames(df_uncharted_matches_TTM)[colnames(df_uncharted_matches_TTM) == "net_sa_skill"] <- "loser_net_sa_skill"
df_uncharted_matches_TTM$delta_net_sa_skill <- df_uncharted_matches_TTM$winner_net_sa_skill - df_uncharted_matches_TTM$loser_net_sa_skill
hist(df_uncharted_matches_TTM$delta_net_sa_skill)
abline(v = mean(df_uncharted_matches_TTM$delta_net_sa_skill), col = "red", lwd = 2)
mean(df_uncharted_matches_TTM$delta_net_sa_skill)
median(df_uncharted_matches_TTM$delta_net_sa_skill)

# Test alternative hypothesis of if, on average, net_sa_skill of winner > net_sa_skill of loser
t.test(df_uncharted_matches_TTM$delta_net_sa_skill, mu = 0, alternative = "greater")
# Proportion of correct guesses about match winner based on net_sa_skill - TODO: not fair because net_sa_skill has look-ahead bias
mean(df_uncharted_matches_TTM$delta_net_sa_skill > 0) # Prediction accuracy

df_uncharted_matches_TTM <- df_uncharted_matches_TTM %>% 
  filter(!is.na(winner_rank)) %>% 
  filter(!is.na(winner_rank_points)) %>% 
  filter(!is.na(loser_rank)) %>% 
  filter(!is.na(loser_rank_points))

# Calculate win probabilities for each player based on net_sa_skill deltas
df_uncharted_matches_TTM$abs_delta <- abs(df_uncharted_matches_TTM$delta_net_sa_skill)
df_uncharted_matches_TTM$result <- ifelse(df_uncharted_matches_TTM$delta_net_sa_skill >= 0, 1, 0)
win_prob_sa_skill_TTM <- glm(result ~ abs_delta, 
                         family = binomial(link = "logit"), 
                         data = df_uncharted_matches_TTM)
coeftest(win_prob_sa_skill_TTM)
summary(win_prob_sa_skill_TTM) # AIC: 17829

df_uncharted_matches_TTM$delta_rank <- df_uncharted_matches_TTM$loser_rank - df_uncharted_matches_TTM$winner_rank
df_uncharted_matches_TTM$delta_rank_points <- df_uncharted_matches_TTM$winner_rank_points - df_uncharted_matches_TTM$loser_rank_points

hist(df_uncharted_matches_TTM$delta_rank)
hist(df_uncharted_matches_TTM$delta_rank_points)

summary(glm(result ~ delta_rank, # AIC: 17921
            family = binomial(link = "logit"), 
            data = df_uncharted_matches_TTM))
summary(glm(result ~ delta_rank_points, # AIC: 16905
            family = binomial(link = "logit"), 
            data = df_uncharted_matches_TTM))
summary(glm(result ~ delta_rank + delta_rank_points, # AIC: 16902
            family = binomial(link = "logit"), 
            data = df_uncharted_matches_TTM))

mean(df_uncharted_matches$delta_rank > 0)
mean(df_uncharted_matches$delta_rank_points > 0)

# Add net_sa_skill to winner and loser of each match
df_uncharted_matches <- df_uncharted_matches %>%
  left_join(select(df_skills, player_name, net_sa_skill), by = c("winner_name" = "player_name")) %>%
  rename(winner_net_sa_skill = net_sa_skill)
df_uncharted_matches <- df_uncharted_matches %>%
  left_join(select(df_skills, player_name, net_sa_skill), by = c("loser_name" = "player_name")) %>%
  rename(loser_net_sa_skill = net_sa_skill)
# Remove rows that are missing net_sa_skill for winner or loser
df_uncharted_matches <- df_uncharted_matches %>%
  filter(!is.na(winner_net_sa_skill)) %>% 
  filter(!is.na(loser_net_sa_skill))
# Calculate the difference in net_sa_skill between the match winner and loser
df_uncharted_matches$delta_net_sa_skill <- df_uncharted_matches$winner_net_sa_skill - df_uncharted_matches$loser_net_sa_skill
hist(df_uncharted_matches$delta_net_sa_skill)
abline(v = mean(df_uncharted_matches$delta_net_sa_skill), col = "red", lwd = 2)
mean(df_uncharted_matches$delta_net_sa_skill)
median(df_uncharted_matches$delta_net_sa_skill)



# Test alternative hypothesis of if, on average, net_sa_skill of winner > net_sa_skill of loser
t.test(df_uncharted_matches$delta_net_sa_skill, mu = 0, alternative = "greater")
# Proportion of correct guesses about match winner based on net_sa_skill - TODO: not fair because net_sa_skill has look-ahead bias
mean(df_uncharted_matches$delta_net_sa_skill > 0) # Prediction accuracy

# Calculate win probabilities for each player based on net_sa_skill deltas
df_uncharted_matches <- df_uncharted_matches %>%
  filter(!is.na(winner_rank)) %>% 
  filter(!is.na(winner_rank_points)) %>% 
  filter(!is.na(loser_rank)) %>% 
  filter(!is.na(loser_rank_points))
df_uncharted_matches$abs_delta <- abs(df_uncharted_matches$delta_net_sa_skill)
df_uncharted_matches$result <- ifelse(df_uncharted_matches$delta_net_sa_skill >= 0, 1, 0)
win_prob_sa_skill <- glm(result ~ abs_delta, 
                 family = binomial(link = "logit"), 
                 data = df_uncharted_matches)
coeftest(win_prob_sa_skill)
summary(win_prob_sa_skill)
# RESULT: An increase in the delta in net_sa_skill between the higher-skill and 
# lower-skill players results in an increase of ~6.94 (6.83) of the log-odds that the 
# higher-skill player wins the match - why isn't intercept 0? We know it should be 0 in theory

# Predict win probabilities per match with standard errors
win_prob_predictions <- predict(win_prob_sa_skill, newdata=df_uncharted_matches, type="response", se.fit=TRUE)
df_uncharted_matches$win_prob <- win_prob_predictions$fit
df_uncharted_matches$win_prob_se <- win_prob_predictions$se.fit


plot(x = df_uncharted_matches$abs_delta, 
     y = df_uncharted_matches$result,
     main = "Logit model of higher-skill player's win probability based on net_sa_skill delta",
     xlab = "abs_delta",
     ylab = "result",
     pch = 20,
     xlim = c(-0.5, 0.5),
     ylim = c(-0.4, 1.4),
     cex.main = 0.85)

# add horizontal dashed lines and text
abline(h = 1, lty = 2, col = "darkred")
abline(h = 0, lty = 2, col = "darkred")
text(2.5, 0.9, cex = 0.8, "Higher-skill player wins")
text(2.5, -0.1, cex= 0.8, "Lower-skill player wins")

# add estimated regression line
x <- seq(-1, 1, 0.0006)
y_logit <- predict(win_prob_sa_skill, list(abs_delta = x), type = "response")
lines(x, y_logit, lwd = 1.5, col = "black", lty = 2)

sum(df_uncharted_matches$win_prob) / sum(df_uncharted_matches$result) # Calibration = 1 via logit binomial model

# Compare to naive guesses based on rank/rank_points

df_uncharted_matches$delta_rank <- df_uncharted_matches$loser_rank - df_uncharted_matches$winner_rank
df_uncharted_matches$delta_rank_points <- df_uncharted_matches$winner_rank_points - df_uncharted_matches$loser_rank_points

hist(df_uncharted_matches$delta_rank)
hist(df_uncharted_matches$delta_rank_points)

summary(glm(result ~ delta_rank, 
                         family = binomial(link = "logit"), 
                         data = df_uncharted_matches))
summary(glm(result ~ delta_rank_points, # Better than my approach by AIC
            family = binomial(link = "logit"), 
            data = df_uncharted_matches))
summary(glm(result ~ delta_rank + delta_rank_points, 
            family = binomial(link = "logit"), 
            data = df_uncharted_matches))

mean(df_uncharted_matches$delta_rank > 0)
mean(df_uncharted_matches$delta_rank_points > 0)


# NEXT: by surface
# 1st serve / 2nd serve
# Shot selection
# Candlestick for player improvement over time bar charts ...
# TODO: change server_name in proc to name, replicate everything over to returners and net
# Pythagorean for tennis pts scored vs. pts allowed
# Predict prob of winning on the next pt, compare to pts achieved, sum up and make a forecast about betting
# (that's in game pythagorean)
# Show distribution of rallyCounts
# Adjust for common opponents https://content.iospress.com/articles/journal-of-sports-analytics/jsa200345
# Use Excel to model a match? https://www.researchgate.net/publication/228562992_Using_Microsoft_Excel_to_model_a_tennis_match
# Take approaches that use Elo, etc. to predict match outcomes and use my net_sa_skill rank instead!