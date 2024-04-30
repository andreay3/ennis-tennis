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
library(gridExtra)

##### SHINY CONTROLS #####
shiny_skills <- TRUE # Also updates ATP data
shiny_improvement <- FALSE
shiny_rally <- FALSE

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
df_server_rally$Date <- as.Date(as.character(df_server_rally$Date), format = "%Y%m%d")
df_server_rally$Year <- format(df_server_rally$Date, "%Y")
df_server_rally_list <- split(df_server_rally, df_server_rally$Year)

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
  colnames(skills_output) <- c("player_name", "adv_serv", "adv_ret", "net_adv", "total_pts")
  skills_output$adv_ret <- -skills_output$adv_ret
  
  # Add current ATP data
  ATP_ranks <- read.csv("ennis-tennis/scraped_atp_ranks_20240427.csv")
  colnames(ATP_ranks) <- c("ATP_rank", "player_name", "ATP_pts")
  merged_skills_output <- merge(skills_output, ATP_ranks, by="player_name", all.x=TRUE)
  merged_skills_output <- merged_skills_output %>% select(c(-ATP_pts))
  merged_skills_output$ATP_rank <- as.numeric(merged_skills_output$ATP_rank)
  
  current_ATP_serve_ratings <- read.csv("ennis-tennis/scraped_atp_serve_rating_20240430.csv")
  colnames(current_ATP_serve_ratings) <- c("player_name", "serve_rating")
  merged_skills_output <- merge(merged_skills_output, current_ATP_serve_ratings, by="player_name", all.x=TRUE)
  merged_skills_output$serve_rating <- as.numeric(gsub(",", "", merged_skills_output$serve_rating))

  current_ATP_return_ratings <- read.csv("ennis-tennis/scraped_atp_return_rating_20240430.csv")
  colnames(current_ATP_return_ratings) <- c("player_name", "return_rating")
  merged_skills_output <- merge(merged_skills_output, current_ATP_return_ratings, by="player_name", all.x=TRUE)
  merged_skills_output$return_rating <- as.numeric(gsub(",", "", merged_skills_output$return_rating))

  # Order by descending net_advantage
  merged_skills_output <- merged_skills_output[order(-merged_skills_output$net_adv), ]
  write.csv(merged_skills_output, "ennis-tennis/skills.csv", row.names = FALSE)
  
  hist_net_adv <- ggplot(merged_skills_output, aes(x = net_adv)) +
    geom_histogram(fill = "skyblue", color = "black", bins = 20) +
    labs( x = "NetAdv",
         y = "Frequency")
  
  hist_adv_serv <- ggplot(merged_skills_output, aes(x = adv_serv)) +
    geom_histogram(fill = "lightgreen", color = "black", bins = 20) +
    labs(
         x = "AdvS",
         y = "Frequency")
  
  hist_adv_ret <- ggplot(merged_skills_output, aes(x = adv_ret)) +
    geom_histogram(fill = "lightcoral", color = "black", bins = 20) +
    labs(
         x = "AdvR",
         y = "Frequency")
  
  # Combine histograms into one plot with subplots
  grid.arrange(hist_adv_serv, hist_adv_ret, hist_net_adv, nrow = 1)
}


##### SHINY: RALLY STRENGTH #####
if (shiny_rally) {
  write.csv(df_server_rally, "ennis-tennis/server_rally.csv", row.names=FALSE)
  write.csv(df_returner_rally, "ennis-tennis/returner_rally.csv", row.names=FALSE)
}
