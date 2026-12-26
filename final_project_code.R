# =====================================================
# Stats 15 Final Project: Popular WNBA Personalities
# Team 10: Tyler Chan, Angie Zhou, Jessica Zhang
# ==============================================================

# PART A: DATA PREPARATION

# Step 1. Load the four data files

# Read in data
gamedate <- read.table( "WNBAgameDate.tsv", sep="\t", header=TRUE )
playerdate <- read.table( "WNBAplayerDate.tsv", sep="\t", header=TRUE )
teamdate <- read.table( "WNBAteamDate.tsv", sep="\t", header=TRUE )
attendance=read.csv("All_Game_Attendance_thru2026.csv", header=TRUE)


# Step 2. Restrict seasons and remove unusable records

# Remove data before 2015
attendance <- attendance[attendance$Year >= 2015,]
# Remove All Star games
attendance <- attendance[attendance$Game.Type != "All star",]
# Remove 2020 and 2021 seasons since attendance doesn't have all the data
attendance <- attendance[attendance$Year != 2021,]
teamdate <- teamdate[!(teamdate$date>20200000 & teamdate$date<20220000),]
gamedate <- gamedate[!(gamedate$date>20200000 & gamedate$date<20220000),] 
playerdate <- playerdate[!(playerdate$date>20200000 & playerdate$date<20220000),]
# Remove data where players did not play
playerdate <- playerdate[playerdate$secs!=0,]


# Step 3. Clean data and collapse the team file to one row per game

# Fix wrongly dated game in attendance
fix <- attendance$Year == 2019 & attendance$Month == "August" & attendance$Day == 30 &
  attendance$Home.Team == "Atlanta Dream" & attendance$Away.Team == "Phoenix Mercury"
attendance$Day[fix] <- 29

# Split away (HA == -1) and home (HA == 1) rows from teamdate
away_df <- teamdate[teamdate$HA == -1, ]
home_df <- teamdate[teamdate$HA == 1, ]

# Assign matching unique game_ids
away_df$game_id <- seq_len(nrow(away_df))
home_df$game_id <- seq_len(nrow(home_df))

# Prefix columns except game_id, date, regsea, HA
shared_cols <- c("game_id", "date", "regsea", "HA")
away_only <- setdiff(names(away_df), shared_cols)
home_only <- setdiff(names(home_df), shared_cols)

names(away_df)[names(away_df) %in% away_only] <- paste0("away_", names(away_df)[names(away_df) %in% away_only])
names(home_df)[names(home_df) %in% home_only] <- paste0("home_", names(home_df)[names(home_df) %in% home_only])

# Merge into one row per game using game_id
teamdate <- merge(away_df, home_df, by = c("game_id", "date", "regsea"))



# Step 4. Link the datasets: attendance to games, players to games

# Matching game_ids for gamedate
gamedate$game_id <- seq_len(nrow(gamedate))

# Add a date column that matches the other data sets 
attendance$date <- attendance$Year*10000 + match(attendance$Month, month.name)*100 + attendance$Day

# Create a matching key for attendance and gamedate
attendance$key <- paste(attendance$date, attendance$Home.Team, attendance$Away.Team, sep="|")
gamedate$key <- paste(gamedate$date, gamedate$HT, gamedate$VT, sep="|")

# Fill in the att column
gamedate$att <- attendance$Attendance[ match(gamedate$key, attendance$key)]

home_key <- paste(gamedate$date, gamedate$HTabbr)
away_key <- paste(gamedate$date, gamedate$VTabbr)
p_key    <- paste(playerdate$date, playerdate$team)
by_home <- gamedate$game_id[ match(p_key, home_key) ]
by_away <- gamedate$game_id[ match(p_key, away_key) ]
playerdate$game_id <- ifelse(is.na(by_home), by_away, by_home)

for (i in seq_len(nrow(playerdate))) {
  # Each iteration only checks games on the same day instead of all games
  same_day <- gamedate[gamedate$date == playerdate$date[i], ]
  # Check if playerdate row matches the home or away team
  match <- which(same_day$HTabbr == playerdate$team[i] | same_day$VTabbr == playerdate$team[i])
  if (length(match) == 1) 
    playerdate$game_id[i] <- same_day$game_id[match]
}


# Step 5. Add team points to each game

# Bring home_pts and away_pts from teamdate into reg
gamedate <- merge(
  gamedate,
  teamdate[, c("game_id", "home_pts", "away_pts")],
  by = "game_id"
)


# PART B: ATTENDANCE AND PLAYER POPULARITY

# Step 6. Descriptive analysis of attendance (arena, season, game type)

# Step 6a. Average attendance by arena, season and game type

arena_att <- aggregate(Attendance ~ Arena, data = attendance, FUN = mean)
arena_att <- arena_att[order(arena_att$Attendance, decreasing=TRUE), ]            
arena_att

year_att <- aggregate(Attendance ~ Year, data = attendance, FUN = mean)
year_att <- year_att[order(year_att$Attendance, decreasing=TRUE), ]      
year_att

game_type_att <- aggregate(Attendance ~ Game.Type, data = attendance, FUN = mean)
game_type_att <- game_type_att[order(game_type_att$Attendance, decreasing=TRUE), ]            
game_type_att


# Step 6b. Table 1: Average attendance by arena

library(xtable)

tab <- arena_att
tab$Attendance <- format(round(tab$Attendance), big.mark = ",")   # 9701.949 -> "9,702"
names(tab) <- c("Arena", "Average attendance")

print(xtable(tab, caption = "Table 1. Average attendance per game by arena, 2015-2026"),
      type = "html", file = "table_arena.html", include.rownames = FALSE)


# Step 6c. Figure: Average attendance by season

yr <- year_att[order(year_att$Year), ]     # copy sorted by year, for the chart

plot(yr$Year, yr$Attendance, type = "b", pch = 19,
     xlab = "Season", ylab = "Average attendance per game",
     main = "Average WNBA attendance by season")


# Step 6d. Figure: Average attendance by playoff round

# Sort ascending so the highest-attended round plots at the top
plot_data <- game_type_att[order(game_type_att$Attendance, decreasing = FALSE), ]

# Increase left margin (mar = c(bottom, left, top, right)) to fit long round names
par(mar = c(5, 14, 4, 3))

bp <- barplot(
  plot_data$Attendance,
  names.arg = plot_data$Game.Type,
  horiz     = TRUE,
  las       = 1,                          # Keep y-axis labels horizontal
  col       = "steelblue",
  border    = NA,
  xlim      = c(0, max(plot_data$Attendance) * 1.18),
  xlab      = "Average Attendance",
  main      = "Average WNBA Attendance by Round (2015-2026)"
)

# Add rounded attendance labels to the right of each bar
text(
  x      = plot_data$Attendance,
  y      = bp,
  labels = format(round(plot_data$Attendance), big.mark = ","),
  pos    = 4,
  cex    = 0.85
)


# Step 7. Descriptive analysis of players: average attendance at games played

# Step 7a. Average attendance for each player

playerdate$att <- gamedate$att[ match(playerdate$game_id, gamedate$game_id)]
player_att <- aggregate(att ~ name, data = playerdate, FUN = mean)
player_att <- player_att[order(player_att$att, decreasing=TRUE), ] 
head(player_att)


# Step 7b. Table 2: Players with the highest average attendance (60+ games)

tab2 <- player_att
tab2$games <- as.vector(table(playerdate$name[!is.na(playerdate$att)])[tab2$name])  # games behind each average
tab2 <- head(tab2[tab2$games >= 60, ], 15)                    # players with 60+ games, top 15
tab2$att <- format(round(tab2$att), big.mark = ",")           # 15853.83 -> "15,854"
names(tab2) <- c("Player", "Average attendance", "Games")

print(xtable(tab2, caption = "Table 2. Highest average attendance at games played, players with at least 60 games"),
      type = "html", file = "table_player.html", include.rownames = FALSE)


# Step 8. Multiple linear regression: what predicts game attendance?

# Regression: what predicts game attendance?

# One row per game, keeping only games with known attendance
reg <- gamedate[!is.na(gamedate$att), ]
nrow(gamedate); nrow(reg)        # games total vs. games with attendance

# Build the predictors
reg$date2   <- as.Date(as.character(reg$date), format = "%Y%m%d")
reg$season  <- factor(format(reg$date2, "%Y"))           # each year its own category
reg$HTabbr  <- factor(reg$HTabbr)                        # each home team its own category
reg$VTabbr  <- factor(reg$VTabbr)
reg$avg_ht_pts <- ave(reg$home_pts, reg$season, reg$HTabbr, FUN = mean)
reg$avg_at_pts <- ave(reg$away_pts, reg$season, reg$VTabbr, FUN = mean)
reg$playoff <- reg$regsea == "No"                         # TRUE = playoff game
reg$weekend <- format(reg$date2, "%u") %in% c("6", "7")   # TRUE = Saturday/Sunday



# Fit the model
m0 <- lm(att ~ season + HTabbr + VTabbr + avg_ht_pts + avg_at_pts + playoff + weekend, data = reg)
summary(m0)

s  <- summary(m0)
co <- s$coefficients
rn <- rownames(co)

# Full team names, e.g. "CHI" -> "Chicago Sky"
teams <- unique(gamedate[, c("HTabbr", "HT")])
full  <- setNames(teams$HT, teams$HTabbr)
base_team <- full[levels(reg$HTabbr)[1]]        # baseline team (first alphabetically)

# Readable label for every row
lab <- rn
lab[rn == "(Intercept)"] <- "Intercept"
lab[rn == "avg_ht_pts"]  <- "Home team's average points (that season)"
lab[rn == "avg_at_pts"]  <- "Visiting team's average points (that season)"
lab[rn == "playoffTRUE"] <- "Playoff game"
lab[rn == "weekendTRUE"] <- "Weekend game"
lab <- sub("^season(.*)", "Season \\1 (vs. 2015)", lab)

ht <- grepl("^HTabbr", rn)
vt <- grepl("^VTabbr", rn)
lab[ht] <- paste0("Home team: ",     full[sub("^HTabbr", "", rn[ht])], " (vs. ", base_team, ")")
lab[vt] <- paste0("Visiting team: ", full[sub("^VTabbr", "", rn[vt])], " (vs. ", base_team, ")")

full_tab <- data.frame(Predictor    = lab,
                       Estimate     = sprintf("%.1f", co[, "Estimate"]),
                       "Std. error" = sprintf("%.1f", co[, "Std. Error"]),
                       "t value"    = sprintf("%.2f", co[, "t value"]),
                       "p-value"    = format.pval(co[, "Pr(>|t|)"], digits = 2, eps = 0.001),
                       check.names = FALSE)

# Model fit statistics as extra rows at the bottom
fit <- data.frame(Predictor    = c("Number of games", "R-squared", "Adjusted R-squared"),
                  Estimate     = c(nobs(m0), sprintf("%.3f", s$r.squared), sprintf("%.3f", s$adj.r.squared)),
                  "Std. error" = "", "t value" = "", "p-value" = "",
                  check.names = FALSE)
full_tab <- rbind(full_tab, fit)

print(xtable(full_tab, caption = "Results of the regression of game attendance"),
      type = "html", file = "table_regression_full.html",
      include.rownames = FALSE, caption.placement = "top")

# Step 9. Player popularity: average regression residual of games played

# Player popularity: average residual of the games she played in

# Residual for each game: actual attendance - predicted attendance
reg$resid <- resid(m0)

# Give each player-game row the residual of its game
playerdate$resid <- reg$resid[match(playerdate$game_id, reg$game_id)]

# Per player: average residual, number of games, standard error
p_mean <- aggregate(resid ~ name, data = playerdate, FUN = mean)
p_n    <- aggregate(resid ~ name, data = playerdate, FUN = length)
p_sd   <- aggregate(resid ~ name, data = playerdate, FUN = sd)
names(p_mean)[2] <- "avg_resid"
names(p_n)[2]    <- "games"
names(p_sd)[2]   <- "sd"

player_resid <- merge(merge(p_mean, p_n, by = "name"), p_sd, by = "name")
player_resid$se <- player_resid$sd / sqrt(player_resid$games)

# Keep players with enough games, then rank
player_resid <- player_resid[player_resid$games >= 60, ]
player_resid <- player_resid[order(player_resid$avg_resid, decreasing = TRUE), ]
rownames(player_resid) <- NULL
head(player_resid, 15)

# Top 15 players by average attendance residual

# Select the top 15 players
top_players <- head(player_resid, 15)

# Create a horizontal bar graph
par(mar = c(5, 12, 4, 2))

barplot(
  rev(top_players$avg_resid),
  names.arg = rev(top_players$name),
  horiz = TRUE,
  las = 1,
  col = "steelblue",
  xlab = "Average attendance residual (number of attendees)",
  main = "Top 15 WNBA Players by Average Attendance Residual"
)

abline(v = 0, lty = 2)


# PART C: REFEREE POPULARITY

# Step 10. Referee popularity, method 1: popularity with fans (attendance residuals)

# Step 10a. One row per referee per game

refdate <- gamedate[c("game_id", "att", "refs")]
refdate <- refdate[refdate$refs!= "---",]
# Split comma-separated referee names and trim extra whitespace
ref_list <- strsplit(refdate$refs, ",")
ref_list <- lapply(ref_list, function(x) trimws(x))

# Repeat game_id and att for each referee in that game
n_refs <- lengths(ref_list)

refdate <- data.frame(
  game_id  = rep(refdate$game_id, times = n_refs),
  att      = rep(refdate$att, times = n_refs),
  referee  = unlist(ref_list, use.names = FALSE),
  stringsAsFactors = FALSE
)


# Step 10b. Average regression residual for each referee

# Ref popularity: average residual of the games they participated in

# 2. Give each ref the residual of their game
refdate$resid <- reg$resid[match(refdate$game_id, reg$game_id)]

# 3. Per ref: average residual, number of games, standard error
p_mean <- aggregate(resid ~ referee, data = refdate, FUN = mean)
p_n    <- aggregate(resid ~ referee, data = refdate, FUN = length)
p_sd   <- aggregate(resid ~ referee, data = refdate, FUN = sd)
names(p_mean)[2] <- "avg_resid"
names(p_n)[2]    <- "games"
names(p_sd)[2]   <- "sd"

ref_resid <- merge(merge(p_mean, p_n, by = "referee"), p_sd, by = "referee")
ref_resid$se <- ref_resid$sd / sqrt(ref_resid$games)

# 4. Keep refs with enough games, then rank
ref_resid <- ref_resid[ref_resid$games >= 60, ]
ref_resid <- ref_resid[order(ref_resid$avg_resid, decreasing = TRUE), ]
rownames(ref_resid) <- NULL



# Step 10c. Figure: Top 15 referees by average attendance residual

# Graph: Top 15 referees by average attendance residual

# Select the top 15 referees
top_referees <- head(ref_resid, 15)

# Create horizontal bar graph
par(mar = c(5, 12, 4, 2))

barplot(
  rev(top_referees$avg_resid),
  names.arg = rev(top_referees$referee),
  horiz = TRUE,
  las = 1,
  col = "red",
  xlab = "Average attendance residual (number of attendees)",
  main = "Top 15 Referees by Average Attendance Residual"
)

abline(v = 0, lty = 2)



# Step 11. Referee popularity, method 2: trust by the league (playoff assignments)

# Step 11a. Label each game's playoff stage (all seasons)
# ==============================================================
# REFEREE POPULARITY - METHOD 2: TRUST BY THE LEAGUE
# The league assigns its most important games (playoffs, especially
# semifinals and Finals) to the referees it trusts most.
# Uses all seasons 2015-2026, since attendance is not needed here.
# ==============================================================

# Load data and label each game's playoff stage (all seasons; attendance not needed)
gd      <- read.table("WNBAgameDate.tsv", sep = "\t", header = TRUE)
att_all <- read.csv("All_Game_Attendance_thru2026.csv")

# Fix the wrongly dated 2019 game, then match each game to its round name
fix <- with(att_all, Year == 2019 & Month == "August" & Day == 30 &
              Home.Team == "Atlanta Dream" & Away.Team == "Phoenix Mercury")
att_all$Day[fix] <- 29
att_all$key <- paste(att_all$Year * 10000 + match(att_all$Month, month.name) * 100 + att_all$Day,
                     att_all$Home.Team, att_all$Away.Team, sep = "|")
game_type <- att_all$Game.Type[match(paste(gd$date, gd$HT, gd$VT, sep = "|"), att_all$key)]

gd$season  <- gd$date %/% 10000          # 20150605 -> 2015
gd$playoff <- gd$regsea == "No"

# Group round names into comparable stages (NA = playoff game with unknown round)
stage_map <- c("First Round"                   = "Early rounds",
               "Second Round"                  = "Early rounds",
               "Eastern Conference Semifinals" = "Early rounds",
               "Western Conference Semifinals" = "Early rounds",
               "Semifinals"                    = "Semifinals",
               "Eastern Conference Finals"     = "Semifinals",
               "Western Conference Finals"     = "Semifinals",
               "Finals"                        = "Finals")
gd$stage <- ifelse(gd$playoff, unname(stage_map[game_type]), "Regular season")

# Same two teams regardless of who is home, e.g. "LVA SEA"
gd$pair <- ifelse(gd$HTabbr < gd$VTabbr, paste(gd$HTabbr, gd$VTabbr),
                  paste(gd$VTabbr, gd$HTabbr))

# Rule 1: an unknown game gets the round of other games in the same series
for (i in which(is.na(gd$stage))) {
  same <- which(gd$season == gd$season[i] & gd$pair == gd$pair[i] &
                  gd$playoff & !is.na(gd$stage))
  if (length(same) > 0) gd$stage[i] <- gd$stage[same[1]]
}

# Rule 2: 2020 has no round labels -> last series = Finals,
# other multi-game series = Semifinals, single games = Early rounds
s20       <- gd$season == 2020 & gd$playoff
last_pair <- gd$pair[s20][which.max(gd$date[s20])]
n_games   <- table(gd$pair[s20])[gd$pair[s20]]
gd$stage[s20] <- ifelse(gd$pair[s20] == last_pair, "Finals",
                        ifelse(n_games > 1, "Semifinals", "Early rounds"))

table(gd$season, gd$stage)    # games per stage per season


# Step 11b. Table 3: Number of games by season and stage

# Rounds in the order they happen (table() sorts them alphabetically)
stage_tab <- table(gd$season, gd$stage)[, c("Regular season", "Early rounds", "Semifinals", "Finals")]
stage_tab <- cbind(stage_tab, Total = rowSums(stage_tab))    # total games per season
stage_tab <- rbind(stage_tab, Total = colSums(stage_tab))    # total games per round

tab3 <- data.frame(Season = rownames(stage_tab), stage_tab, check.names = FALSE)

print(xtable(tab3, digits = 0,
             caption = "Table 3. Number of games by season and stage, 2015-2026"),
      type = "html", file = "table_stage.html", include.rownames = FALSE)



# Step 11c. One row per referee per game, with names cleaned

# Split referee lists, remove placeholders, merge spelling variants, drop repeats
ref_list <- lapply(strsplit(gd$refs, ","), trimws)
n_refs   <- lengths(ref_list)
ref_games <- data.frame(ref     = unlist(ref_list),
                        date    = rep(gd$date,    n_refs),
                        season  = rep(gd$season,  n_refs),
                        playoff = rep(gd$playoff, n_refs),
                        stage   = rep(gd$stage,   n_refs))

# Drop missing names and the "---" placeholder
ref_games <- ref_games[!is.na(ref_games$ref) & !(ref_games$ref %in% c("", "---")), ]

# Merge spelling variants: keep the spelling used in more games
variants <- list(c("Bianca Burns",     "Blanca Burns"),
                 c("Bryon Jarrett",    "Byron Jarrett"),
                 c("Claire Aubry",     "Clare Aubry"),
                 c("Danica Mosher",    "Dannica Mosher"),
                 c("Jeanna Schroeder", "Jenna Schroeder"),
                 c("Jeff Wooten",      "Jeffrey Wooten"),
                 c("John Conely",      "John Conley"),
                 c("Sha'Rae Mitchell", "Sharae Mitchell"))
for (v in variants) {
  hit <- ref_games$ref %in% v
  ref_games$ref[hit] <- v[which.max(table(factor(ref_games$ref[hit], levels = v)))]
}

# A referee can't work two games on the same day, so drop exact repeats
ref_games <- ref_games[!duplicated(ref_games[, c("date", "ref")]), ]


# Step 11d. Trust table: playoff, semifinal and Finals games per referee

# Count each referee's playoff, semifinal and Finals games; compare with league average
ref_games$semis  <- ref_games$stage == "Semifinals"
ref_games$finals <- ref_games$stage == "Finals"

trust <- aggregate(cbind(playoff, semis, finals) ~ ref, data = ref_games, FUN = sum)
names(trust)[2:4] <- c("playoff_games", "semi_games", "finals_games")
trust$games   <- as.vector(table(ref_games$ref)[trust$ref])
trust$seasons <- as.vector(tapply(ref_games$season, ref_games$ref,
                                  function(x) length(unique(x)))[trust$ref])

league_share        <- mean(gd$playoff)       # share of all games that are playoffs
trust$playoff_share <- round(trust$playoff_games / trust$games, 3)
trust$vs_league     <- round(trust$playoff_share / league_share, 2)   # 2 = twice the average

league_share
nrow(trust)                                    # all referees

# Keep referees with at least 60 games; rank by Finals, then semifinals, then share
trust <- trust[trust$games >= 60, ]
trust <- trust[order(-trust$finals_games, -trust$semi_games, -trust$playoff_share), ]
rownames(trust) <- NULL
nrow(trust)                                    # referees left after the cutoff
head(trust, 15)


# Step 11e. Table 4: Referees ranked by playoff assignments

tab4 <- head(trust, 15)
tab4$playoff_share <- paste0(round(tab4$playoff_share * 100, 1), "%")   # 0.181 -> "18.1%"
tab4 <- tab4[, c("ref", "games", "seasons", "playoff_games", "semi_games",
                 "finals_games", "playoff_share", "vs_league")]
names(tab4) <- c("Referee", "Games", "Seasons", "Playoff games", "Semifinal games",
                 "Finals games", "Playoff share", "Times league average")

print(xtable(tab4, digits = c(0, 0, 0, 0, 0, 0, 0, 0, 1),
             caption = "Table 4. Referees ranked by Finals, semifinal and playoff assignments (minimum 60 games)"),
      type = "html", file = "table_trust.html", include.rownames = FALSE)


# Step 11f. Concentration of Finals assignments, and referees with no playoff games

# Share of Finals spots held by the top referees; referees never given a playoff game
finals_slots <- sum(ref_games$finals)
c(finals_slots = finals_slots,
  top3_share   = round(sum(head(trust$finals_games, 3))  / finals_slots, 2),
  top10_share  = round(sum(head(trust$finals_games, 10)) / finals_slots, 2))

trust[trust$playoff_games == 0, c("ref", "games", "seasons")]


# Step 11g. Tables 5 and 6: Finals concentration and referees without playoff games

# Table 5: how concentrated Finals assignments are
top3_n  <- sum(head(trust$finals_games, 3))
top10_n <- sum(head(trust$finals_games, 10))
tab5 <- data.frame(Group = c("Top 3 referees", "Top 10 referees", "All referees"),
                   Referees = c(3, 10, length(unique(ref_games$ref))),
                   "Finals assignments" = c(top3_n, top10_n, finals_slots),
                   "Share of all Finals assignments" =
                     paste0(round(100 * c(top3_n, top10_n, finals_slots) / finals_slots), "%"),
                   check.names = FALSE)

print(xtable(tab5, digits = 0,
             caption = "Table 5. Concentration of Finals assignments among referees, 2015-2026"),
      type = "html", file = "table_finals_concentration.html", include.rownames = FALSE)

# Table 6: referees with 60+ games but no playoff games
tab6 <- trust[trust$playoff_games == 0, c("ref", "games", "seasons")]
tab6$expected <- round(tab6$games * league_share, 1)   # playoff games expected at the league rate
names(tab6) <- c("Referee", "Games", "Seasons", "Expected playoff games")

print(xtable(tab6, digits = c(0, 0, 0, 0, 1),
             caption = "Table 6. Referees with at least 60 games but no playoff assignments"),
      type = "html", file = "table_no_playoffs.html", include.rownames = FALSE)



# Step 11h. Figure: Referees most often assigned to playoff games

# Bar chart of playoff share for the top 15 referees, with the league average
top_share <- head(trust[order(-trust$playoff_share), ], 15)
par(mar = c(5, 10, 3, 1))
barplot(rev(top_share$playoff_share * 100), names.arg = rev(top_share$ref),
        horiz = TRUE, las = 1, col = "#E7ACCF", xlim = c(0, 20),
        xlab = "Percent of a referee's games that were playoff games",
        main = "Referees most often assigned to playoff games\n(referees with at least 60 games)")
abline(v = league_share * 100, lty = 2, lwd = 2)
legend("bottomright", lty = 2, lwd = 2, bty = "n",
       legend = paste0("League average (", round(league_share * 100, 1), "%)"))


# Step 11i. Figure: Playoff rounds worked by the top 10 referees

# Stacked bars showing early-round, semifinal and Finals games for the top 10
top10 <- head(trust, 10)
stage_mat <- rbind("Early rounds" = top10$playoff_games - top10$semi_games - top10$finals_games,
                   "Semifinals"   = top10$semi_games,
                   "Finals"       = top10$finals_games)
colnames(stage_mat) <- top10$ref
cols <- c("#79BAEC", "#6495ED", "#4169E1")

par(mar = c(5, 10, 3, 1))
barplot(stage_mat[, 10:1], horiz = TRUE, las = 1, col = cols,
        xlab = "Number of playoff games worked",
        main = "Playoff assignments by round, top 10 referees")
legend("bottomright", legend = rownames(stage_mat), fill = cols, bty = "n")


# Step 11j. Figure: Top 3 referees by round, counts and percentages vs. league average

# Two panels - playoff games by round, and share of all games vs. league average

top3 <- stage_mat[, 1:3]          # from step 11i: counts by round, top 3 referees
pct  <- round(100 * cbind(sweep(top3, 2, head(trust$games, 3), "/"),
                          "League average" = as.vector(table(gd$stage)[rownames(top3)]) / nrow(gd)), 1)

# Grouped bar chart with each bar's value written above it
bars <- function(m, labels, ylab, main) {
  bp <- barplot(m, beside = TRUE, col = cols, ylim = c(0, max(m) * 1.25),
                ylab = ylab, main = main,
                names.arg = sub(" ", "\n", colnames(m)))   
  text(bp, m, labels, pos = 3, cex = 0.7)
}

par(mfrow = c(1, 2), mar = c(6, 4, 4, 1))
bars(top3, top3, "Number of games", "Playoff games worked, by round")
legend("topright", legend = rownames(top3), fill = cols, bty = "n", cex = 0.8)
bars(pct, paste0(pct, "%"), "Percent of all games worked",
     "Share of games in each round vs. league average")
par(mfrow = c(1, 1))







