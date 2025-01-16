library(dplyr)
library(readr)

data <- read_csv("data.csv")


# STEP 1: Replace "-" with NA and convert columns to numeric

convert_columns <- function(col)
{
  as.numeric(replace(col, col == "-", NA))
}

data <- data %>%
  mutate(
    Runs = convert_columns(Runs),
    Ave = round(convert_columns(Ave), 2),
    Inns = convert_columns(Inns),
    Century = convert_columns(Century),
    Fifty = convert_columns(Fifty),
    NO = convert_columns(NO),
    Ducks = convert_columns(Ducks)
  )


# STEP 2: Calculate the mean of key stats by era taking top 50 player by runs

mean_stats <- data %>%
  group_by(Era) %>%
  slice_max(Runs, n = 50, with_ties = FALSE) %>%
  summarize(
    mean_innings = mean(Inns, na.rm = TRUE),
    mean_runs = mean(Runs, na.rm = TRUE),
    mean_average = mean(Ave, na.rm = TRUE),
    mean_centuries = mean(Century, na.rm = TRUE),
    mean_fifties = mean(Fifty, na.rm = TRUE),
    mean_not_outs = mean(NO, na.rm = TRUE),
    mean_ducks = mean(Ducks, na.rm = TRUE)
  )


# STEP 3: Calculate the max of means across all eras for each stat

max_mean_stats <- mean_stats %>%
  summarize(
    max_mean_innings = max(mean_innings, na.rm = TRUE),
    max_mean_runs = max(mean_runs, na.rm = TRUE),
    max_mean_average = max(mean_average, na.rm = TRUE),
    max_mean_centuries = max(mean_centuries, na.rm = TRUE),
    max_mean_fifties = max(mean_fifties, na.rm = TRUE),
    max_mean_not_outs = max(mean_not_outs, na.rm = TRUE),
    max_mean_ducks = max(mean_ducks, na.rm = TRUE)
  )


# STEP 4 : ADJUST INNINGS

# For Era 1 - 4

# Filter the data to select the top 10 players by Runs for each team and era
top_10_players_by_team_era <- data %>%
  group_by(Team, Era) %>%
  slice_max(Runs, n = 10, with_ties = FALSE)

# Calculate the mean innings for these top 10 players
mean_innings_by_team_era <- top_10_players_by_team_era %>%
  group_by(Team, Era) %>%
  summarize(mean_inns = round(mean(Inns, na.rm = TRUE)))

# Calculate the maximum mean innings across all eras for each team
max_mean_innings_by_team <- mean_innings_by_team_era %>%
  group_by(Team) %>%
  summarize(max_mean_inns = max(mean_inns, na.rm = TRUE))

# Merge the maximum mean innings for each team with the mean innings by team and era
mean_innings_with_factor <- mean_innings_by_team_era %>%
  left_join(max_mean_innings_by_team, by = "Team") %>%
  mutate(factor = round(max_mean_inns / mean_inns, 2))

# Save the result
#write_csv(mean_innings_with_factor, "mean_innings_with_factor1.csv")

# Adjust innings
data <- data %>%
  left_join(mean_innings_with_factor, by = c("Team", "Era")) %>%
  mutate(
    adj_innings = ifelse(Inns > mean_inns, 
                         round((0.4 * mean_inns + 0.6 * Inns) * factor), # If player has more innings than his team  
                         round(Inns * factor))
  )

# For Era 5 - 7
for (i in seq_len(nrow(data)))
{
  if (data$Era[i] == 5)
  {
    mean_innings_for_era <- mean_stats$mean_innings[mean_stats$Era == 5]
    data$adj_innings[i] <- round(data$Inns[i] * (max_mean_stats$max_mean_innings / mean_innings_for_era))
  }
  else if (data$Era[i] == 6)
  {
    mean_innings_for_era <- mean_stats$mean_innings[mean_stats$Era == 6]
    data$adj_innings[i] <- round(data$Inns[i] * (max_mean_stats$max_mean_innings / mean_innings_for_era))
  }
  else if (data$Era[i] == 7)
  {
    mean_innings_for_era <- mean_stats$mean_innings[mean_stats$Era == 7]
    data$adj_innings[i] <- round(data$Inns[i] * (max_mean_stats$max_mean_innings / mean_innings_for_era))
  }
}

# STEP 5 : Adjust Stats

data <- data %>%
  left_join(mean_stats, by = "Era") %>%
  mutate(
    adj_average = round(Ave * (max_mean_stats$max_mean_average / mean_average), 2),
    adj_runs = round(Runs + (adj_innings - Inns) * adj_average),
    adj_runs = round(Runs + (adj_innings - Inns) * adj_average),
    adj_centuries = round(Century * (adj_innings / Inns)),
    adj_fifties = ifelse(is.na(Fifty), NA, round(Fifty * (adj_innings / Inns))),
    adj_not_outs = ifelse(is.na(NO), NA, round(NO * (adj_innings / Inns))),
    adj_ducks = ifelse(is.na(Ducks), NA, round(Ducks * (adj_innings / Inns)))
  )


# STEP 6: Normalize adjusted stats

data <- data %>%
  mutate(
    norm_adj_runs = ifelse(is.na(adj_runs), 0, adj_runs / max(adj_runs, na.rm = TRUE)),
    norm_adj_centuries = ifelse(is.na(adj_centuries), 0, adj_centuries / max(adj_centuries, na.rm = TRUE)),
    norm_adj_fifties = ifelse(is.na(adj_fifties), 0, adj_fifties / max(adj_fifties, na.rm = TRUE)),
    norm_adj_not_outs = ifelse(is.na(adj_not_outs), 0, adj_not_outs / max(adj_not_outs, na.rm = TRUE)),
    norm_adj_ducks = ifelse(is.na(adj_ducks), 0, adj_ducks / max(adj_ducks, na.rm = TRUE)),
    norm_adj_average = ifelse(is.na(adj_average), 0, adj_average / max(adj_average, na.rm = TRUE))
  )


# STEP 7: Define weights

data <- data %>%
  rowwise() %>%
  mutate(
    weights = case_when(
      !is.na(Runs) & !is.na(Ave) & !is.na(Fifty) & !is.na(NO) & !is.na(Ducks) ~ list(c(0.45, 0.3, 0.2, 0.07, -0.05, 0.03)), # If all stats available
      is.na(Fifty) & !is.na(NO) & !is.na(Ducks) ~ list(c(0.48, 0.34, 0.2, 0, -0.05, 0.03)), # Only Fifties data not available
      is.na(NO) & !is.na(Fifty) & !is.na(Ducks) ~ list(c(0.45, 0.3, 0.2, 0.1, -0.05, 0)), # Only Not-Outs data not available
      is.na(Ducks) & !is.na(Fifty) & !is.na(NO) ~ list(c(0.43, 0.28, 0.18, 0.07, 0, 0.04)), # Only Ducks data not available
      is.na(Fifty) & is.na(NO) & !is.na(Ducks) ~ list(c(0.5, 0.33, 0.22, 0, -0.05, 0)), # Both Fifties and Not-Outs data not available
      is.na(Ducks) & is.na(NO) & !is.na(Fifty) ~ list(c(0.45, 0.3, 0.2, 0.09, 0, 0)), # Both Ducks and Not-Outs data not available
      is.na(Runs) ~ list(c(0, 0, 0, 0, 0, 0)),  # Runs data not available
      TRUE ~ list(c(0.45, 0.3, 0.2, 0.07, -0.05, 0.03))  # Default weights
    )
  )


# STEP 8: Calculate WPI(Weighted Performance Index)
data <- data %>%
  rowwise() %>%
  mutate(
    WPI = sum(
      weights[[1]][1] * norm_adj_runs,
      weights[[1]][2] * norm_adj_average,
      weights[[1]][3] * norm_adj_centuries,
      weights[[1]][4] * norm_adj_fifties,
      weights[[1]][5] * norm_adj_ducks,
      weights[[1]][6] * norm_adj_not_outs,
      na.rm = TRUE
    )
  )


# STEP 9: Rank players

data <- data %>%
  arrange(desc(WPI)) %>%
  mutate(Rank = ifelse(is.na(Runs), max(row_number()) + row_number(), row_number()))


# Save Data
write_csv(data, "rank.csv")


# After this did some manual changes in rank
