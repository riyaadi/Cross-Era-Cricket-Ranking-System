library(tidyr)

data <- read.csv('merged_table.csv')
size <- dim(data)[1]


# Remove * From High Score
data[, 8] <- gsub("\\*", "", data[, 8])


# BY RUNS FILL 100s and 50s
for(i in 1:size)
{
  if(data[i, 7] != "-" && as.integer(data[i, 7]) < 50) # If total runs less than 50
  {
    data[i, 11] <- "0"
    data[i, 12] <- "0"
  }
  else if(data[i, 7] != "-" && as.integer(data[i, 7]) < 100) # If total runs less than 100
  {
    data[i, 11] <- "0"
  }
}

# BY HIGH SCORE CHECK 100s and 50s
for(i in 1:size) 
{
  if(data[i, 8] != "-" && as.integer(data[i, 8]) < 50) # If High-Score less than 50
  {
    data[i, 11] <- "0"
    data[i, 12] <- "0"
  }
  else if(data[i, 8] != "-" && as.integer(data[i, 8]) < 100) # If High-Score less than 100
  {
    data[i, 11] <- "0"
  }
}


# REMOVE ZERO STRIKE RATE IF RUNS > 0
for(i in 1:size)
{
  if(data[i, 7] != "-" && as.integer(data[i, 7]) > 0 && data[i, 10] == "0")
  {
    data[i, 10] <- "-"
  }
}


# CALCULATE UNKNOWN AVERAGE BY INNINGS, RUNS & NOT - OUTS
for(i in 1:size)
{
  if(data[i, 5] != "-" && as.integer(data[i, 5]) > 0 && data[i, 7] != "-" && as.integer(data[i, 7]) > 0 && data[i, 6] != "-" && data[i, 9] == "0")
  {
    inn <- as.integer(data[i, 5]) - as.integer(data[i, 6])
    if(inn > 0)
    {
      av <- as.integer(data[i, 7]) / inn
      data[i, 9] <- av
    }
    else if(inn == 0)
    {
      data[i, 9] <- "-"
    }
  }
}


# CALCULATE UNKNOWN NOT OUTS FROM AVERAGE AND RUNS
for(i in 1:size)
{
  if(data[i, 6] == "-" && data[i, 5] != "-" && as.integer(data[i, 5]) > 0 && data[i, 7] != "-" && data[i, 9] != "-" && as.integer(data[i, 9]) > 0)
  {
    no <- as.numeric(data[i, 5]) - as.numeric(data[i, 7]) / as.numeric(data[i, 9])
    no <- as.integer(no)
    data[i, 6] <- no
  }
}


## ASSIGN ERA OF PLAYER

# Seperate Span into start and end 
data <- data %>%
  separate(Span, into = c("Start", "End"), sep = "-", convert = TRUE)

# Define the era boundaries
eras <- data.frame(
  era = c(1, 2, 3, 4, 5, 6, 7),
  era_name = c("Early Era", "Interwar Period", "Post-War Recovery", 
               "Golden Era", "Commercial Era", "Modern Era", "Contemporary Era"),
  start = c(1877, 1918, 1945, 1960, 1980, 2000, 2010),
  end = c(1914, 1945, 1960, 1980, 2000, 2010, 2025)
)

# Function to assign players to the era they played the most
assign_era <- function(start, end, eras)
{
  years_played <- seq(start, end)
  era_counts <- numeric(nrow(eras))
  
  # Count how many years fall into each era
  for (i in seq_len(nrow(eras)))
  {
    era_years <- seq(eras$start[i], eras$end[i])
    era_counts[i] <- sum(years_played %in% era_years)
  }
  
  # Return the era with the maximum overlap
  max_era <- which.max(era_counts)
  return(eras$era[max_era])
}

# Apply the function to data
data$era <- mapply(assign_era, data$Start, data$End, MoreArgs = list(eras = eras))



# Save Data
write.csv(data, "data.csv")


# After this did dome manual changes in data
