library(rvest)

## Extract Data

size <- 12
teams <- c("IND", "AUS", "ENG", "SA", "NZ", "PAK", "SL", "WI", "BAN", "AFG", "ZIM", "IRE")
links <- c(
  "https://www.espncricinfo.com/records/team/averages-batting/india-6/test-matches-1",
  "https://www.espncricinfo.com/records/team/averages-batting/australia-2/test-matches-1",
  "https://www.espncricinfo.com/records/team/averages-batting/england-1/test-matches-1",
  "https://www.espncricinfo.com/records/team/averages-batting/south-africa-3/test-matches-1",
  "https://www.espncricinfo.com/records/team/averages-batting/new-zealand-5/test-matches-1",
  "https://www.espncricinfo.com/records/team/averages-batting/pakistan-7/test-matches-1",
  "https://www.espncricinfo.com/records/team/averages-batting/sri-lanka-8/test-matches-1",
  "https://www.espncricinfo.com/records/team/averages-batting/west-indies-4/test-matches-1",
  "https://www.espncricinfo.com/records/team/averages-batting/bangladesh-25/test-matches-1",
  "https://www.espncricinfo.com/records/team/averages-batting/afghanistan-40/test-matches-1",
  "https://www.espncricinfo.com/records/team/averages-batting/zimbabwe-9/test-matches-1",
  "https://www.espncricinfo.com/records/team/averages-batting/ireland-29/test-matches-1"
)

data <- vector("list", size)

for (i in 1:size)
{
  html <- read_html(links[i])
  tab <- html_node(html, "table")
  
  table_data <- as.data.frame(html_table(tab))
  table_data$team <- teams[i]
  data[[i]] <- table_data
}

merged_table <- do.call(rbind, data)

#print(merged_table)

write.csv(merged_table, "merged_table.csv")


# After this did some manual changes in merged_table