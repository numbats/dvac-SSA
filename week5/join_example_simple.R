library(tidyverse)

df1 <- tibble(
  join_key = c(1, 2, 3),
  value1 = c("A", "B", "C")
)

df2 <- tibble(
  join_key = c(2, 3, 4),
  value2 = c("X", "Y", "Z")
)

# keep everything 
full_join(df1, df2) |> View()

# only keep if in both
inner_join(df1, df2) |> View()

# keep everything in left
left_join(df1, df2) |> View()

# keep everything in right
right_join(df1, df2) |> View()
