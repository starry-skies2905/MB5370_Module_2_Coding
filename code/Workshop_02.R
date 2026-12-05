library(tidyverse)

billboard

billboard |>
  pivot_longer(cols = starts_with("wk"),
               names_to = "week",
               values_to = "rank"
  )

billboard |>
  pivot_longer(cols = starts_with("wk"),
               names_to = "week",
               values_to = "rank", 
               values_drop_na = TRUE
  )

df <- tribble(
  ~id,  ~bp1, ~bp2,
  "A",  100,  120,
  "B",  140,  115,
  "C",  120,  125
)
