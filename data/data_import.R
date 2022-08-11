# Código usado para la importación de los datos

library(googlesheets4)
library(dplyr)

old_adults <- read_sheet(
  ss = "1TrbQ9dpdSjY3VQ4MyF1RHlO_leMp3hvdTda2vpNqQuc",
  sheet = "BASE DE DATOS",
  skip = 7,
  na = c("N/A", "")
)

1

old_adults <- old_adults |>
  mutate_if(is.character, as.factor)

save(old_adults, file = "data/old_adults.rda")
