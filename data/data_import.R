# Código usado para la importación de los datos

library(googlesheets4)
library(dplyr)

sft_protocol <- read_sheet(
  ss = "1TrbQ9dpdSjY3VQ4MyF1RHlO_leMp3hvdTda2vpNqQuc",
  sheet = "BASE DE DATOS",
  skip = 7,
  na = c("N/A", "")
)

sft_protocol <- sft_protocol |>
  mutate_if(is.character, as.factor)

save(sft_protocol, file = "data/sft_protocol.rda")
