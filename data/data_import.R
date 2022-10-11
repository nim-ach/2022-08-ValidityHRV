# Código usado para la importación de los datos

library(googlesheets4)
library(dplyr)

sft_protocol <- read_sheet(
  ss = "1TrbQ9dpdSjY3VQ4MyF1RHlO_leMp3hvdTda2vpNqQuc",
  sheet = "BASE DE DATOS",
  skip = 7,
  na = c("N/A", ""),
  trim_ws = TRUE
)

sft_protocol <- sft_protocol %>%
  mutate_if(is.character, as.factor)

## Creamos deltas (∆) para poder describirlos ----
sft_protocol <- sft_protocol %>%
  mutate(
    # PRE SFT
    # Dominio de tiempo
    pre_rmssd = f1_sft2_pre_rmssd - f1_sft1_pre_rmssd,
    pre_sdnn = f1_sft2_pre_sdnn - f1_sft1_pre_sdnn,
    pre_mean_rr = f1_sft2_pre_mean_rr - f1_sft1_pre_mean_rr,
    # Dominio de frequencia
    pre_hf = f1_sft2_pre_hf - f1_sft1_pre_hf,
    pre_lf = f1_sft2_pre_lf - f1_sft1_pre_lf,
    pre_vlf = f1_sft2_pre_vlf - f1_sft1_pre_vlf,
    # Índices de actividad autonómica
    pre_pns = f1_sft2_pre_pns - f1_sft1_pre_pns,
    pre_sns = f1_sft2_pre_sns - f1_sft1_pre_sns,
    pre_stress = f1_sft2_pre_stress - f1_sft1_pre_stress,

    # POST SFT
    # Dominio de tiempo
    post_rmssd = f1_sft2_post_rmssd - f1_sft1_post_rmssd,
    post_sdnn = f1_sft2_post_sdnn - f1_sft1_post_sdnn,
    post_mean_rr = f1_sft2_post_mean_rr - f1_sft1_post_mean_rr,
    # Dominio de frequencia
    post_hf = f1_sft2_post_hf - f1_sft1_post_hf,
    post_lf = f1_sft2_post_lf - f1_sft1_post_lf,
    post_vlf = f1_sft2_post_vlf - f1_sft1_post_vlf,
    # Índices de actividad autonómica
    post_pns = f1_sft2_post_pns - f1_sft1_post_pns,
    post_sns = f1_sft2_post_sns - f1_sft1_post_sns,
    post_stress = f1_sft2_post_stress - f1_sft1_post_stress,
  )

save(sft_protocol, file = "data/sft_protocol.rda")
