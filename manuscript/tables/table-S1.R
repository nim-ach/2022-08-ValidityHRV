# Cargamos los paquetes ---------------------------------------------------

library(data.table)
library(rstanarm)
library(bayestestR)
library(gt)

# Cargamos los datos
data("sft_protocol")
sft_protocol <- as.data.table(sft_protocol)

# Cargamos los modelos
local(expr = {
  models <- list.files("models", pattern = "rds$")
  for (model in models) {
    name <- gsub("\\.rds$", "", model)
    path <- paste0("models/", model)
    assign(x = name, readRDS(path), envir = globalenv())
  }
})


# Funciones auxiliares ----------------------------------------------------

bind_priors <- function(models) {
  rbindlist(
    l = lapply(
      X = models,
      FUN = describe_prior
    ), idcol = "SFT"
  )
}

# Generamos tablas a partir de los modelos --------------------------------

models_priors <- list(RMSSD = bind_priors(rmssd),
                          SDNN = bind_priors(sdnn),
                          `Mean R-R` = bind_priors(mean_rr),
                          HF = bind_priors(hf),
                          LF = bind_priors(lf),
                          VLF = bind_priors(vlf),
                          PNS = bind_priors(pns),
                          SNS = bind_priors(sns),
                          Stress = bind_priors(stress))

models_draws <- rbindlist(models_priors, idcol = "Measure")

models_draws[, `:=`(
  Measure = factor(Measure, levels = names(models_priors)),
  SFT = factor(SFT, levels = c("pre", "post"), labels = c("∆ HRV-pre", "∆ HRV-post")),
  Parameter = NULL
)]

models_draws[, Prior_Scale := round(Prior_Scale, 3)]
models_draws[, Prior_Scale := format(Prior_Scale, digits = 3, nsmall = 3)]

names(models_draws) <- c("Measure", "SFT", "Distribution", "Location", "Scale")

tbl <- gt(models_draws, groupname_col = "SFT") |>
  gt::tab_spanner(label = md("**Prior**"), columns = 3:5) |>
  gt::tab_style(style = cell_text(weight = "bold"), locations = cells_column_labels())

print(tbl)

saveRDS(tbl, "manuscript/tables/table-S1.RDS")
gtsave(tbl, filename = "manuscript/tables/table-S1.pdf")
gtsave(tbl, filename = "manuscript/tables/table-S1.html")
