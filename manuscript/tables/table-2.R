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
  SFT = factor(SFT, levels = c("pre", "post"), labels = c("Pre", "Post")),
  Parameter = NULL
)]

models_draws[, Prior_Scale := round(Prior_Scale, 3)]
models_draws[, Prior_Scale := format(Prior_Scale, digits = 3, nsmall = 3)]

names(models_draws) <- c("Measure", "SFT", "Distribution", "Location", "Scale")

tab2 <- gt(models_draws, groupname_col = "SFT") |>
  gt::tab_spanner(label = "Prior", columns = 3:5)

print(tab2)

saveRDS(tab2, "manuscript/tables/table-2.RDS")
gtsave(tab2, filename = "manuscript/tables/table-2.docx")
gtsave(tab2, filename = "manuscript/tables/table-2.pdf")
gtsave(tab2, filename = "manuscript/tables/table-2.html")
