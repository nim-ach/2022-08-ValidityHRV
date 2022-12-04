# Cargamos los paquetes ---------------------------------------------------

library(data.table)
library(rstanarm)
library(bayestestR)
library(gt)

# Cargamos los datos
data("sft_protocol")
sft_protocol <- as.data.table(sft_protocol)

# MCMC hiperparámetros
k = 50000
ch = 5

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

bind_posteriors <- function(models) {
  posterior = function(object) {
    describe_posterior(
      posteriors = object,
      rope_range = rope_range(object),
      rope_ci = 1,
      ci_method = "hdi",
      test = c("p_direction", "rope", "bf")
    )
  }

  rbindlist(
    l = lapply(
      X = models,
      FUN = posterior
    ), idcol = "SFT"
  )
}

is_outlier <- function (x, coef = 3) {
  res <- x
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  .IQR <- IQR(x, na.rm = TRUE)
  upper.limit <- Q3 + (coef * .IQR)
  lower.limit <- Q1 - (coef * .IQR)
  outlier <- ifelse(x < lower.limit | x > upper.limit, TRUE, FALSE)
  return(outlier)
}

# Generamos tablas a partir de los modelos --------------------------------

models_posteriors <- list(RMSSD = bind_posteriors(rmssd),
                          SDNN = bind_posteriors(sdnn),
                          `Mean R-R` = bind_posteriors(mean_rr),
                          HF = bind_posteriors(hf),
                          LF = bind_posteriors(lf),
                          VLF = bind_posteriors(vlf),
                          PNS = bind_posteriors(pns),
                          SNS = bind_posteriors(sns),
                          Stress = bind_posteriors(stress))

models_draws <- rbindlist(models_posteriors, idcol = "Measure")

models_draws[, `:=`(
  Measure = factor(Measure, levels = names(models_posteriors)),
  SFT = factor(SFT, levels = c("pre", "post"), labels = c("∆ HRV-pre", "∆ HRV-post")),
  BF = exp(log_BF), log_BF = NULL, ROPE_CI = NULL, CI = NULL, Parameter = NULL
)]

numvars <- models_draws[, names(.SD), .SDcols = is.numeric]
models_draws[, (numvars) := lapply(.SD, round, digits = 3), .SDcols = numvars]
models_draws[, Rhat := format(Rhat, digits = 3, nsmall = 3)]
models_draws[, Median := round(Median, 2)]
models_draws[, ESS := round(ESS)]
models_draws[, pd := paste0(pd * 100, "%")]
models_draws[, ROPE_Percentage := paste0(ROPE_Percentage * 100, "%")]

names(models_draws) <- c("Measure", "SFT", "Median", "CI Low", "CI High", "pd", "Low",
                         "High", "% Inside", "R-hat", "ESS", "BF")

tbl <- gt(models_draws, groupname_col = "SFT") |>
  gt::tab_spanner(label = md("**CI 95%**"), columns = 4:5) |>
  gt::tab_spanner(label = md("**ROPE**"), columns = 7:9) |>
  gt::tab_style(style = cell_text(weight = "bold"), locations = cells_column_labels()) |>
  gt::tab_footnote(footnote = "CI = Credible interval.",
                   locations = cells_column_spanners(spanners = "**CI 95%**")) |>
  gt::tab_footnote(footnote = "pd = Probability of direction.",
                 locations = cells_column_labels(columns = pd)) |>
  gt::tab_footnote(footnote = "ROPE = Region of practical equivalence.",
                   locations = cells_column_spanners(spanners = "**ROPE**")) |>
  gt::tab_footnote(footnote = "R-hat = Potential scale reduction factor.",
                   locations = cells_column_labels(columns = "R-hat")) |>
  gt::tab_footnote(footnote = "ESS = Effective sample size.",
                   locations = cells_column_labels(columns = ESS)) |>
  gt::tab_footnote(footnote = "BF = Bayes factor.",
                   locations = cells_column_labels(columns = BF))

print(tbl)

saveRDS(tbl, "manuscript/tables/table-2.RDS")
gtsave(tbl, filename = "manuscript/tables/table-2.pdf")
gtsave(tbl, filename = "manuscript/tables/table-2.html")
