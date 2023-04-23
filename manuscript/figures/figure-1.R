
# Cargamos los paquetes ---------------------------------------------------

library(rstanarm)
library(bayestestR)
library(ggplot2)
library(data.table)
library(ggdist)
library(tidybayes)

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


# Extraemos las iteraciones de cada modelo --------------------------------

bind_posteriors <- function(models) {
  rbindlist(
    l = lapply(models, tidybayes::spread_draws, `(Intercept)`),
    idcol = "sft"
  )
}

models_posteriors <- list(RMSSD = bind_posteriors(rmssd),
                          SDNN = bind_posteriors(sdnn),
                          `Mean R-R` = bind_posteriors(mean_rr),
                          HF = bind_posteriors(hf),
                          LF = bind_posteriors(lf),
                          VLF = bind_posteriors(vlf),
                          PNS = bind_posteriors(pns),
                          SNS = bind_posteriors(sns),
                          Stress = bind_posteriors(stress))

plot_data <- rbindlist(models_posteriors, idcol = "var")

plot_data[, var := factor(var, levels = names(models_posteriors))]
plot_data[, sft := factor(sft, levels = c("pre", "post"), labels = c("Pre", "Post"))]

fig1 <- ggplot(plot_data, aes(x = `(Intercept)`, y = sft)) +
  facet_wrap(var ~ ., scales = "free_x", ncol = 3) +
  tidybayes::stat_halfeye(
    mapping = aes(fill = stat(level)),
    .width = c(.5, .8, .95),
    # normalize = "groups",
    point_interval = ggdist::mode_hdci
  ) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  tidybayes::theme_ggdist() +
  labs(x = expression(Delta * " TMST [2"-"1]"),
       y = "TMST",
       fill = "CI") +
  scale_x_continuous(expand = c(-.1,.1)) +
  scale_y_discrete(expand = c(.05,.05)) +
  scale_fill_brewer(na.value = "gray95",
                    breaks = c(.5, .8, .95, NA),
                    labels = c("50%", '90%', '95%', '100%'))

print(fig1)

ggsave(filename = "manuscript/figures/figure-1.pdf", fig1, "pdf", width = 8, height = 10)
pdf(file = "manuscript/figures/figure-1.pdf", width = 8, height = 10); print(fig1); dev.off()
ggsave(filename = "manuscript/figures/figure-1.tiff", fig1, "tiff", dpi = 320, width = 8, height = 10)
