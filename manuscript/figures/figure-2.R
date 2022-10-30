
# Cargamos los paquetes ---------------------------------------------------

library(rstanarm)
library(ggplot2)
library(data.table)
library(ggpubr)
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


set.seed(123)
sample_data <- plot_data[, .SD[sample(.N, 500)], list(var, sft, .chain)]

# PRE
pre <- ggplot(plot_data[sft == "Pre"], aes(.iteration, `(Intercept)`)) +
  facet_wrap(var ~ ., scales = "free_y", ncol = 3) +
  geom_line(data = sample_data[sft == "Pre"], aes(col = factor(.chain))) +
  stat_summary(geom = "line", fun = median, aes(x = (round(.iteration / 500) * 500)), col = "white") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(x = "", y = expression(Delta * " HRV-pre"), col = "Chain") +
  scale_x_continuous(labels = function(x) x/1000) +
  tidybayes::theme_ggdist() +
  scale_color_brewer()

# POST
post <- ggplot(plot_data[sft == "Post"], aes(.iteration, `(Intercept)`)) +
  facet_wrap(var ~ ., scales = "free_y", ncol = 3) +
  geom_line(data = sample_data[sft == "Post"], aes(col = factor(.chain))) +
  stat_summary(geom = "line", fun = median, aes(x = (round(.iteration / 500) * 500)), col = "white") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(x = "Iterations (thousands)", y = expression(Delta * " HRV-post"), col = "Chain") +
  scale_x_continuous(labels = function(x) x/1000) +
  tidybayes::theme_ggdist() +
  scale_color_brewer()

fig2 <- ggpubr::ggarrange(pre, post, ncol = 1, labels = c("A.", "B."), common.legend = TRUE)

print(fig2)

ggsave(filename = "manuscript/figures/figure-2.pdf", fig2, "pdf", height = 10.6)
ggsave(filename = "manuscript/figures/figure-2.tiff", fig2, "tiff", dpi = 320, height = 10.6)
