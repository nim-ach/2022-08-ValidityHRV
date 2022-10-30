
# Cargamos los paquetes ---------------------------------------------------

library(data.table)
library(ggplot2)
library(ggdist)

# Cargamos los datos ------------------------------------------------------

data("sft_protocol")
sft_protocol <- as.data.table(sft_protocol)

# Preparación de los datos ------------------------------------------------

# Frecuencia cardíaca máxima alcanzada
sft_protocol[, f1_sft1_peri_mean_hr |> median_hdi()]
sft_protocol[, f1_sft2_peri_mean_hr |> median_hdi()]

plot_data <- sft_protocol[, list(
  id, fc_max = f1_fc_max,
  pre_1 = f1_sft1_pre_mean_hr,
  pre_2 = f1_sft2_pre_mean_hr,
  peri_1 = f1_sft1_peri_mean_hr,
  peri_2 = f1_sft2_peri_mean_hr,
  post_1 = f1_sft1_post_mean_hr,
  post_2 = f1_sft2_post_mean_hr)] |>
  melt.data.table(
    id.vars = c("id", "fc_max"),
    measure = patterns("^pre_", "^peri_", "^post_"),
    variable.name = "SFT", variable.factor = TRUE,
    value.name = c("Pre", "Peri", "Post")) |>
  melt.data.table(
    id.vars = c("id", "fc_max", "SFT"),
    measure.vars = c("Post", "Peri", "Pre"),
    value.name = "HR", variable.factor = TRUE,
    variable.name = "Measurement")

plot_data[, SFT := `levels<-`(SFT, c("SFT-1", "SFT-2"))]
plot_data[, HR := round(HR/fc_max, 3) * 100]

# Gráficamos --------------------------------------------------------------

# Función auxiliar
median_text <- function(x) {
  out <- data.frame(y = median(x), label = paste0(round(x, 1)))
  return(out)
}

median_text <- plot_data[, list(HR = median(HR), label = paste0(median(HR), "%")), list(SFT, Measurement)]

fig3 <- ggplot(plot_data[HR < 200], aes(HR, Measurement)) +
  facet_grid(cols = vars(SFT)) +
  stat_dots(side = "left", height = .7, col = "#3182BD", pch = 16, dotsize = 1.1, quantiles = 100) +
  stat_slab(side = "right", aes(fill_ramp = stat(level)), fill = "#3182BD", .width = c(1, .95, .8, .5), height = 0.8, point_interval = "median_hdci") +
  stat_pointinterval(.width = c( .95, .8, .5), point_interval = "median_hdci") +
  stat_summary(geom = "line", fun = median, aes(group = 1), lwd = .8) +
  ggrepel::geom_label_repel(data = median_text,
                            mapping = aes(label = label),
                            col = "black",
                            nudge_y = .1,
                            #nudge_x = c(-7,-7,7,7,0,0),
                            size = 2.5) +
  scale_fill_ramp_discrete(from = "white",
                           breaks = c(.5, .8, .95, 1),
                           labels = c("50%", '90%', '95%', '100%')) +
  labs(fill_ramp = "HDI:", x = "% of HR max") +
  theme_ggdist() +
  theme(legend.position = "top")

print(fig3)

# Exportamos --------------------------------------------------------------

ggsave(filename = "manuscript/figures/figure-3.pdf", fig3, "pdf")
ggsave(filename = "manuscript/figures/figure-3.tiff", fig3, "tiff", dpi = 320)
