
# Cargamos los paquetes ---------------------------------------------------

library(data.table)
library(ggplot2)
library(ggdist)

# Cargamos los datos ------------------------------------------------------

data("sft_protocol")
sft_protocol <- as.data.table(sft_protocol)


# Funciones auxiliares ----------------------------------------------------

# Detecta outliers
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

# Escribe la mediana para los graficos
median_text <- function(x) {
  out <- data.frame(y = median(x), label = paste0(round(x, 1)))
  return(out)
}

# Preparación de los datos ------------------------------------------------

plot_data <- sft_protocol[, list(
  id, fc_max = f1_fc_max,
  pre_1 = f1_sft1_pre_mean_hr,
  pre_2 = f1_sft2_pre_mean_hr,
  peri_1 = f1_sft1_peri_mean_hr,
  peri_2 = f1_sft2_peri_mean_hr,
  post_1 = f1_sft1_post_mean_hr,
  post_2 = f1_sft2_post_mean_hr)]

plot_data <- melt.data.table(
  data = plot_data,
  id.vars = c("id", "fc_max"),
  measure = patterns("^pre_", "^peri_", "^post_"),
  variable.name = "SFT", variable.factor = TRUE,
  value.name = c("Pre", "Peri", "Post"))

plot_data <- melt.data.table(
  data = plot_data,
  id.vars = c("id", "fc_max", "SFT"),
  measure.vars = c("Post", "Peri", "Pre"),
  value.name = "HR", variable.factor = TRUE,
  variable.name = "Measurement")

plot_data[, `:=`(
  SFT = `levels<-`(SFT, c("TMST-1", "TMST-2")),
  HR = round(HR/fc_max, 3) * 100
)]

plot_data <- plot_data[, .SD[!is_outlier(HR, 1.5)], list(SFT, Measurement)]

# Gráficamos --------------------------------------------------------------

median_text <- plot_data[, list(HR = median(HR), label = paste0(median(HR), "%")), list(SFT, Measurement)]

fig3 <- ggplot(plot_data, aes(HR, Measurement)) +
  facet_grid(cols = vars(SFT)) +
  stat_dots(side = "left", height = .7, col = "#3182BD", pch = 16, dotsize = 1.1, quantiles = 100) +
  stat_slab(side = "right", aes(fill_ramp = stat(level)), fill = "#3182BD", .width = c(1, .95, .8, .5), height = 0.8, point_interval = "median_hdci") +
  stat_pointinterval(.width = c( .95, .8, .5), point_interval = "median_hdci") +
  # stat_summary(geom = "line", fun = median, aes(group = 1), lwd = .8) +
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

ggsave(filename = "manuscript/figures/figure-3.pdf", fig3, "pdf", width = 8, height = 6)
ggsave(filename = "manuscript/figures/figure-3.tiff", fig3, "tiff", dpi = 320, width = 8, height = 6)
