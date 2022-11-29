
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
# median_text <- function(x) {
#   out <- data.frame(y = median(x), label = paste0(round(x, 1)))
#   return(out)
# }

# Preparación de los datos ------------------------------------------------

ind <- names(sft_protocol)
ind <- grep("rmssd|sdnn|mean_rr|hf|lf|pns|sns|stress", ind, value = TRUE) |>
  grep(pattern = "f1", value = TRUE) |>
  grep(pattern = "peri", value = TRUE, invert = TRUE)

vars <- c("rmssd", "sdnn", "mean_rr", "hf", "lf", "vlf", "sns", "pns", "stress")
var_names <- c("RMSSD", "SDNN", "Mean RR", "HF", "LF", "VLF", "SNS", "PNS", "Stress")

plot_data <- melt.data.table(
  data = sft_protocol[, .SD, .SDcols = c("id", ind)],
  id.vars = "id"
)

plot_data <- plot_data[, .SD[!is_outlier(value)], variable]

plot_data[, `:=`(
  sft = fcase(grepl("sft1", variable), "SFT-1",
              grepl("sft2", variable), "SFT-2"),
  measure = fcase(grepl("pre", variable), "Pre",
                  grepl("post", variable), "Post"),
  variable = factor(
    x = gsub("f1_|sft1_|sft2_|pre_|post_", "", variable),
    levels = vars, labels = var_names
  )
)]

plot_data <- dcast(plot_data, ... ~ sft, value.var = "value")
plot_data[, measure := factor(measure, levels = c("Pre", "Post"))]
plot_data[, `:=`(
  avg_value = rowMeans(data.frame(`SFT-1`,`SFT-2`)),
  diff = `SFT-2` - `SFT-1`
)]

ci_data <- plot_data[, list(mu = mean(diff, na.rm = TRUE),
                            sigma = sd(diff, na.rm = TRUE),
                            avg_value = min(avg_value, na.rm = TRUE)),
                     list(variable, measure)]

ci_prob <- function(p) stats::qnorm((p+1)/2, lower.tail = TRUE)

# Gráficamos --------------------------------------------------------------

pre <- ggplot(plot_data[measure == "Pre"], aes(avg_value, diff)) +
  facet_wrap(~ variable, scales = "free", ncol = 3) +
  labs(x = "", y = expression(Delta * " HRV-pre")) +
  geom_point(na.rm = TRUE) +
  geom_hline(data = ci_data[measure == "Pre"], aes(yintercept = mu + ci_prob(.95) * sigma), lty = 2, col = "Black") +
  geom_hline(data = ci_data[measure == "Pre"], aes(yintercept = mu - ci_prob(.95) * sigma), lty = 2, col = "Black") +
  geom_hline(data = ci_data[measure == "Pre"], aes(yintercept = mu), lty = 1, col = "Black") +
  theme_ggdist() +
  geom_label(aes(label = paste(round(mu + ci_prob(.95) * sigma, 1), "(+1.96 SD)"),
                 y = mu + ci_prob(.95) * sigma), cex = 3.5,
             ci_data[measure == "Pre"], vjust = "middle", hjust = "inward", fill = "#3182BD", col = "white") +
  geom_label(aes(label = paste(round(mu - ci_prob(.95) * sigma, 1), "(-1.96 SD)"),
                 y = mu - ci_prob(.95) * sigma), cex = 3.5,
             ci_data[measure == "Pre"], vjust = "middle", hjust = "inward", fill = "#3182BD", col = "white")

post <- ggplot(plot_data[measure == "Post"], aes(avg_value, diff)) +
  facet_wrap(~ variable, scales = "free", ncol = 3) +
  labs(x = "Average of both measurements", y = expression(Delta * " HRV-post")) +
  geom_point(na.rm = TRUE) +
  geom_hline(data = ci_data[measure == "Post"], aes(yintercept = mu + ci_prob(.95) * sigma), lty = 2, col = "Black") +
  geom_hline(data = ci_data[measure == "Post"], aes(yintercept = mu - ci_prob(.95) * sigma), lty = 2, col = "Black") +
  geom_hline(data = ci_data[measure == "Post"], aes(yintercept = mu), lty = 1, col = "Black") +
  theme_ggdist() +
  geom_label(aes(label = paste(round(mu + ci_prob(.95) * sigma, 1), "(+1.96 SD)"),
                 y = mu + ci_prob(.95) * sigma), cex = 3.5,
             ci_data[measure == "Post"], vjust = "middle", hjust = "inward", fill = "#3182BD", col = "white") +
  geom_label(aes(label = paste(round(mu - ci_prob(.95) * sigma, 1), "(-1.96 SD)"),
                 y = mu - ci_prob(.95) * sigma), cex = 3.5,
             ci_data[measure == "Post"], vjust = "middle", hjust = "inward", fill = "#3182BD", col = "white")

fig4 <- ggpubr::ggarrange(pre, post, ncol = 1, labels = c("A.", "B."))


# Exportamos --------------------------------------------------------------

ggsave(filename = "manuscript/figures/figure-4.pdf", fig4, "pdf", width = 9, height = 16)
ggsave(filename = "manuscript/figures/figure-4.tiff", fig4, "tiff", dpi = 320, width = 9, height = 16)
