
# Cargamos los paquetes ---------------------------------------------------

library(rstanarm)
library(bayestestR)
library(ggplot2)
library(data.table)


library(bayesplot); bayesplot_theme_set(theme_default() + ggplot2::theme(text = ggplot2::element_text(family = "Times")))
library(see)

# Cargamos los datos
data("sft_protocol")
sft_protocol <- as.data.table(sft_protocol)

# Cargamos los modelos
load("models/stan_models.RData")


# Extraemos las iteraciones de cada modelo --------------------------------

