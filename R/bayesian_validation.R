
# Importamos paquetes -----------------------------------------------------

# Para análisis y visualización bayesiana
library(rstanarm); options(mc.cores = parallel::detectCores())
library(bayestestR);
# library(bayesplot); bayesplot_theme_set(theme_default() + ggplot2::theme(text = ggplot2::element_text(family = "Times")))

# Manipulación de datos
library(dplyr)

# Datos
data("sft_protocol")

# Función auxiliar
posterior = function(object) {
  describe_posterior(
    posteriors = object,
    rope_range = rope_range(object),
    rope_ci = 1,
    ci_method = "hdi",
    test = c("p_direction", "rope", "p_map", "bf")
  )
}

# Preparación de datos ----------------------------------------------------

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



# Modelos SFT ---------------------------------------------------------

# MCMC hiperparámetros
k = 50000
ch = 5


## Dominios de tiempo ------------------------------------------------------

### RMSSD ----
rmssd = list(); set.seed(123)
rmssd$pre = stan_glm(pre_rmssd ~ 1, gaussian(), sft_protocol, iter = k, chains = ch, prior = normal())
rmssd$post = stan_glm(post_rmssd ~ 1, gaussian(), sft_protocol, iter = k, chains = ch, prior = normal())

# lapply(rmssd, posterior)
#> $pre
#> Parameter   | Median |        95% CI | p (MAP) |     pd |          ROPE | % in ROPE |  Rhat |      ESS |    BF
#> -------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |   0.07 | [-1.47, 1.57] |  > .999 | 53.38% | [-0.42, 0.42] |    41.62% | 1.000 | 73981.00 | 0.073 (strong)
#>
#> $post
#> Parameter   | Median |        95% CI | p (MAP) |     pd |          ROPE | % in ROPE |  Rhat |      ESS |    BF
#> -------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |  -0.18 | [-1.58, 1.20] |   0.959 | 60.55% | [-0.39, 0.39] |    41.25% | 1.000 | 78225.00 | 0.073 (strong)


# lapply(rmssd, describe_prior)
#> $pre
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal     0.06774194    10.49611
#>
#> $post
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal        -0.1875    9.633558

### SDNN ----
sdnn = list(); set.seed(123)
sdnn$pre = stan_glm(pre_sdnn ~ 1, gaussian(), sft_protocol, iter = k, chains = ch, prior = normal())
sdnn$post = stan_glm(post_sdnn ~ 1, gaussian(), sft_protocol, iter = k, chains = ch, prior = normal())

# lapply(sdnn, posterior)
#> $pre
#> Parameter   | Median |       95% CI | p (MAP) |     pd |          ROPE | % in ROPE |  Rhat |      ESS |   BF
#> ------------------------------------------------------------------------------------------------------------ -
#> (Intercept) |   4.64 | [1.42, 7.85] |   0.019 | 99.72% | [-0.89, 0.89] |     1.12% | 1.000 | 78605.00 | 3.72 (moderate)
#>
#> $post
#> Parameter   | Median |        95% CI | p (MAP) |     pd |          ROPE | % in ROPE |  Rhat |      ESS |    BF
#> -------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |  -2.81 | [-6.25, 0.66] |   0.265 | 94.66% | [-0.97, 0.97] |    12.72% | 1.000 | 77653.00 | 0.275 (moderate)

# lapply(sdnn, describe_prior)
#> $pre
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal       4.632258    22.14266
#>
#> $post
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal      -2.815625    24.23242

### R-R ----
mean_rr = list(); set.seed(123)
mean_rr$pre = stan_glm(pre_mean_rr ~ 1, gaussian(), sft_protocol, iter = k, chains = ch, prior = normal())
mean_rr$post = stan_glm(post_mean_rr ~ 1, gaussian(), sft_protocol, iter = k, chains = ch, prior = normal())

# lapply(mean_rr, posterior)
#> $pre
#> Parameter   | Median |         95% CI | p (MAP) |     pd |          ROPE | % in ROPE |  Rhat |      ESS |    BF
#> --------------------------------------------------------------------------------------------------------------- -
#> (Intercept) | -18.90 | [-41.40, 4.00] |   0.244 | 95.11% | [-6.22, 6.22] |    11.57% | 1.000 | 75373.00 | 0.295 (moderate)
#>
#> $post
#> Parameter   | Median |          95% CI | p (MAP) |     pd |          ROPE | % in ROPE |  Rhat |      ESS |    BF
#> ---------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |  14.83 | [-14.26, 43.52] |   0.578 | 84.91% | [-8.03, 8.03] |    25.80% | 1.000 | 74961.00 | 0.124 (moderate)

# lapply(mean_rr, describe_prior)
#> $pre
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal      -18.90323    155.6229
#>
#> $post
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal       14.78125    200.8528


## Dominios de frecuencia --------------------------------------------------

### HF ----
hf = list(); set.seed(123)
hf$pre = stan_glm(pre_hf ~ 1, gaussian(), sft_protocol, iter = k, chains = ch, prior = normal())
hf$post = stan_glm(post_hf ~ 1, gaussian(), sft_protocol, iter = k, chains = ch, prior = normal())

# lapply(hf, posterior)
#> $pre
#> Parameter   | Median |            95% CI | p (MAP) |     pd |            ROPE | % in ROPE |  Rhat |      ESS |    BF
#> -------------------------------------------------------------------------------------------------------------------- -
#> (Intercept) | 138.75 | [-156.72, 427.25] |   0.623 | 83.01% | [-79.65, 79.65] |    27.31% | 1.000 | 75355.00 | 0.116 (moderate)
#>
#> $post
#> Parameter   | Median |           95% CI | p (MAP) |     pd |            ROPE | % in ROPE |  Rhat |      ESS |    BF
#> ------------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |  38.85 | [-59.11, 134.35] |   0.715 | 79.00% | [-26.90, 26.90] |    31.40% | 1.000 | 75399.00 | 0.099 (strong)

# lapply(hf, describe_prior)
#> $pre
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal       139.2258    1991.306
#>
#> $post
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal       38.71875    672.5041

### LF ----
lf = list(); set.seed(123)
lf$pre = stan_glm(pre_lf ~ 1, gaussian(), sft_protocol, iter = k, chains = ch, prior = normal())
lf$post = stan_glm(post_lf ~ 1, gaussian(), sft_protocol, iter = k, chains = ch, prior = normal())

# lapply(lf, posterior)
#> $pre
#> Parameter   | Median |          95% CI | p (MAP) |     pd |            ROPE | % in ROPE |  Rhat |      ESS |    BF
#> ------------------------------------------------------------------------------------------------------------------ -
#> (Intercept) | 207.50 | [16.51, 406.23] |   0.105 | 98.03% | [-53.18, 53.18] |     5.34% | 1.000 | 76313.00 | 0.698 (anecdotal)
#>
#> $post
#> Parameter   |  Median |           95% CI | p (MAP) |     pd |            ROPE | % in ROPE |  Rhat |      ESS |    BF
#> -------------------------------------------------------------------------------------------------------------------- -
#> (Intercept) | -168.09 | [-388.46, 47.66] |   0.295 | 93.81% | [-60.91, 60.91] |    14.10% | 1.000 | 77003.00 | 0.241 (moderate)

# lapply(lf, describe_prior)
#> $pre
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal       207.3226    1329.575
#>
#> $post
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal       -168.375    1522.681

### VLF ----
vlf = list(); set.seed(123)
vlf$pre = stan_glm(pre_vlf ~ 1, gaussian(), sft_protocol, iter = k, chains = ch, prior = normal())
vlf$post = stan_glm(post_vlf ~ 1, gaussian(), sft_protocol, iter = k, chains = ch, prior = normal())

# lapply(vlf, posterior)
#> $pre
#> Parameter   | Median |         95% CI | p (MAP) |     pd |            ROPE | % in ROPE |  Rhat |      ESS |    BF
#> ----------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |  37.87 | [-2.44, 77.84] |   0.175 | 96.85% | [-11.08, 11.08] |     8.25% | 1.000 | 75300.00 | 0.423 (anecdotal)
#>
#> $post
#> Parameter   | Median |           95% CI | p (MAP) |     pd |            ROPE | % in ROPE |  Rhat |      ESS |    BF
#> ------------------------------------------------------------------------------------------------------------------- -
#> (Intercept) | -81.88 | [-194.47, 28.91] |   0.337 | 92.67% | [-31.13, 31.13] |    15.63% | 1.000 | 77179.00 | 0.219 (moderate)

# lapply(vlf, describe_prior)
#> $pre
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal       37.83871    277.0244
#>
#> $post
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal       -82.1875    778.1493


## Indices de actividad autonómica --------------------------------------------------

### PNS ----
pns = list(); set.seed(123)
pns$pre = stan_glm(pre_pns ~ 1, gaussian(), sft_protocol, iter = k, chains = ch, prior = normal())
pns$post = stan_glm(post_pns ~ 1, gaussian(), sft_protocol, iter = k, chains = ch, prior = normal())

# lapply(pns, posterior)
#> $pre
#> Parameter   | Median |         95% CI | p (MAP) |     pd |          ROPE | % in ROPE |  Rhat |      ESS |    BF
#> ---------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |  -0.24 | [-0.48,  0.00] |   0.133 | 97.58% | [-0.07, 0.07] |     6.46% | 1.000 | 76633.00 | 0.570 (anecdotal)
#>
#> $post
#> Parameter   | Median |        95% CI | p (MAP) |     pd |          ROPE | % in ROPE |  Rhat |      ESS |    BF
#> --------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |   0.09 | [-0.07, 0.25] |   0.551 | 85.91% | [-0.05, 0.05] |    24.75% | 1.000 | 78737.00 | 0.129 (moderate)

# lapply(pns, describe_prior)
#> $pre
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal     -0.2432258    1.641803
#>
#> $post
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal      0.0884375    1.136281


### SNS ----
sns = list(); set.seed(123)
sns$pre = stan_glm(pre_sns ~ 1, gaussian(), sft_protocol, iter = k, chains = ch, prior = normal())
sns$post = stan_glm(post_sns ~ 1, gaussian(), sft_protocol, iter = k, chains = ch, prior = normal())

# lapply(sns, posterior)
#> $pre
#> Parameter   | Median |        95% CI | p (MAP) |     pd |          ROPE | % in ROPE |  Rhat |      ESS |    BF
#> ---------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |  -0.24 | [-0.48, 0.00] |   0.134 | 97.53% | [-0.07, 0.07] |     6.62% | 1.000 | 74587.00 | 0.563 (anecdotal)
#>
#> $post
#> Parameter   | Median |        95% CI | p (MAP) |     pd |          ROPE | % in ROPE |  Rhat |      ESS |    BF
#> --------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |  -0.16 | [-0.58, 0.26] |   0.747 | 77.34% | [-0.12, 0.12] |    32.50% | 1.000 | 79263.00 | 0.097 (strong)

# lapply(sns, describe_prior)
#> $pre
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal     -0.2422581    1.653591
#>
#> $post
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal     -0.1540625    2.905639


### Stress ----
stress = list(); set.seed(123)
stress$pre = stan_glm(pre_stress ~ 1, gaussian(), sft_protocol, iter = k, chains = ch, prior = normal())
stress$post = stan_glm(post_stress ~ 1, gaussian(), sft_protocol, iter = k, chains = ch, prior = normal())

# lapply(stress, posterior)
#> $pre
#> Parameter   | Median |         95% CI | p (MAP) |     pd |          ROPE | % in ROPE |  Rhat |      ESS |    BF
#> ---------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |  -2.65 | [-4.14, -1.18] |   0.004 | 99.95% | [-0.41, 0.41] |     0.23% | 1.000 | 77604.00 | 21.38 (strong)
#>
#> $post
#> Parameter   | Median |        95% CI | p (MAP) |     pd |          ROPE | % in ROPE |  Rhat |      ESS |    BF
#> --------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |   0.17 | [-1.55, 1.84] |   0.983 | 58.05% | [-0.47, 0.47] |    41.48% | 1.000 | 75924.00 | 0.073 (strong)

# lapply(stress, describe_prior)
#> $pre
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal      -2.648387    10.20169
#>
#> $post
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal        0.16875    11.78323


