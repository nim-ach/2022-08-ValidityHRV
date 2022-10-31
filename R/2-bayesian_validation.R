
# Importamos paquetes -----------------------------------------------------

# Para análisis y visualización bayesiana
library(rstanarm)
library(bayestestR)

# Opciones multi-core
options(mc.cores = parallel::detectCores())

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

# Modelos SFT ---------------------------------------------------------

# MCMC hiperparámetros
k = 50000
ch = 5

## Dominios de tiempo ------------------------------------------------------

### RMSSD ----
rmssd = list(); set.seed(123)

rmssd$pre = stan_glm(
  formula = pre_rmssd ~ 1,
  family = gaussian(),
  subset = !is_outlier(pre_rmssd),
  data = sft_protocol,
  iter = k, chains = ch,
  prior_intercept = normal(autoscale = TRUE)
)

rmssd$post = stan_glm(
  formula = post_rmssd ~ 1,
  family = gaussian(),
  subset = !is_outlier(post_rmssd),
  data = sft_protocol,
  iter = k, chains = ch,
  prior_intercept = normal(autoscale = TRUE)
)

# lapply(rmssd, posterior)
#> $pre
#> Parameter   | Median |        95% CI | p (MAP) |     pd |          ROPE | % in ROPE |  Rhat |      ESS |    BF
#> -------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |  -0.45 | [-1.27, 0.36] |   0.533 | 86.57% | [-0.42, 0.42] |    44.99% | 1.000 | 84341.00 | 0.073
#>
#> $post
#> Parameter   | Median |        95% CI | p (MAP) |     pd |          ROPE | % in ROPE |  Rhat |      ESS |    BF
#> -------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |   0.24 | [-0.49, 0.97] |   0.802 | 73.86% | [-0.38, 0.38] |    60.09% | 1.000 | 84403.00 | 0.048


# lapply(rmssd, describe_prior)
#> $pre
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal              0    10.43409
#>
#> $post
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal              0    9.459562

### SDNN ----
sdnn = list(); set.seed(123)

sdnn$pre = stan_glm(
  formula = pre_sdnn ~ 1,
  family = gaussian(),
  subset = !is_outlier(pre_sdnn),
  data = sft_protocol,
  iter = k, chains = ch,
  prior_intercept = normal(autoscale = TRUE)
)

sdnn$post = stan_glm(
  formula = post_sdnn ~ 1,
  family = gaussian(),
  subset = !is_outlier(post_sdnn),
  data = sft_protocol,
  iter = k, chains = ch,
  prior_intercept = normal(autoscale = TRUE)
)

# lapply(sdnn, posterior)
#> $pre
#> Parameter   | Median |       95% CI | p (MAP) |     pd |          ROPE | % in ROPE |  Rhat |      ESS |   BF
#> ------------------------------------------------------------------------------------------------------------ -
#> (Intercept) |   1.90 | [0.67, 3.12] |   0.014 | 99.83% | [-0.64, 0.64] |     2.28% | 1.000 | 85393.00 | 3.42
#>
#> $post
#> Parameter   | Median |        95% CI | p (MAP) |     pd |          ROPE | % in ROPE |  Rhat |      ESS |    BF
#> -------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |   0.36 | [-1.18, 1.86] |   0.894 | 68.11% | [-0.79, 0.79] |    64.39% | 1.000 | 83343.00 | 0.043

# lapply(sdnn, describe_prior)
#> $pre
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal              0    15.98004
#>
#> $post
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal              0    19.72066

### R-R ----
mean_rr = list(); set.seed(123)

mean_rr$pre = stan_glm(
  formula = pre_mean_rr ~ 1,
  family = gaussian(),
  subset = !is_outlier(pre_mean_rr),
  data = sft_protocol,
  iter = k, chains = ch,
  prior_intercept = normal(autoscale = TRUE)
)

mean_rr$post = stan_glm(
  formula = post_mean_rr ~ 1,
  family = gaussian(),
  subset = !is_outlier(post_mean_rr),
  data = sft_protocol,
  iter = k, chains = ch,
  prior_intercept = normal(autoscale = TRUE)
)

# lapply(mean_rr, posterior)
#> $pre
#> Parameter   | Median |          95% CI | p (MAP) |     pd |          ROPE | % in ROPE |  Rhat |      ESS |    BF
#> --------------------------------------------------------------------------------------------------------------- -
#> (Intercept) | -19.62 | [-32.57, -7.06] |   0.013 | 99.85% | [-6.65, 6.65] |     2.37% | 1.000 | 85525.00 | 3.56
#>
#> $post
#> Parameter   | Median |         95% CI | p (MAP) |     pd |          ROPE | % in ROPE |  Rhat |      ESS |    BF
#> ---------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |  10.60 | [-4.68, 25.86] |   0.384 | 91.55% | [-7.88, 7.88] |    35.28% | 1.000 | 83165.00 | 0.102

# lapply(mean_rr, describe_prior)
#> $pre
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal              0    166.163
#>
#> $post
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal              0    196.9719


## Dominios de frecuencia --------------------------------------------------

### HF ----
hf = list(); set.seed(123)

hf$pre = stan_glm(
  formula = pre_hf ~ 1,
  family = gaussian(),
  subset = !is_outlier(pre_hf),
  data = sft_protocol,
  iter = k, chains = ch,
  prior_intercept = normal(autoscale = TRUE)
)

hf$post = stan_glm(
  formula = post_hf ~ 1,
  family = gaussian(),
  subset = !is_outlier(post_hf),
  data = sft_protocol,
  iter = k, chains = ch,
  prior_intercept = normal(autoscale = TRUE)
)

# lapply(hf, posterior)
#> $pre
#> Parameter   | Median |           95% CI | p (MAP) |     pd |            ROPE | % in ROPE |  Rhat |      ESS |    BF
#> -------------------------------------------------------------------------------------------------------------------- -
#> (Intercept) | -10.86 | [-114.80, 94.53] |   0.979 | 58.12% | [-54.39, 54.39] |    68.21% | 1.000 | 86568.00 | 0.040
#>
#> $post
#> Parameter   | Median |          95% CI | p (MAP) |     pd |            ROPE | % in ROPE |  Rhat |      ESS |    BF
#> ------------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |  27.87 | [-23.41, 80.42] |   0.583 | 85.56% | [-26.81, 26.81] |    46.40% | 1.000 | 82199.00 | 0.069

# lapply(hf, describe_prior)
#> $pre
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal              0    1359.648
#>
#> $post
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal              0    670.24

### LF ----
lf = list(); set.seed(123)

lf$pre = stan_glm(
  formula = pre_lf ~ 1,
  family = gaussian(),
  subset = !is_outlier(pre_lf),
  data = sft_protocol,
  iter = k, chains = ch,
  prior_intercept = normal(autoscale = TRUE)
)

lf$post = stan_glm(
  formula = post_lf ~ 1,
  family = gaussian(),
  subset = !is_outlier(post_lf),
  data = sft_protocol,
  iter = k, chains = ch,
  prior_intercept = normal(autoscale = TRUE)
)


# lapply(lf, posterior)
#> $pre
#> Parameter   | Median |         95% CI | p (MAP) |     pd |            ROPE | % in ROPE |  Rhat |      ESS |    BF
#> ------------------------------------------------------------------------------------------------------------------ -
#> (Intercept) |  72.07 | [7.88, 136.75] |   0.088 | 98.60% | [-33.39, 33.39] |    11.97% | 1.000 | 82025.00 | 0.439
#>
#> $post
#> Parameter   |  Median |          95% CI | p (MAP) |     pd |            ROPE | % in ROPE |  Rhat |      ESS |    BF
#> -------------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |  32.28 | [-82.65, 146.68] |   0.850 | 71.15% | [-59.41, 59.41] |    62.46% | 1.000 | 85086.00 | 0.045

# lapply(lf, describe_prior)
#> $pre
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal              0    834.704
#>
#> $post
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal              0    1485.14

### VLF ----
vlf = list(); set.seed(123)

vlf$pre = stan_glm(
  formula = pre_vlf ~ 1,
  family = gaussian(),
  subset = !is_outlier(pre_vlf),
  data = sft_protocol,
  iter = k, chains = ch,
  prior_intercept = normal(autoscale = TRUE)
)

vlf$post = stan_glm(
  formula = post_vlf ~ 1,
  family = gaussian(),
  subset = !is_outlier(post_vlf),
  data = sft_protocol,
  iter = k, chains = ch,
  prior_intercept = normal(autoscale = TRUE)
)

# lapply(vlf, posterior)
#> $pre
#> Parameter   | Median |        95% CI | p (MAP) |     pd |          ROPE | % in ROPE |  Rhat |      ESS |    BF
#> ----------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |  17.80 | [3.19, 32.95] |   0.067 | 99.01% | [-7.74, 7.74] |     9.12% | 1.000 | 84127.00 | 0.622
#>
#> $post
#> Parameter   | Median |          95% CI | p (MAP) |     pd |            ROPE | % in ROPE |  Rhat |      ESS |    BF
#> ------------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |  -5.67 | [-49.68, 40.34] |   0.970 | 59.78% | [-23.44, 23.44] |    68.02% | 1.000 | 87034.00 | 0.040

# lapply(vlf, describe_prior)
#> $pre
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal              0    193.4702
#>
#> $post
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal              0    586.0416


## Indices de actividad autonómica --------------------------------------------------

### PNS ----
pns = list(); set.seed(123)

pns$pre = stan_glm(
  formula = pre_pns ~ 1,
  family = gaussian(),
  subset = !is_outlier(pre_pns),
  data = sft_protocol,
  iter = k, chains = ch,
  prior_intercept = normal(autoscale = TRUE)
)

pns$post = stan_glm(
  formula = post_pns ~ 1,
  family = gaussian(),
  subset = !is_outlier(post_pns),
  data = sft_protocol,
  iter = k, chains = ch,
  prior_intercept = normal(autoscale = TRUE)
)

# lapply(pns, posterior)
#> $pre
#> Parameter   | Median |        95% CI | p (MAP) |     pd |          ROPE | % in ROPE |  Rhat |      ESS |    BF
#> ---------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |  -0.74 | [-1.86, 0.35] |   0.423 | 90.80% | [-0.57, 0.57] |    37.02% | 1.000 | 82508.00 | 0.094
#>
#> $post
#> Parameter   | Median |        95% CI | p (MAP) |     pd |          ROPE | % in ROPE |  Rhat |      ESS |    BF
#> --------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |   0.08 | [-0.03, 0.18] |   0.359 | 92.39% | [-0.06, 0.06] |    33.24% | 1.000 | 83139.00 | 0.109

# lapply(pns, describe_prior)
#> $pre
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal              0    14.2268
#>
#> $post
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal              0    1.377497


### SNS ----
sns = list(); set.seed(123)

sns$pre = stan_glm(
  formula = pre_sns ~ 1,
  family = gaussian(),
  subset = !is_outlier(pre_sns),
  data = sft_protocol,
  iter = k, chains = ch,
  prior_intercept = normal(autoscale = TRUE)
)

sns$post = stan_glm(
  formula = post_sns ~ 1,
  family = gaussian(),
  subset = !is_outlier(post_sns),
  data = sft_protocol,
  iter = k, chains = ch,
  prior_intercept = normal(autoscale = TRUE)
)

# lapply(sns, posterior)
#> $pre
#> Parameter   | Median |        95% CI | p (MAP) |     pd |          ROPE | % in ROPE |  Rhat |      ESS |    BF
#> ---------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |  -0.18 | [-0.48, 0.12] |   0.521 | 87.51% | [-0.15, 0.15] |    43.01% | 1.000 | 84513.00 | 0.077
#>
#> $post
#> Parameter   | Median |        95% CI | p (MAP) |     pd |          ROPE | % in ROPE |  Rhat |      ESS |    BF
#> --------------------------------------------------------------------------------------------------------------- -
#> (Intercept) |  -0.16 | [-0.49, 0.18] |   0.643 | 82.27% | [-0.17, 0.17] |    51.20% | 1.000 | 83670.00 | 0.060

# lapply(sns, describe_prior)
#> $pre
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal              0    3.86994
#>
#> $post
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal              0    4.365077


### Stress ----
stress = list(); set.seed(123)

stress$pre = stan_glm(
  formula = pre_stress ~ 1,
  family = gaussian(),
  subset = !is_outlier(pre_stress),
  data = sft_protocol,
  iter = k, chains = ch,
  prior_intercept = normal(autoscale = TRUE)
)

stress$post = stan_glm(
  formula = post_stress ~ 1,
  family = gaussian(),
  subset = !is_outlier(post_stress),
  data = sft_protocol,
  iter = k, chains = ch,
  prior_intercept = normal(autoscale = TRUE)
)

# lapply(stress, posterior)
#> $pre
#> Parameter   | Median |             95% CI | p (MAP) |     pd |              ROPE | % in ROPE |  Rhat |      ESS |    BF
#> ---------------------------------------------------------------------------------------------------------------- -
#> (Intercept) | 425.40 | [-412.32, 1271.95] |   0.596 | 83.99% | [-437.25, 437.25] |    49.01% | 1.000 | 83219.00 | 0.064
#>
#> $post
#> Parameter   | Median |             95% CI | p (MAP) |     pd |              ROPE | % in ROPE |  Rhat |      ESS |    BF
#> --------------------------------------------------------------------------------------------------------------- -
#> (Intercept) | 424.26 | [-413.45, 1278.39] |   0.608 | 83.99% | [-435.71, 435.71] |    48.72% | 1.000 | 83694.00 | 0.064

# lapply(stress, describe_prior)
#> $pre
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal              0    10931.18
#>
#> $post
#>     Parameter Prior_Distribution Prior_Location Prior_Scale
#> 1 (Intercept)             normal              0    10892.82


# Guardamos los modelos ---------------------------------------------------

saveRDS(rmssd, file = "models/rmssd.rds")
saveRDS(sdnn, file = "models/sdnn.rds")
saveRDS(mean_rr, file = "models/mean_rr.rds")
saveRDS(hf, file = "models/hf.rds")
saveRDS(lf, file = "models/lf.rds")
saveRDS(vlf, file = "models/vlf.rds")
saveRDS(pns, file = "models/pns.rds")
saveRDS(sns, file = "models/sns.rds")
saveRDS(stress, file = "models/stress.rds")
