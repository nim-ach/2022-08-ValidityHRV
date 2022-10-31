# ---
# title: "Análisis de la validez del protocolo"
# author: "Matías Castillo"
# date: "Agosto 11, 2022"
# output: pdf_document
# ---


# ## Paquetes y datos
  library(dplyr) # For data wrangling
  library(bayestestR) # For describing the posterior
  library(agRee) # For CCC

  data("sft_protocol") # Cargamos los datos

# ## Función personalizada
#
# Función especificada para el cálculo del alfa de cronbach

  check_cc <- function(.data, ..., seed = 123, iter = 50000, ci = .95) {
    sft_protocol <- dplyr::select(.data, ...)
    sft_protocol <- as.matrix(sft_protocol)

    set.seed(seed)
    out <- agRee::agree.ccc(
      ratings = as.matrix(sft_protocol),
      method = "mvn.jeffreys",
      nmcmc = iter,
      conf.level = ci
    )

    out <- tibble(
      ccc = out$value,
      ci = ci,
      ci_lower = out$lbound,
      ci_upper = out$ubound
    )

    plot <- agRee::agree.plot(sft_protocol)
    print(plot)
    return(out)
  }

## Pre-SFT

### Dominio de tiempo

# SDNN
check_cc(sft_protocol, f1_sft1_pre_sdnn, f1_sft2_pre_sdnn)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.773  0.95    0.697    0.841

# RMSSD
check_cc(sft_protocol, f1_sft1_pre_rmssd, f1_sft2_pre_rmssd)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.872  0.95    0.823    0.914

# Media RR
check_cc(sft_protocol, f1_sft1_pre_mean_rr, f1_sft2_pre_mean_rr)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.866  0.95    0.817    0.911

### Dominio de frecuencia

# High frequency
check_cc(sft_protocol, f1_sft1_pre_hf, f1_sft2_pre_hf)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.818  0.95    0.756    0.873

# Low frequency
check_cc(sft_protocol, f1_sft1_pre_lf, f1_sft2_pre_lf)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.366  0.95    0.256    0.474

# Very low frequency
check_cc(sft_protocol, f1_sft1_pre_vlf, f1_sft2_pre_vlf)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.383  0.95    0.247    0.507

### Índices autonómicos

# Índice PNS
check_cc(sft_protocol, f1_sft1_pre_pns, f1_sft2_pre_pns)
#> # A tibble: 1 × 4
#>      ccc    ci ci_lower ci_upper
#>    <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.0575  0.95  0.00833    0.105


# Índice SNS
check_cc(sft_protocol, f1_sft1_pre_sns, f1_sft2_pre_sns)
#> # A tibble: 1 × 7
#>   alpha    ci ci_lower ci_upper `p(>0.7)` `p(>0.8)` `p(>0.9)`
#>   <dbl> <dbl>    <dbl>    <dbl> <chr>     <chr>     <chr>
#> 1 0.799  0.95    0.718    0.866 98.3%     49%       0%

# Índice stress
check_cc(sft_protocol, f1_sft1_pre_stress, f1_sft2_pre_stress)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.660  0.95    0.551    0.758


## Post-SFT

### Dominio de tiempo

# SDNN
check_cc(sft_protocol, f1_sft1_post_sdnn, f1_sft2_post_sdnn)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.724  0.95    0.627    0.808

# RMSSD
check_cc(sft_protocol, f1_sft1_post_rmssd, f1_sft2_post_rmssd)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.871  0.95    0.821    0.914

# Media RR
check_cc(sft_protocol, f1_sft1_post_mean_rr, f1_sft2_post_mean_rr)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.824  0.95    0.758    0.881

### Dominio de frecuencia

# High frequency
check_cc(sft_protocol, f1_sft1_post_hf, f1_sft2_post_hf)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.762  0.95    0.675    0.834

# Low frequency
check_cc(sft_protocol, f1_sft1_post_lf, f1_sft2_post_lf)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.412  0.95    0.250    0.564

# Very low frequency
check_cc(sft_protocol, f1_sft1_post_vlf, f1_sft2_post_vlf)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.195  0.95   0.0133    0.368

### Índices autonómicos

# Índice PNS
check_cc(sft_protocol, f1_sft1_post_pns, f1_sft2_post_pns)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.755  0.95    0.669    0.832

# Índice SNS
check_cc(sft_protocol, f1_sft1_post_sns, f1_sft2_post_sns)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.646  0.95    0.528    0.748

# Índice stress
check_cc(sft_protocol, f1_sft1_post_stress, f1_sft2_post_stress)
#> # A tibble: 1 × 4
#>         ccc    ci  ci_lower ci_upper
#>       <dbl> <dbl>     <dbl>    <dbl>
#> 1 0.0000927  0.95 -0.000645 0.000797

