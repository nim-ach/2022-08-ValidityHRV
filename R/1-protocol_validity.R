# ---
# title: "Análisis de la validez del protocolo"
# author: "Matías Castillo"
# date: "Agosto 11, 2022"
# output: pdf_document
# ---


# ## Paquetes y datos
  library(dplyr) # For data wrangling
  library(data.table) # For data wrangling
  library(bayestestR) # For describing the posterior
  library(agRee) # For CCC

  data("sft_protocol") # Cargamos los datos
  sft_protocol <- as.data.table(sft_protocol)

# ## Función personalizada
#
# Función especificada para el cálculo del alfa de cronbach

  check_cc <- function(.data, ..., seed = 123, iter = 50000, ci = .95) {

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

    sft_protocol <- dplyr::select(.data, ...)
    sft_protocol <- dplyr::filter(sft_protocol, dplyr::if_all(dplyr::everything(), ~ !is_outlier(.x)))
    sft_protocol <- as.matrix(sft_protocol)

    set.seed(seed)
    out <- agRee::agree.ccc(
      ratings = as.matrix(sft_protocol),
      method = "mvn.jeffreys",
      nmcmc = iter,
      conf.level = ci
    )

    out <- dplyr::tibble(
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
#> 1 0.651  0.95    0.534    0.751

# RMSSD
check_cc(sft_protocol, f1_sft1_pre_rmssd, f1_sft2_pre_rmssd)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.722  0.95    0.624    0.808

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
#> 1 0.449  0.95    0.285    0.601

# Low frequency
check_cc(sft_protocol, f1_sft1_pre_lf, f1_sft2_pre_lf)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.376  0.95    0.201    0.540

# Very low frequency
check_cc(sft_protocol, f1_sft1_pre_vlf, f1_sft2_pre_vlf)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.335  0.95    0.159    0.502

### Índices autonómicos

# Índice PNS
check_cc(sft_protocol, f1_sft1_pre_pns, f1_sft2_pre_pns)
#> # A tibble: 1 × 4
#>      ccc    ci ci_lower ci_upper
#>    <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.769  0.95    0.687    0.840


# Índice SNS
check_cc(sft_protocol, f1_sft1_pre_sns, f1_sft2_pre_sns)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.839  0.95    0.778    0.893

# Índice stress
check_cc(sft_protocol, f1_sft1_pre_stress, f1_sft2_pre_stress)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.716  0.95    0.614    0.800


## Post-SFT

### Dominio de tiempo

# SDNN
check_cc(sft_protocol, f1_sft1_post_sdnn, f1_sft2_post_sdnn)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.712  0.95    0.608    0.801

# RMSSD
check_cc(sft_protocol, f1_sft1_post_rmssd, f1_sft2_post_rmssd)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.755  0.95    0.666    0.832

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
#> 1 0.703  0.95    0.599    0.794

# Low frequency
check_cc(sft_protocol, f1_sft1_post_lf, f1_sft2_post_lf)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.656  0.95    0.538    0.761

# Very low frequency
check_cc(sft_protocol, f1_sft1_post_vlf, f1_sft2_post_vlf)
#> # A tibble: 1 × 4
#>     ccc    ci ci_lower ci_upper
#>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 0.361  0.95    0.199    0.520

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
#> 1 0.780  0.95    0.698    0.849

# Índice stress
check_cc(sft_protocol, f1_sft1_post_stress, f1_sft2_post_stress)
#> # A tibble: 1 × 4
#>         ccc    ci  ci_lower ci_upper
#>       <dbl> <dbl>     <dbl>    <dbl>
#> 1 0.726  0.95    0.628    0.811

