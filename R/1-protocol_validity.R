#' ---
#' title: "Análisis de la validez del protocolo"
#' author: "Matías Castillo"
#' date: "Agosto 11, 2022"
#' output: pdf_document
#' ---


#' ## Paquetes y datos

#+ message=FALSE, warning=FALSE
  library(dplyr) # For data wrangling
  library(ltm) # For cronbach alpha

  data("sft_protocol")

#' ## Función personalizada
#'
#' Función especificada para el cálculo del alfa de cronbach

  check_cronbach <- function(.data, ..., seed = 123, nboot = 5000, ci = TRUE) {
    sft_protocol <- dplyr::select(.data, ...)

    set.seed(seed)
    out <- ltm::cronbach.alpha(
      data = sft_protocol,
      standardized = TRUE,
      CI = ci,
      B = nboot,
      na.rm = TRUE
    )

    out$alpha <- round(out$alpha, 3)
    out$ci <- round(out$ci, 3)

    output <- paste0("alpha = ", out$alpha, ", CI95% [",
           paste(unname(out$ci), collapse = ", "), "]")
    cat(output)
  }

#' ## Pre-SFT

#' ### Dominio de frecuencia
#'
#' High frequency
#+ results='asis', echo=FALSE
check_cronbach(sft_protocol, f1_sft1_pre_hf, f1_sft2_pre_hf)

#' Low frequency
#+ results='asis', echo=FALSE
check_cronbach(sft_protocol, f1_sft1_pre_lf, f1_sft2_pre_lf)

#' Very low frequency
#+ results='asis', echo=FALSE
check_cronbach(sft_protocol, f1_sft1_pre_vlf, f1_sft2_pre_vlf)


#' ### Dominio de tiempo
#'
#' SDNN
#+ results='asis', echo=FALSE
check_cronbach(sft_protocol, f1_sft1_pre_sdnn, f1_sft2_pre_sdnn)

#' RMSSD
#+ results='asis', echo=FALSE
check_cronbach(sft_protocol, f1_sft1_pre_rmssd, f1_sft2_pre_rmssd)

#' Media RR
#+ results='asis', echo=FALSE
check_cronbach(sft_protocol, f1_sft1_pre_mean_rr, f1_sft2_pre_mean_rr)


#' ### Otros
#'
#' SD1
#+ results='asis', echo=FALSE
check_cronbach(sft_protocol, f1_sft1_pre_sd1, f1_sft2_pre_sd1)

#' SD2
#+ results='asis', echo=FALSE
check_cronbach(sft_protocol, f1_sft1_pre_sd2, f1_sft2_pre_sd2)

#' Índice PNS
#+ results='asis', echo=FALSE
check_cronbach(sft_protocol, f1_sft1_pre_pns, f1_sft2_pre_pns)

#' Índice SNS
#+ results='asis', echo=FALSE
check_cronbach(sft_protocol, f1_sft1_pre_sns, f1_sft2_pre_sns)


#' ## Post-SFT

#' ### Dominio de frecuencia
#'
#' High frequency
#+ results='asis', echo=FALSE
check_cronbach(sft_protocol, f1_sft1_post_hf, f1_sft2_post_hf)

#' Low frequency
#+ results='asis', echo=FALSE
check_cronbach(sft_protocol, f1_sft1_post_lf, f1_sft2_post_lf)

#' Very low frequency
#+ results='asis', echo=FALSE
check_cronbach(sft_protocol, f1_sft1_post_vlf, f1_sft2_post_vlf)


#' ### Dominio de tiempo
#'
#' SDNN
#+ results='asis', echo=FALSE
check_cronbach(sft_protocol, f1_sft1_post_sdnn, f1_sft2_post_sdnn)

#' RMSSD
#+ results='asis', echo=FALSE
check_cronbach(sft_protocol, f1_sft1_post_rmssd, f1_sft2_post_rmssd)

#' Media RR
#+ results='asis', echo=FALSE
check_cronbach(sft_protocol, f1_sft1_post_mean_rr, f1_sft2_post_mean_rr)


#' ### Otros
#'
#' SD1
#+ results='asis', echo=FALSE
check_cronbach(sft_protocol, f1_sft1_post_sd1, f1_sft2_post_sd1)

#' SD2
#+ results='asis', echo=FALSE
check_cronbach(sft_protocol, f1_sft1_post_sd2, f1_sft2_post_sd2)

#' Índice PNS
#+ results='asis', echo=FALSE
check_cronbach(sft_protocol, f1_sft1_post_pns, f1_sft2_post_pns)

#' Índice SNS
#+ results='asis', echo=FALSE
check_cronbach(sft_protocol, f1_sft1_post_sns, f1_sft2_post_sns)


#' ## Delta-SFT


#' ### Dominio de frecuencia
#'
#' High frequency
#+ results='asis', echo=FALSE
mutate(.data = sft_protocol,
       f1_sft1_delta_hf = f1_sft1_post_hf/f1_sft1_pre_hf,
       f1_sft2_delta_hf = f1_sft2_post_hf/f1_sft2_pre_hf) |>
  check_cronbach(f1_sft1_delta_hf, f1_sft2_delta_hf)

#' Low frequency
#+ results='asis', echo=FALSE
mutate(.data = sft_protocol,
       f1_sft1_delta_lf = f1_sft1_post_lf/f1_sft1_pre_lf,
       f1_sft2_delta_lf = f1_sft2_post_lf/f1_sft2_pre_lf) |>
  check_cronbach(f1_sft1_delta_lf, f1_sft2_delta_lf)

#' Very low frequency
#+ results='asis', echo=FALSE
mutate(.data = sft_protocol,
       f1_sft1_delta_vlf = f1_sft1_post_vlf/f1_sft1_pre_vlf,
       f1_sft2_delta_vlf = f1_sft2_post_vlf/f1_sft2_pre_vlf) |>
  check_cronbach(f1_sft1_delta_vlf, f1_sft2_delta_vlf)


#' ### Dominio de tiempo
#'
#' SDNN
#+ results='asis', echo=FALSE
mutate(.data = sft_protocol,
       f1_sft1_delta_sdnn = f1_sft1_post_sdnn/f1_sft1_pre_sdnn,
       f1_sft2_delta_sdnn = f1_sft2_post_sdnn/f1_sft2_pre_sdnn) |>
  check_cronbach(f1_sft1_delta_sdnn, f1_sft2_delta_sdnn)

#' RMSSD
#+ results='asis', echo=FALSE
mutate(.data = sft_protocol,
       f1_sft1_delta_rmssd = f1_sft1_post_rmssd/f1_sft1_pre_rmssd,
       f1_sft2_delta_rmssd = f1_sft2_post_rmssd/f1_sft2_pre_rmssd) |>
  check_cronbach(f1_sft1_delta_rmssd, f1_sft2_delta_rmssd)

#' Media RR
#+ results='asis', echo=FALSE
mutate(.data = sft_protocol,
       f1_sft1_delta_mean_rr = f1_sft1_post_mean_rr/f1_sft1_pre_mean_rr,
       f1_sft2_delta_mean_rr = f1_sft2_post_mean_rr/f1_sft2_pre_mean_rr) |>
  check_cronbach(f1_sft1_delta_mean_rr, f1_sft2_delta_mean_rr)


#' ### Otros
#'
#' SD1
#+ results='asis', echo=FALSE
mutate(.data = sft_protocol,
       f1_sft1_delta_sd1 = f1_sft1_post_sd1/f1_sft1_pre_sd1,
       f1_sft2_delta_sd1 = f1_sft2_post_sd1/f1_sft2_pre_sd1) |>
  check_cronbach(f1_sft1_delta_sd1, f1_sft2_delta_sd1)

#' SD2
#+ results='asis', echo=FALSE
mutate(.data = sft_protocol,
       f1_sft1_delta_sd2 = f1_sft1_post_sd2/f1_sft1_pre_sd2,
       f1_sft2_delta_sd2 = f1_sft2_post_sd2/f1_sft2_pre_sd2) |>
  check_cronbach(f1_sft1_delta_sd2, f1_sft2_delta_sd2)

#' Índice PNS
#+ results='asis', echo=FALSE
mutate(.data = sft_protocol,
       f1_sft1_delta_pns = f1_sft1_post_pns/f1_sft1_pre_pns,
       f1_sft2_delta_pns = f1_sft2_post_pns/f1_sft2_pre_pns) |>
  check_cronbach(f1_sft1_delta_pns, f1_sft2_delta_pns)

#' Índice SNS
#+ results='asis', echo=FALSE
mutate(.data = sft_protocol,
       f1_sft1_delta_sns = f1_sft1_post_sns/f1_sft1_pre_sns,
       f1_sft2_delta_sns = f1_sft2_post_sns/f1_sft2_pre_sns) |>
  check_cronbach(f1_sft1_delta_sns, f1_sft2_delta_sns)
