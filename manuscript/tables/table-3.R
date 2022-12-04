# Cargamos los paquetes ---------------------------------------------------

library(data.table)
library(gtsummary)
library(gt)

# Cargamos funcion auxiliar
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

  return(out)
}

# Cargamos los datos
data("sft_protocol")
sft_protocol <- as.data.table(sft_protocol)

# Generamos tabla con descriptivos ----------------------------------------

ind <- names(sft_protocol)
ind <- grep("rmssd|sdnn|mean_rr|hf|lf|pns|sns|stress", ind, value = TRUE) |>
  grep(pattern = "f1", value = TRUE) |>
  grep(pattern = "peri", value = TRUE, invert = TRUE)

vars <- c("rmssd", "sdnn", "mean_rr", "hf", "lf", "vlf", "sns", "pns", "stress")
var_names <- c("RMSSD", "SDNN", "Mean RR", "HF", "LF", "VLF", "SNS", "PNS", "Stress")

tbl_data <- melt.data.table(
  data = sft_protocol[, .SD, .SDcols = c("id", ind)],
  id.vars = "id"
)

tbl_data[, `:=`(
  sft = fcase(grepl("sft1", variable), "SFT-1",
              grepl("sft2", variable), "SFT-2"),
  measure = fcase(grepl("pre", variable), "Pre",
                  grepl("post", variable), "Post"),
  variable = factor(
    x = gsub("f1_|sft1_|sft2_|pre_|post_", "", variable),
    levels = vars, labels = var_names
  )
)]

tbl_data <- dcast(tbl_data, ... ~ sft, value.var = "value")

gt_tbl <- tbl_data[, check_cc(.SD, `SFT-1`, `SFT-2`), list(variable, measure)]

gt_tbl[, measure := factor(measure, levels = c("Pre", "Post"), labels = c("∆ HRV-pre", "∆ HRV-post"))][]

gt_tbl[, ci := effectsize::interpret_r(ccc, rules = "evans1996")
       ][, ci := stringr::str_to_title(ci)][]

gt_tbl[, `:=`(ccc = round(ccc, 3),
              ci_lower = round(ci_lower, 3),
              ci_upper = round(ci_upper, 3))][]


names(gt_tbl) <- c("Parameter", "Measurement", "CCC", "Interpretation", "Low", "High")

tbl <- gt(gt_tbl[order(Measurement)], groupname_col = "Measurement") |>
  gt::tab_spanner(label = md("**CI 95%**"), columns = 5:6) |>
  gt::tab_style(style = cell_text(weight = "bold"), locations = cells_column_labels()) |>
  gt::tab_footnote(footnote = "CCC = Lin's concordance correlation coefficient",
               locations = cells_column_labels(columns = CCC)) |>
  gt::tab_footnote(footnote = "Interpretation according to Evans (1996)",
               locations = cells_column_labels(columns = Interpretation)) |>
  gt::tab_footnote(footnote = "CI = Credible Interval",
               locations = cells_column_spanners(spanners = "**CI 95%**"))

print(tbl)

saveRDS(tbl, "manuscript/tables/table-3.RDS")
gtsave(tbl, filename = "manuscript/tables/table-3.pdf")
gtsave(tbl, filename = "manuscript/tables/table-3.html")
