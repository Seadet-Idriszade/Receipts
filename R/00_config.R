suppressPackageStartupMessages({
  library(data.table)
})

CFG <- list(
  raw_file   = "fp_final.csv.gz",
  out_dir    = "output",
  app_data   = file.path("output", "app_data.rds"),
  cache_dir  = file.path("output", "cache")
)

PAR <- list(
  day_mcd_quantile    = 0.975,
  min_coverage        = 0.55,
  price_z_cut         = 3.5,
  price_min_obs       = 30,
  iforest_ntrees      = 150,
  iforest_sample      = 256,
  iforest_flag_q      = 0.99,
  kmeans_k_range      = 3:7,
  fc_max_h            = 14,
  fc_min_train        = 12,
  fc_backtest_h       = 7,
  fdr_alpha           = 0.05,
  min_effect_delta    = 0.10,
  amt_as_qnt_price_hi = 1.05,
  amt_as_qnt_min_qnt  = 500
)

PAL <- list(
  shell    = "#111C2B",
  shell2   = "#1A2738",
  shline   = "#2A3B52",
  shink    = "#E8EEF6",
  shmuted  = "#93A6BD",
  card     = "#FFFFFF",
  bg       = "#F4F7FA",
  line     = "#E3E9F0",
  grid     = "#EDF1F6",
  ink      = "#16293F",
  slate    = "#55697F",
  muted    = "#8296AC",
  primary  = "#1F6FB8",
  primary2 = "#4D9BE0",
  teal     = "#0E8C7D",
  amber    = "#D08705",
  red      = "#CE3B32",
  purple   = "#7152B0",
  grey     = "#9AA9BA",
  ink2     = "#33475E"
)

PAL_SERIES <- c("#1F6FB8", "#0E8C7D", "#D08705", "#7152B0",
                "#CE3B32", "#3FA7D6", "#5BA87C", "#B3671A")

SEV_COL <- c("kritik" = PAL$red, "yüksək" = "#D9611C",
             "orta" = PAL$amber, "aşağı" = PAL$teal, "məlumat" = PAL$slate)

GUN_AD <- c("Bazar ertəsi", "Çərşənbə axşamı", "Çərşənbə",
            "Cümə axşamı", "Cümə", "Şənbə", "Bazar")

gun_adi <- function(d) GUN_AD[as.integer(format(as.Date(d), "%u"))]

GUN_TIP <- c(
  normal  = "Normal",
  backlog = "Toplu yükləmə (backlog)",
  kesinti = "Məlumat axını kəsintisi",
  qismi   = "Qismən ötürülmə",
  bos     = "Heç bir qeyd yoxdur",
  kenar   = "Çoxölçülü kənarlaşma"
)

fmt_n <- function(x, digits = 0) {
  ifelse(is.na(x), "–",
         formatC(round(x, digits), format = "f", digits = digits,
                 big.mark = " ", decimal.mark = ","))
}

fmt_qisa <- function(x) {
  if (!length(x)) return(character(0))
  vapply(x, function(v) {
    if (!is.finite(v)) return("–")
    if (abs(v) >= 1e6) return(sprintf("%.2f mln", v / 1e6))
    if (abs(v) >= 1e3) return(sprintf("%.1f min", v / 1e3))
    if (abs(v - round(v)) > 1e-3) return(sprintf("%.2f", v))
    sprintf("%.0f", v)
  }, character(1))
}

fmt_faiz <- function(x, digits = 1) {
  ifelse(is.na(x), "–", sprintf(paste0("%.", digits, "f%%"), 100 * x))
}

robust_z <- function(x) {
  m <- stats::median(x, na.rm = TRUE)
  s <- stats::mad(x, center = m, na.rm = TRUE)
  if (!is.finite(s) || s < 1e-9) s <- stats::sd(x, na.rm = TRUE)
  if (!is.finite(s) || s < 1e-9) return(rep(0, length(x)))
  (x - m) / s
}

safe_div <- function(a, b, alt = 0) ifelse(is.finite(b) & b != 0, a / b, alt)

hhi <- function(v) {
  v <- v[is.finite(v) & v > 0]
  if (!length(v)) return(NA_real_)
  p <- v / sum(v)
  sum(p^2)
}

qisalt <- function(x, n = 34) {
  x <- as.character(x)
  ifelse(nchar(x) > n, paste0(substr(x, 1, n - 2), "…"), x)
}

log_addim <- function(...) {
  cat(sprintf("[%s] ", format(Sys.time(), "%H:%M:%S")), ..., "\n", sep = "")
  utils::flush.console()
}