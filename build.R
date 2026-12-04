t_start <- Sys.time()

if (!dir.exists("R")) stop("Bu skript layihə qovluğundan işə salınmalıdır (R/ alt-qovluğu görünmür).")

source("R/00_config.R", encoding = "UTF-8")
source("R/01_prepare.R", encoding = "UTF-8")
source("R/02_anomaly.R", encoding = "UTF-8")
source("R/03_forecast.R", encoding = "UTF-8")
source("R/04_insights.R", encoding = "UTF-8")

dir.create(CFG$out_dir, showWarnings = FALSE, recursive = TRUE)
setDTthreads(0)

log_addim("=== MƏRHƏLƏ 1: Datanın hazırlanması ===")
P <- prepare_data()
df <- P$raw
P$raw <- NULL
gc()

log_addim("=== MƏRHƏLƏ 2: Anomaliya mühərriki ===")


log_addim("2.1  Məlumat örtüyü (sabit mağaza paneli)")
cov_res <- estimate_coverage(P$store_day, P$daily)
log_addim("     panel ölçüsü: ", cov_res$n_panel, " mağaza")

log_addim("2.2  Gün səviyyəsində çoxölçülü model (Mahalanobis)")
day_mcd <- detect_day_anomalies(P$daily, cov_res)
log_addim("     təmiz günlərdən öyrənildi: ", day_mcd$n_train,
          " gün | işarələnən: ", day_mcd$n_anom)

log_addim("2.2b Hər iki detektorun birləşdirilməsi")
day_res <- finalize_day_flags(day_mcd, cov_res)
log_addim("     MCD: ", day_res$n_mcd, " | örtük: ", day_res$n_ortuk,
          " | birlikdə: ", day_res$n_anom, " / ", nrow(P$daily), " gün")
print(day_res$daily[anom == TRUE, .(rec_date, gun, setir, magaza,
                                    ortuk = round(ortuk, 3), tip, detektor)])

log_addim("2.3  İzolyasiya Meşəsi (mağaza anomaliyaları)")
store_an <- detect_store_anomalies(P$store_feat)
log_addim("     işarələnən mağaza: ", sum(store_an$if_anom, na.rm = TRUE))

log_addim("2.4  Mağaza seqmentasiyası (k-means + siluet)")
seg <- segment_stores(P$store_feat)
log_addim("     avtomatik seçilən klaster sayı: k = ", seg$k)
print(seg$profil[, .(klaster, ad, magaza, gelir = round(gelir), pay = round(pay, 3))])

store_an <- merge(store_an,
                  seg$store[, .(pos, klaster, klaster_ad)],
                  by = "pos", all.x = TRUE)
setorder(store_an, -if_skor)

log_addim("2.5  Rəqəm profili testi (Benford məntiqi)")
dig <- digit_profile_test(df)
log_addim("     yoxlanan mağaza: ", nrow(dig$store),
          "; FDR-dən sonra şübhəli: ", sum(dig$store$supheli))

log_addim("2.6  Qiymət anomaliyaları (məhsul daxili robust z)")
price_an <- detect_price_anomalies(df, P$prod_price)
log_addim("     aşkarlanan mağaza–məhsul cütü: ", nrow(price_an))

rm(df); gc()

log_addim("=== MƏRHƏLƏ 3: Proqnoz mühərriki ===")

all_dates <- P$daily$rec_date
ok_dates  <- day_res$daily[anom == FALSE & setir > 0, rec_date]
log_addim("     modelə verilən etibarlı gün sayı: ", length(ok_dates))

log_addim("3.1  Ümumi gəlir")
fc_gelir <- forecast_series(P$daily[, .(rec_date, v = gelir)],
                            ok_dates, all_dates, label = "Ümumi gəlir")
if (!is.null(fc_gelir)) {
  log_addim("     qalib model: ", fc_gelir$qalib_ad,
            "  |  MASE = ", sprintf("%.3f", fc_gelir$mase),
            "  |  sınaq sayı = ", fc_gelir$n_test)
  print(fc_gelir$models[, .(ad, MASE = round(MASE, 3), MAPE = round(MAPE, 1),
                            MAE = round(MAE), n_test)])
}

log_addim("3.2  Əməliyyat sayı")
fc_setir <- forecast_series(P$daily[, .(rec_date, v = setir)],
                            ok_dates, all_dates, label = "Əməliyyat sayı")

log_addim("3.3  Komponentlər (mağaza × əməliyyat × orta çek)")
fc_komp <- forecast_components(P$daily, ok_dates, all_dates, h = PAR$fc_max_h)

log_addim("3.4  Kateqoriyalar üzrə")
top_kat <- P$cube[, .(g = sum(gelir)), by = category][order(-g)][1:5, as.character(category)]
fc_kat <- lapply(top_kat, function(k) {
  r <- tryCatch(forecast_series(P$cube[category == k, .(v = sum(gelir)), by = rec_date],
                                ok_dates, all_dates, label = k),
                error = function(e) NULL)
  if (!is.null(r)) log_addim("     ", k, ": ", r$qalib_ad,
                             " (MASE ", sprintf("%.2f", r$mase), ")")
  r
})
names(fc_kat) <- top_kat
fc_kat <- Filter(Negate(is.null), fc_kat)

log_addim("3.5  Coğrafi qruplar və məhsul tipi")
fc_reg <- lapply(c("Bakı", "Regionlar"), function(k)
  tryCatch(forecast_series(P$cube[region_grp == k, .(v = sum(gelir)), by = rec_date],
                           ok_dates, all_dates, label = k),
           error = function(e) NULL))
names(fc_reg) <- c("Bakı", "Regionlar")
fc_reg <- Filter(Negate(is.null), fc_reg)

tipler <- as.character(unique(P$cube$product_type))
fc_tip <- lapply(tipler, function(k)
  tryCatch(forecast_series(P$cube[product_type == k, .(v = sum(gelir)), by = rec_date],
                           ok_dates, all_dates, label = k),
           error = function(e) NULL))
names(fc_tip) <- tipler
fc_tip <- Filter(Negate(is.null), fc_tip)

log_addim("=== MƏRHƏLƏ 4: Hipotez mühərriki ===")
HYP <- run_hypotheses(P$smp, day_res$daily, P$cube)
log_addim("     aparılan test: ", nrow(HYP),
          " | FDR-dən sonra əhəmiyyətli: ", sum(HYP$netice == "var"))

log_addim("=== MƏRHƏLƏ 5: Tapıntıların yaradılması ===")

A <- list(day = day_res, cov = cov_res, store = store_an, seg = seg,
          digit = dig, price = price_an, fc_gelir = fc_gelir)

FIND <- build_findings(P, A)
log_addim("     yaradılan tapıntı: ", nrow(FIND))
print(FIND[, .(nomre, ciddilik, baslik)])

log_addim("=== MƏRHƏLƏ 6: app_data.rds yazılır ===")

yungullesdir <- function(r) {
  if (is.null(r)) return(NULL)
  list(label = r$label, fc = r$fc, models = r$models,
       qalib = r$qalib, qalib_ad = r$qalib_ad,
       mase = r$mase, mape = r$mape, n_test = r$n_test,
       n_train = r$n_train, etibar = r$etibar,
       hist = r$series[ok == TRUE, .(rec_date, v)],
       tam  = r$series[, .(rec_date, v, ok)])
}

APP <- list(
  meta = list(
    qurulma  = Sys.time(),
    versiya  = "2.0",
    r_versiya = paste(R.version$major, R.version$minor, sep = "."),
    muddet_san = as.numeric(difftime(Sys.time(), t_start, units = "secs"))
  ),
  info       = P$info,
  daily      = day_res$daily,
  day_hedd   = day_res$hedd,
  coverage   = cov_res$coverage,
  n_panel    = cov_res$n_panel,
  ok_dates   = ok_dates,
  cube       = P$cube,
  smp        = P$smp,
  profit_cov = P$profit_cov,
  cat_stats  = P$cat_stats,
  ay_stats   = P$ay_stats,
  fmt_stats  = P$fmt_stats,
  top_tx     = P$top_tx,
  top_prod_fmt = P$top_prod_fmt,
  bottom_prod_fmt = P$bottom_prod_fmt,
  top_pos_fmt  = P$top_pos_fmt,
  bottom_pos_fmt  = P$bottom_pos_fmt,
  an_spread    = P$an_spread,
  an_kritik    = P$an_kritik,
  ad_xulase    = P$ad_xulase,
  na_xulase    = P$na_xulase,
  top_prod   = P$top_prod,
  prod_price = P$prod_price[order(-gelir)][1:3000],

  store      = store_an[, .(pos, gelir, setir, orta_cek, gun_say, mehsul_say,
                            q_cv, kat_hhi, we_pay, gun_cv, amt_pay, ad_bos_pay,
                            yuv_pay, aktiv_pay, mehsul_tx, if_skor, if_anom,
                            sebeb, sebeb_z, klaster, klaster_ad)],
  seg_profil = seg$profil,
  seg_k      = seg$k,
  seg_siluet = seg$siluet,
  digit      = dig,
  price_an   = price_an[1:min(500, nrow(price_an))],
  an_zerer   = P$an_zerer,
  an_prof_gt = P$an_prof_gt,
  an_ad      = P$an_ad,
  an_amt     = P$an_amt,


  fc_gelir = yungullesdir(fc_gelir),
  fc_setir = yungullesdir(fc_setir),
  fc_komp  = fc_komp,
  fc_kat   = lapply(fc_kat, yungullesdir),
  fc_reg   = lapply(fc_reg, yungullesdir),
  fc_tip   = lapply(fc_tip, yungullesdir),

  hyp   = HYP,
  find  = FIND
)

tmp <- paste0(CFG$app_data, ".tmp")
saveRDS(APP, tmp, compress = "gzip")
if (file.exists(CFG$app_data)) file.remove(CFG$app_data)
file.rename(tmp, CFG$app_data)

log_addim("HAZIRDIR: ", CFG$app_data, "  (",
          round(file.size(CFG$app_data) / 1e6, 1), " MB)")
log_addim("Ümumi müddət: ",
          round(as.numeric(difftime(Sys.time(), t_start, units = "mins")), 1), " dəqiqə")
