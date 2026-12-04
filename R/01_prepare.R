prepare_data <- function(raw_file = CFG$raw_file) {

  log_addim("1/8  Xam fayl oxunur: ", raw_file)

  keep <- c("pos", "rec_date", "product_name", "qnt", "unit_price", "revenue",
            "product_type", "profit_margin", "profit", "region", "category",
            "subcategory", "unit_grp")

  df <- data.table::fread(raw_file, select = keep, encoding = "UTF-8",
                          showProgress = FALSE)
  df[, rec_date := as.Date(rec_date)]

  for (j in c("pos", "product_name", "product_type", "region",
              "category", "subcategory", "unit_grp")) {
    set(df, j = j, value = factor(df[[j]]))
  }
  gc()
  log_addim("     oxundu: ", fmt_n(nrow(df)), " sətir, ",
            round(as.numeric(object.size(df)) / 1e6), " MB RAM")

  log_addim("2/8  Yazılış konvensiyaları aşkarlanır")
  df[, amt_as_qnt := unit_price <= PAR$amt_as_qnt_price_hi &
                     qnt        >= PAR$amt_as_qnt_min_qnt]

  df[, qnt_net := fifelse(amt_as_qnt, NA_real_, qnt)]

  n_aq  <- sum(df$amt_as_qnt)
  rev_aq <- sum(df$revenue[df$amt_as_qnt])
  log_addim("     'məbləğ miqdar kimi' qeydlər: ", fmt_n(n_aq),
            " sətir, ", fmt_qisa(rev_aq), " AZN")

  lv      <- levels(df$product_name)
  lv_pis  <- is.na(lv) | !grepl("[[:alpha:]əƏışİIçÇğĞöÖüÜ]", lv)
  df[, ad_bos := lv_pis[as.integer(product_name)]]
  df[is.na(ad_bos), ad_bos := TRUE]

  log_addim("3/8  Törəmə sütunlar hesablanır")

  df[, price_seg := cut(unit_price, c(-Inf, 5, 20, 100, Inf),
                        labels = c("0–5 AZN", "5–20 AZN", "20–100 AZN", "100+ AZN"),
                        right = FALSE)]

  baki_reg <- c("Nizami/Xətai", "Yasamal/Nəsimi", "Bakı (Mərkəz)",
                "Qəsəbələr/Bağlar", "Nərimanov",
                "Sabunçu/Suraxanı", "Binəqədi")
  reg_reg  <- c("Mərkəzi Rayonlar", "Qərb Regionu", "Cənub Regionu",
                "Şimal Regionu", "Abşeron (Xırdalan/Masazır)", "Sumqayıt")

  df[, region_grp := fcase(
    as.character(region) %in% baki_reg, "Bakı",
    as.character(region) %in% reg_reg,  "Regionlar",
    default = "Naməlum")]
  df[, region_grp := factor(region_grp, c("Bakı", "Regionlar", "Naməlum"))]

  df[, gun := factor(gun_adi(rec_date), levels = GUN_AD)]
  gc()

  log_addim("4/8  Günlük xülasə qurulur")
  daily <- df[, .(
    gelir     = sum(revenue),
    setir     = .N,
    miqdar    = sum(qnt_net, na.rm = TRUE),
    magaza    = uniqueN(pos),
    mehsul    = uniqueN(product_name),
    profit_na = mean(is.na(profit))
  ), by = rec_date]

  tam <- data.table(rec_date = seq(min(df$rec_date), max(df$rec_date), by = "day"))
  daily <- merge(tam, daily, by = "rec_date", all.x = TRUE)
  for (j in c("gelir", "setir", "miqdar", "magaza", "mehsul"))
    set(daily, which(is.na(daily[[j]])), j, 0)

  daily[, `:=`(
    gun          = factor(gun_adi(rec_date), levels = GUN_AD),
    orta_cek     = safe_div(gelir, setir),         
    gelir_magaza = safe_div(gelir, magaza),         
    setir_magaza = safe_div(setir, magaza)          
  )]
  setorder(daily, rec_date)


  log_addim("5/8  Mağaza × gün matrisi")
  store_day <- df[, .(gelir = sum(revenue), setir = .N), by = .(pos, rec_date)]


  log_addim("6/8  Analitik kub toplanır")
  cube <- df[, .(
    gelir  = sum(revenue),
    setir  = .N,
    miqdar = sum(qnt_net, na.rm = TRUE)
  ), by = .(rec_date, region, region_grp, category, subcategory,
            product_type, unit_grp, price_seg)]
  log_addim("     kub ölçüsü: ", fmt_n(nrow(cube)), " sətir")

  log_addim("7/8  Mağaza davranış profilləri")
  store_feat <- build_store_features(df, daily)


  log_addim("8/8  Məhsul statistikası və nümunə")

  say <- df[amt_as_qnt == FALSE, .N, by = product_name][N >= PAR$price_min_obs]
  prod_price <- df[amt_as_qnt == FALSE & product_name %in% say$product_name, .(
    n        = .N,
    n_pos    = uniqueN(pos),
    p_med    = median(unit_price),
    p_mad    = mad(unit_price),
    p_min    = min(unit_price),
    p_max    = max(unit_price),
    gelir    = sum(revenue)
  ), by = product_name]
  log_addim("     qiymət norması hesablanan məhsul: ", fmt_n(nrow(prod_price)),
            " / ", fmt_n(uniqueN(df$product_name)))

  tp <- df[, .(gelir = sum(revenue), setir = .N,
               miqdar = sum(qnt_net, na.rm = TRUE),
               orta_q = mean(unit_price)), by = product_name][order(-gelir)][1:500]
  tp_pos <- df[product_name %in% tp$product_name,
               .(n_pos = uniqueN(pos)), by = product_name]
  top_prod <- merge(tp, tp_pos, by = "product_name")[order(-gelir)]

  set.seed(42)
  smp <- df[sample(.N, min(300000L, .N)),
            .(rec_date, gun, qnt_net, unit_price, revenue, profit, profit_margin,
              region, region_grp, category, subcategory, product_type,
              unit_grp, price_seg, amt_as_qnt)]

  cat_stats <- df[, .(gelir  = sum(revenue),
                      setir  = .N,
                      cesid  = uniqueN(product_name),
                      magaza = uniqueN(pos)), by = category]
  cat_stats[, `:=`(gelir_cesid = gelir / pmax(cesid, 1),
                   orta_cek    = gelir / setir)]
  setorder(cat_stats, -gelir)

  ay_stats <- df[, .(gelir = sum(revenue), setir = .N,
                     gun = uniqueN(rec_date)),
                 by = .(ay = fifelse(data.table::month(rec_date) == 4, "Aprel", "May"))]

  fmt_stats <- df[, .(gelir = sum(revenue), setir = .N), by = unit_grp]
  fmt_stats[, `:=`(gelir_pay = gelir / sum(gelir), setir_pay = setir / sum(setir))]
  fmt_stats[, indeks := gelir_pay / setir_pay]
  setorder(fmt_stats, -gelir_pay)

  kol <- c("pos", "rec_date", "product_name", "qnt", "unit_price", "revenue", "profit")
  top_tx <- rbind(
    cbind(tip = "Ən yüksək gəlir",   df[which.max(revenue), ..kol]),
    cbind(tip = "Ən yüksək mənfəət", df[which.max(profit),  ..kol]))


  prod_fmt_all <- df[, .(gelir = sum(revenue), miqdar = sum(qnt_net, na.rm = TRUE),
                         setir = .N), by = .(unit_grp, product_name)]
  setorder(prod_fmt_all, unit_grp, -gelir)
  top_prod_fmt    <- prod_fmt_all[, head(.SD, 30), by = unit_grp]
  bottom_prod_fmt <- prod_fmt_all[setir >= 10][order(unit_grp, gelir)][, head(.SD, 30), by = unit_grp]

  pp <- df[, .(gelir = sum(revenue)), by = .(unit_grp, pos, product_name)]
  setorder(pp, unit_grp, pos, -gelir)
  lider <- pp[, head(.SD, 1), by = .(unit_grp, pos)]
  setorder(lider, unit_grp, -gelir)
  top_pos_fmt    <- lider[, head(.SD, 30), by = unit_grp]
  bottom_pos_fmt <- copy(lider)[order(unit_grp, gelir)][, head(.SD, 30), by = unit_grp]

  an_spread <- df[amt_as_qnt == FALSE,
                  .(pmin = min(unit_price), pmin_pos = pos[which.min(unit_price)],
                    pmax = max(unit_price), pmax_pos = pos[which.max(unit_price)],
                    npos = uniqueN(pos), n = .N),
                  by = product_name][npos >= 2]
  an_spread[, ferq := pmax - pmin]
  setorder(an_spread, -ferq)
  an_spread <- an_spread[1:30]

  an_kritik <- df[!is.na(profit) & profit > revenue,
                  .(qebz = .N, miqdar = sum(qnt), gelir = sum(revenue),
                    menfeet = sum(profit)), by = .(pos, product_name)]
  setorder(an_kritik, -menfeet)
  an_kritik <- an_kritik[1:15]

  ad_xulase <- df[ad_bos == TRUE, .(setir = .N, miqdar = sum(qnt_net, na.rm = TRUE),
                                    orta_q = mean(unit_price), gelir = sum(revenue),
                                    menfeet = sum(profit, na.rm = TRUE))]

  na_xulase <- data.table(
    gosterici = c("Mənfəət (Profit)", "Mənfəət marjası (Profit margin)"),
    na_say    = c(sum(is.na(df$profit)), sum(is.na(df$profit_margin))),
    faiz      = c(100 * mean(is.na(df$profit)), 100 * mean(is.na(df$profit_margin))))

  profit_cov <- df[, .(
    setir     = .N,
    dolu_pct  = 100 * mean(!is.na(profit)),
    menfeet   = sum(profit, na.rm = TRUE),
    gelir_dolu = sum(revenue[!is.na(profit)])
  ), by = category][order(-dolu_pct)]

  info <- list(
    n_setir    = nrow(df),
    n_magaza   = uniqueN(df$pos),
    n_mehsul   = uniqueN(df$product_name),
    n_region   = uniqueN(df$region),
    n_kateqori = uniqueN(df$category),
    tarix_min  = min(df$rec_date),
    tarix_max  = max(df$rec_date),
    n_gun_data = uniqueN(df$rec_date),
    n_gun_tam  = nrow(tam),
    gelir_cem  = sum(df$revenue),
    profit_na  = mean(is.na(df$profit)),
    n_amt_qnt  = n_aq,
    rev_amt_qnt = rev_aq,
    n_ad_bos   = sum(df$ad_bos),
    rev_ad_bos = sum(df$revenue[df$ad_bos]),
    n_prof_gt  = sum(!is.na(df$profit) & df$profit > df$revenue),
    n_prof_neg = sum(!is.na(df$profit) & df$profit < 0),
    rev_region_namelum = sum(df$revenue[df$region_grp == "Naməlum"]) / sum(df$revenue)
  )

  an_zerer <- df[!is.na(profit) & profit < 0 & revenue > 0,
                 .(setir = .N, gelir = sum(revenue), zerer = sum(profit)),
                 by = .(pos, product_name)][order(zerer)][1:40]
  an_zerer[, zerer_pct := round(100 * zerer / gelir, 1)]

  an_prof_gt <- df[!is.na(profit) & profit > revenue,
                   .(setir = .N, gelir = sum(revenue), menfeet = sum(profit)),
                   by = .(pos, product_name)][order(-menfeet)][1:40]

  an_ad <- df[ad_bos == TRUE, .(setir = .N, gelir = sum(revenue)),
              by = product_name][order(-gelir)][1:20]

  an_amt <- df[amt_as_qnt == TRUE, .(qebz = .N, miqdar = sum(qnt),
                                      gelir = sum(revenue),
                                      orta_q = mean(unit_price)),
               by = .(pos, product_name)][order(-gelir)][1:15]

  list(
    daily      = daily,
    store_day  = store_day,
    cube       = cube,
    store_feat = store_feat,
    prod_price = prod_price,
    top_prod   = top_prod,
    smp        = smp,
    profit_cov = profit_cov,
    cat_stats  = cat_stats,
    ay_stats   = ay_stats,
    fmt_stats  = fmt_stats,
    top_tx     = top_tx,
    top_prod_fmt = top_prod_fmt,
    bottom_prod_fmt = bottom_prod_fmt,
    top_pos_fmt  = top_pos_fmt,
    bottom_pos_fmt  = bottom_pos_fmt,
    an_spread    = an_spread,
    an_kritik    = an_kritik,
    ad_xulase    = ad_xulase,
    na_xulase    = na_xulase,
    info       = info,
    an_zerer   = an_zerer,
    an_prof_gt = an_prof_gt,
    an_ad      = an_ad,
    an_amt     = an_amt,
    raw        = df        
  )
}



build_store_features <- function(df, daily) {

  f <- df[, .(
    gelir      = sum(revenue),
    setir      = .N,
    orta_cek   = mean(revenue),
    med_cek    = median(revenue),
    gun_say    = uniqueN(rec_date),
    mehsul_say = uniqueN(product_name),
    q_med      = median(unit_price),
    q_iqr      = IQR(unit_price),
    amt_pay    = mean(amt_as_qnt),
    ad_bos_pay = mean(ad_bos),
    yuv_pay    = mean(abs(unit_price * 100 - round(unit_price * 100)) < 1e-6 &
                      (round(unit_price * 100) %% 50 == 0)),
    prof_pay   = mean(!is.na(profit))
  ), by = pos]


  hh <- df[, .(g = sum(revenue)), by = .(pos, category)][
            , .(kat_hhi = hhi(g), kat_say = .N), by = pos]
  f <- merge(f, hh, by = "pos", all.x = TRUE)

  we <- df[, .(we_pay = sum(revenue[gun %in% c("Şənbə", "Bazar")]) /
                        sum(revenue)), by = pos]
  f <- merge(f, we, by = "pos", all.x = TRUE)

  sd_ <- df[, .(g = sum(revenue)), by = .(pos, rec_date)][
            , .(gun_cv = safe_div(mad(g), median(g))), by = pos]
  f <- merge(f, sd_, by = "pos", all.x = TRUE)

  n_gun_tam <- nrow(daily)
  f[, `:=`(
    q_cv      = safe_div(q_iqr, q_med),           
    aktiv_pay = gun_say / n_gun_tam,              
    mehsul_tx = safe_div(mehsul_say, setir)       
  )]
  f[is.na(f)] <- 0
  f[]
}
