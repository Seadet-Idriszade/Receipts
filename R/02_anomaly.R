suppressPackageStartupMessages(library(MASS))

detect_day_anomalies <- function(daily, cov_res) {

  d <- copy(daily)
  d <- merge(d, cov_res$coverage[, .(rec_date, ortuk, magaza_pay)],
             by = "rec_date", all.x = TRUE)
  d[is.na(ortuk), ortuk := 0]

  d[, bos := setir == 0]

  fx <- c("log_setir", "log_magaza", "log_gelir_mag", "log_orta_cek")
  d[, `:=`(
    log_setir     = log1p(setir),
    log_magaza    = log1p(magaza),
    log_gelir_mag = log1p(gelir_magaza),
    log_orta_cek  = log1p(orta_cek)
  )]

  X <- as.matrix(d[bos == FALSE, ..fx])

  temiz_idx <- d[bos == FALSE,
                 ortuk >= PAR$min_coverage & ortuk <= 1 / PAR$min_coverage]
  if (sum(temiz_idx) < length(fx) + 3) temiz_idx <- rep(TRUE, nrow(X))

  Xt <- X[temiz_idx, , drop = FALSE]

  merkez <- colMeans(Xt)
  S      <- stats::cov(Xt)

  if (!all(is.finite(S)) || det(S) < 1e-12)
    S <- S + diag(1e-6 * max(1, mean(diag(S))), ncol(S))

  dist_m <- stats::mahalanobis(X, merkez, S)
  hedd   <- stats::qchisq(PAR$day_mcd_quantile, df = length(fx))

  d[, `:=`(md = NA_real_, anom = FALSE)]
  d[bos == FALSE, md   := dist_m]
  d[bos == FALSE, anom := dist_m > hedd]
  d[bos == TRUE,  `:=`(md = Inf, anom = TRUE)]

  rob <- list(center = merkez, cov = S, n_train = sum(temiz_idx))

  temiz <- d[anom == FALSE]
  zsc <- function(v, ref) {
    m <- median(ref, na.rm = TRUE)
    s <- mad(ref, center = m, na.rm = TRUE)
    if (!is.finite(s) || s < 1e-9) s <- sd(ref, na.rm = TRUE)
    if (!is.finite(s) || s < 1e-9) s <- 1
    (v - m) / s
  }
  d[, z_setir  := zsc(log_setir,  temiz$log_setir)]
  d[, z_magaza := zsc(log_magaza, temiz$log_magaza)]

  d[, tip := fcase(
    bos,                            "bos",
    !anom,                          "normal",
    z_setir >  2   & z_magaza >  1.5, "backlog",
    z_setir < -2   & z_magaza < -1.5, "kesinti",
    z_setir < -1.5,                 "qismi",
    default = "kenar")]

  d[, sebeb := fcase(
    tip == "bos",
      "Bu tarix üçün datada heç bir qeyd yoxdur.",
    tip == "backlog",
      "Gündəlik normadan qat-qat çox qeyd gəlib — yığılmış köhnə məlumat bir günə düşüb.",
    tip == "kesinti",
      "Həm mağaza sayı, həm əməliyyat sayı kəskin aşağıdır — məlumat axını kəsilib.",
    tip == "qismi",
      "Mağaza sayı normala yaxındır, lakin hər mağazadan az qeyd gəlib — qismən ötürülmə.",
    tip == "kenar",
      "Göstəricilərin birləşməsi normal günlərin profilinə uyğun gəlmir.",
    default = "")]

  d[, esas_gost := fifelse(abs(z_setir) >= abs(z_magaza),
                           "Əməliyyat sayı", "Aktiv mağaza sayı")]

  d[, c("bos", "ortuk", "magaza_pay") := NULL]
  list(daily = d[], hedd = hedd, n_anom = sum(d$anom),
       merkez = rob$center, n_train = rob$n_train)
}


estimate_coverage <- function(store_day, daily) {

  butun_g <- daily$rec_date

  ds    <- daily[setir > 0]
  temiz <- ds[setir >= median(setir), rec_date]
  if (length(temiz) < 5) temiz <- ds[order(-setir)][1:min(.N, 10L), rec_date]

  # Panel: həmin günlərin ən azı 80%-ində qeydi olan mağazalar
  say   <- store_day[rec_date %in% temiz, .(n = uniqueN(rec_date)), by = pos]
  panel <- say[n >= 0.8 * length(temiz), pos]
  if (length(panel) < 50) panel <- say[n >= 0.5 * length(temiz), pos]

  pd <- store_day[pos %in% panel,
                  .(gelir = sum(gelir), setir = sum(setir), aktiv = uniqueN(pos)),
                  by = rec_date]
  pd <- merge(data.table(rec_date = butun_g), pd, by = "rec_date", all.x = TRUE)
  for (j in c("gelir", "setir", "aktiv"))
    set(pd, which(is.na(pd[[j]])), j, 0)
  pd[, gun := factor(gun_adi(rec_date), levels = GUN_AD)]

  ust_yari <- pd$setir[pd$setir >= median(pd$setir)]
  L <- median(ust_yari)
  if (!is.finite(L) || L <= 0) L <- max(pd$setir, na.rm = TRUE)

  A <- median(pd$aktiv[pd$aktiv >= median(pd$aktiv)])
  if (!is.finite(A) || A <= 0) A <- max(pd$aktiv, na.rm = TRUE)

  dolu <- pd[setir >= 0.6 * L & setir <= 2 * L]
  wdf  <- dolu[, .(f = median(setir) / L), by = gun]
  pd   <- merge(pd, wdf, by = "gun", all.x = TRUE)
  pd[is.na(f) | !is.finite(f), f := 1]

  pd[, `:=`(norm_setir = L * f, norm_aktiv = A)]
  pd[, `:=`(
    ortuk      = pmin(5, safe_div(setir, norm_setir)),   
    magaza_pay = pmin(5, safe_div(aktiv, norm_aktiv))    
  )]
  setorder(pd, rec_date)

  list(panel_pos = panel,
       n_panel   = length(panel),
       norm_setir = L,
       coverage  = pd[, .(rec_date, gun, panel_gelir = gelir, panel_setir = setir,
                          panel_aktiv = aktiv, norm_setir, ortuk, magaza_pay)],
       temiz_gun = temiz)
}


finalize_day_flags <- function(day_res, cov_res) {

  d <- copy(day_res$daily)
  d <- merge(d, cov_res$coverage[, .(rec_date, ortuk, magaza_pay)],
             by = "rec_date", all.x = TRUE)
  d[is.na(ortuk), ortuk := 0]
  d[is.na(magaza_pay), magaza_pay := 0]

  d[, ortuk_az  := ortuk < PAR$min_coverage]                 
  d[, ortuk_cox := ortuk > 1 / PAR$min_coverage]             

  d[, anom_mcd := anom]
  d[, anom := anom_mcd | ortuk_az | ortuk_cox]

  d[, tip := fcase(
    setir == 0,                                   "bos",
    !anom,                                        "normal",
    ortuk_cox,                                    "backlog",
    ortuk_az & magaza_pay < 0.9,                  "kesinti",
    ortuk_az,                                     "qismi",
    default = "kenar")]

  d[, sebeb := fcase(
    tip == "bos",
      "Bu tarix üçün datada heç bir qeyd yoxdur.",
    tip == "backlog",
      sprintf("Sabit panelin gəliri normanın %s-i qədərdir — yığılmış köhnə məlumat bir günə düşüb.",
              fmt_faiz(ortuk)),
    tip == "kesinti",
      sprintf("Məlumatın yalnız %s-i gəlib və aktiv mağaza sayı da düşüb — məlumat axını kəsilib.",
              fmt_faiz(ortuk)),
    tip == "qismi",
      sprintf("Mağazalar yazır, lakin məlumatın yalnız %s-i gəlib — qismən ötürülmə.",
              fmt_faiz(ortuk)),
    tip == "kenar",
      "Göstəricilərin birləşməsi normal günlərin profilinə uyğun gəlmir (çoxölçülü kənarlaşma).",
    default = "")]

  d[, detektor := fcase(
    !anom,                      "—",
    anom_mcd & (ortuk_az | ortuk_cox), "Hər iki detektor",
    anom_mcd,                   "Mahalanobis (MCD)",
    default                   = "Məlumat örtüyü")]

  setorder(d, rec_date)
  list(daily = d[], hedd = day_res$hedd, n_anom = sum(d$anom),
       n_mcd = sum(d$anom_mcd), n_ortuk = sum(d$ortuk_az | d$ortuk_cox))
}


c_factor <- function(n) {
  if (n <= 1) return(0)
  2 * (log(n - 1) + 0.5772156649) - 2 * (n - 1) / n
}

if_tree <- function(X, depth, max_depth) {
  n <- nrow(X)
  if (depth >= max_depth || n <= 1) return(list(leaf = TRUE, size = n))

  rng  <- apply(X, 2, function(v) diff(range(v)))
  cand <- which(rng > 0)
  if (!length(cand)) return(list(leaf = TRUE, size = n))

  f  <- if (length(cand) == 1) cand else sample(cand, 1)
  rg <- range(X[, f])
  s  <- stats::runif(1, rg[1], rg[2])
  go <- X[, f] < s
  if (all(go) || !any(go)) return(list(leaf = TRUE, size = n))

  list(leaf = FALSE, f = f, s = s,
       l = if_tree(X[go,  , drop = FALSE], depth + 1, max_depth),
       r = if_tree(X[!go, , drop = FALSE], depth + 1, max_depth))
}

if_depth <- function(node, X, rows, depth, out) {
  if (node$leaf) {
    out[rows] <- depth + c_factor(node$size)
    return(out)
  }
  go <- X[rows, node$f] < node$s
  if (any(go))  out <- if_depth(node$l, X, rows[go],  depth + 1, out)
  if (any(!go)) out <- if_depth(node$r, X, rows[!go], depth + 1, out)
  out
}

isolation_forest <- function(X, ntrees = PAR$iforest_ntrees,
                             psi = PAR$iforest_sample, seed = 42) {
  set.seed(seed)
  n   <- nrow(X)
  psi <- min(psi, n)
  max_depth <- ceiling(log2(max(2, psi)))

  dep <- numeric(n)
  for (t in seq_len(ntrees)) {
    idx  <- sample.int(n, psi)
    tree <- if_tree(X[idx, , drop = FALSE], 0, max_depth)
    dep  <- dep + if_depth(tree, X, seq_len(n), 0, numeric(n))
  }
  2^(-(dep / ntrees) / c_factor(psi))
}


detect_store_anomalies <- function(store_feat) {

  f <- copy(store_feat)
  f[, `:=`(log_gelir = log1p(gelir), log_setir = log1p(setir))]

  fx <- c("log_gelir", "log_setir", "orta_cek", "q_cv", "kat_hhi",
          "we_pay", "gun_cv", "amt_pay", "ad_bos_pay", "yuv_pay",
          "aktiv_pay", "mehsul_tx")

  f[, modelde := setir >= 30]

  X <- as.matrix(f[modelde == TRUE, ..fx]); X[!is.finite(X)] <- 0

  mu <- apply(X, 2, median)
  sg <- apply(X, 2, function(v) {
    s <- mad(v); if (!is.finite(s) || s < 1e-9) s <- sd(v)
    if (!is.finite(s) || s < 1e-9) 1 else s
  })
  Z <- sweep(sweep(X, 2, mu, "-"), 2, sg, "/"); Z[!is.finite(Z)] <- 0

  skor <- isolation_forest(Z)

  f[, if_skor := NA_real_]
  f[modelde == TRUE, if_skor := skor]
  hedd <- stats::quantile(skor, PAR$iforest_flag_q, na.rm = TRUE)
  f[, if_anom := !is.na(if_skor) & if_skor >= hedd]

  izah <- c(
    log_gelir  = "Çox yüksək ümumi gəlir",
    log_setir  = "Çox yüksək əməliyyat sayı",
    orta_cek   = "Qeyri-adi orta əməliyyat dəyəri",
    q_cv       = "Qiymətlər çox geniş aralıqda dağılıb",
    kat_hhi    = "Satış yalnız bir neçə kateqoriyada cəmlənib",
    we_pay     = "Həftəsonu / həftəiçi balansı qeyri-adidir",
    gun_cv     = "Gündən-günə gəlir çox qərarsızdır",
    amt_pay    = "Qeydlərin böyük hissəsində məbləğ miqdar kimi yazılıb",
    ad_bos_pay = "Məhsul adları boş və ya simvoldur",
    yuv_pay    = "Qiymətlər həddən artıq yuvarlaqdır (əl ilə yazılma əlaməti)",
    aktiv_pay  = "Əməliyyat günlərinin sayı qeyri-adidir",
    mehsul_tx  = "Çeşid / əməliyyat nisbəti qeyri-adidir")

  f[, `:=`(sebeb = NA_character_, sebeb_z = NA_real_)]
  if (nrow(Z)) {
    k  <- max.col(abs(Z), ties.method = "first")
    zv <- Z[cbind(seq_len(nrow(Z)), k)]
    f[modelde == TRUE, `:=`(sebeb = unname(izah[fx[k]]), sebeb_z = round(zv, 1))]
  }

  setorder(f, -if_skor)
  f[]
}

digit_profile_test <- function(df, min_rows = 300) {

  ilk <- function(x) as.integer(substr(formatC(abs(x), format = "f", digits = 4), 1, 1))

  fd_all <- ilk(df$revenue)
  fd_all <- fd_all[fd_all >= 1 & fd_all <= 9]
  pop <- as.numeric(table(factor(fd_all, levels = 1:9)))
  pop <- pop / sum(pop)

  benford <- log10(1 + 1 / (1:9))   

  big <- df[, .N, by = pos][N >= min_rows, pos]
  sub <- df[pos %in% big, .(pos, revenue)]
  sub[, d := ilk(revenue)]
  sub <- sub[d >= 1 & d <= 9]

  tb   <- dcast(sub[, .N, by = .(pos, d)], pos ~ d, value.var = "N", fill = 0)
  cols <- setdiff(names(tb), "pos")
  M    <- as.matrix(tb[, ..cols])
  tot  <- rowSums(M)
  P    <- M / tot

  E    <- outer(tot, pop)
  chi  <- rowSums((M - E)^2 / pmax(E, 1e-9))
  pval <- stats::pchisq(chi, df = ncol(M) - 1, lower.tail = FALSE)

  mad_dev <- rowMeans(abs(P - matrix(pop, nrow(P), ncol(P), byrow = TRUE)))

  res <- data.table(pos = tb$pos, n = tot, chi2 = chi, p = pval, mad_dev = mad_dev)

  res[, p_fdr := stats::p.adjust(p, method = "BH")]
  res[, supheli := p_fdr < 0.01 & mad_dev > stats::quantile(mad_dev, 0.95)]
  setorder(res, -mad_dev)

  list(store = res[],
       pop_profile = data.table(reqem  = 1:9,
                                faktiki = round(100 * pop, 2),
                                benford = round(100 * benford, 2),
                                ferq    = round(100 * (pop - benford), 2)))
}


detect_price_anomalies <- function(df, prod_price, top_n = 4000) {

  pp <- prod_price[n >= 50 & n_pos >= 5][order(-gelir)]
  if (!nrow(pp)) return(data.table())
  if (nrow(pp) > top_n) pp <- pp[1:top_n]

  sub <- df[product_name %in% pp$product_name & amt_as_qnt == FALSE,
            .(n = .N, q_med = median(unit_price), gelir = sum(revenue)),
            by = .(product_name, pos)][n >= 5]

  sub <- merge(sub, pp[, .(product_name, p_med, p_mad,
                           bazar_n = n, bazar_pos = n_pos)],
               by = "product_name")

  sub[, z := fifelse(p_mad > 1e-6, (q_med - p_med) / p_mad,
                     fifelse(abs(q_med - p_med) > 1e-6,
                             sign(q_med - p_med) * 99, 0))]
  sub[, nisbet := safe_div(q_med, p_med, 1)]

  sub[, anom := abs(z) > PAR$price_z_cut & (nisbet > 1.25 | nisbet < 0.8)]
  sub[, istiqamet := fifelse(nisbet > 1, "Bahadır", "Ucuzdur")]

  setorder(sub, -gelir)
  sub[anom == TRUE][]
}


segment_stores <- function(store_feat, k_range = PAR$kmeans_k_range, seed = 7) {

  f  <- store_feat[setir >= 30]
  f[, log_gelir := log1p(gelir)]
  fx <- c("log_gelir", "orta_cek", "q_cv", "kat_hhi", "we_pay",
          "gun_cv", "aktiv_pay", "mehsul_tx")

  X <- as.matrix(f[, ..fx]); X[!is.finite(X)] <- 0
  Z <- scale(X); Z[!is.finite(Z)] <- 0

  set.seed(seed)
  idx <- sample.int(nrow(Z), min(1200L, nrow(Z)))
  D   <- stats::dist(Z[idx, , drop = FALSE])

  sil <- sapply(k_range, function(k) {
    km <- stats::kmeans(Z, centers = k, nstart = 10, iter.max = 50)
    cl <- km$cluster[idx]
    if (length(unique(cl)) < 2) return(-1)
    silhouette_ort(cl, D)
  })
  k_best <- k_range[which.max(sil)]

  set.seed(seed)
  km <- stats::kmeans(Z, centers = k_best, nstart = 25, iter.max = 100)
  f[, klaster := km$cluster]

  prof <- f[, .(
    magaza    = .N,
    gelir     = sum(gelir),
    pay       = NA_real_,
    orta_cek  = median(orta_cek),
    q_cv      = median(q_cv),
    kat_hhi   = median(kat_hhi),
    we_pay    = median(we_pay),
    aktiv     = median(aktiv_pay),
    gun_cv    = median(gun_cv),
    med_gelir = median(gelir)
  ), by = klaster][order(-gelir)]
  prof[, pay := gelir / sum(gelir)]
  prof[, ad := adlandir_klaster(prof)]

  f <- merge(f, prof[, .(klaster, klaster_ad = ad)], by = "klaster", all.x = TRUE)

  list(store  = f[],
       profil = prof[],
       k      = k_best,
       siluet = data.table(k = k_range, siluet = round(sil, 3)))
}

silhouette_ort <- function(cl, D) {
  M <- as.matrix(D)
  s <- vapply(seq_along(cl), function(i) {
    oz <- cl == cl[i]; oz[i] <- FALSE
    if (!any(oz)) return(0)
    a  <- mean(M[i, oz])
    b  <- min(vapply(setdiff(unique(cl), cl[i]),
                     function(k) mean(M[i, cl == k]), numeric(1)))
    (b - a) / max(a, b)
  }, numeric(1))
  mean(s, na.rm = TRUE)
}

adlandir_klaster <- function(p) {
  z <- function(v) {
    s <- sd(v)
    if (!is.finite(s) || s < 1e-12) rep(0, length(v)) else (v - mean(v)) / s
  }

  xus <- list(
    med_gelir = c("Böyük həcmli şəbəkə nöqtələri", "Kiçik həcmli nöqtələr"),
    orta_cek  = c("Yüksək çekli / bahalı satış",   "Aşağı çekli gündəlik alış"),
    aktiv     = c("Hər gün işləyən sabit nöqtələr", "Kəsikli işləyən nöqtələr"),
    gun_cv    = c("Qərarsız gündəlik gəlir",       "Çox sabit gündəlik gəlir"),
    kat_hhi   = c("Dar çeşidli ixtisaslaşmış nöqtələr", "Geniş çeşidli marketlər"),
    q_cv      = c("Geniş qiymət diapazonu",        "Dar qiymət diapazonu"),
    we_pay    = c("Həftəsonu güclü nöqtələr",      "Həftəiçi güclü nöqtələr"))

  Z <- sapply(names(xus), function(k) z(p[[k]]))
  if (is.null(dim(Z))) Z <- matrix(Z, nrow = nrow(p),
                                   dimnames = list(NULL, names(xus)))

  ad <- character(nrow(p))
  sira <- order(-apply(abs(Z), 1, max))
  for (i in sira) {
    namizedler <- order(-abs(Z[i, ]))
    for (j in namizedler) {
      k <- colnames(Z)[j]
      nam <- if (Z[i, j] >= 0) xus[[k]][1] else xus[[k]][2]
      if (!(nam %in% ad)) { ad[i] <- nam; break }
    }
    if (!nzchar(ad[i]))
      ad[i] <- sprintf("Qarışıq profil %d", i)
  }
  ad
}
