
suppressPackageStartupMessages({
  library(forecast)
  library(mgcv)
  library(MASS)
})

make_series <- function(dt, ok_dates, all_dates) {
  s <- merge(data.table(rec_date = all_dates), dt, by = "rec_date", all.x = TRUE)
  s[is.na(v), v := NA_real_]
  s[, `:=`(
    ok = rec_date %in% ok_dates & !is.na(v) & v > 0,
    t  = as.numeric(rec_date - min(all_dates)),
    wd = factor(gun_adi(rec_date), levels = GUN_AD)
  )]
  s[, we := factor(fifelse(wd %in% c("Şənbə", "Bazar"), "həftəsonu", "həftəiçi"),
                   levels = c("həftəiçi", "həftəsonu"))]
  s[]
}



MODELS <- list()

MODELS$snaive <- list(
  ad   = "Mövsümi sadəlövh (keçən eyni gün)",
  izah = "Hər gün üçün ən son eyni həftə gününün dəyərini götürür. Etalon modeldir: digər modellər bundan yaxşı olmalıdır.",
  fun  = function(tr, nd) {
    vapply(seq_len(nrow(nd)), function(i) {
      k <- tr[wd == nd$wd[i]]
      if (nrow(k)) k$v[nrow(k)] else median(tr$v)
    }, numeric(1))
  })

MODELS$wd_med <- list(
  ad   = "Həftə günü medianı",
  izah = "Hər həftə günü üçün son 3 eyni günün medianını götürür. Sadə, lakin kənar dəyərlərə davamlıdır.",
  fun  = function(tr, nd) {
    vapply(seq_len(nrow(nd)), function(i) {
      k <- tr[wd == nd$wd[i]]
      if (nrow(k)) median(tail(k$v, 3)) else median(tr$v)
    }, numeric(1))
  })

MODELS$level <- list(
  ad   = "Son günlərin səviyyəsi",
  izah = "Son 7 müşahidənin medianını bütün gələcək günlər üçün təkrarlayır. Trend və həftə effekti nəzərə alınmır.",
  fun  = function(tr, nd) rep(median(tail(tr$v, 7)), nrow(nd)))

MODELS$lm_wd <- list(
  ad   = "Loq-xətti model (həftə günü + trend)",
  izah = "log(gəlir) ~ həftə günü + zaman. Həftəlik dövrü və ümumi meyli birlikdə qiymətləndirir; boş günlər problem yaratmır.",
  fun  = function(tr, nd) fit_loglm(tr, nd, v ~ wd + t))

MODELS$lm_wd0 <- list(
  ad   = "Loq-xətti model (yalnız həftə günü)",
  izah = "log(gəlir) ~ həftə günü. Qısa seriyada trend qiymətləndirməyə kifayət qədər məlumat olmadıqda daha dəqiq olur.",
  fun  = function(tr, nd) fit_loglm(tr, nd, v ~ wd))

MODELS$lm_we <- list(
  ad   = "Loq-xətti model (həftəsonu + trend)",
  izah = "7 həftə günü əvəzinə yalnız həftəsonu/həftəiçi ayrımı. Az müşahidədə daha az parametr = daha sabit proqnoz.",
  fun  = function(tr, nd) fit_loglm(tr, nd, v ~ we + t))

MODELS$rlm_wd <- list(
  ad   = "Robust xətti model",
  izah = "Loq-xətti modelin kənar dəyərlərə davamlı variantı: bir anomal gün bütün xətti öz tərəfinə çəkə bilmir.",
  fun  = function(tr, nd) {
    tr2 <- tr[v > 0]
    fit <- tryCatch(suppressWarnings(MASS::rlm(log(v) ~ wd + t, data = tr2, maxit = 200)),
                    error = function(e) NULL)
    if (is.null(fit)) return(rep(median(tr$v), nrow(nd)))
    smear <- mean(exp(stats::residuals(fit)))
    exp(stats::predict(fit, newdata = nd)) * smear
  })

MODELS$gam <- list(
  ad   = "GAM (əyri trend + həftə günü)",
  izah = "Ümumiləşdirilmiş additiv model: trendin düz xətt olmasını tələb etmir, datanın göstərdiyi əyriliyi öyrənir.",
  fun  = function(tr, nd) {
    tr2 <- tr[v > 0]
    k   <- max(3, min(4, nrow(tr2) - 8))
    fit <- tryCatch(mgcv::gam(log(v) ~ wd + s(t, k = k), data = tr2),
                    error = function(e) NULL)
    if (is.null(fit)) return(rep(median(tr$v), nrow(nd)))
    smear <- mean(exp(stats::residuals(fit)))
    as.numeric(exp(mgcv::predict.gam(fit, newdata = nd))) * smear
  })

MODELS$ets <- list(
  ad   = "ETS (eksponensial hamarlaşdırma)",
  izah = "Klassik zaman seriyası modeli. Tam seriya tələb etdiyi üçün boş günlər doldurulur — bu, modelə süni məlumat vermək deməkdir.",
  fun  = function(tr, nd) {
    y <- regular_series(tr)
    if (length(y) < 14) return(rep(median(tr$v), nrow(nd)))
    h <- max(nd$t) - max(tr$t)
    f <- tryCatch(forecast::forecast(forecast::ets(stats::ts(y, frequency = 7)), h = h),
                  error = function(e) NULL)
    if (is.null(f)) return(rep(median(tr$v), nrow(nd)))
    pmax(0, as.numeric(f$mean)[nd$t - max(tr$t)])
  })

MODELS$arima <- list(
  ad   = "ARIMA + həftəlik harmonika",
  izah = "Avtomatik ARIMA, həftəlik dövr Fourier harmonikaları ilə verilir. Bu da tam seriya tələb edir.",
  fun  = function(tr, nd) {
    y <- regular_series(tr)
    if (length(y) < 14) return(rep(median(tr$v), nrow(nd)))
    h  <- max(nd$t) - max(tr$t)
    ts_ <- stats::ts(y, frequency = 7)
    f <- tryCatch({
      xr  <- forecast::fourier(ts_, K = 1)
      fit <- forecast::auto.arima(ts_, xreg = xr, seasonal = FALSE,
                                  stepwise = TRUE, approximation = TRUE)
      forecast::forecast(fit, xreg = forecast::fourier(ts_, K = 1, h = h), h = h)
    }, error = function(e) NULL)
    if (is.null(f)) return(rep(median(tr$v), nrow(nd)))
    pmax(0, as.numeric(f$mean)[nd$t - max(tr$t)])
  })


fit_loglm <- function(tr, nd, form) {
  tr2 <- tr[v > 0]
  if (nrow(tr2) < 6) return(rep(median(tr$v), nrow(nd)))
  form <- stats::update(form, log(v) ~ .)
  fit  <- tryCatch(stats::lm(form, data = tr2), error = function(e) NULL)
  if (is.null(fit)) return(rep(median(tr$v), nrow(nd)))
  smear <- mean(exp(stats::residuals(fit)))
  pr <- tryCatch(stats::predict(fit, newdata = nd), error = function(e) NULL)
  if (is.null(pr) || any(!is.finite(pr))) return(rep(median(tr$v), nrow(nd)))
  as.numeric(exp(pr)) * smear
}

regular_series <- function(tr) {
  g <- data.table(rec_date = seq(min(tr$rec_date), max(tr$rec_date), by = "day"))
  g[, wd := factor(gun_adi(rec_date), levels = GUN_AD)]
  g <- merge(g, tr[, .(rec_date, v)], by = "rec_date", all.x = TRUE)

  wdm <- tr[, .(m = median(v)), by = wd]
  g   <- merge(g, wdm, by = "wd", all.x = TRUE)
  setorder(g, rec_date)
  lvl <- median(tr$v)
  g[is.na(v), v := fifelse(is.na(m), lvl, m)]
  g$v
}

backtest <- function(s, models = MODELS, min_train = PAR$fc_min_train,
                     h_max = PAR$fc_backtest_h) {

  obs <- s[ok == TRUE]
  n   <- nrow(obs)
  if (n < min_train + 2) return(NULL)

  res <- list()
  for (o in seq(min_train, n - 1)) {
    tr <- obs[1:o]
    son <- tr$t[o]
    nd  <- s[t > son & t <= son + h_max]
    if (!nrow(nd)) next
    hak <- nd[ok == TRUE]
    if (!nrow(hak)) next

    for (m in names(models)) {
      p <- tryCatch(models[[m]]$fun(tr, nd), error = function(e) rep(NA_real_, nrow(nd)))
      if (length(p) != nrow(nd)) p <- rep(NA_real_, nrow(nd))
      nd2 <- copy(nd)[, pred := pmax(0, p)]
      k   <- nd2[ok == TRUE]
      res[[length(res) + 1]] <- data.table(
        model  = m,
        origin = o,
        h      = k$t - son,
        actual = k$v,
        pred   = k$pred)
    }
  }
  if (!length(res)) return(NULL)
  bt <- rbindlist(res)
  bt[, err := actual - pred]
  bt[]
}

score_models <- function(bt, s, models = MODELS) {
  if (is.null(bt)) return(NULL)

  obs <- s[ok == TRUE]
  v   <- obs$v
  wd  <- obs$wd
  naive_err <- vapply(seq_along(v), function(i) {
    k <- which(wd[seq_len(i - 1)] == wd[i])
    if (!length(k)) NA_real_ else abs(v[i] - v[max(k)])
  }, numeric(1))
  scale_ <- mean(naive_err, na.rm = TRUE)

  if (!is.finite(scale_) || scale_ <= 0) scale_ <- mean(abs(diff(v)), na.rm = TRUE)
  if (!is.finite(scale_) || scale_ <= 0) scale_ <- max(1e-9, 0.01 * mean(abs(v)))

  sm <- bt[, .(
    MAE   = mean(abs(err), na.rm = TRUE),
    RMSE  = sqrt(mean(err^2, na.rm = TRUE)),
    MAPE  = 100 * mean(abs(err) / pmax(actual, 1), na.rm = TRUE),
    MASE  = mean(abs(err), na.rm = TRUE) / scale_,
    n_test = .N
  ), by = model]

  sm[, ad   := vapply(model, function(m) models[[m]]$ad,   character(1))]
  sm[, izah := vapply(model, function(m) models[[m]]$izah, character(1))]
  sm[, mase_scale := scale_]
  setorder(sm, MASE)
  sm[]
}

empirical_interval <- function(bt, model_id, h_vec, level = 0.80) {
  b <- bt[bt$model == model_id & is.finite(bt$pred) & bt$pred > 0]
  if (!nrow(b)) return(data.table(h = h_vec, lo_r = 0.6, hi_r = 1.6))

  b[, r := actual / pred]
  a     <- (1 - level) / 2
  h_max <- max(b$h)          

  out <- rbindlist(lapply(h_vec, function(hh) {
    href <- min(hh, h_max)
    k <- b[h == href]
    if (nrow(k) < 5) k <- b                

    lo <- stats::quantile(k$r, a,     na.rm = TRUE, names = FALSE)
    hi <- stats::quantile(k$r, 1 - a, na.rm = TRUE, names = FALSE)

    g <- if (hh > h_max) sqrt(hh / h_max) else 1

    data.table(h = hh,
               lo_r = max(0.05, 1 - (1 - lo) * g),
               hi_r = min(5,    1 + (hi - 1) * g))
  }))
  out[]
}

forecast_series <- function(dt, ok_dates, all_dates, h = PAR$fc_max_h,
                            models = MODELS, label = "") {

  s <- make_series(dt, ok_dates, all_dates)
  if (sum(s$ok) < PAR$fc_min_train + 2) return(NULL)

  bt <- backtest(s, models)
  sm <- score_models(bt, s, models)
  if (is.null(sm)) return(NULL)

  best <- sm$model[1]


  en_yaxsi <- sm$model[seq_len(min(3, nrow(sm)))]
  w <- 1 / sm$MASE[match(en_yaxsi, sm$model)]; w <- w / sum(w)

  obs <- s[ok == TRUE]
  gelecek <- data.table(rec_date = max(all_dates) + seq_len(h))
  gelecek[, `:=`(
    t  = as.numeric(rec_date - min(all_dates)),
    wd = factor(gun_adi(rec_date), levels = GUN_AD))]
  gelecek[, we := factor(fifelse(wd %in% c("Şənbə", "Bazar"), "həftəsonu", "həftəiçi"),
                         levels = c("həftəiçi", "həftəsonu"))]

  pred_ens <- rowSums(vapply(en_yaxsi, function(m)
                  pmax(0, models[[m]]$fun(obs, gelecek)), numeric(h)) *
                matrix(w, h, length(en_yaxsi), byrow = TRUE))

  if (!is.null(bt)) {
    be <- dcast(bt[model %in% en_yaxsi], origin + h + actual ~ model,
                value.var = "pred")
    if (all(en_yaxsi %in% names(be))) {
      be[, pred := as.vector(as.matrix(be[, en_yaxsi, with = FALSE]) %*% w)]
      be[, err := actual - pred]
      scale_ <- sm$mase_scale[1]
      sm <- rbind(sm, data.table(
        model = "ensemble", MAE = mean(abs(be$err)),
        RMSE = sqrt(mean(be$err^2)),
        MAPE = 100 * mean(abs(be$err) / pmax(be$actual, 1)),
        MASE = mean(abs(be$err)) / scale_, n_test = nrow(be),
        mase_scale = scale_,
        ad = "Ansambl (ən yaxşı 3 modelin çəkili ortası)",
        izah = "Üç ən dəqiq modelin proqnozlarını səhvlərinə tərs mütənasib çəki ilə birləşdirir."),
        fill = TRUE)
      setorder(sm, MASE)
      bt <- rbind(bt, be[, .(model = "ensemble", origin, h, actual, pred,
                             err = actual - pred)])
    }
  }

  qalib <- sm$model[1]
  pred  <- if (qalib == "ensemble") pred_ens else pmax(0, models[[qalib]]$fun(obs, gelecek))

  pi <- empirical_interval(bt, qalib, seq_len(h))
  fc <- data.table(rec_date = gelecek$rec_date,
                   gun      = gelecek$wd,
                   h        = seq_len(h),
                   tahmin   = pred)
  fc <- merge(fc, pi, by = "h")
  fc[, `:=`(alt = pmax(0, tahmin * lo_r), ust = tahmin * hi_r)]
  setorder(fc, h)

  mase <- sm$MASE[1]; mape <- sm$MAPE[1]; ntest <- sm$n_test[1]
  etibar <- fcase(
    mase < 0.75 & ntest >= 20, "yüksək",
    mase < 1.00 & ntest >= 10, "orta",
    default = "aşağı")

  list(
    label    = label,
    series   = s,
    backtest = bt,
    models   = sm,
    qalib    = qalib,
    qalib_ad = sm$ad[1],
    fc       = fc[, .(rec_date, gun, h, tahmin, alt, ust)],
    mase     = mase,
    mape     = mape,
    n_test   = ntest,
    n_train  = sum(s$ok),
    etibar   = etibar
  )
}


forecast_components <- function(daily, ok_dates, all_dates, h = 7) {
  kom <- list(
    magaza   = list(ad = "Aktiv mağaza sayı",            col = "magaza"),
    setir_mg = list(ad = "Mağaza başına əməliyyat",      col = "setir_magaza"),
    orta_cek = list(ad = "Orta əməliyyat dəyəri (AZN)",  col = "orta_cek"))

  out <- lapply(names(kom), function(k) {
    cl <- kom[[k]]$col
    r  <- forecast_series(daily[, .(rec_date, v = get(cl))],
                          ok_dates, all_dates, h = h, label = kom[[k]]$ad)
    if (is.null(r)) return(NULL)
    list(ad = kom[[k]]$ad, fc = r$fc, qalib_ad = r$qalib_ad,
         mase = r$mase, etibar = r$etibar)
  })
  names(out) <- names(kom)
  Filter(Negate(is.null), out)
}
