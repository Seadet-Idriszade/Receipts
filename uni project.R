# 1-ci addim: BIR DEFE isledin (fp_final.rds ile eyni qovluqda). Netice: app_data.rds (kicik fayl)
library(data.table)
df <- as.data.table(readRDS("fp_final.rds")); df[, rec_date := as.Date(rec_date)]
df[, price_seg := fcase(unit_price < 5, "0-5 AZN", unit_price < 100, "5-100 AZN", default = "100+ AZN")]
df[, region_grp := fifelse(grepl("Nizami|Yasamal|Qəsəbələr|Sabunçu|Nərimanov|Bakı|Binəqədi", region), "Bakı",
                           fifelse(grepl("Abşeron|Rayonlar|Regionu|Sumqayıt", region), "Regionlar", "Qeyri-müəyyən"))]

cube <- df[, .(gelir = sum(revenue), say = .N, miqdar = sum(qnt)),
           by = .(rec_date, region, region_grp, category, subcategory, product_type, unit_grp, price_seg)]

# ---- gunluk cedvel + avtomatik anomaliya skoru (robust z-score, MAD) ----
daily <- df[, .(gelir = sum(revenue), say = .N, miqdar = sum(qnt), mag = uniqueN(pos),
                profit_dolu = sum(!is.na(profit))), by = rec_date]
daily <- merge(data.table(rec_date = seq(min(df$rec_date), max(df$rec_date), by = "day")), daily, by = "rec_date", all.x = TRUE)
for (j in c("gelir", "say", "miqdar", "mag", "profit_dolu")) set(daily, which(is.na(daily[[j]])), j, 0)
rz <- function(x) abs(x - median(x)) / mad(x)
daily[, skor := round(pmax(rz(gelir), rz(say), rz(mag)), 1)]
daily[, rps := fifelse(mag > 0, gelir / mag, 0)]
daily[, flag := skor > 3.5 | mag < 0.9 * median(mag) | say > 3 * median(say) | say == 0 | (mag > 0 & rps < 0.6 * median(rps[mag > 0]))]
daily[, sebeb := fifelse(say == 0, "Məlumat yoxdur",
                         fifelse(say > 3 * median(say), "Sistem yığılması (qeyri-adi çox sətir)",
                                 fifelse(mag < 0.9 * median(mag), "Aktiv satış nöqtəsi sayı azalıb",
                                         fifelse(mag > 0 & rps < 0.6 * median(rps[mag > 0]), "Hər nöqtəyə düşən gəlir qeyri-adi aşağıdır", "Kənarlaşma"))))]

# ---- anomaliya cedvelleri ----
nm <- df[is.na(product_name) | !grepl("\\p{L}", product_name, perl = TRUE),
         .(say = .N, miqdar = sum(qnt), orta_qiymet = round(mean(unit_price), 2), gelir = round(sum(revenue)), profit = round(sum(profit, na.rm = TRUE)))]
pr <- df[revenue > 0 & profit > revenue]
an_profit <- pr[, .(qebz = .N, miqdar = sum(qnt), gelir = round(sum(revenue), 2), profit = round(sum(profit), 2)), by = .(pos, product_name)][order(-profit)][1:10]
p1 <- df[unit_price <= 1.02 & qnt >= 1000]
an_p1 <- p1[, .(qebz = .N, miqdar = sum(qnt), gelir = round(sum(revenue), 2), vahid_qiymet = round(mean(unit_price), 2)), by = .(pos, product_name)][order(-gelir)][1:10]
an_spread <- df[, .(min_qiymet = min(unit_price), min_pos = pos[which.min(unit_price)], max_qiymet = max(unit_price), max_pos = pos[which.max(unit_price)]),
                by = product_name][, ferq := round(max_qiymet - min_qiymet, 2)][order(-ferq)][1:20]
ls <- df[profit < 0 & revenue > 0]
an_loss <- ls[, .(miqdar = sum(qnt), gelir = round(sum(revenue), 1), zerer = round(sum(profit), 1)), by = .(pos, product_name)][, zerer_pct := round(100 * zerer / gelir)][order(zerer_pct)][1:20]

# ---- tesviri cedveller ----
top_unit <- df[, .(gelir = sum(revenue)), by = .(unit_grp, product_name)][order(-gelir)][, head(.SD, 10), by = unit_grp]
top_pos <- df[, .(g = sum(revenue)), by = .(unit_grp, pos, product_name)][order(-g)][, head(.SD, 1), by = .(unit_grp, pos)][order(-g)][, head(.SD, 10), by = unit_grp]
cat_stats <- df[, .(gelir = sum(revenue), cesid = uniqueN(product_name)), by = category]
ptype <- df[, .(gelir = sum(revenue), miqdar = sum(qnt), menfeet = sum(profit, na.rm = TRUE)), by = product_type]
st <- function(x) data.table(Min = min(x, na.rm = TRUE), Q1 = unname(quantile(x, .25, na.rm = TRUE)), Median = median(x, na.rm = TRUE),
                             Ortalama = mean(x, na.rm = TRUE), Q3 = unname(quantile(x, .75, na.rm = TRUE)), Max = max(x, na.rm = TRUE), `NA %` = 100 * mean(is.na(x)))
stats <- rbindlist(lapply(c("qnt", "unit_price", "revenue", "profit_margin", "profit"), function(v) cbind(Gostərici = v, round(st(df[[v]]), 2))))
cols <- c("pos", "rec_date", "product_name", "qnt", "unit_price", "revenue", "profit")
top_tx <- rbind(cbind(Tip = "Ən yüksək gəlir", df[which.max(revenue), ..cols]), cbind(Tip = "Ən yüksək mənfəət", df[which.max(profit), ..cols]))
top_prod <- df[, .(gelir = sum(revenue), say = .N, miqdar = sum(qnt), orta_qiymet = round(mean(unit_price), 2)), by = product_name][order(-gelir)][1:200]
prod_cube <- df[product_name %in% top_prod$product_name | product_name %in% df[, .(g = sum(revenue)), by = product_name][order(-g)][1:20000, product_name],
                .(gelir = sum(revenue), say = .N, miqdar = sum(qnt)), by = .(product_name, region, category, subcategory, product_type, unit_grp)]
nm_top <- df[is.na(product_name) | !grepl("\\p{L}", product_name, perl = TRUE), .(say = .N, gelir = round(sum(revenue))), by = product_name][order(-gelir)][1:10]
set.seed(42)
smp <- df[sample(.N, 300000), .(rec_date, qnt, unit_price, revenue, profit, region, region_grp, category, subcategory, product_type, unit_grp, price_seg)]
info <- list(n = nrow(df), stores = uniqueN(df$pos), products = uniqueN(df$product_name), regions = uniqueN(df$region),
             profit_na = mean(is.na(df$profit)), name_n = nm$say, name_rev = nm$gelir, prof_gt_n = nrow(pr), p1_n = nrow(p1),
             p1_rev = sum(p1$revenue), loss_n = nrow(ls), loss_sum = sum(ls$profit))
saveRDS(list(cube = cube, daily = daily, nm = nm, an_profit = an_profit, an_p1 = an_p1, an_spread = an_spread, an_loss = an_loss,
             top_unit = top_unit, top_pos = top_pos, cat_stats = cat_stats, ptype = ptype, stats = stats, top_tx = top_tx,
             top_prod = top_prod, prod_cube = prod_cube, nm_top = nm_top, smp = smp, info = info), "app_data.rds")
cat("Hazirdir: app_data.rds\n")










# app.R ile app_data.rds eyni qovluqda olsun, sonra: shiny::runApp()
# Lazim paketler: shiny bslib plotly DT data.table forecast leaflet ggplot2
library(shiny); library(bslib); library(plotly); library(DT); library(data.table); library(forecast); library(leaflet); library(ggplot2)

unfac <- function(x) { for (j in names(x)) if (is.factor(x[[j]])) set(x, j = j, value = as.character(x[[j]])); x }
D <- lapply(readRDS("app_data.rds"), function(x) if (is.data.table(x)) unfac(x) else x); cube <- D$cube; daily <- D$daily; smp <- D$smp; pc <- D$prod_cube; info <- D$info
gun_ad <- c("Bazar ertəsi", "Çərşənbə axşamı", "Çərşənbə", "Cümə axşamı", "Cümə", "Şənbə", "Bazar")
gun_of <- function(d) gun_ad[as.integer(format(d, "%u"))]
daily[, gun := gun_of(rec_date)]
bad_days <- daily[flag == TRUE, rec_date]
med_say <- median(daily$say); med_mag <- median(daily$mag)
OUT_RATIO <- median(daily[mag > 0 & mag < 0.9 * med_mag & say < 3 * med_say, gelir]) / median(daily[flag == FALSE, gelir])

fmt <- function(x) format(round(x), big.mark = ",", scientific = FALSE)
fmtm <- function(x) ifelse(abs(x) >= 1e6, sprintf("%.1fM", x / 1e6), ifelse(abs(x) >= 1e3, sprintf("%.0fK", x / 1e3), sprintf("%.0f", x)))
PAL <- c("#6CB4EE", "#FF6B6B", "#4FA3E0", "#48C9B0", "#F5B041", "#BB8FCE", "#95A5A6", "#58D68D")
tema <- function(p) p |> layout(font = list(family = "Segoe UI", color = "#E6EDF5", size = 12), margin = list(t = 20, r = 25, l = 10, b = 55),
                                legend = list(orientation = "h", y = -0.25), paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "#2F3A4C",
                                xaxis = list(gridcolor = "#44526A", zerolinecolor = "#44526A"), yaxis = list(gridcolor = "#44526A", zerolinecolor = "#44526A")) |> config(displaylogo = FALSE, displayModeBar = FALSE)
gg_dk <- function() theme_minimal(base_size = 12) + theme(plot.background = element_rect(fill = "#1B2433", color = NA), panel.background = element_rect(fill = "#2F3A4C", color = NA),
                                                          panel.grid = element_line(color = "#44526A"), text = element_text(color = "#E6EDF5"), axis.text = element_text(color = "#E6EDF5"), strip.text = element_text(face = "bold", color = "#FFFFFF"), strip.background = element_rect(fill = "#243044", color = NA))
short <- function(l) make.unique(ifelse(nchar(l) > 34, paste0(substr(l, 1, 32), "…"), l))
hbar <- function(l, v, col = PAL[3], xt = "Gəlir (AZN)", lab = fmtm(v)) { o <- order(v); l <- short(as.character(l))[o]; v <- v[o]; lab <- lab[o]; if (length(col) > 1) col <- col[o]
plot_ly(y = factor(l, l), x = v, type = "bar", orientation = "h", marker = list(color = col), text = lab, textposition = "outside", cliponaxis = FALSE) |>
  layout(yaxis = list(title = "", automargin = TRUE), xaxis = list(title = xt, range = c(0, max(v, na.rm = TRUE) * 1.3), automargin = TRUE)) |> tema() }
bar <- function(l, v, col = PAL[3], xt = "", yt = "Gəlir (AZN)", lab = fmtm(v)) plot_ly(x = factor(l, unique(l)), y = v, type = "bar", marker = list(color = col), text = lab, textposition = "outside", cliponaxis = FALSE) |>
  layout(xaxis = list(title = xt), yaxis = list(title = yt, range = c(0, max(v, na.rm = TRUE) * 1.22), automargin = TRUE)) |> tema()
donut <- function(l, v) plot_ly(labels = l, values = v, type = "pie", hole = .5, textinfo = "percent", textposition = "inside", sort = FALSE) |> layout(legend = list(orientation = "v", x = 1.02)) |> tema()
dtab <- function(x, n = 8, nm = NULL) { x <- as.data.frame(x); if (!is.null(nm)) names(x) <- nm
datatable(x, rownames = FALSE, options = list(pageLength = n, scrollX = TRUE, dom = "tp")) }
kart <- function(t, ...) card(card_header(t), ..., full_screen = TRUE)
akart <- function(t, ...) card(card_header(tagList(t, span(class = "aibadge", "AI aşkarladı"))), ..., full_screen = TRUE)
vb <- function(t, o, th = "primary", ic = "chart-bar") value_box(t, textOutput(o), theme = th, showcase = icon(ic))
note <- function(...) p(class = "text-muted", style = "font-size:.88rem;margin:4px 0 8px", ...)

# ---------------- Proqnoz motoru ----------------
MODEL_AD <- c("Naive" = "Son günün təkrarı", "Orta (14 gün)" = "Son 14 günün ortası", "ETS" = "Hamarlaşdırılmış trend", "ARIMA" = "Avtomatik zaman seriyası modeli", "Həftə təkrarı" = "Keçən həftənin təkrarı")
fc_run <- function(d, h = 14, cands = c("Naive", "Orta (14 gün)", "ETS", "ARIMA")) {
  all <- data.table(rec_date = seq(min(daily$rec_date), max(daily$rec_date), by = "day"))
  d <- merge(all, d, by = "rec_date", all.x = TRUE); d[is.na(v), v := 0]; d[, ok := !(rec_date %in% bad_days)]
  r <- range(d$rec_date[d$ok]); w <- d[rec_date >= r[1] & rec_date <= r[2]]
  yv <- approx(which(w$ok), w$v[w$ok], xout = seq_len(nrow(w)))$y; okv <- w$ok       # texniki gunler qonsu gunlere gore doldurulur
  gap <- as.integer(max(d$rec_date) - r[2])                                          # son temiz gunden proqnoz baslayana qeder
  mf <- function(y, hh, m) switch(m, "Naive" = rwf(y, h = hh), "Orta (14 gün)" = meanf(tail(y, 14), h = hh),
                                  "ETS" = forecast(ets(y, model = "ZZN"), h = hh, level = 95), "ARIMA" = forecast(auto.arima(y, seasonal = FALSE), h = hh, level = 95),
                                  "Həftə təkrarı" = snaive(ts(y, frequency = 7), h = hh))
  n <- length(yv)
  bt <- rbindlist(lapply(14:(n - 3), function(o) rbindlist(lapply(cands, function(m) {      # gecmis sinaq: yalniz real gunlerde olculur
    f <- tryCatch(as.numeric(mf(yv[1:o], 3, m)$mean), error = function(e) rep(NA_real_, 3)); idx <- (o + 1):(o + 3); k <- okv[idx]
    data.table(model = m, ae = abs(yv[idx] - f)[k], ape = (abs(yv[idx] - f) / pmax(yv[idx], 1))[k]) }))))
  sm <- bt[, .(MAE = mean(ae, na.rm = TRUE), MAPE = 100 * mean(ape, na.rm = TRUE)), by = model][order(MAE)]
  best <- sm$model[1]; f <- mf(yv, gap + h, best); idx <- gap + seq_len(h)
  lo <- tryCatch(as.numeric(f$lower[, ncol(f$lower)])[idx], error = function(e) rep(NA_real_, h)); up <- tryCatch(as.numeric(f$upper[, ncol(f$upper)])[idx], error = function(e) rep(NA_real_, h))
  list(hist = w[ok == TRUE, .(rec_date, v)], sm = sm, best = best, gap = gap,
       fc = data.table(rec_date = max(d$rec_date) + seq_len(h), tahmin = pmax(0, as.numeric(f$mean)[idx]), alt = pmax(0, lo), ust = pmax(0, up))) }
fc_plot <- function(r, h, yt, p, leg = TRUE) { f <- copy(r$fc[seq_len(h)]); f[, gozl := tahmin * (1 - p + p * OUT_RATIO)]
plot_ly() |> add_lines(data = r$hist, x = ~rec_date, y = ~v, name = "Faktiki satış (təmiz günlər)", line = list(color = PAL[1], width = 3), showlegend = leg) |>
  add_ribbons(data = f, x = ~rec_date, ymin = ~alt, ymax = ~ust, name = "Mümkün aralıq", fillcolor = "rgba(108,180,238,.25)", line = list(color = "transparent"), showlegend = leg) |>
  add_lines(data = f, x = ~rec_date, y = ~tahmin, name = "Proqnoz (data normal gələrsə)", line = list(color = PAL[3], width = 3, dash = "dash"), showlegend = leg) |>
  add_lines(data = f, x = ~rec_date, y = ~gozl, name = "Gözlənilən (kəsinti ehtimalı ilə)", line = list(color = PAL[2], width = 3, dash = "dot"), showlegend = leg) |>
  layout(xaxis = list(title = "Tarix", automargin = TRUE), yaxis = list(title = yt, rangemode = "tozero", automargin = TRUE)) |> tema() }
fc_tbl <- function(r, h, p, unit = "AZN") { f <- r$fc[seq_len(h)]; s <- sum(f$tahmin)
data.table(Ssenari = c("Data normal gələrsə", "Gözlənilən (kəsinti ehtimalı ilə)", "Data kəsintisi təkrarlansa"),
           `Cəm` = fmt(c(s, s * (1 - p + p * OUT_RATIO), s * OUT_RATIO)), `Gündəlik orta` = fmt(c(s, s * (1 - p + p * OUT_RATIO), s * OUT_RATIO) / h),
           `Mümkün aralıq (normal halda)` = c(paste(fmt(sum(f$alt)), "–", fmt(sum(f$ust))), "", "")) }
rel_box <- function(r) { b <- r$sm[1]; lvl <- if (b$MAPE < 12) "yüksək" else if (b$MAPE < 25) "orta" else "aşağı"
div(class = "relbox", strong("Etibarlılıq: ", lvl), sprintf("  ·  %s  ·  keçmiş sınaqda orta səhv %.0f%%", MODEL_AD[[b$model]], b$MAPE)) }
cmp_plot <- function(r) { s <- copy(r$sm); s[, ad := MODEL_AD[model]]; hbar(s$ad, s$MAE, PAL[c(4, rep(7, nrow(s) - 1))][seq_len(nrow(s))], "Orta səhv, AZN (aşağı = daha yaxşı)") }

# ---------------- Fərziyyə köməkçiləri ----------------
vtxt <- c(yes = "Bəli, fərq var", small = "Fərq var, amma çox kiçikdir", no = "Fərq tapılmadı", none = "Yoxlamaq mümkün olmadı")
conf <- function(p) if (p < .001) "Nəticənin təsadüf olma ehtimalı 0.1%-dən azdır." else if (p < .05) sprintf("Nəticənin təsadüf olma ehtimalı təxminən %.1f%%.", 100 * p) else sprintf("Fərq təsadüfi ola bilər (ehtimal %.0f%%).", 100 * p)
verd <- function(p, ratio) if (is.na(p)) "none" else if (p < .05 && (ratio >= 1.1 || ratio <= 1 / 1.1)) "yes" else if (p < .05) "small" else "no"
bar2 <- function(l, v, yt, lab = sprintf("%.2f", v)) bar(l, v, PAL[c(1, 2, 3, 4, 5, 6)][seq_along(l)], "", yt, lab)
safe <- function(q, f) tryCatch(f(), error = function(e) list(q = q, v = "none", a = vtxt[["none"]], d = "Seçilmiş filtrlərlə bu sual üçün kifayət qədər data yoxdur.", p = NULL))
two <- function(q, x, val, g, a, b, la, lb, yt) safe(q, function() {
  va <- x[[val]][x[[g]] == a]; vb <- x[[val]][x[[g]] == b]; stopifnot(length(va) > 30, length(vb) > 30)
  p <- wilcox.test(sample(va, min(length(va), 40000)), sample(vb, min(length(vb), 40000)), exact = FALSE)$p.value; ma <- median(va); mb <- median(vb); v <- verd(p, ma / mb)
  list(q = q, v = v, a = vtxt[[v]], d = sprintf("%s: median %.2f AZN. %s: median %.2f AZN (%.1f dəfə fərq). %s", la, ma, lb, mb, max(ma, mb) / min(ma, mb), conf(p)), p = bar2(c(la, lb), c(ma, mb), yt)) })

kategori_all <- sort(unique(cube$category))
geo <- data.table(pat = c("Nizami", "Yasamal", "Qəsəbələr", "Sabunçu", "Nərimanov", "Bakı \\(", "Binəqədi", "Abşeron", "Sumqayıt", "Mərkəzi", "Qərb", "Cənub", "Şimal"),
                  lat = c(40.382, 40.390, 40.420, 40.435, 40.410, 40.367, 40.460, 40.448, 40.590, 40.500, 40.683, 39.200, 41.370),
                  lon = c(49.915, 49.820, 50.120, 50.000, 49.870, 49.835, 49.820, 49.755, 49.669, 47.600, 46.361, 48.850, 48.500))
loc_i <- function(r) { for (i in seq_len(nrow(geo))) if (grepl(geo$pat[i], r)) return(i); NA_integer_ }

ui <- page_navbar(
  title = "Pərakəndə Satış Analitikası", id = "nav", fillable = FALSE,
  theme = bs_theme(version = 5, bg = "#EEF2F7", fg = "#1F3A5F", primary = "#1F3A5F", secondary = "#E74C3C", base_font = "Segoe UI"),
  sidebar = sidebar(title = "Filtrlər", width = 300, open = "desktop",
                    dateRangeInput("dr", "Tarix aralığı", min(cube$rec_date), max(cube$rec_date), min(cube$rec_date), max(cube$rec_date), format = "dd.mm.yyyy", separator = " – "),
                    selectizeInput("rg", "Region", sort(unique(cube$region)), multiple = TRUE, options = list(placeholder = "Hamısı")),
                    selectizeInput("ct", "Kateqoriya", kategori_all, multiple = TRUE, options = list(placeholder = "Hamısı")),
                    selectizeInput("sc", "Alt kateqoriya", sort(unique(cube$subcategory)), multiple = TRUE, options = list(placeholder = "Hamısı")),
                    selectizeInput("pt", "Məhsul tipi (ərzaq / qeyri-ərzaq)", sort(unique(cube$product_type)), multiple = TRUE, options = list(placeholder = "Hamısı")),
                    selectizeInput("ug", "Satış formatı", sort(unique(cube$unit_grp)), multiple = TRUE, options = list(placeholder = "Hamısı")),
                    actionButton("reset", "Filtrləri sıfırla", icon = icon("rotate-left"), class = "btn-outline-secondary btn-sm")),
  header = tags$style(HTML("
   body{background:#E9EEF5}
   .card:not(.bslib-value-box){background:#1B2433;color:#E6EDF5;border:0;box-shadow:0 6px 18px rgba(15,25,40,.25);border-radius:14px;overflow:hidden}
   .card:not(.bslib-value-box) .card-header{background:#243044;color:#fff;font-weight:600;border-bottom:1px solid #33425A}
   .card .text-muted{color:#9FB0C6!important}.card label{color:#E6EDF5}
   .navbar{box-shadow:0 3px 14px rgba(0,0,0,.25);background:linear-gradient(90deg,#14263F,#1F3A5F)!important}
   .navbar .nav-link{color:#cfd8e3!important;font-weight:500}.navbar .nav-link.active{color:#fff!important;border-bottom:3px solid #E74C3C}
   .navbar-brand{color:#fff!important;font-weight:800}
   .bslib-value-box{border-radius:14px!important;box-shadow:0 4px 14px rgba(31,58,95,.18)}
   .aibadge{background:#E74C3C;color:#fff;border-radius:10px;padding:1px 9px;font-size:.7rem;margin-left:10px;font-weight:600}
   .relbox{background:#1F3B35;color:#E6EDF5;border-left:5px solid #48C9B0;border-radius:8px;padding:9px 14px;margin:8px 0}
   .step{background:#263244;color:#E6EDF5;border-radius:10px;padding:8px 14px;margin:5px 0;border-left:4px solid #6CB4EE}
   .hq{font-size:1.1rem;font-weight:700;margin-bottom:8px;color:#fff}
   .verdict{display:inline-block;padding:5px 16px;border-radius:20px;color:#fff;font-weight:700;margin-bottom:8px}
   .verdict.yes{background:#27AE60}.verdict.small{background:#F39C12}.verdict.no{background:#7F8C8D}.verdict.none{background:#95A5A6}
   .insight{padding:10px 14px;margin:6px 0;background:#263244;color:#E6EDF5;border-left:4px solid #48C9B0;border-radius:8px}
   table.dataTable,table.dataTable td,table.dataTable th{color:#E6EDF5!important;background:transparent!important;border-color:#33425A!important}
   table.dataTable thead th{background:#243044!important;color:#fff!important}
   table.dataTable tbody tr.odd td{background:#202B3C!important}
   .dataTables_wrapper .dataTables_paginate .paginate_button{color:#E6EDF5!important}")),
  
  nav_panel("Ümumi məlumat", icon = icon("circle-info"),
            layout_columns(col_widths = c(3, 3, 3, 3), vb("Seçilmiş gəlir (AZN)", "v1"), vb("Satış əməliyyatı sayı", "v2", "secondary", "receipt"), vb("Satılan miqdar", "v3", "primary", "cart-shopping"), vb("Orta əməliyyat dəyəri (AZN)", "v4", "secondary", "calculator")),
            layout_columns(col_widths = c(5, 7), kart("Datanın passportu", DTOutput("t_pass")), kart("Statistik göstəricilər", DTOutput("t_stats"))),
            layout_columns(col_widths = c(6, 6), kart("Satışların məbləğ aralıqlarına görə paylanması", plotlyOutput("p_b1", height = 340)), kart("Məhsulların qiymət aralıqlarına görə paylanması", plotlyOutput("p_b2", height = 340))),
            layout_columns(col_widths = c(7, 5), kart("Ən yüksək gəlir və mənfəət gətirən əməliyyat", DTOutput("t_tx2")), kart("Məlumatda nələr var?", DTOutput("t_dict")))),
  
  nav_panel("Satış dinamikası", icon = icon("chart-line"),
            layout_columns(col_widths = c(12), kart("Gündəlik gəlir", plotlyOutput("p_daily", height = 340))),
            layout_columns(col_widths = c(4, 4, 4), kart("Aylıq gəlir", plotlyOutput("p_month", height = 320)), kart("Həftənin günləri üzrə ümumi gəlir", plotlyOutput("p_wd1", height = 320)), kart("Həftənin günləri üzrə orta gəlir (anomaliyasız)", plotlyOutput("p_wd2", height = 320))),
            layout_columns(col_widths = c(6, 6), kart("Anomaliyasız günlərin 7 günlük orta gəliri", plotlyOutput("p_ma", height = 320)), kart("Toplanan gəlir", plotlyOutput("p_cum", height = 320))),
            layout_columns(col_widths = c(6, 6), kart("Gündəlik satış əməliyyatı sayı", plotlyOutput("p_tx", height = 320)), kart("Gündəlik orta əməliyyat dəyəri (AZN)", plotlyOutput("p_bsk", height = 320))),
            layout_columns(col_widths = c(6, 6), kart("Gündə aktiv satış nöqtəsi sayı (filtrsiz)", plotlyOutput("p_pos", height = 320)), kart("Aktiv nöqtə başına gündəlik gəlir (filtrsiz)", plotlyOutput("p_rps", height = 320)))),
  
  nav_panel("Kateqoriyalar", icon = icon("layer-group"),
            layout_columns(col_widths = c(6, 6), kart("Kateqoriyalar üzrə gəlir", plotlyOutput("p_cat", height = 420)), kart("Kateqoriyalar üzrə satış payı", plotlyOutput("p_catd", height = 420))),
            layout_columns(col_widths = c(6, 6), kart("Məhsul çeşidi sayı", plotlyOutput("p_ces", height = 400)), kart("Çeşid başına orta gəlir", plotlyOutput("p_eff", height = 400))),
            kart("Kateqoriya və alt kateqoriya", plotlyOutput("p_tree", height = 520)),
            kart("Kateqoriya üzrə ən güclü alt kateqoriyalar", plotOutput("g_sub", height = 1050)),
            layout_columns(col_widths = c(6, 6), kart("Ən çox gəlir gətirən 10 alt kateqoriya", plotlyOutput("p_sub", height = 420)), kart("Ərzaq və qeyri-ərzaq payı", plotlyOutput("p_pt", height = 260), DTOutput("t_pt"))),
            layout_columns(col_widths = c(6, 6), kart("Kateqoriya × həftənin günü (%)", plotlyOutput("p_hm", height = 420)),
                           kart("Kateqoriyaların gündəlik gəliri", plotlyOutput("p_stk", height = 420)))),
  
  nav_panel("Regionlar", icon = icon("map-location-dot"),
            card(card_body(fillable = FALSE, selectInput("rcat", "Kateqoriya", c("Hamısı", kategori_all), width = "340px"))),
            layout_columns(col_widths = c(7, 5), kart("Azərbaycan xəritəsi: region üzrə gəlir", leafletOutput("m_az", height = 480)), kart("Bakı xəritəsi: rayonlar üzrə gəlir", leafletOutput("m_bk", height = 480))),
            layout_columns(col_widths = c(6, 6), kart("Bakı və regionlar: kateqoriyalar üzrə gəlir", plotlyOutput("p_bkr", height = 430)), kart("Region üzrə gəlir", plotlyOutput("p_rg", height = 430))),
            layout_columns(col_widths = c(6, 6), kart("Bakı rayonlarının payı (seçilmiş kateqoriya)", plotlyOutput("p_d1", height = 340)), kart("Regionların payı (seçilmiş kateqoriya)", plotlyOutput("p_d2", height = 340))),
            layout_columns(col_widths = c(6, 6), kart("Region üzrə orta əməliyyat dəyəri, AZN", plotlyOutput("p_rgb", height = 400)), kart("Region × kateqoriya payı (%)", plotlyOutput("p_rhm", height = 400))),
            kart("Hər kateqoriya üçün region müqayisəsi", plotOutput("g_rc", height = 1100))),
  
  nav_panel("Məhsullar və qiymət", icon = icon("tags"),
            layout_columns(col_widths = c(4, 4, 4), kart("Ən çox gəlir gətirən 10 çəkili məhsul", plotlyOutput("p_u1", height = 400)), kart("Ən çox gəlir gətirən 10 ədədlə satılan məhsul", plotlyOutput("p_u2", height = 400)), kart("Ən çox gəlir gətirən 10 xidmət / maliyyə əməliyyatı", plotlyOutput("p_u3", height = 400))),
            layout_columns(col_widths = c(6, 6), kart("Ən çox satılan 10 məhsul (miqdara görə)", plotlyOutput("p_q10", height = 400)), kart("Satış formatı üzrə gəlir payı", plotlyOutput("p_fmt", height = 400))),
            layout_columns(col_widths = c(6, 6), kart("Qiymət seqmentləri: əməliyyat payı və gəlir payı", plotlyOutput("p_seg", height = 380)), kart("Hər kateqoriyada qiymət seqmentlərinin gəlir payı", plotlyOutput("p_segc", height = 380))),
            kart("Mağaza üzrə lider məhsullar (filtrsiz)", DTOutput("t_pos")),
            kart("Ən çox gəlir gətirən 200 məhsul", DTOutput("t_prod"))),
  
  nav_panel("Anomaliyalar", icon = icon("triangle-exclamation"),
            layout_columns(col_widths = c(3, 3, 3, 3), vb("Anomaliyalı gün", "a1", "secondary", "calendar-xmark"), vb("Mənfəəti gəlirdən böyük sətir", "a2", "secondary", "scale-unbalanced"), vb("1 AZN-lik şübhəli sətir", "a3", "secondary", "tag"), vb("Zərərli satış sətri", "a4", "secondary", "arrow-trend-down")),
            layout_columns(col_widths = c(6, 6), akart("Gündə aktiv satış nöqtəsi sayı", plotlyOutput("a_pos", height = 360)), akart("Gündəlik ümumi gəlir", plotlyOutput("a_rev", height = 360))),
            layout_columns(col_widths = c(6, 6), akart("Həftənin günləri üzrə gəlir: normal və anomaliya hissəsi", plotlyOutput("a_wd", height = 360)), akart("Anomaliya növləri üzrə sətir sayı", plotlyOutput("a_cnt", height = 360))),
            layout_columns(col_widths = c(6, 6), akart("Anomaliyalı günlər", DTOutput("a_tfl")), akart("Gəlirin neçə faizi anomaliyalı günlərdədir", plotlyOutput("a_dn", height = 300))),
            layout_columns(col_widths = c(6, 6), akart("Zərərli satışlar: ən böyük zərər (AZN)", plotlyOutput("a_loss", height = 400)), akart("Zərərli satışlar (zərər faizi ən yüksək olanlar)", DTOutput("a_tls"))),
            layout_columns(col_widths = c(6, 6), akart("Mənfəəti gəlirdən böyük olan satışlar: mənfəət (AZN)", plotlyOutput("a_pg", height = 400)), akart("Mənfəəti gəlirdən böyük olan satışlar", DTOutput("a_tpg"))),
            layout_columns(col_widths = c(6, 6), akart("1 AZN qiymətlə qeyd olunan böyük miqdarlı satışlar: gəlir (AZN)", plotlyOutput("a_p1", height = 400)), akart("1 AZN qiymətlə qeyd olunan satışlar", DTOutput("a_tp1"))),
            layout_columns(col_widths = c(6, 6), akart("Eyni məhsulun fərqli mağazalarda qiymət uçurumu", plotlyOutput("a_sp", height = 460)), akart("Qiymət uçurumu cədvəli", DTOutput("a_tsp"))),
            layout_columns(col_widths = c(6, 6), akart("Adı boş və ya simvol olan məhsullar", DTOutput("a_nm")), akart("Adı anomaliyalı ən böyük qeydlər", DTOutput("a_nmt")))),
  
  nav_panel("Proqnoz", icon = icon("arrow-trend-up"),
            layout_columns(col_widths = c(7, 5),
                           card(card_header("Proqnoz necə hazırlanıb? (4 addım)"), uiOutput("steps")),
                           card(card_header("Proqnoz parametrləri"), sliderInput("h", "Neçə gün irəli baxaq?", 3, 14, 7, step = 1), sliderInput("pout", "Data kəsintisinin təkrarlanma ehtimalı (%)", 0, 100, 20))),
            navset_pill(
              nav_panel("Ümumi gəlir", kart("Gündəlik gəlir", plotlyOutput("f1", height = 420)), uiOutput("f1r"),
                        layout_columns(col_widths = c(6, 6), kart("Proqnozlaşdırılan gəlir", DTOutput("f1t")), kart("Üsulların keçmiş dəqiqliyi", plotlyOutput("f1c", height = 300)))),
              nav_panel("Satış əməliyyatı sayı", kart("Gündəlik əməliyyat sayı", plotlyOutput("f2", height = 420)), uiOutput("f2r"), kart("Proqnozlaşdırılan əməliyyat sayı", DTOutput("f2t"))),
              nav_panel("Kateqoriyalar", kart("Kateqoriyalar üzrə gəlir", plotlyOutput("f3", height = 900)), kart("Kateqoriyalar üzrə proqnoz", DTOutput("f3t"))),
              nav_panel("Bakı və regionlar", kart("Bakı və regionlar üzrə gəlir", plotlyOutput("f4", height = 640)), kart("Bakı və regionlar üzrə proqnoz", DTOutput("f4t"))),
              nav_panel("Ərzaq və qeyri-ərzaq", kart("Ərzaq və qeyri-ərzaq üzrə gəlir", plotlyOutput("f5", height = 640)), kart("Ərzaq və qeyri-ərzaq üzrə proqnoz", DTOutput("f5t"))))),
  
  nav_panel("Fərziyyələr", icon = icon("flask"),
            uiOutput("hy_ui")),
  
  nav_panel("Xülasə", icon = icon("clipboard-check"),
            layout_columns(col_widths = c(8, 4), kart("Əsas nəticələr", uiOutput("ins")), kart("Hesabatı yüklə", downloadButton("dl", "Hesabatı yüklə"))))
)

server <- function(input, output, session) {
  flt <- function(x, dated = TRUE) {
    if (dated && "rec_date" %in% names(x)) x <- x[rec_date >= input$dr[1] & rec_date <= input$dr[2]]
    if (length(input$rg) && "region" %in% names(x)) x <- x[region %in% input$rg]
    if (length(input$ct) && "category" %in% names(x)) x <- x[category %in% input$ct]
    if (length(input$sc) && "subcategory" %in% names(x)) x <- x[subcategory %in% input$sc]
    if (length(input$pt) && "product_type" %in% names(x)) x <- x[product_type %in% input$pt]
    if (length(input$ug) && "unit_grp" %in% names(x)) x <- x[unit_grp %in% input$ug]
    x }
  fc <- reactive({ x <- flt(cube); validate(need(nrow(x) > 0, "Seçilmiş filtrlərə uyğun data yoxdur.")); x })
  fs <- reactive(flt(smp)); fpc <- reactive({ x <- flt(pc, FALSE); validate(need(nrow(x) > 0, "Seçilmiş filtrlərə uyğun məhsul yoxdur.")); x })
  dd <- reactive({ x <- fc()[, .(gelir = sum(gelir), say = sum(say), miqdar = sum(miqdar)), by = rec_date]
  x <- merge(daily[, .(rec_date, flag)], x, by = "rec_date", all.x = TRUE); x[is.na(gelir), `:=`(gelir = 0, say = 0, miqdar = 0)]; x[, gun := gun_of(rec_date)]; x[order(rec_date)] })
  observeEvent(input$ct, { ch <- if (length(input$ct)) sort(unique(cube[category %in% input$ct, subcategory])) else sort(unique(cube$subcategory))
  updateSelectizeInput(session, "sc", choices = ch, selected = intersect(input$sc, ch), server = FALSE) }, ignoreNULL = FALSE)
  observeEvent(input$reset, { updateDateRangeInput(session, "dr", start = min(cube$rec_date), end = max(cube$rec_date))
    for (i in c("rg", "ct", "sc", "pt", "ug")) updateSelectizeInput(session, i, selected = character(0)) })
  
  # ---------- Umumi melumat ----------
  output$v1 <- renderText(fmt(sum(fc()$gelir))); output$v2 <- renderText(fmt(sum(fc()$say))); output$v3 <- renderText(fmt(sum(fc()$miqdar)))
  output$v4 <- renderText(sprintf("%.2f", sum(fc()$gelir) / max(1, sum(fc()$say))))
  output$t_pass <- renderDT(dtab(data.frame(c("Əməliyyat (sətir) sayı", "Sütun sayı", "Satış nöqtəsi sayı", "Unikal məhsul sayı", "Region sayı", "Başlanğıc tarixi", "Son tarix", "Ümumi satış miqdarı", "Ümumi gəlir (AZN)"),
                                            c(fmt(info$n), "17", fmt(info$stores), fmt(info$products), info$regions, "19 aprel 2024", "31 may 2024", fmt(sum(daily$miqdar)), fmt(sum(daily$gelir)))), 9, c("Göstərici", "Dəyər")))
  output$t_stats <- renderDT({ s <- copy(D$stats); s[[1]] <- c("Satış miqdarı", "Vahid qiymət (AZN)", "Gəlir (AZN)", "Mənfəət marjası", "Mənfəət (AZN)")
  dtab(s, 6, c("Göstərici", "Ən kiçik", "1-ci kvartil", "Median", "Orta", "3-cü kvartil", "Ən böyük", "Boş dəyər (%)")) })
  band <- function(x, br, lb) { t <- table(cut(x, br, lb, right = FALSE)); data.frame(l = names(t), v = 100 * as.numeric(t) / sum(t)) }
  output$p_b1 <- renderPlotly({ b <- band(fs()$revenue, c(0, 2, 5, 10, 20, 50, 100, Inf), c("0–2", "2–5", "5–10", "10–20", "20–50", "50–100", "100+")); bar(b$l, b$v, PAL[3], "Satış məbləği (AZN)", "Satışların payı (%)", sprintf("%.1f%%", b$v)) })
  output$p_b2 <- renderPlotly({ b <- band(fs()$unit_price, c(0, 1, 2, 5, 10, 20, 100, Inf), c("0–1", "1–2", "2–5", "5–10", "10–20", "20–100", "100+")); bar(b$l, b$v, PAL[4], "Vahid qiymət (AZN)", "Satışların payı (%)", sprintf("%.1f%%", b$v)) })
  output$t_tx2 <- renderDT(dtab(D$top_tx, 4, c("Növ", "Satış nöqtəsi", "Tarix", "Məhsul", "Miqdar", "Vahid qiymət", "Gəlir", "Mənfəət")))
  output$t_dict <- renderDT(dtab(data.frame(c("Satış nöqtəsi", "Tarix", "Qəbz", "Məhsul", "Miqdar və qiymət", "Gəlir", "Mənfəət", "Region", "Kateqoriya", "Alt kateqoriya", "Satış formatı"),
                                            c("Satışın baş verdiyi mağaza", "Satış günü", "Əməliyyatın nömrəsi", "Satılan məhsulun adı", "Neçə ədəd / kq və vahid qiyməti", "Miqdar × qiymət", "Satışdan qalan xalis qazanc (çox hissəsi boşdur)", "Mağazanın yerləşdiyi bölgə", "Məhsulun ümumi qrupu", "Qrupun daha dar bölməsi", "Çəkiyə görə, ədədlə, ya xidmət")), 11, c("Məlumat", "Mənası")))
  
  # ---------- Satis dinamikasi ----------
  output$p_daily <- renderPlotly({ d <- dd(); f <- d[flag == TRUE]
  plot_ly(d, x = ~rec_date, y = ~gelir, type = "scatter", mode = "lines+markers", fill = "tozeroy", fillcolor = "rgba(46,134,193,.15)", line = list(color = PAL[1], width = 3), marker = list(color = PAL[1], size = 5), name = "Normal gün") |>
    add_markers(data = f, x = ~rec_date, y = ~gelir, name = "Anomaliyalı gün", marker = list(color = PAL[2], size = 11, symbol = "x")) |>
    layout(xaxis = list(title = "Tarix"), yaxis = list(title = "Gəlir (AZN)", automargin = TRUE)) |> tema() })
  output$p_month <- renderPlotly({ d <- dd()[, .(g = sum(gelir)), by = .(ay = ifelse(as.integer(format(rec_date, "%m")) == 4, "Aprel (19–30)", "May"))]; bar(d$ay, d$g, c(PAL[7], PAL[1]), "", "Gəlir (AZN)") })
  output$p_wd1 <- renderPlotly({ d <- dd()[, .(g = sum(gelir)), by = gun][match(gun_ad, gun)][!is.na(gun)]; bar(d$gun, d$g, ifelse(d$g > 1.8 * median(d$g), PAL[2], PAL[1]), "Həftənin günü", "Gəlir (AZN)") })
  output$p_wd2 <- renderPlotly({ d <- dd()[flag == FALSE, .(g = mean(gelir)), by = gun][match(gun_ad, gun)][!is.na(gun)]; bar(d$gun, d$g, PAL[4], "Həftənin günü", "Orta gündəlik gəlir (AZN)") })
  output$p_ma <- renderPlotly({ d <- copy(dd()); d[, m := frollmean(ifelse(flag, NA_real_, gelir), 7, na.rm = TRUE, align = "right")]; d <- d[!is.na(m)]
  plot_ly(d, x = ~rec_date, y = ~m, type = "scatter", mode = "lines", line = list(color = PAL[4], width = 4)) |> layout(xaxis = list(title = "Tarix"), yaxis = list(title = "Orta gəlir (AZN)", automargin = TRUE)) |> tema() })
  output$p_cum <- renderPlotly({ d <- copy(dd()); d[, cs := cumsum(gelir)]; plot_ly(d, x = ~rec_date, y = ~cs, type = "scatter", mode = "lines", fill = "tozeroy", fillcolor = "rgba(31,58,95,.12)", line = list(color = PAL[1], width = 3)) |>
    layout(xaxis = list(title = "Tarix"), yaxis = list(title = "Toplanan gəlir (AZN)", automargin = TRUE)) |> tema() })
  lp <- function(x, y, col, yt) plot_ly(x = x, y = y, type = "scatter", mode = "lines+markers", line = list(color = col, width = 3)) |> layout(xaxis = list(title = "Tarix"), yaxis = list(title = yt, rangemode = "tozero", automargin = TRUE)) |> tema()
  output$p_tx <- renderPlotly({ d <- dd(); lp(d$rec_date, d$say, PAL[1], "Əməliyyat sayı") })
  output$p_bsk <- renderPlotly({ d <- dd()[say > 0]; lp(d$rec_date, d$gelir / d$say, PAL[5], "Orta əməliyyat dəyəri (AZN)") })
  output$p_pos <- renderPlotly(lp(daily$rec_date, daily$mag, PAL[4], "Aktiv satış nöqtəsi sayı"))
  output$p_rps <- renderPlotly({ d <- daily[mag > 0]; lp(d$rec_date, d$rps, PAL[6], "Gəlir / aktiv nöqtə (AZN)") })
  
  # ---------- Kateqoriyalar ----------
  cg <- reactive(fc()[, .(g = sum(gelir)), by = category])
  output$p_cat <- renderPlotly({ d <- cg(); hbar(d$category, d$g, PAL[3]) }); output$p_catd <- renderPlotly({ d <- cg(); donut(d$category, d$g) })
  output$p_ces <- renderPlotly(hbar(D$cat_stats$category, D$cat_stats$cesid, PAL[6], "Məhsul çeşidi sayı", fmt(D$cat_stats$cesid)))
  output$p_eff <- renderPlotly(hbar(D$cat_stats$category, D$cat_stats$gelir / D$cat_stats$cesid, PAL[5], "Çeşid başına gəlir (AZN)", fmt(D$cat_stats$gelir / D$cat_stats$cesid)))
  output$p_tree <- renderPlotly({ d <- fc()[, .(g = sum(gelir)), by = .(category, subcategory)]; cc <- d[, .(g = sum(g)), by = category]
  plot_ly(type = "treemap", ids = c(cc$category, paste(d$category, d$subcategory, sep = " / ")), labels = c(cc$category, d$subcategory), parents = c(rep("", nrow(cc)), d$category), values = c(cc$g, d$g), branchvalues = "total", textinfo = "label+percent parent") |> tema() })
  output$g_sub <- renderPlot({ d <- fc()[, .(g = sum(gelir) / 1e6), by = .(category, subcategory)][order(-g)][, head(.SD, 8), by = category]
  ggplot(d, aes(reorder(subcategory, g), g)) + geom_col(fill = PAL[1]) + geom_text(aes(label = sprintf("%.1fM", g)), hjust = -.15, size = 3.4, color = "#E6EDF5") + coord_flip() +
    facet_wrap(~category, scales = "free", ncol = 3) + scale_y_continuous(expand = expansion(mult = c(0, .35))) + labs(x = NULL, y = "Gəlir (milyon AZN)") +
    gg_dk() }, res = 96, bg = "#1B2433")
  output$p_sub <- renderPlotly({ d <- fc()[, .(g = sum(gelir)), by = subcategory][order(-g)][1:10]; hbar(d$subcategory, d$g, PAL[2]) })
  output$p_pt <- renderPlotly({ d <- fc()[, .(g = sum(gelir)), by = product_type]; donut(d$product_type, d$g) })
  output$t_pt <- renderDT({ d <- fc()[, .(g = sum(gelir), m = sum(miqdar)), by = product_type]; mp <- D$ptype[match(d$product_type, product_type), menfeet]
  dtab(data.frame(d$product_type, fmt(d$g), fmt(d$m), fmt(mp)), 3, c("Məhsul tipi", "Gəlir (AZN)", "Satış miqdarı", "Mənfəət (bütün data, AZN)")) })
  output$p_hm <- renderPlotly({ d <- fc()[, .(g = sum(gelir)), by = .(gun = gun_of(rec_date), category)]; w <- dcast(d, category ~ gun, value.var = "g", fill = 0)
  cols <- intersect(gun_ad, names(w)); m <- as.matrix(w[, ..cols]); m <- round(100 * m / pmax(rowSums(m), 1), 1)
  plot_ly(x = cols, y = short(w$category), z = m, type = "heatmap", colors = c("#2F3A4C", "#6CB4EE"), hovertemplate = "%{y}<br>%{x}: %{z}%<extra></extra>") |> layout(xaxis = list(title = "Həftənin günü", automargin = TRUE), yaxis = list(title = "", automargin = TRUE)) |> tema() })
  output$p_stk <- renderPlotly({ top <- cg()[order(-g)][1:6, category]; d <- fc()[, .(g = sum(gelir)), by = .(rec_date, k = ifelse(category %in% top, as.character(category), "Digər"))]
  plot_ly(d, x = ~rec_date, y = ~g, color = ~k, type = "bar") |> layout(barmode = "stack", xaxis = list(title = "Tarix"), yaxis = list(title = "Gəlir (AZN)", automargin = TRUE)) |> tema() })
  
  # ---------- Regionlar ----------
  fr <- reactive({ x <- fc(); if (input$rcat != "Hamısı") x <- x[category == input$rcat]; validate(need(nrow(x) > 0, "Bu kateqoriya üçün data yoxdur.")); x })
  rtab <- reactive({ x <- fr(); d <- x[, .(gelir = sum(gelir), say = sum(say)), by = .(region, region_grp)]; tc <- x[, .(g = sum(gelir)), by = .(region, category)][order(-g)][, .SD[1], by = region]
  d[, topc := tc$category[match(region, tc$region)]]; d[, gi := vapply(region, loc_i, 1L)]; d <- d[!is.na(gi)]; d[, `:=`(lat = geo$lat[gi], lon = geo$lon[gi])]; d[, pay := 100 * gelir / sum(fr()$gelir)]; d })
  mapw <- function(d, zoom, ctr) { leaflet(d) |> addTiles() |> fitBounds(min(d$lon) - ifelse(zoom > 9, .04, .7), min(d$lat) - ifelse(zoom > 9, .04, .5), max(d$lon) + ifelse(zoom > 9, .04, .7), max(d$lat) + ifelse(zoom > 9, .04, .5)) |>
      addCircleMarkers(~lon, ~lat, radius = ~6 + 20 * sqrt(gelir / max(gelir)), color = PAL[1], fillColor = PAL[2], fillOpacity = .65, weight = 2,
                       label = ~lapply(sprintf("<b>%s</b><br>Gəlir: %s AZN<br>Payı: %.1f%%<br>Əməliyyat sayı: %s<br>Orta əməliyyat dəyəri: %.2f AZN<br>Ən güclü kateqoriya: %s", region, fmt(gelir), pay, fmt(say), gelir / say, topc), htmltools::HTML)) }
  output$m_az <- renderLeaflet({ validate(need(nrow(rtab()) > 0, "Xəritədə göstərmək üçün data yoxdur.")); mapw(rtab(), 7, c(40.3, 48.4)) })
  output$m_bk <- renderLeaflet({ validate(need(nrow(rtab()[region_grp == "Bakı"]) > 0, "Bakı üçün data yoxdur.")); mapw(rtab()[region_grp == "Bakı"], 11, c(40.41, 49.87)) })
  output$p_bkr <- renderPlotly({ d <- fc()[region_grp != "Qeyri-müəyyən", .(g = sum(gelir)), by = .(region_grp, category)]
  plot_ly(d, y = ~short(category), x = ~g, color = ~region_grp, colors = c(PAL[1], PAL[4]), type = "bar", orientation = "h") |> layout(barmode = "group", yaxis = list(title = "", automargin = TRUE), xaxis = list(title = "Gəlir (AZN)", automargin = TRUE)) |> tema() })
  output$p_rg <- renderPlotly({ d <- fr()[, .(g = sum(gelir)), by = region]; hbar(d$region, d$g, PAL[6]) })
  sup <- function(grp) { d <- fr()[region_grp == grp, .(g = sum(gelir)), by = region]; validate(need(nrow(d) > 0, "Data yoxdur.")); donut(d$region, d$g) }
  output$p_d1 <- renderPlotly(sup("Bakı")); output$p_d2 <- renderPlotly(sup("Regionlar"))
  output$p_rgb <- renderPlotly({ d <- fr()[, .(v = sum(gelir) / sum(say)), by = region]; hbar(d$region, d$v, PAL[5], "Orta əməliyyat dəyəri (AZN)", sprintf("%.2f", d$v)) })
  output$p_rhm <- renderPlotly({ w <- dcast(fc()[, .(g = sum(gelir)), by = .(region, category)], region ~ category, value.var = "g", fill = 0); m <- as.matrix(w[, -1]); m <- round(100 * m / pmax(rowSums(m), 1), 1)
  plot_ly(x = short(colnames(m)), y = w$region, z = m, type = "heatmap", colors = c("#2F3A4C", "#6CB4EE"), hovertemplate = "%{y}<br>%{x}: %{z}%<extra></extra>") |> layout(xaxis = list(title = "", automargin = TRUE), yaxis = list(title = "", automargin = TRUE)) |> tema() })
  output$g_rc <- renderPlot({ d <- fc()[, .(g = sum(gelir) / 1e6), by = .(category, region)]
  ggplot(d, aes(reorder(region, g), g)) + geom_col(fill = PAL[3]) + coord_flip() + facet_wrap(~category, scales = "free", ncol = 3) + scale_y_continuous(expand = expansion(mult = c(0, .1))) +
    labs(x = NULL, y = "Gəlir (milyon AZN)") + gg_dk() }, res = 96, bg = "#1B2433")
  
  # ---------- Mehsullar ve qiymet ----------
  pcg <- reactive(fpc()[, .(gelir = sum(gelir), miqdar = sum(miqdar), say = sum(say)), by = .(product_name, unit_grp)])
  topu <- function(pat) { d <- pcg()[grepl(pat, unit_grp)][order(-gelir)][1:10]; validate(need(nrow(d) > 0 && !is.na(d$gelir[1]), "Bu filtrlə data yoxdur.")); hbar(d$product_name, d$gelir, PAL[3]) }
  output$p_u1 <- renderPlotly(topu("Çəki")); output$p_u2 <- renderPlotly(topu("Ədəd")); output$p_u3 <- renderPlotly(topu("Xidm"))
  output$p_q10 <- renderPlotly({ d <- pcg()[order(-miqdar)][1:10]; hbar(d$product_name, d$miqdar, PAL[4], "Satılan miqdar") })
  output$p_fmt <- renderPlotly({ d <- fc()[, .(g = sum(gelir)), by = unit_grp]; donut(d$unit_grp, d$g) })
  output$p_seg <- renderPlotly({ d <- fc()[, .(r = sum(say), g = sum(gelir)), by = price_seg][order(price_seg)]
  plot_ly(d, x = ~price_seg, y = ~100 * r / sum(r), type = "bar", name = "Əməliyyat payı (%)", marker = list(color = "#BDC3C7"), text = ~sprintf("%.1f%%", 100 * r / sum(r)), textposition = "outside") |>
    add_trace(y = ~100 * g / sum(g), name = "Gəlir payı (%)", marker = list(color = PAL[2]), text = ~sprintf("%.1f%%", 100 * g / sum(g))) |>
    layout(barmode = "group", xaxis = list(title = "Vahid qiymət seqmenti"), yaxis = list(title = "Pay (%)", range = c(0, 105))) |> tema() })
  output$p_segc <- renderPlotly({ d <- fc()[, .(g = sum(gelir)), by = .(category, price_seg)]; d[, p := 100 * g / sum(g), by = category]
  plot_ly(d, y = ~short(category), x = ~p, color = ~price_seg, colors = c(PAL[3], PAL[5], PAL[2]), type = "bar", orientation = "h") |> layout(barmode = "stack", yaxis = list(title = "", automargin = TRUE), xaxis = list(title = "Gəlir payı (%)", range = c(0, 100))) |> tema() })
  output$t_pos <- renderDT(dtab(D$top_pos[, .(unit_grp, pos, product_name, gelir = round(g))], 10, c("Satış formatı", "Satış nöqtəsi", "Ən çox satılan məhsul", "Gəlir (AZN)")))
  output$t_prod <- renderDT({ d <- pcg()[, .(gelir = sum(gelir), miqdar = sum(miqdar), say = sum(say)), by = product_name][order(-gelir)][1:200]; dtab(d[, .(product_name, gelir = round(gelir), miqdar = round(miqdar), say)], 10, c("Məhsul", "Gəlir (AZN)", "Satış miqdarı", "Əməliyyat sayı")) })
  
  # ---------- Anomaliyalar ----------
  output$a1 <- renderText(sum(daily$flag)); output$a2 <- renderText(fmt(info$prof_gt_n)); output$a3 <- renderText(fmt(info$p1_n)); output$a4 <- renderText(fmt(info$loss_n))
  output$a_pos <- renderPlotly(bar(daily$rec_date, daily$mag, ifelse(daily$flag, PAL[2], "#BDC3C7"), "Tarix", "Aktiv satış nöqtəsi sayı", fmt(daily$mag)) |> layout(xaxis = list(type = "category", tickangle = -60)))
  output$a_rev <- renderPlotly(bar(daily$rec_date, daily$gelir, ifelse(daily$flag, PAL[2], "#BDC3C7"), "Tarix", "Gəlir (AZN)") |> layout(xaxis = list(type = "category", tickangle = -60)))
  output$a_wd <- renderPlotly({ d <- daily[, .(normal = sum(gelir[!flag]), anom = sum(gelir[flag])), by = gun][match(gun_ad, gun)][!is.na(gun)]
  plot_ly(d, x = ~factor(gun, gun_ad), y = ~normal, type = "bar", name = "Normal günlər", marker = list(color = PAL[1])) |> add_trace(y = ~anom, name = "Anomaliyalı günlər", marker = list(color = PAL[2])) |>
    layout(barmode = "stack", xaxis = list(title = "Həftənin günü"), yaxis = list(title = "Gəlir (AZN)", automargin = TRUE)) |> tema() })
  output$a_cnt <- renderPlotly(hbar(c("Mənfəət gəlirdən böyük", "1 AZN şübhəli qiymət", "Zərərli satış", "Adı boş məhsul"), c(info$prof_gt_n, info$p1_n, info$loss_n, info$name_n), PAL[2], "Sətir sayı", fmt(c(info$prof_gt_n, info$p1_n, info$loss_n, info$name_n))))
  output$a_tfl <- renderDT(dtab(daily[flag == TRUE, .(rec_date, round(gelir), say, mag, sebeb)], 8, c("Tarix", "Gəlir (AZN)", "Əməliyyat sayı", "Aktiv nöqtə", "Səbəb")))
  output$a_dn <- renderPlotly(donut(c("Anomaliyalı günlər", "Normal günlər"), c(sum(daily$gelir[daily$flag]), sum(daily$gelir[!daily$flag]))) |> style(marker = list(colors = c(PAL[2], PAL[1]))))
  lbl <- function(d) paste(d$pos, "–", d$product_name)
  output$a_loss <- renderPlotly({ d <- D$an_loss[order(zerer)][1:10]; hbar(lbl(d), abs(d$zerer), PAL[2], "Zərər (AZN)", fmt(abs(d$zerer))) })
  output$a_tls <- renderDT(dtab(D$an_loss, 8, c("Satış nöqtəsi", "Məhsul", "Miqdar", "Gəlir (AZN)", "Zərər (AZN)", "Zərər (%)")) |> formatStyle("Zərər (%)", color = "white", backgroundColor = styleInterval(c(-100, -50), c("#C0392B", "#E67E22", "#F5B041"))))
  output$a_pg <- renderPlotly({ d <- D$an_profit; hbar(lbl(d), d$profit, PAL[2], "Mənfəət (AZN)", fmt(d$profit)) })
  output$a_tpg <- renderDT(dtab(D$an_profit, 8, c("Satış nöqtəsi", "Məhsul", "Qəbz sayı", "Miqdar", "Gəlir (AZN)", "Mənfəət (AZN)")))
  output$a_p1 <- renderPlotly({ d <- D$an_p1; hbar(lbl(d), d$gelir, PAL[2], "Gəlir (AZN)", fmt(d$gelir)) })
  output$a_tp1 <- renderDT(dtab(D$an_p1, 8, c("Satış nöqtəsi", "Məhsul", "Qəbz sayı", "Miqdar", "Gəlir (AZN)", "Vahid qiymət (AZN)")))
  output$a_sp <- renderPlotly({ d <- D$an_spread[1:10][order(ferq)]; d[, y := factor(short(product_name), short(product_name))]
  plot_ly(d) |> add_segments(x = ~min_qiymet, xend = ~max_qiymet, y = ~y, yend = ~y, line = list(color = "#BDC3C7", width = 4), showlegend = FALSE) |>
    add_markers(x = ~min_qiymet, y = ~y, name = "Ən ucuz satış qiyməti", marker = list(color = PAL[4], size = 12)) |> add_markers(x = ~max_qiymet, y = ~y, name = "Ən baha satış qiyməti", marker = list(color = PAL[2], size = 12)) |>
    layout(xaxis = list(title = "Qiymət (AZN)", automargin = TRUE), yaxis = list(title = "", automargin = TRUE)) |> tema() })
  output$a_tsp <- renderDT(dtab(D$an_spread, 8, c("Məhsul", "Ən ucuz qiymət", "Ən ucuz satan nöqtə", "Ən baha qiymət", "Ən baha satan nöqtə", "Fərq (AZN)")))
  output$a_nm <- renderDT(dtab(D$nm, 3, c("Sətir sayı", "Satış miqdarı", "Orta qiymət", "Gəlir (AZN)", "Mənfəət (AZN)"))); output$a_nmt <- renderDT(dtab(D$nm_top, 8, c("Məhsul adı", "Sətir sayı", "Gəlir (AZN)")))
  
  # ---------- Proqnoz ----------
  output$steps <- renderUI({ nb <- sum(daily$flag); nc <- sum(!daily$flag)
  tagList(div(class = "step", sprintf("Texniki anomaliyalı %d gün çıxarıldı, %d normal gün istifadə olundu", nb, nc)), div(class = "step", "Boş günlər qonşu günlərlə dolduruldu"),
          div(class = "step", "Üsullar keçmiş günlərdə sınaqdan keçirildi, ən az yanılan seçildi"), div(class = "step", "İki ssenari: data normal gələrsə və ya kəsinti təkrarlanarsa")) })
  rA <- reactive(fc_run(fc()[, .(v = sum(gelir)), by = rec_date], 14, c("Naive", "Orta (14 gün)", "ETS", "ARIMA", "Həftə təkrarı")))
  rB <- reactive(fc_run(fc()[, .(v = sum(say)), by = rec_date], 14))
  grp_run <- function(col, top = NULL) { x <- fc(); g <- if (is.null(top)) sort(unique(x[[col]])) else x[, .(s = sum(gelir)), by = c(col)][order(-s)][[col]][seq_len(min(top, uniqueN(x[[col]])))]
  L <- setNames(lapply(g, function(k) tryCatch(fc_run(x[get(col) == k, .(v = sum(gelir)), by = rec_date], 14), error = function(e) NULL)), g); L <- Filter(Negate(is.null), L); validate(need(length(L) > 0, "Seçilmiş filtrlərlə bu proqnoz üçün kifayət qədər data yoxdur.")); L }
  grp_plot <- function(L, p) { h <- input$h; n <- length(L); pl <- lapply(seq_len(n), function(i) fc_plot(L[[i]], h, short(names(L)[i]), p / 100, i == 1) |> layout(yaxis = list(title = list(text = short(names(L)[i]), font = list(size = 11)))))
  subplot(pl, nrows = n, shareX = TRUE, titleY = TRUE, margin = .04) |> layout(legend = list(orientation = "h", y = -0.08)) }
  grp_tbl <- function(L, p) { h <- input$h; rbindlist(lapply(names(L), function(k) { f <- L[[k]]$fc[seq_len(h)]; s <- sum(f$tahmin); data.table(Qrup = k, `Data normal gələrsə (AZN)` = fmt(s), `Gözlənilən (AZN)` = fmt(s * (1 - p / 100 + p / 100 * OUT_RATIO)),
                                                                                                                                                `Mümkün aralıq` = paste(fmt(sum(f$alt)), "–", fmt(sum(f$ust))), `Etibarlılıq (orta səhv %)` = sprintf("%.0f%%", L[[k]]$sm$MAPE[1])) })) }
  output$f1 <- renderPlotly(fc_plot(rA(), input$h, "Gündəlik gəlir (AZN)", input$pout / 100)); output$f1r <- renderUI(rel_box(rA()))
  output$f1t <- renderDT(dtab(fc_tbl(rA(), input$h, input$pout / 100), 3)); output$f1c <- renderPlotly(cmp_plot(rA()))
  output$f2 <- renderPlotly(fc_plot(rB(), input$h, "Gündəlik əməliyyat sayı", input$pout / 100)); output$f2r <- renderUI(rel_box(rB()))
  output$f2t <- renderDT(dtab(fc_tbl(rB(), input$h, input$pout / 100), 3))
  r3 <- reactive(grp_run("category", 4)); r4 <- reactive(grp_run("region_grp") |> (\(L) L[names(L) != "Qeyri-müəyyən"])()); r5 <- reactive(grp_run("product_type"))
  output$f3 <- renderPlotly(grp_plot(r3(), input$pout)); output$f3t <- renderDT(dtab(grp_tbl(r3(), input$pout), 6))
  output$f4 <- renderPlotly(grp_plot(r4(), input$pout)); output$f4t <- renderDT(dtab(grp_tbl(r4(), input$pout), 6))
  output$f5 <- renderPlotly(grp_plot(r5(), input$pout)); output$f5t <- renderDT(dtab(grp_tbl(r5(), input$pout), 6))
  
  # ---------- Ferziyyeler ----------
  hy <- reactive({ x <- fs(); validate(need(nrow(x) > 100, "Seçilmiş filtrlərlə kifayət qədər data yoxdur.")); d <- dd()[flag == FALSE & say > 0]; L <- list()
  tt <- names(sort(table(x$product_type), decreasing = TRUE)); fm <- sort(unique(x$unit_grp))
  L[[1]] <- if (length(tt) >= 2) two("Ərzaq və qeyri-ərzaq satışlarının orta məbləği fərqlidirmi?", x, "revenue", "product_type", tt[1], tt[2], tt[1], tt[2], "Median satış məbləği (AZN)") else safe("Ərzaq və qeyri-ərzaq satışlarının orta məbləği fərqlidirmi?", function() stop("x"))
  L[[2]] <- two("Bakıda orta satış məbləği regionlardan fərqlidirmi?", x, "revenue", "region_grp", "Bakı", "Regionlar", "Bakı", "Regionlar", "Median satış məbləği (AZN)")
  L[[3]] <- safe("Həftəsonu günlərində gündəlik gəlir həftəiçindən fərqlidirmi?", function() { we <- d$gelir[d$gun %in% c("Şənbə", "Bazar")]; wd <- d$gelir[!d$gun %in% c("Şənbə", "Bazar")]; stopifnot(length(we) >= 3, length(wd) >= 3)
  p <- wilcox.test(we, wd, exact = FALSE)$p.value; v <- verd(p, mean(we) / mean(wd)); list(q = "Həftəsonu günlərində gündəlik gəlir həftəiçindən fərqlidirmi?", v = v, a = vtxt[[v]],
                                                                                           d = sprintf("Həftəsonu orta gündəlik gəlir %s AZN, həftəiçi %s AZN. Yalnız %d normal gün əsasında. %s", fmt(mean(we)), fmt(mean(wd)), nrow(d), conf(p)), p = bar2(c("Həftəsonu", "Həftəiçi"), c(mean(we), mean(wd)), "Orta gündəlik gəlir (AZN)", fmtm(c(mean(we), mean(wd))))) })
  L[[4]] <- safe("May ayında gəlir aprelə nisbətən daha yüksəkdirmi?", function() { m <- as.integer(format(d$rec_date, "%m")); a <- d$gelir[m == 4]; b <- d$gelir[m == 5]; stopifnot(length(a) >= 3, length(b) >= 3)
  p <- wilcox.test(b, a, exact = FALSE)$p.value; v <- verd(p, mean(b) / mean(a)); list(q = "May ayında gəlir aprelə nisbətən daha yüksəkdirmi?", v = v, a = vtxt[[v]],
                                                                                       d = sprintf("Anomaliyalar çıxarıldıqdan sonra orta gündəlik gəlir: aprel %s AZN, may %s AZN. %s", fmt(mean(a)), fmt(mean(b)), conf(p)), p = bar2(c("Aprel", "May"), c(mean(a), mean(b)), "Orta gündəlik gəlir (AZN)", fmtm(c(mean(a), mean(b))))) })
  L[[5]] <- safe("Bahalı satışlar (100 AZN-dən yuxarı) gəlirdə qeyri-mütənasib yer tutur?", function() { hi <- x$price_seg == "100+ AZN"; stopifnot(sum(hi) > 20); rs <- mean(hi); gs <- sum(x$revenue[hi]) / sum(x$revenue)
  i0 <- sample.int(nrow(x), min(nrow(x), 30000)); r0 <- x$revenue[i0]; h0 <- hi[i0]; bs <- replicate(300, { i <- sample.int(length(r0), length(r0), TRUE); sum(r0[i] * h0[i]) / sum(r0[i]) }); v <- if (quantile(bs, .025) > 1.5 * rs) "yes" else "no"
  list(q = "Bahalı satışlar (100 AZN-dən yuxarı) gəlirdə qeyri-mütənasib yer tutur?", v = v, a = if (v == "yes") "Bəli, çox az sayda bahalı satış gəlirin böyük hissəsini verir" else vtxt[["no"]],
       d = sprintf("Əməliyyatların cəmi %.1f%%-i bahalıdır, amma gəlirin %.1f%%-ini verir.", 100 * rs, 100 * gs), p = bar2(c("Əməliyyat payı", "Gəlir payı"), 100 * c(rs, gs), "Pay (%)", sprintf("%.1f%%", 100 * c(rs, gs)))) })
  L[[6]] <- safe("Səhiyyə və tibb satışlarının payı regionlarda Bakıdan yüksəkdir?", function() { y <- x[region_grp %in% c("Bakı", "Regionlar")]; h <- grepl("Səhiyyə", y$category); b <- y$region_grp == "Bakı"; stopifnot(sum(b) > 50, sum(!b) > 50)
  pt <- prop.test(c(sum(h[!b]), sum(h[b])), c(sum(!b), sum(b))); pr <- mean(h[!b]); pb <- mean(h[b]); v <- verd(pt$p.value, pr / max(pb, 1e-9))
  list(q = "Səhiyyə və tibb satışlarının payı regionlarda Bakıdan yüksəkdir?", v = v, a = vtxt[[v]], d = sprintf("Regionlarda əməliyyatların %.1f%%-i, Bakıda %.1f%%-i səhiyyə sahəsindədir (%.1f dəfə). %s", 100 * pr, 100 * pb, pr / max(pb, 1e-9), conf(pt$p.value)),
       p = bar2(c("Regionlar", "Bakı"), 100 * c(pr, pb), "Səhiyyə payı (%)", sprintf("%.1f%%", 100 * c(pr, pb)))) })
  L[[7]] <- safe("Çəki, ədəd və xidmət satışlarının orta məbləği fərqlidirmi?", function() { s <- x[sample.int(nrow(x), min(nrow(x), 60000))]; k <- kruskal.test(revenue ~ factor(unit_grp), data = s); md <- s[, .(m = median(revenue)), by = unit_grp][order(unit_grp)]; stopifnot(nrow(md) >= 2)
  v <- verd(k$p.value, max(md$m) / min(md$m)); list(q = "Çəki, ədəd və xidmət satışlarının orta məbləği fərqlidirmi?", v = v, a = vtxt[[v]], d = paste0(paste0(md$unit_grp, ": ", sprintf("%.2f", md$m), " AZN", collapse = "; "), ". ", conf(k$p.value)), p = bar2(md$unit_grp, md$m, "Median satış məbləği (AZN)")) })
  L[[8]] <- safe("Qiymət artdıqca satılan miqdar azalır?", function() { s <- x[sample.int(nrow(x), min(nrow(x), 30000))]; ct <- cor.test(s$unit_price, s$qnt, method = "spearman", exact = FALSE); rho <- unname(ct$estimate)
  v <- if (ct$p.value < .05 && abs(rho) >= .1) "yes" else if (ct$p.value < .05) "small" else "no"; bd <- cut(x$unit_price, c(0, 1, 2, 5, 20, 100, Inf), c("0–1", "1–2", "2–5", "5–20", "20–100", "100+"), right = FALSE); mq <- tapply(x$qnt, bd, mean)
  list(q = "Qiymət artdıqca satılan miqdar azalır?", v = v, a = if (v == "yes") (if (rho < 0) "Bəli, bahalı məhsullar daha az miqdarda satılır" else "Əksinə, bahalı məhsullar daha çox miqdarda satılır") else vtxt[[v]],
       d = sprintf("Qiymət ilə miqdar arasında əlaqənin gücü: %.2f (0 = əlaqə yoxdur, -1 = qiymət artdıqca miqdar tam azalır). %s", rho, conf(ct$p.value)), p = bar(names(mq), as.numeric(mq), PAL[3], "Vahid qiymət aralığı (AZN)", "Orta satış miqdarı", sprintf("%.1f", as.numeric(mq)))) })
  L })
  output$hy_ui <- renderUI({ L <- hy(); cards <- lapply(seq_along(L), function(i) { x <- L[[i]]
  card(fill = FALSE, card_body(fillable = FALSE, div(class = "hq", paste0(i, ". ", x$q)), span(class = paste("verdict", x$v), x$a), p(x$d), if (!is.null(x$p)) plotlyOutput(paste0("hp", i), height = 300))) }); do.call(layout_columns, c(list(col_widths = c(6, 6)), cards)) })
  lapply(1:8, function(i) output[[paste0("hp", i)]] <- renderPlotly({ p <- hy()[[i]]$p; validate(need(!is.null(p), "")); p }))
  
  # ---------- Xulase ----------
  ins <- reactive({ tc <- cube[, .(g = sum(gelir)), by = category][order(-g)]; sg <- cube[, .(r = sum(say), g = sum(gelir)), by = price_seg]
  c(sprintf("Datada %s satış əməliyyatı, %s satış nöqtəsi və %s məhsul var; ümumi gəlir %s AZN.", fmt(info$n), fmt(info$stores), fmt(info$products), fmt(sum(daily$gelir))),
    sprintf("%d gün texniki anomaliya kimi aşkarlanıb: %s. Gəlirin düşməsi bazar trendi deyil, məlumatın yarımçıq düşməsidir.", sum(daily$flag), paste(format(bad_days, "%d.%m"), collapse = ", ")),
    sprintf("Ən böyük kateqoriya '%s' (%.1f%% gəlir).", tc$category[1], 100 * tc$g[1] / sum(tc$g)),
    sprintf("'%s' seqmenti əməliyyatların %.1f%%-ni, gəlirin %.1f%%-ni təşkil edir.", sg[which.max(r), price_seg], 100 * max(sg$r) / sum(sg$r), 100 * sg[which.max(r), g] / sum(sg$g)),
    sprintf("%s sətirdə mənfəət gəlirdən böyükdür, %s sətirdə bahalı məhsul 1 AZN ilə qeyd olunub, %s sətirdə satış zərərlidir.", fmt(info$prof_gt_n), fmt(info$p1_n), fmt(info$loss_n)),
    sprintf("Mənfəət sütununun %.1f%%-i boşdur, ona görə mənfəət əsaslı nəticələr məhduddur.", 100 * info$profit_na)) })
  output$ins <- renderUI(tagList(lapply(ins(), function(x) div(class = "insight", x))))
  output$dl <- downloadHandler("hesabat.html", function(file) writeLines(c("<meta charset='utf-8'><h1>Satış Analitikası Hesabatı</h1>", paste0("<p>", ins(), "</p>")), file, useBytes = TRUE))
}
shinyApp(ui, server)