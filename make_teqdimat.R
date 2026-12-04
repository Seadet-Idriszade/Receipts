# ==============================================================================
#  make_pptx.R  —  30 Slaydlıq High-Level PowerPoint (.pptx) Generatoru
# ==============================================================================

if (!requireNamespace("officer", quietly = TRUE)) install.packages("officer")
if (!requireNamespace("ggplot2", quietly = TRUE)) install.packages("ggplot2")

suppressPackageStartupMessages({ library(officer); library(ggplot2); library(data.table) })
source("R/00_config.R", encoding = "UTF-8")
if (!file.exists(CFG$app_data)) stop("output/app_data.rds tapılmadı. Əvvəl source('build.R') işlədin.")

D <- readRDS(CFG$app_data)
cube <- as.data.table(D$cube); daily <- as.data.table(D$daily)
smp  <- as.data.table(D$smp);  store <- as.data.table(D$store)
cover <- as.data.table(D$coverage); info <- D$info; hyp <- as.data.table(D$hyp)

SEG_ORD <- c("0–5 AZN", "5–20 AZN", "20–100 AZN", "100+ AZN")
unfac <- function(x) {
  for (j in names(x)) {
    if (j == "price_seg") set(x, j = j, value = factor(as.character(x[[j]]), levels = SEG_ORD))
    else if (j == "gun")  set(x, j = j, value = factor(as.character(x[[j]]), levels = GUN_AD))
    else if (is.factor(x[[j]])) set(x, j = j, value = as.character(x[[j]]))
  }; x
}
invisible(lapply(list(cube, smp, store), unfac))
temiz_gun <- as.Date(D$ok_dates); n_ok <- length(temiz_gun); n_anom <- sum(daily$anom)

# ---- Korporativ ggplot2 slayd teması ----
th_sl <- function(b = 11) {
  theme_minimal(base_size = b, base_family = "sans") + theme(
    plot.background = element_rect(fill = "#FFFFFF", color = NA),
    panel.background = element_rect(fill = "#FFFFFF", color = NA),
    panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(color = "#E8EEF4", linewidth = 0.5),
    axis.line.x = element_line(color = "#CBD6E2", linewidth = 0.6),
    axis.text = element_text(color = "#33475E", size = rel(0.88)),
    axis.title = element_text(color = "#55697F", size = rel(0.88), face = "bold"),
    plot.title = element_text(color = "#111C2B", size = rel(1.06), face = "bold", margin = margin(b = 6)),
    legend.position = "bottom", legend.title = element_blank(),
    legend.text = element_text(color = "#33475E", size = rel(0.84)),
    plot.margin = margin(8, 12, 6, 8)
  )
}

tmp_dir <- tempfile("pptx_figs_"); dir.create(tmp_dir, recursive = TRUE); fid <- 0L
sgg <- function(p, w = 5.8, h = 3.8) {
  fid <<- fid + 1L; f <- file.path(tmp_dir, sprintf("f_%02d.png", fid))
  ggsave(f, plot = p, width = w, height = h, dpi = 220, bg = "#FFFFFF"); f
}

# Tünd fon şəkli
df_bg <- data.frame(x = seq(0, 10, length.out = 60))
df_bg$y <- 1.8 + 0.7 * sin(df_bg$x * 0.7) + 0.14 * df_bg$x
p_bg <- ggplot(df_bg, aes(x, y)) +
  geom_ribbon(aes(ymin = 0, ymax = y), fill = "#1F6FB8", alpha = 0.18) +
  geom_line(color = "#4D9BE0", linewidth = 1.1, alpha = 0.5) +
  coord_cartesian(xlim = c(0, 10), ylim = c(0, 6), expand = FALSE) +
  theme_void() + theme(plot.background = element_rect(fill = "#111C2B", color = NA))
bg_dark <- file.path(tmp_dir, "dark_bg.png")
ggsave(bg_dark, p_bg, width = 10, height = 7.5, dpi = 180, bg = "#111C2B")

# ---- PPTX qurucusu ----
prs <- read_pptx(); sz <- slide_size(prs); W <- sz$width; H <- sz$height
lsum <- layout_summary(prs); m_nm <- lsum$master[1]
l_nm <- if ("Blank" %in% lsum$layout) "Blank" else lsum$layout[nrow(lsum)]

ft_tit <- fp_text(font.size = 19, bold = TRUE, color = "#111C2B", font.family = "Segoe UI")
ft_bdg <- fp_text(font.size = 10, bold = TRUE, color = "#1F6FB8", font.family = "Segoe UI")
ft_num <- fp_text(font.size = 10, bold = TRUE, color = "#8296AC", font.family = "Segoe UI")
ft_h2  <- fp_text(font.size = 12.5, bold = TRUE, color = "#1F6FB8", font.family = "Segoe UI")
ft_txt <- fp_text(font.size = 11, color = "#24374E", font.family = "Segoe UI")
ft_bld <- fp_text(font.size = 11, bold = TRUE, color = "#111C2B", font.family = "Segoe UI")
ft_not <- fp_text(font.size = 10.5, color = "#13405F", font.family = "Segoe UI")
ft_wh  <- fp_text(font.size = 30, bold = TRUE, color = "#FFFFFF", font.family = "Segoe UI")
ft_w2  <- fp_text(font.size = 14, color = "#B6C6D8", font.family = "Segoe UI")
ft_w3  <- fp_text(font.size = 11, bold = TRUE, color = "#4D9BE0", font.family = "Segoe UI")

new_sl <- function(bdg, tit, no) {
  prs <<- add_slide(prs, layout = l_nm, master = m_nm)
  prs <<- ph_with(prs, fpar(ftext(paste0(bdg, "   |   "), ft_bdg), ftext(sprintf("Slayd %02d / 30", no), ft_num)),
                  ph_location(left = 0.04*W, top = 0.025*H, width = 0.92*W, height = 0.04*H))
  prs <<- ph_with(prs, fpar(ftext(tit, ft_tit)),
                  ph_location(left = 0.04*W, top = 0.065*H, width = 0.92*W, height = 0.075*H))
}
add_txt <- function(items, l, t, w, h, head = NULL, bg = "#F7FAFD") {
  ps <- list()
  if (!is.null(head)) ps[[1]] <- fpar(ftext(head, ft_h2), fp_p = fp_par(padding.bottom = 5, shading.color = bg))
  for (it in items) {
    if (length(it) == 2) ps[[length(ps)+1]] <- fpar(ftext("• ", ft_bdg), ftext(it[1], ft_bld), ftext(paste0(" ", it[2]), ft_txt), fp_p = fp_par(padding.bottom = 4, shading.color = bg))
    else ps[[length(ps)+1]] <- fpar(ftext("• ", ft_bdg), ftext(it[1], ft_txt), fp_p = fp_par(padding.bottom = 4, shading.color = bg))
  }
  prs <<- ph_with(prs, do.call(block_list, ps), ph_location(left = l*W, top = t*H, width = w*W, height = h*H))
}
add_note <- function(tit, txt, top = 0.84, bg = "#EBF4FC") {
  prs <<- ph_with(prs, block_list(fpar(ftext(paste0(tit, " "), ft_bld), ftext(txt, ft_not), fp_p = fp_par(padding = 6, shading.color = bg))),
                  ph_location(left = 0.04*W, top = top*H, width = 0.92*W, height = 0.12*H))
}
add_im <- function(p, l, t, w, h) prs <<- ph_with(prs, external_img(p), ph_location(left = l*W, top = t*H, width = w*W, height = h*H))
add_tb <- function(df, l, t, w, h) prs <<- ph_with(prs, as.data.frame(df), ph_location(left = l*W, top = t*H, width = w*W, height = h*H))

cat("1. High-Level qrafiklər çəkilir...\n")

# --- TAB 1 ---
d_ay <- cube[, .(g = sum(gelir)), by = .(ay = fifelse(month(rec_date) == 4, "Aprel (12 gün)", "May (28 aktiv gün)"))][order(ay)]
i_ay <- sgg(ggplot(d_ay, aes(ay, g, fill = ay)) + geom_col(width = 0.52, show.legend = FALSE) +
              geom_text(aes(label = paste(fmt_qisa(g), "AZN")), vjust = -0.4, fontface = "bold", size = 3.5) +
              scale_fill_manual(values = c("#8296AC", "#1F6FB8")) + scale_y_continuous(labels = fmt_qisa, expand = expansion(mult = c(0, .18))) +
              labs(title = "Aylıq Ümumi Gəlir", x = NULL, y = "Gəlir (AZN)") + th_sl())

x_wd <- merge(cube, daily[, .(rec_date, gun)], by = "rec_date")
d_hef <- x_wd[, .(g = sum(gelir)), by = gun][match(GUN_AD, as.character(gun))][!is.na(gun)]
d_hef[, `:=`(gun = factor(as.character(gun), levels = GUN_AD), saxta = g > 1.8 * median(g))]
i_hef <- sgg(ggplot(d_hef, aes(gun, g, fill = saxta)) + geom_col(width = 0.6, show.legend = FALSE) +
               geom_text(aes(label = fmt_qisa(g)), vjust = -0.4, size = 3.1, fontface = "bold") +
               scale_fill_manual(values = c("FALSE" = "#0E8C7D", "TRUE" = "#CE3B32")) + scale_y_continuous(labels = fmt_qisa, expand = expansion(mult = c(0, .18))) +
               labs(title = "Həftənin Günləri (Xam Data — Cümə 19.04 Təhrifi)", x = NULL, y = "Gəlir (AZN)") +
               th_sl() + theme(axis.text.x = element_text(angle = 16, hjust = 1)))

d_l3 <- melt(daily[, .(rec_date, anom, `Gündəlik Gəlir (AZN)` = gelir, `Tranzaksiya Sayı` = setir, `Aktiv POS Sayı` = magaza)],
             id.vars = c("rec_date", "anom"))
i_d3 <- sgg(ggplot(d_l3, aes(rec_date, value)) + geom_line(color = "#1F6FB8", linewidth = 0.8) +
              geom_point(aes(color = anom), size = 1.9) + facet_wrap(~variable, scales = "free_y", ncol = 1) +
              scale_color_manual(values = c("FALSE" = "#1F6FB8", "TRUE" = "#CE3B32"), labels = c("Normal gün", "Anomal / Kəsinti")) +
              scale_y_continuous(labels = fmt_qisa) + labs(title = "43 Günlük Zaman Seriyası (Qırmızı = 22 Problemli Gün)", x = NULL, y = NULL) +
              th_sl(10) + theme(strip.text = element_text(face = "bold", size = 9.5)), 9.5, 4.6)

d_act <- daily[setir > 0]
i_atv <- sgg(ggplot(d_act, aes(rec_date, gelir / setir)) + geom_line(color = "#D08705", linewidth = 0.9) +
               geom_point(aes(color = anom), size = 2) + scale_color_manual(values = c("FALSE" = "#D08705", "TRUE" = "#CE3B32"), labels = c("Normal", "Anomal")) +
               scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, .15))) + labs(title = "Orta Çek Sabitliyi (~13–15 AZN)", x = NULL, y = "AZN") + th_sl(), 5.0, 3.6)

d_cum <- copy(daily)[, cs := cumsum(gelir)]
i_cum <- sgg(ggplot(d_cum, aes(rec_date, cs)) + geom_area(fill = "#1F6FB8", alpha = 0.14) + geom_line(color = "#1F6FB8", linewidth = 1) +
               scale_y_continuous(labels = fmt_qisa) + labs(title = "Kumulyativ (Toplanan) Gəlir", x = NULL, y = "Cəmi Gəlir (AZN)") + th_sl(), 5.0, 3.6)

# --- TAB 2 ---
CAT <- cube[, .(gelir = sum(gelir), setir = sum(setir)), by = category][order(-gelir)]
CAT <- merge(CAT, as.data.table(D$cat_stats)[, .(category, cesid)], by = "category", all.x = TRUE)
CAT[is.na(cesid), cesid := 1][, `:=`(eff = gelir/pmax(cesid,1), cek = gelir/pmax(setir,1), pay = 100*gelir/sum(gelir))]

i_cg <- sgg(ggplot(CAT, aes(reorder(qisalt(category, 26), gelir), gelir)) + geom_col(fill = "#1F6FB8", width = 0.65) +
              geom_text(aes(label = sprintf("%s (%.1f%%)", fmt_qisa(gelir), pay)), hjust = -0.06, size = 2.9) +
              coord_flip() + scale_y_continuous(labels = fmt_qisa, expand = expansion(mult = c(0, .32))) +
              labs(title = "Kateqoriyalar Üzrə Gəlir və Pay", x = NULL, y = "Gəlir (AZN)") + th_sl(10), 5.6, 3.9)

i_cc <- sgg(ggplot(CAT, aes(reorder(qisalt(category, 24), eff), eff)) + geom_col(fill = "#0E8C7D", width = 0.65) +
              geom_text(aes(label = sprintf("%.0f ₼", eff)), hjust = -0.08, size = 2.9) +
              coord_flip() + scale_y_continuous(labels = fmt_qisa, expand = expansion(mult = c(0, .25))) +
              labs(title = "1 Məhsul Çeşidinə Düşən Gəlir", x = NULL, y = "AZN / Çeşid") + th_sl(10), 5.0, 3.7)

d_sub <- cube[, .(g = sum(gelir)), by = .(subcategory, category)][order(-g)][1:min(10, .N)]
i_cs <- sgg(ggplot(d_sub, aes(reorder(qisalt(subcategory, 22), g), g, fill = qisalt(category, 18))) + geom_col(width = 0.65) +
              geom_text(aes(label = fmt_qisa(g)), hjust = -0.08, size = 2.9) + coord_flip() + scale_fill_manual(values = PAL_SERIES) +
              scale_y_continuous(labels = fmt_qisa, expand = expansion(mult = c(0, .24))) + labs(title = "TOP 10 Alt Kateqoriya", x = NULL, y = "Gəlir (AZN)") + th_sl(9.5), 5.2, 3.7)

i_cst <- sgg(ggplot(CAT, aes(reorder(qisalt(category, 24), setir), setir)) + geom_col(fill = "#4D9BE0", width = 0.65) +
               geom_text(aes(label = fmt_qisa(setir)), hjust = -0.08, size = 2.9) + coord_flip() + scale_y_continuous(labels = fmt_qisa, expand = expansion(mult = c(0, .25))) +
               labs(title = "Kateqoriyalar Üzrə Əməliyyat Sayı", x = NULL, y = "Əməliyyat") + th_sl(10), 5.0, 3.6)

i_chm <- sgg(ggplot(CAT, aes(reorder(qisalt(category, 24), cek), cek)) + geom_col(fill = "#D08705", width = 0.65) +
               geom_text(aes(label = sprintf("%.1f ₼", cek)), hjust = -0.08, size = 2.9) + coord_flip() + scale_y_continuous(expand = expansion(mult = c(0, .25))) +
               labs(title = "Orta Çek (Elektronika = 22×)", x = NULL, y = "Orta Çek (AZN)") + th_sl(10), 5.0, 3.6)

# --- TAB 3 ---
d_pt <- cube[, .(g = sum(gelir), m = sum(miqdar), s = sum(setir)), by = product_type][, pay := 100*g/sum(g)]
i_mpt <- sgg(ggplot(d_pt, aes(product_type, g, fill = product_type)) + geom_col(width = 0.48, show.legend = FALSE) +
               geom_text(aes(label = sprintf("%s\n(%.1f%%)", fmt_qisa(g), pay)), vjust = -0.25, size = 3.3, fontface = "bold") +
               scale_fill_manual(values = c("#1F6FB8", "#0E8C7D")) + scale_y_continuous(labels = fmt_qisa, expand = expansion(mult = c(0, .26))) +
               labs(title = "Ərzaq vs Qeyri-Ərzaq Gəliri", x = NULL, y = "Gəlir (AZN)") + th_sl(), 4.8, 3.4)

d_fmt <- as.data.table(D$fmt_stats)
i_mfmt <- sgg(ggplot(d_fmt, aes(reorder(unit_grp, gelir), gelir)) + geom_col(fill = "#33475E", width = 0.55) +
                geom_text(aes(label = sprintf("%s (%.1f%%)", fmt_qisa(gelir), 100*gelir_pay)), hjust = -0.08, size = 3) +
                coord_flip() + scale_y_continuous(labels = fmt_qisa, expand = expansion(mult = c(0, .38))) +
                labs(title = "Satış Formatları Üzrə Gəlir", x = NULL, y = "Gəlir (AZN)") + th_sl(10), 5.0, 3.4)

d_mt <- head(as.data.table(D$top_prod_fmt)[unit_grp == "Ədəd"][order(-gelir)], 10)
i_mtop <- sgg(ggplot(d_mt, aes(reorder(qisalt(product_name, 26), gelir), gelir)) + geom_col(fill = "#1F6FB8", width = 0.65) +
                geom_text(aes(label = fmt_qisa(gelir)), hjust = -0.08, size = 2.9) + coord_flip() + scale_y_continuous(labels = fmt_qisa, expand = expansion(mult = c(0, .25))) +
                labs(title = "TOP 10 Məhsul (Ədəd formatı)", x = NULL, y = "Gəlir (AZN)") + th_sl(9.5), 5.1, 3.6)

d_mp <- head(as.data.table(D$top_pos_fmt)[unit_grp == "Ədəd"][order(-gelir)], 10)
d_mp[, lbl := make.unique(qisalt(pos, 22), " ")]
i_mpos <- sgg(ggplot(d_mp, aes(reorder(lbl, gelir), gelir)) + geom_col(fill = "#0E8C7D", width = 0.65) +
                geom_text(aes(label = sprintf("%s (%s)", qisalt(product_name, 14), fmt_qisa(gelir))), hjust = -0.05, size = 2.7) +
                coord_flip() + scale_y_continuous(labels = fmt_qisa, expand = expansion(mult = c(0, .55))) +
                labs(title = "POS Üzrə Lider Məhsul (Ədəd)", x = NULL, y = "Gəlir (AZN)") + th_sl(9.5), 5.3, 3.6)

band <- function(x, br, lb) { x <- x[is.finite(x)]; t <- table(cut(x, br, lb, right = FALSE)); data.frame(l = factor(names(t), names(t)), v = 100*as.numeric(t)/sum(t)) }
b1 <- band(smp$revenue, c(0,2,5,10,20,50,100,Inf), c("0–2","2–5","5–10","10–20","20–50","50–100","100+"))
b2 <- band(smp$unit_price, c(0,1,2,5,10,20,100,Inf), c("0–1","1–2","2–5","5–10","10–20","20–100","100+"))
i_md1 <- sgg(ggplot(b1, aes(l, v)) + geom_col(fill = "#1F6FB8", width = 0.62) + geom_text(aes(label = sprintf("%.0f%%", v)), vjust = -0.35, size = 3) +
               scale_y_continuous(expand = expansion(mult = c(0, .2))) + labs(title = "Satış Məbləği Paylanması (AZN)", x = NULL, y = "Pay (%)") + th_sl(9.5), 4.9, 2.7)
i_md2 <- sgg(ggplot(b2, aes(l, v)) + geom_col(fill = "#0E8C7D", width = 0.62) + geom_text(aes(label = sprintf("%.0f%%", v)), vjust = -0.35, size = 3) +
               scale_y_continuous(expand = expansion(mult = c(0, .2))) + labs(title = "Məhsul Qiyməti Paylanması (AZN)", x = NULL, y = "Pay (%)") + th_sl(9.5), 4.9, 2.7)

# --- TAB 4 ---
RG <- cube[region_grp != "Naməlum", .(gelir = sum(gelir), setir = sum(setir)), by = .(region, region_grp)]
d_rcov <- cube[, .(g = sum(gelir)), by = .(grp = fifelse(region_grp == "Naməlum", "Naməlum (Digər)", "Regionu məlum"))][, p := 100*g/sum(g)]
i_rcov <- sgg(ggplot(d_rcov, aes(grp, g, fill = grp)) + geom_col(width = 0.5, show.legend = FALSE) +
                geom_text(aes(label = sprintf("%s\n(%.1f%%)", fmt_qisa(g), p)), vjust = -0.25, size = 3.3, fontface = "bold") +
                scale_fill_manual(values = c("#9AA9BA", "#1F6FB8")) + scale_y_continuous(labels = fmt_qisa, expand = expansion(mult = c(0, .26))) +
                labs(title = "Region Məlumatının Örtüyü", x = NULL, y = "Gəlir (AZN)") + th_sl(), 4.6, 3.6)

i_rbar <- sgg(ggplot(RG, aes(reorder(qisalt(region, 22), gelir), gelir)) + geom_col(fill = "#1F6FB8", width = 0.65) +
                geom_text(aes(label = fmt_qisa(gelir)), hjust = -0.08, size = 2.9) + coord_flip() + scale_y_continuous(labels = fmt_qisa, expand = expansion(mult = c(0, .25))) +
                labs(title = "Regionlar Üzrə Gəlir (~21% Məlum Biznes)", x = NULL, y = "Gəlir (AZN)") + th_sl(9.5), 5.4, 3.6)

d_rcat <- cube[region_grp != "Naməlum", .(g = sum(gelir)), by = .(region_grp, category)]
i_rcat <- sgg(ggplot(d_rcat, aes(reorder(qisalt(category, 20), g), g, fill = region_grp)) + geom_col(position = "dodge", width = 0.7) +
                coord_flip() + scale_fill_manual(values = c("#1F6FB8", "#0E8C7D")) + scale_y_continuous(labels = fmt_qisa) +
                labs(title = "Bakı vs Regionlar (Kateqoriya)", x = NULL, y = "Gəlir (AZN)") + th_sl(9), 5.0, 2.9)

i_ratv <- sgg(ggplot(RG, aes(reorder(qisalt(region, 20), gelir/setir), gelir/setir)) + geom_col(fill = "#D08705", width = 0.65) +
                geom_text(aes(label = sprintf("%.1f ₼", gelir/setir)), hjust = -0.08, size = 2.8) + coord_flip() + scale_y_continuous(expand = expansion(mult = c(0, .25))) +
                labs(title = "Regionlar Üzrə Orta Çek", x = NULL, y = "AZN") + th_sl(9), 5.0, 2.9)

d_rdyn <- cube[region_grp != "Naməlum", .(g = sum(gelir)), by = .(rec_date, region_grp)]
i_rdyn <- sgg(ggplot(d_rdyn, aes(rec_date, g, color = region_grp)) + geom_line(linewidth = 0.9) + geom_point(size = 1.6) +
                scale_color_manual(values = c("#1F6FB8", "#0E8C7D")) + scale_y_continuous(labels = fmt_qisa) +
                labs(title = "Bakı və Regionların Gündəlik Dinamikası (Sinxron Kəsintilər)", x = NULL, y = "Gəlir (AZN)") + th_sl(9.5), 9.5, 2.1)

# --- TAB 5 ---
cv <- copy(cover)[, p := pmin(ortuk, 2) * 100]
cv[, st := fifelse(ortuk < PAR$min_coverage, "Kəsinti", fifelse(ortuk > 1/PAR$min_coverage, "Backlog", "Normal"))]
i_acov <- sgg(ggplot(cv, aes(rec_date, p, fill = st)) + geom_col(width = 0.72) + geom_hline(yintercept = 100, linetype = "dotted", color = "#55697F") +
                scale_fill_manual(values = c("Normal" = "#0E8C7D", "Backlog" = "#D08705", "Kəsinti" = "#CE3B32")) +
                labs(title = "Sabit Panel Üzrə Günlük Örtük (%)", x = NULL, y = "Tamlıq (%)") + th_sl(9.5), 5.2, 3.1)

i_apos <- sgg(ggplot(daily, aes(rec_date, magaza, fill = anom)) + geom_col(width = 0.72, show.legend = FALSE) +
                scale_fill_manual(values = c("FALSE" = "#33475E", "TRUE" = "#CE3B32")) +
                labs(title = "Günlük Aktiv Satış Nöqtəsi Sayı", x = NULL, y = "POS Sayı") + th_sl(9.5), 4.8, 3.1)

st_m <- store[!is.na(if_skor)]
i_ast <- sgg(ggplot(st_m, aes(log10(pmax(gelir, 1)), orta_cek)) +
               geom_point(data = st_m[if_anom == FALSE], color = "#1F6FB8", alpha = 0.25, size = 1.6) +
               geom_point(data = st_m[if_anom == TRUE],  color = "#CE3B32", alpha = 0.9,  size = 3.2) +
               scale_y_log10() + labs(title = "İzolyasiya Meşəsi (Qırmızı = 27 Anomal POS)", x = "log10(Ümumi Gəlir)", y = "Orta Çek (AZN, loq)") + th_sl(9.5), 5.2, 3.3)

# --- TAB 6 ---
fr <- D$fc_gelir; tam_fc <- as.data.table(fr$tam); f7 <- as.data.table(fr$fc)[h <= 7]
son_ok <- tail(tam_fc[ok == TRUE], 1); kec_fc <- data.table(rec_date = c(son_ok$rec_date, f7$rec_date[1]), v = c(son_ok$v, f7$tahmin[1]))
i_fmain <- sgg(ggplot() +
                 geom_ribbon(data = f7, aes(rec_date, ymin = alt, ymax = ust), fill = "#D08705", alpha = 0.2) +
                 geom_line(data = tam_fc, aes(rec_date, v), color = "#33475E", linewidth = 0.85) +
                 geom_point(data = tam_fc[ok == TRUE], aes(rec_date, v), color = "#33475E", size = 1.8) +
                 geom_point(data = tam_fc[ok == FALSE], aes(rec_date, v), color = "#CE3B32", shape = 4, size = 2.6, stroke = 1.1) +
                 geom_line(data = kec_fc, aes(rec_date, v), color = "#D08705", linetype = "dotted", linewidth = 0.9) +
                 geom_line(data = f7, aes(rec_date, tahmin), color = "#D08705", linetype = "dashed", linewidth = 1.1) +
                 geom_point(data = f7, aes(rec_date, tahmin), color = "#D08705", size = 2.3) +
                 scale_y_continuous(labels = fmt_qisa, limits = c(0, NA)) +
                 labs(title = "7 Günlük Gəlir Proqnozu (× = Çıxarılan 22 Gün)", x = NULL, y = "Gəlir (AZN)") + th_sl(9.5), 5.6, 3.6)

mk_k <- function(k, col, tit) {
  f <- as.data.table(D$fc_komp[[k]]$fc)[h <= 7]
  ggplot(f, aes(rec_date, tahmin)) + geom_ribbon(aes(ymin = alt, ymax = ust), fill = col, alpha = 0.16) +
    geom_line(color = col, linewidth = 1) + geom_point(color = col, size = 2) +
    geom_text(aes(label = fmt_qisa(tahmin)), vjust = -0.6, size = 2.6) +
    scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, .2))) + labs(title = tit, x = NULL, y = NULL) + th_sl(8.5)
}
i_fk1 <- sgg(mk_k("magaza", "#7152B0", "Aktiv POS"), 3.2, 2.3)
i_fk2 <- sgg(mk_k("setir_mg", "#0E8C7D", "Satış / POS"), 3.2, 2.3)
i_fk3 <- sgg(mk_k("orta_cek", "#D08705", "Orta Çek (₼)"), 3.2, 2.3)

d_fkat <- rbindlist(lapply(names(D$fc_kat), function(k) {
  f <- as.data.table(D$fc_kat[[k]]$fc)[h <= 7]; data.table(ad = k, v = sum(f$tahmin), mase = D$fc_kat[[k]]$mase)
}))
i_fkat <- sgg(ggplot(d_fkat, aes(reorder(qisalt(ad, 24), v), v)) + geom_col(fill = "#1F6FB8", width = 0.6) +
                geom_text(aes(label = sprintf("%s (MASE %.2f)", fmt_qisa(v), mase)), hjust = -0.06, size = 2.9) +
                coord_flip() + scale_y_continuous(labels = fmt_qisa, expand = expansion(mult = c(0, .42))) +
                labs(title = "Kateqoriyalar Üzrə 7 Günlük Proqnoz", x = NULL, y = "Gəlir (AZN)") + th_sl(9.5), 6.2, 2.6)

# --- TAB 7 ---
SEG_DT <- cube[, .(g = sum(gelir), r = sum(setir)), by = price_seg]
SEG_DT[, price_seg := factor(as.character(price_seg), levels = SEG_ORD)]
SEG_DT <- SEG_DT[!is.na(price_seg)][order(price_seg)][, `:=`(gp = 100*g/sum(g), rp = 100*r/sum(r))]
i_hseg <- sgg(ggplot(SEG_DT, aes(price_seg)) +
                geom_col(aes(y = rp, fill = "Satış həcmi (%)"), width = 0.55) +
                geom_line(aes(y = gp, group = 1, color = "Gəlir payı (%)"), linewidth = 1.2) +
                geom_point(aes(y = gp, color = "Gəlir payı (%)"), size = 2.8) +
                geom_text(aes(y = gp, label = sprintf("%.1f%%", gp)), vjust = -0.8, size = 2.9, color = "#CE3B32", fontface = "bold") +
                scale_fill_manual(values = c("Satış həcmi (%)" = "#D7DEE7")) + scale_color_manual(values = c("Gəlir payı (%)" = "#CE3B32")) +
                scale_y_continuous(expand = expansion(mult = c(0, .22))) + labs(title = "1. Qiymət Seqmenti (Trafik vs Gəlir)", x = NULL, y = "%") + th_sl(9), 4.0, 3.2)

FMT_DT <- cube[, .(g = sum(gelir), r = sum(setir)), by = unit_grp][, `:=`(gp = 100*g/sum(g), rp = 100*r/sum(r))][, idx := gp/pmax(rp,1e-9)]
i_hfmt <- sgg(ggplot(FMT_DT, aes(reorder(unit_grp, gp), gp, fill = idx >= 1)) + geom_col(width = 0.55, show.legend = FALSE) +
                geom_text(aes(label = sprintf("%.1f%% (%.2f×)", gp, idx)), hjust = -0.06, size = 2.8) +
                coord_flip() + scale_fill_manual(values = c("FALSE" = "#9AA9BA", "TRUE" = "#1F6FB8")) +
                scale_y_continuous(expand = expansion(mult = c(0, .45))) + labs(title = "2. Satış Formatı Səmərəliliyi", x = NULL, y = "Gəlir %") + th_sl(9), 4.0, 3.2)

GUN_DT <- merge(cube[rec_date %in% temiz_gun], daily[, .(rec_date, gun)], by = "rec_date")[,
                                                                                           .(g = sum(gelir), r = sum(setir)), by = gun][match(GUN_AD, as.character(gun))][!is.na(gun)]
GUN_DT[, `:=`(gp = 100*g/sum(g), rp = 100*r/sum(r))][, `:=`(idx = gp/pmax(rp,1e-9), gun = factor(as.character(gun), levels = GUN_AD))]
i_hgun <- sgg(ggplot(GUN_DT, aes(gun, gp)) + geom_col(fill = "#4D9BE0", width = 0.6) +
                geom_text(aes(label = sprintf("%.1f%%", gp)), vjust = -0.4, size = 2.7) +
                scale_y_continuous(expand = expansion(mult = c(0, .2))) + labs(title = "3. Təmiz Həftəlik Profil", x = NULL, y = "Gəlir %") +
                th_sl(9) + theme(axis.text.x = element_text(angle = 22, hjust = 1)), 4.0, 3.2)

s_cr <- smp[is.finite(qnt_net) & qnt_net > 0 & amt_as_qnt == FALSE]
b_cr <- cut(s_cr$unit_price, c(0,1,2,5,20,100,Inf), c("0–1","1–2","2–5","5–20","20–100","100+"), right = FALSE)
m_cr <- tapply(s_cr$qnt_net, b_cr, mean); df_cr <- data.frame(l = factor(names(m_cr), names(m_cr)), v = as.numeric(m_cr))
df_cr <- df_cr[!is.na(df_cr$v), ]
i_hcr <- sgg(ggplot(df_cr, aes(l, v)) + geom_col(fill = "#1F6FB8", width = 0.58) +
               geom_text(aes(label = sprintf("%.2f", v)), vjust = -0.35, size = 3.1, fontface = "bold") +
               scale_y_continuous(expand = expansion(mult = c(0, .2))) + labs(title = "Qiymət vs Alınan Miqdar (rho = -0.44)", x = "Qiymət (AZN)", y = "Orta miqdar") + th_sl(9.5), 4.8, 3.3)

# ==============================================================================
#  30 SLAYDIN YIĞILMASI
# ==============================================================================
cat("2. 30 slayd PowerPoint-ə yığılır...\n")

# SLAYD 1 — TİTUL
prs <- add_slide(prs, layout = l_nm, master = m_nm)
add_im(bg_dark, 0, 0, 1, 1)
prs <- ph_with(prs, fpar(ftext("PƏRAKƏNDƏ SATIŞ ANALİTİKASI VƏ SÜNİ İNTELLEKT HESABATI", ft_w3)),
               ph_location(left = 0.07*W, top = 0.16*H, width = 0.86*W, height = 0.06*H))
prs <- ph_with(prs, fpar(ftext("Pərakəndə Satış Datasının Kompleks Təhlili, Anomaliya Deteksiyası və Proqnozlaşdırma Sistemi", ft_wh)),
               ph_location(left = 0.07*W, top = 0.24*H, width = 0.86*W, height = 0.24*H))
prs <- ph_with(prs, fpar(ftext("10 Milyon Tranzaksiya Üzərində Nəzarətsiz Maşın Öyrənməsi, Statistik Hipotez Testləri və R Shiny Qərar-Dəstək Platforması", ft_w2)),
               ph_location(left = 0.07*W, top = 0.49*H, width = 0.86*W, height = 0.12*H))
prs <- ph_with(prs, fpar(ftext("10 000 909 Sətir   ·   4 136 Satış Nöqtəsi   ·   629 776 Məhsul   ·   144.3 Mln AZN   ·   19 Aprel – 31 May 2024", ft_w3)),
               ph_location(left = 0.07*W, top = 0.78*H, width = 0.86*W, height = 0.08*H))

# SLAYD 2 — XÜLASƏ
new_sl("01 · GİRİŞ", "Layihənin Xülasəsi və 3 Əsas Metodoloji Kəşf", 2)
add_txt(list(
  c("Miqyas:", "10 000 909 sətir, 4 136 POS, 629 776 məhsul, 144.3 mln AZN, 43 təqvim günü (orta çek 14.4 AZN)."),
  c("AI İşinin Nəticəsi:", "6 detektor, 11 proqnoz modeli, 19 hipotez testi → 14 tapıntı (2 kritik), 22 problemli gün, 27 anomal POS, 885 qiymət anomaliyası.")
), 0.04, 0.16, 0.92, 0.18, "Ümumi Baxış")
add_txt(list(
  c("1. Zaman seriyası İT rejimini göstərir:", "19 Aprel bütün datanın 22.6%-idir (2.26M sətir backlog). 30.04–09.05 ~85% itki, 28–30.05 sıfırdır."),
  c("2. Təmizlənməmiş data səhv qərara aparır:", "Xam datada Cümə (49.9M AZN) 2.7× böyük görünür — səbəb 19 Aprelin Cüməyə düşməsidir."),
  c("3. rec_id qəbz nömrəsi deyil:", "10M sətirdə 10M unikal rec_id var — hər sətir ayrı qeyddir, səbət təhlili mümkün deyil.")
), 0.04, 0.37, 0.92, 0.44, "3 Kritik Kəşf")
add_note("Əsas Mesaj:", "Məqsəd sadəcə qrafik çəkmək deyil — çirkli datadan texniki xətaları ayırıb dürüst biznes mənzərəsi verməkdir.")

# SLAYD 3 — ARXİTEKTURA
new_sl("02 · ARXİTEKTURA", "Sistem Arxitekturası və Performans Mühəndisliyi", 3)
add_txt(list(
  c("2 Mərhələli Pipeline:", "fp_final.csv.gz (2 GB) → build.R (ETL + ML) → output/app_data.rds (Yüngül Kub) → app.R (Shiny UI)."),
  c("RAM Qənaəti (~700 MB):", "Analizdə istifadəsiz rec_id, period, ay, weekday_name oxunmur; mətnlər faktora çevrilir."),
  c("Sürət (~16×):", "product_name regex-i 10M sətirdə yox, 630k faktor səviyyəsində işlədilir; median/mad üçün GForce süzgəci tətbiq edilir."),
  c("Atomik Yazılış:", "Əvvəl .tmp faylına yazılır, sonra dəyişdirilir — proses kəsilsə baza zədələnmir.")
), 0.04, 0.17, 0.45, 0.64, "Texniki Mühəndislik (data.table)")
add_txt(list(
  c("Millisaniyəlik Reaksiya:", "Ağır ML (Isolation Forest, 39 backtest, k-means) offlayn icra olunur; istifadəçi gözləmir."),
  c("Dinamik Kublaşdırma:", "10M sətir aqreqat kubda saxlandığı üçün bütün filtrlər (tarix, kateqoriya, region) ani işləyir."),
  c("Modulyar Struktur:", "00_config, 01_prepare, 02_anomaly, 03_forecast, 04_insights — təmiz 7 modullu kod.")
), 0.51, 0.17, 0.45, 0.64, "Biznes və İstifadəçi Üstünlüyü")
add_note("Nəticə:", "10 milyon sətirlik məlumat bazası standart noutbukda donmadan interaktiv idarə olunur.", 0.84, "#EDF8F6")

# SLAYD 4 — DATA STRUKTURU
new_sl("03 · DATA AUDİTİ", "Datanın Strukturu və Keyfiyyət Pasportu", 4)
add_tb(data.frame(
  Sutun = c("pos", "rec_date", "rec_id", "product_name", "qnt / unit_price", "revenue", "profit / margin", "region", "category / sub", "unit_grp"),
  Bos = c("0%", "0%", "0%", "0%", "0%", "0%", "94.31%", "0% (74% Digər)", "0%", "0%"),
  Unikal = c("4 136", "40/43", "10 000 909", "629 776", "10 981 / 17 361", "307 653", "2 514 / 149", "14", "11 / 36", "3")
), 0.04, 0.17, 0.48, 0.65)
add_txt(list(
  c("Mənfəət (94.3% boş):", "Mövcud 5.7% təsadüfi deyil (Supermarket 7.7%, Geyim 0%). Əsas KPI-lar GƏLİR üzərindədir."),
  c("Məbləğ = Miqdar:", "1 141 sətirdə qiymət ~1 AZN yazılıb, məbləğ qnt-yə atılıb (qnt_net ilə ayrıldı)."),
  c("Region Örtüyü:", "74% sətir (78.9% gəlir) «Digər»dir; xəritə məlum ~21%-i göstərir."),
  c("Qrup POS Adları:", "MAGAZA (549k), ARAZ MARKET (1.33M), APTEK (325k), ANBAR (28.8k) tək nöqtə deyil.")
), 0.54, 0.17, 0.42, 0.65, "Keyfiyyət Qərarları")
add_note("Metodologiya:", "Bütün keyfiyyət qüsurları avtomatik tanınır və hesabatın müvafiq bölmələrində açıq göstərilir.")

# SLAYD 5 — TAB 1 KPI + AY
new_sl("04 · TAB 1: SATIŞ DİNAMİKASI", "Ümumi KPI Mənzərəsi və Aylıq Müqayisə", 5)
add_im(i_ay, 0.04, 0.17, 0.48, 0.62)
add_txt(list(
  c("Ümumi Gəlir:", paste(fmt_qisa(info$gelir_cem), "AZN (10M əməliyyat)")),
  c("Orta Çek:", sprintf("%.2f AZN", info$gelir_cem / info$n_setir)),
  c("Şəbəkə:", "4 136 POS · 629 776 məhsul çeşidi"),
  c("Aylıq Təhrif:", "Apreldə cəmi 12 gün olsa da 19.04 backlog-u (2.26M sətir) ayı süni böyüdür; Mayda isə 10 günlük kəsinti var.")
), 0.54, 0.17, 0.42, 0.62, "KPI və Aylıq Şərh")
add_note("Biznes Qaydası:", "Aprel vs May müqayisəsini toplam gəlirlə yox, yalnız normal günlərin gündəlik ortası ilə aparmaq lazımdır.", 0.84, "#FEF8EC")

# SLAYD 6 — TAB 1 HƏFTƏ
new_sl("05 · TAB 1: SATIŞ DİNAMİKASI", "Həftəlik Satış Həcmi və Xam Data Təhrifi", 6)
add_im(i_hef, 0.04, 0.17, 0.50, 0.63)
add_txt(list(
  c("Xam Mənzərə:", "Cümə günü 49.9 mln AZN ilə ikinci yerdən 2.7 dəfə böyük görünür."),
  c("Texniki Səbəb:", "19 Aprel toplu yükləmə günü təqvimdə Cüməyə düşüb (2.26M sətir)."),
  c("Həll:", "Anomal günlər Fərziyyələr və Proqnoz modullarında çıxarılaraq real həftəlik profil bərpa olunur.")
), 0.56, 0.17, 0.40, 0.63, "Cümə Günü İllüziyası")
add_note("Qərar Riski:", "Təmizlənməmiş qrafikə əsaslanıb Cümə gününə əlavə kadr və büdcə ayırmaq yanlış biznes qərarıdır.", 0.84, "#FDF2F1")

# SLAYD 7 — TAB 1 SERİYALAR
new_sl("06 · TAB 1: SATIŞ DİNAMİKASI", "Gündəlik Gəlir, Tranzaksiya və Aktiv POS Dinamikası", 7)
add_im(i_d3, 0.04, 0.15, 0.92, 0.67)
add_note("Xronologiya:", "19.04: 2.26M sətir (7.5× pik) | 20–29.04: Normal | 30.04–09.05: ~85% itki | 11–24.05: Normal (145k–379k) | 25–30.05: Kəsinti və 3 boş gün.")

# SLAYD 8 — TAB 1 ÇEK + KUMULYATİV
new_sl("07 · TAB 1: SATIŞ DİNAMİKASI", "Orta Çek Sabitliyi və Kumulyativ Gəlir", 8)
add_im(i_atv, 0.04, 0.17, 0.45, 0.62)
add_im(i_cum, 0.51, 0.17, 0.45, 0.62)
add_note("3 Müstəqil Sübut:", "(1) Kəsintidə orta çek 13–15 AZN sabit qalır; (2) Aktiv POS sayı bütün ölkədə eyni gündə çökür; (3) Bərpa 1–2 günə ani olur → Problem tələbdə yox, İT sistemindədir.", 0.84, "#EDF8F6")

# SLAYD 9 — TAB 2 KATEQORİYALAR
new_sl("08 · TAB 2: KATEQORİYALAR", "11 Kateqoriya Üzrə Gəlir və Bazar Payı", 9)
add_im(i_cg, 0.04, 0.17, 0.52, 0.64)
add_tb(CAT[1:6, .(Kateqoriya = qisalt(category, 22), Gelir = fmt_qisa(gelir), Setir = fmt_qisa(setir), Cesid = fmt_n(cesid))],
       0.58, 0.20, 0.38, 0.56)
add_note("Bazar Konsentrasiyası:", "Şəbəkə Supermarketlər (55.4M) və Yerli Marketlər (45.9M) gəlirin >70%-ni verir; Səhiyyə (17.6M) 1 184 POS ilə ən geniş şəbəkədir.")

# SLAYD 10 — TAB 2 ÇEŞİD + SUB
new_sl("09 · TAB 2: KATEQORİYALAR", "Çeşid Səmərəliliyi və TOP 10 Alt Kateqoriya", 10)
add_im(i_cc, 0.04, 0.17, 0.45, 0.62)
add_im(i_cs, 0.51, 0.17, 0.45, 0.62)
add_note("Portfel Səmərəliliyi:", "Yerli Marketlərdə 363.5k çeşid (126 ₼/çeşid), Supermarketlərdə 184.7k çeşid (300 ₼/çeşid — 2.4× effektiv), Elektronikada 1 401 ₼/çeşid!", 0.84, "#EDF8F6")

# SLAYD 11 — TAB 2 SAY VS ÇEK
new_sl("10 · TAB 2: KATEQORİYALAR", "Əməliyyat Sayı vs Orta Çek Kontrastı", 11)
add_im(i_cst, 0.04, 0.17, 0.45, 0.62)
add_im(i_chm, 0.51, 0.17, 0.45, 0.62)
add_note("Strateji Fərq:", "Supermarketlər yüksək trafik (6.88M sətir, ~8.1 ₼ çek), Məişət və Elektronika isə cəmi 27.1k sətirlə 325 ₼ orta çek (22× yüksək) yaradır.")

# SLAYD 12 — TAB 3 ƏRZAQ + FORMAT
new_sl("11 · TAB 3: MƏHSULLAR", "Ərzaq vs Qeyri-Ərzaq və Satış Formatları", 12)
add_im(i_mpt, 0.04, 0.17, 0.45, 0.58)
add_im(i_mfmt, 0.51, 0.17, 0.45, 0.58)
add_note("Əsas Kəşf:", "Qeyri-ərzaq daha az əməliyyatla (4.22M vs 5.78M) daha çox gəlir (78.6M vs 65.8M AZN) gətirir. Xidmət formatı 1% sətirlə 7.7% gəlir (105 ₼ çek) verir.", 0.82, "#EDF8F6")

# SLAYD 13 — TAB 3 LİDERLƏR
new_sl("12 · TAB 3: MƏHSULLAR", "Format Üzrə Lider Məhsullar və Mağaza Liderləri", 13)
add_im(i_mtop, 0.04, 0.17, 0.45, 0.62)
add_im(i_mpos, 0.51, 0.17, 0.45, 0.62)
add_note("Texniki Filtr:", "«Ən az gəlir» siyahısına 1 sətirlik təsadüflər düşməsin deyə setir >= 10 şərti qoyulur; miqdarda amt_as_qnt qeydləri çıxarılır.")

# SLAYD 14 — TAB 3 PAYLANMA + TOP 100
new_sl("13 · TAB 3: MƏHSULLAR", "Qiymət/Məbləğ Paylanması və TOP Məhsullar", 14)
add_im(i_md1, 0.04, 0.16, 0.45, 0.38)
add_im(i_md2, 0.51, 0.16, 0.45, 0.38)
add_tb(D$top_prod[1:6, .(Mehsul = qisalt(product_name, 30), Gelir = fmt_n(gelir), Say = fmt_n(setir), Qiymet = sprintf("%.2f", orta_q), POS = n_pos)],
       0.04, 0.57, 0.92, 0.34)

# SLAYD 15 — TAB 4 REGİON ÖRTÜYÜ
new_sl("14 · TAB 4: REGİONLAR", "Coğrafi Örtük Məhdudiyyəti və Region Gəlirləri", 15)
add_im(i_rcov, 0.04, 0.17, 0.43, 0.62)
add_im(i_rbar, 0.49, 0.17, 0.47, 0.62)
add_note("Şəffaflıq Qeydi:", sprintf("Gəlirin %s-i «Digər» kimi yazılıb. Leaflet xəritəsi və regional müqayisələr ünvanı məlum olan %s dövriyyəni əks etdirir.", fmt_faiz(info$rev_region_namelum), fmt_faiz(1-info$rev_region_namelum)), 0.84, "#FEF8EC")

# SLAYD 16 — TAB 4 BAKI VS REGİONLAR
new_sl("15 · TAB 4: REGİONLAR", "Bakı vs Regionlar: Kateqoriya, Çek və Dinamika", 16)
add_im(i_rcat, 0.04, 0.15, 0.45, 0.44)
add_im(i_ratv, 0.51, 0.15, 0.45, 0.44)
add_im(i_rdyn, 0.04, 0.61, 0.92, 0.34)

# SLAYD 17 — TAB 5 İKİQAT DETEKTOR
new_sl("16 · TAB 5: ANOMALİYALAR", "Gün Səviyyəsində İkiqat Detektor Ansamblı", 17)
add_im(i_acov, 0.04, 0.16, 0.46, 0.47)
add_im(i_apos, 0.52, 0.16, 0.44, 0.47)
add_txt(list(
  c("Sabit Panel (2 299 POS):", "Örtük 150k-lıq avansdan pozulmasın deyə gəlirlə yox, əməliyyat sayı ilə ölçülür — 10 günlük kəsintini tutur."),
  c("MCD Dərsi:", "49% çirklənmədə tək MCD 43/43 günü anomal çıxardı; Örtüyün təmiz günlərindən öyrənildikdə 20 Apreli dəqiq tutdu.")
), 0.04, 0.65, 0.92, 0.30, "Metodoloji Mexanizm")

# SLAYD 18 — TAB 5 22 GÜN
new_sl("17 · TAB 5: ANOMALİYALAR", "22 Problemli Günün Taksonomiyası (~101.6 Mln AZN Təsir)", 18)
add_tb(data.frame(
  Tip = c("Toplu yükləmə (Backlog)", "Məlumat kəsintisi", "Qismən ötürülmə", "Heç bir qeyd yoxdur", "Çoxölçülü kənarlaşma", "CƏMİ (43 təqvim günü)"),
  Gun = c("1 gün", "15 gün", "2 gün", "3 gün", "1 gün", "22 anomal / 21 etibarlı"),
  Tarixler = c("19.04", "30.04–10.05, 25–27.05, 31.05", "29.04, 20.05", "28.05–30.05", "20.04", "21 gündə konsensus")
), 0.04, 0.18, 0.56, 0.54)
add_txt(list(
  c("21 Gün Konsensus:", "Hər iki detektor 21 gündə üst-üstə düşdü; 20.04 əlavə olaraq Mahalanobis ilə tutuldu."),
  c("Maliyyə Təsiri:", "Kəsinti günlərində qeyd olunmamış satış fərqi ~101.6 mln AZN qiymətləndirilir.")
), 0.62, 0.18, 0.34, 0.54, "Nəticə")
add_note("Analitik Qayda:", "Bu 22 gün proqnoz və təmiz hipotez modellərindən avtomatik çıxarılır.", 0.84, "#FDF2F1")

# SLAYD 19 — TAB 5 MALİYYƏ VƏ KEYFİYYƏT
new_sl("18 · TAB 5: ANOMALİYALAR", "Zərərli Satışlar, Boş Mənfəət və Sistem Xətaları", 19)
add_tb(D$an_zerer[1:7, .(POS = qisalt(pos, 18), Mehsul = qisalt(product_name, 20), Gelir = round(gelir,1), Zerer = round(zerer,1), Pct = zerer_pct)],
       0.04, 0.17, 0.46, 0.56)
add_tb(D$an_kritik[1:7, .(POS = qisalt(pos, 18), Mehsul = qisalt(product_name, 20), Gelir = round(gelir,1), Menfeet = round(menfeet,1))],
       0.52, 0.17, 0.44, 0.56)
add_note("Keyfiyyət Xətaları:", sprintf("Mənfəət 94.31%% boşdur | %s sətirdə mənfəət > gəlir (düstur səhvi) | %s sətirdə məhsul adı boş/simvoldur.", fmt_n(info$n_prof_gt), fmt_n(info$n_ad_bos)), 0.82, "#FEF8EC")

# SLAYD 20 — TAB 5 YAZILIŞ + QİYMƏT
new_sl("19 · TAB 5: ANOMALİYALAR", "«Məbləğ Miqdar Kimi» Konvensiyası və Qiymət Uçurumu", 20)
add_tb(D$an_amt[1:6, .(POS = qisalt(pos, 18), Mehsul = qisalt(product_name, 20), Miqdar = fmt_n(miqdar), Gelir = fmt_n(gelir), Qiymet = sprintf("%.2f", orta_q))],
       0.04, 0.17, 0.46, 0.56)
add_tb(D$an_spread[1:6, .(Mehsul = qisalt(product_name, 22), Min = sprintf("%.2f", pmin), Max = fmt_n(pmax), Ferq = fmt_n(ferq))],
       0.52, 0.17, 0.44, 0.56)
add_note("Statistik Həll:", "1 141 sətirdə (10.6M AZN) məbləğ qnt-yə yazılıb (fırıldaq deyil, qeydiyyat konvensiyasıdır). Qiymətdə məhsul daxili MAD (|z|>3.5, ≥25% fərq) ilə 885 cüt tapılıb.")

# SLAYD 21 — TAB 5 NƏZARƏTSİZ ML
new_sl("20 · TAB 5: NƏZARƏTSİZ ML", "İzolyasiya Meşəsi, k-means Seqmentasiyası və Benford", 21)
add_im(i_ast, 0.04, 0.17, 0.48, 0.62)
add_tb(D$seg_profil[, .(Profil = qisalt(ad, 24), POS = magaza, Gelir = fmt_qisa(gelir), Pay = sprintf("%.1f%%", 100*pay), Cek = sprintf("%.1f", orta_cek))],
       0.54, 0.18, 0.42, 0.54)
add_note("ML Xülasəsi:", sprintf("IF (150 ağac, 12 miqyassız göstərici) → 27 anomal POS | k-means (siluetlə k=%d) → 597 POS gəlirin 80.4%%-ni verir | Rəqəm profili (BH FDR) → 70 şübhəli POS | Pareto: 80%% gəlir 378 POS-dan.", D$seg_k), 0.84, "#EDF8F6")

# SLAYD 22 — TAB 6 METODOLOGİYA 1
new_sl("21 · TAB 6: PROQNOZ METODOLOGİYASI", "Niyə Tək ARIMA Səhvdir? — 11 Model və Duan Düzəlişi", 22)
add_txt(list(
  c("Boşluq Problemi:", "ARIMA tam seriya tələb edir; 22 pozulmuş günü interpolyasiya etmək uydurma data verməkdir."),
  c("Qısa Seriya (21 gün):", "Az müşahidədə ARIMA parametrləri sabit qiymətləndirilmir."),
  c("Duan Smearing (1983):", "Loq-xətti modellərdən exp() ilə qayıdanda Jensen meylini mean(exp(residuals)) ilə kompensasiya edirik.")
), 0.04, 0.17, 0.45, 0.62, "Niyə Reqressiya + Yarış?")
add_txt(list(
  c("Etalon & Səviyyə:", "1. Mövsümi sadəlövh, 2. Həftə günü medianı, 3. Son 7 günün səviyyəsi."),
  c("Loq-Xətti & Robust:", "4–6. lm (wd+t, wd, we+t), 7. Huber rlm, 8. GAM (s(t)+wd)."),
  c("Klassik & Ansambl:", "9. ETS, 10. ARIMA+Fourier(K=1), 11. Top-3 Çəkili Ansambl.")
), 0.51, 0.17, 0.45, 0.62, "11 Namizəd Model")
add_note("Prinsip:", "Model tək seçilmir — 11 namizəd keçmiş üzərində sınaqla yarışdırılır.")

# SLAYD 23 — TAB 6 METODOLOGİYA 2
new_sl("22 · TAB 6: PROQNOZ METODOLOGİYASI", "Rolling-Origin Backtest, MASE və Empirik İnterval", 23)
add_txt(list(
  c("Rolling-Origin (39 Sınaq):", "Adi k-fold zaman sızması edir. Genişlənən pəncərə ([1..12]→13..19) yalnız ok=TRUE günlərdə ölçülür."),
  c("Niyə MASE?", "MAPE kiçik dəyərlərdə partlayır, MAE miqyasdan asılıdır. MASE < 1 modelin etalondan yaxşı olduğunu göstərir."),
  c("Empirik 80% İnterval:", "Nəzəri intervallar 21 gündə həddən dar olur; əvəzinə backtest-dəki faktiki nisbi səhv kvantilləri × √h işlədilir.")
), 0.04, 0.17, 0.92, 0.62, "Dürüst Qiymətləndirmə Çərçivəsi")
add_note("Üstünlük:", "İstifadəçi proqnozun arxasındakı real xətanı və etibarlılıq səviyyəsini şəffaf görür.", 0.84, "#EDF8F6")

# SLAYD 24 — TAB 6 YARIŞ VƏ PROQNOZ
new_sl("23 · TAB 6: PROQNOZ NƏTİCƏSİ", "Ümumi Gəlir Proqnozu və 11 Modelin Yarış Cədvəli", 24)
add_im(i_fmain, 0.04, 0.17, 0.50, 0.62)
add_tb(fr$models[1:min(9, .N), .(Model = qisalt(ad, 28), MASE = sprintf("%.3f", MASE), MAPE = sprintf("%.1f%%", MAPE), MAE = fmt_qisa(MAE))],
       0.56, 0.18, 0.40, 0.58)
add_note("Dürüst Nəticə:", sprintf("Qalib (%s): MASE = %.3f (> 1) → Etibar: %s. Sadə modellər GAM-ı (MASE ~1.53) 48%% üstələyib — qısa seriyada az parametr üstündür.", fr$qalib_ad, fr$mase, fr$etibar), 0.84, "#FEF8EC")

# SLAYD 25 — TAB 6 KOMPONENT + KATEQORİYA
new_sl("24 · TAB 6: PROQNOZ DEKOMPOZİSİYASI", "Komponent Dekompozisiyası və Kateqoriya Proqnozları", 25)
add_im(i_fk1, 0.04, 0.15, 0.30, 0.33)
add_im(i_fk2, 0.35, 0.15, 0.30, 0.33)
add_im(i_fk3, 0.66, 0.15, 0.30, 0.33)
add_im(i_fkat, 0.04, 0.50, 0.56, 0.44)
add_txt(list(
  c("Formula:", "Gəlir = POS × (Satış/POS) × Orta Çek."),
  c("Kateqoriya Dəqiqliyi:", "Elektronika MASE 0.23, Hobbi 0.29, Səhiyyə 0.62, Supermarket 0.78 — hər seriya öz modelini seçir!")
), 0.62, 0.52, 0.34, 0.40, "Biznes Dəyəri")

# SLAYD 26 — TAB 7 METODOLOGİYA
new_sl("25 · TAB 7: FƏRZİYYƏ METODOLOGİYASI", "10 Milyon Sətirdə Statistik Tələ: FDR + Cliff's Delta", 26)
add_txt(list(
  c("10M Sətir Paradoksu:", "1 qəpiklik fərqdə belə p = 0.000 çıxır. Təkbaşına p-dəyər biznes qərarı üçün yararsızdır."),
  c("Süzgəc 1 — BH FDR:", "19 paralel testdə yalançı kəşf riskini (alpha = 0.05) düzəldir."),
  c("Süzgəc 2 — Cliff's Delta:", "Effekt həcmi (<0.15 cüzi, 0.15–0.33 kiçik, 0.33–0.47 orta, >0.47 böyük)."),
  c("Tavtologiyadan Qaçınma:", "Qiymət seqmentləri məbləğlə yox, alınan miqdarla (qnt_net) test edilir.")
), 0.04, 0.17, 0.92, 0.62, "Elmi Süzgəc Mexanizmi")
add_note("Nəticə:", "19 avtomatik testdən yalnız həm FDR, həm də effekt həcmini keçən 13 fərziyyə «təsdiqlənmiş» sayılır.", 0.84, "#EDF8F6")

# SLAYD 27 — TAB 7 STRATEJİ KƏŞFLƏR
new_sl("26 · TAB 7: FƏRZİYYƏLƏR", "Strateji Kəşflər: Qiymət Seqmenti, Format və Həftə Günü", 27)
add_im(i_hseg, 0.04, 0.16, 0.30, 0.60)
add_im(i_hfmt, 0.35, 0.16, 0.30, 0.60)
add_im(i_hgun, 0.66, 0.16, 0.30, 0.60)
add_note("Biznes İnsaytları:", "Ucuz seqment (0–5 ₼) trafik yaradır, 100+ ₼ az sayla böyük gəlir verir; Xidmət formatı 7.3× səmərəliliklə liderdir; Həftəsonu stok alışları fərqlənir.")

# SLAYD 28 — TAB 7 19 HİPOTEZ
new_sl("27 · TAB 7: FƏRZİYYƏLƏR", "19 Avtomatik Hipotez Nəticəsi və Tələb Əyrisi", 28)
add_im(i_hcr, 0.04, 0.17, 0.45, 0.60)
add_tb(hyp[1:min(7, .N), .(Sual = qisalt(sual, 36), Effekt = effekt, Delta = sprintf("%.2f", delta), Hokm = netice)],
       0.51, 0.18, 0.45, 0.58)
add_note("Əsas Kəşflər:", "Qiymət–miqdar rho = -0.44 (tələb əyrisi) | Çəki↔Xidmət (6.00↔28.86 ₼, δ=-0.73 böyük) | Ədəd↔Xidmət (δ=-0.66 böyük) | 6 testdə fərq tapılmadı.", 0.83, "#EDF8F6")

# SLAYD 29 — MƏHDUDİYYƏTLƏR VƏ TÖVSİYƏLƏR
new_sl("28 · YEKUN TÖVSİYƏLƏR", "7 Açıq Məhdudiyyət və 10 Strateji İcra Addımı", 29)
add_txt(list(
  c("1. Qısa dövr:", "43 gün (21 etibarlı) — illik mövsüm yoxdur."),
  c("2. Mənfəət:", "94.3% boş və qeyri-bərabər paylanıb."),
  c("3. Region:", "74% «Digər»dir (xəritə ~21%-i göstərir)."),
  c("4. Səbət yoxdur:", "rec_id sətir nömrəsidir, qəbz deyil."),
  c("5–7. Digər:", "Ümumi POS adları, bağlı/kəsinti ikililiyi, korrelyasiya ≠ səbəb.")
), 0.04, 0.17, 0.45, 0.66, "7 Açıq Məhdudiyyət")
add_txt(list(
  c("İnfrastruktur:", "Örtük <90% xəbərdarlığı; backlog real tarixlə yazılsın; ayrıca qəbz nömrəsi sahəsi açılsın."),
  c("Qeydiyyat:", "Avans/xidmət tipi ayrılsın; mağaza ünvanı və məhsul adı icbari edilsin; mənfəət düsturu audit olunsun."),
  c("Analitika:", "Həftə günü təmiz günlərlə ölçülsün; proqnoz aralıq kimi oxunsun; 27 POS və 885 qiymət cütü yoxlanılsın.")
), 0.51, 0.17, 0.45, 0.66, "10 Strateji Tövsiyə")

# SLAYD 30 — TƏŞƏKKÜRLƏR
prs <- add_slide(prs, layout = l_nm, master = m_nm)
add_im(bg_dark, 0, 0, 1, 1)
prs <- ph_with(prs, fpar(ftext("HESABATIN SONU", ft_w3)),
               ph_location(left = 0.08*W, top = 0.25*H, width = 0.84*W, height = 0.06*H))
prs <- ph_with(prs, fpar(ftext("TƏŞƏKKÜRLƏR! SUALLARINIZ?", ft_wh)),
               ph_location(left = 0.08*W, top = 0.34*H, width = 0.84*W, height = 0.14*H))
prs <- ph_with(prs, fpar(ftext("Növbəti addım: Canlı R Shiny Dashboard Demosu (shiny::runApp()) — 7 İnteraktiv Bölmə üzrə Real Vaxt Təhlili", ft_w2)),
               ph_location(left = 0.08*W, top = 0.52*H, width = 0.84*W, height = 0.14*H))

out_pptx <- "Satis_Analitikasi_30_Slayd.pptx"
print(prs, target = out_pptx)
cat("HAZIRDIR:", normalizePath(out_pptx), "\n")
if (.Platform$OS.type == "windows") shell.exec(normalizePath(out_pptx))