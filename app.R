suppressPackageStartupMessages({
  library(shiny); library(bslib); library(plotly); library(DT)
  library(data.table); library(leaflet)
})

source("R/00_config.R",  encoding = "UTF-8")
source("R/ui_helpers.R", encoding = "UTF-8")

if (!file.exists(CFG$app_data))
  stop("output/app_data.rds tapılmadı. Əvvəlcə: Rscript build.R")

D <- readRDS(CFG$app_data)

cube  <- as.data.table(D$cube);  daily <- as.data.table(D$daily)
smp   <- as.data.table(D$smp);   store <- as.data.table(D$store)
cover <- as.data.table(D$coverage)
info  <- D$info; find <- as.data.table(D$find); hyp <- as.data.table(D$hyp)

unfac <- function(x) { for (j in names(x))
  if (is.factor(x[[j]])) set(x, j = j, value = as.character(x[[j]])); x }
invisible(lapply(list(cube, smp, store), unfac))

temiz_gun <- as.Date(D$ok_dates)
n_anom    <- sum(daily$anom)
GUN_QISA  <- c("B.e", "Ç.a", "Çər", "C.a", "Cüm", "Şən", "Baz")

GEO <- data.table(
  region = c("Nizami/Xətai","Yasamal/Nəsimi","Qəsəbələr/Bağlar","Sabunçu/Suraxanı",
             "Nərimanov","Bakı (Mərkəz)","Binəqədi","Abşeron (Xırdalan/Masazır)",
             "Sumqayıt","Mərkəzi Rayonlar","Qərb Regionu","Cənub Regionu","Şimal Regionu"),
  lat = c(40.382,40.390,40.420,40.435,40.410,40.367,40.460,40.448,40.590,40.500,40.683,39.200,41.370),
  lon = c(49.915,49.820,50.120,50.000,49.870,49.835,49.820,49.755,49.669,47.600,46.361,48.850,48.500))


hyp_basliq <- function(r) {
  if (r$tip == "korrelyasiya") return("Qiymət və alınan miqdar əlaqəsi")
  if (r$tip == "gun")          return("Zaman faktoru üzrə satış dinamikası")
  if (r$tip == "pay") {
    k <- regmatches(r$sual, regexpr("«[^»]+»", r$sual))
    k <- if (length(k)) gsub("[«»]", "", k) else "Kateqoriya"
    return(paste(k, "— bölgələr üzrə pay"))
  }
  paste(sub(":.*$", "", r$sual), "üzrə müqayisə")
}
hyp_alt <- function(r) {
  if (r$tip == "korrelyasiya") return("Qiymət aralıqları üzrə bir satışda alınan orta miqdar")
  if (r$tip == "gun")          return("Həftəsonu və həftəiçi gündəlik gəlir səviyyəsi")
  if (r$tip == "pay")          return("Regionlar və Bakı üzrə kateqoriyanın satış payı")
  if (r$vahid == "ədəd/kq")    return("Qruplar üzrə bir satışda alınan tipik miqdar")
  "Qruplar üzrə bir satışın tipik məbləği"
}
hyp_ferziyye <- function(r) {
  var <- r$netice == "var"
  if (r$tip == "korrelyasiya") {
    if (var && r$deyer_a < 0)
      return(sprintf("Qiymət yüksəldikcə bir satışda alınan miqdar azalır (əlaqənin gücü %.2f). Ucuz məhsullar topluca, bahalı məhsullar isə tək-tək alınır — çoxluq endirimləri ucuz seqmentdə daha təsirli olacaq.", r$deyer_a))
    if (var)
      return(sprintf("Qiymət yüksəldikcə alınan miqdar da artır (əlaqənin gücü %.2f) — topdansatış xarakterli alışlara işarədir.", r$deyer_a))
    return("Qiymət ilə alınan miqdar arasında praktiki əhəmiyyətli əlaqə tapılmadı.")
  }
  if (r$tip == "gun") {
    nis <- max(r$deyer_a, r$deyer_b) / max(1e-9, min(r$deyer_a, r$deyer_b))
    if (!var) return(sprintf("Həftəsonu və həftəiçi gündəlik gəlir praktiki olaraq eynidir (%s ↔ %s AZN). Həftə gününə görə ayrıca kadr planı tələb olunmur.",
                             fmt_qisa(r$deyer_a), fmt_qisa(r$deyer_b)))
    ust <- if (r$deyer_a > r$deyer_b) "Həftəsonu" else "Həftəiçi"
    return(sprintf("%s günlərdə gündəlik gəlir digər günlərdən %.2f dəfə yüksəkdir (%s ↔ %s AZN) — kadr qrafiki və mal ehtiyatı bu fərqə uyğunlaşdırılmalıdır.",
                   ust, nis, fmt_qisa(max(r$deyer_a, r$deyer_b)), fmt_qisa(min(r$deyer_a, r$deyer_b))))
  }
  if (r$tip == "pay") {
    nis <- max(r$deyer_a, r$deyer_b) / max(1e-9, min(r$deyer_a, r$deyer_b))
    if (!var) return(sprintf("Bu kateqoriyanın payı regionlarda (%.1f%%) və Bakıda (%.1f%%) praktiki olaraq eynidir — bölgəyə görə fərqli strategiya tələb olunmur.", r$deyer_a, r$deyer_b))
    ust <- if (r$deyer_a > r$deyer_b) "regionlarda" else "Bakıda"
    return(sprintf("Bu kateqoriyanın satış payı %s %.1f dəfə yüksəkdir (%.1f%% ↔ %.1f%%) — həmin bölgədə çeşid və ehtiyat genişləndirilməlidir.",
                   ust, nis, max(r$deyer_a, r$deyer_b), min(r$deyer_a, r$deyer_b)))
  }
  vah <- if (r$vahid == "ədəd/kq") "ədəd/kq" else "AZN"
  olc <- if (r$vahid == "ədəd/kq") "bir satışda alınan miqdar" else "bir satışın tipik məbləği"
  nis <- max(r$deyer_a, r$deyer_b) / max(1e-9, min(r$deyer_a, r$deyer_b))
  if (!var)
    return(sprintf("«%s» və «%s» qrupları arasında %s baxımından praktiki fərq yoxdur (%.2f ↔ %.2f %s) — hər ikisi eyni qiymət siyasəti ilə idarə oluna bilər.",
                   r$qrup_a, r$qrup_b, olc, r$deyer_a, r$deyer_b, vah))
  if (abs(r$deyer_a - r$deyer_b) < 0.05)
    return(sprintf("«%s» və «%s» qruplarında median eyni (%.2f %s) olsa da, paylanma və iri alışların payı fərqlidir (effekt: %s) — eyni kampaniya yanaşması tövsiyə olunmur.",
                   r$qrup_a, r$qrup_b, r$deyer_a, vah, r$effekt))
  ust <- if (r$deyer_a > r$deyer_b) r$qrup_a else r$qrup_b
  alt <- if (r$deyer_a > r$deyer_b) r$qrup_b else r$qrup_a
  sprintf("«%s» satışlarında %s «%s» qrupundan %.1f dəfə yüksəkdir (%.2f ↔ %.2f %s) — bu iki qrup eyni qiymət və kampaniya yanaşması ilə idarə oluna bilməz.",
          ust, olc, alt, nis, max(r$deyer_a, r$deyer_b), min(r$deyer_a, r$deyer_b), vah)
}




ui <- page_navbar(
  title = "Satış Analitikası", id = "nav", fillable = FALSE,
  window_title = "Satış Analitikası",
  theme = bs_theme(version = 5, bg = "#F4F7FA", fg = "#16293F", primary = "#1F6FB8",
                   base_font = "Segoe UI, Inter, system-ui, sans-serif",
                   "font-size-base" = "0.92rem"),
  header = tags$head(
    tags$link(rel = "stylesheet", href = "styles.css"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$script(HTML("Shiny.addCustomMessageHandler('ping', function(m){});"))
  ),
  
  sidebar = sidebar(
    title = "Filtrlər", width = 265, open = "desktop",
    dateRangeInput("dr", "Tarix", min(cube$rec_date), max(cube$rec_date),
                   min(cube$rec_date), max(cube$rec_date),
                   format = "dd.mm.yyyy", separator = " – "),
    selectizeInput("ug", "Satış formatı", sort(unique(cube$unit_grp)),
                   multiple = TRUE, options = list(placeholder = "Hamısı")),
    selectizeInput("ct", "Kateqoriya", sort(unique(cube$category)),
                   multiple = TRUE, options = list(placeholder = "Hamısı")),
    selectizeInput("sc", "Alt kateqoriya", sort(unique(cube$subcategory)),
                   multiple = TRUE, options = list(placeholder = "Hamısı")),
    selectizeInput("rg", "Region", sort(unique(cube$region)),
                   multiple = TRUE, options = list(placeholder = "Hamısı")),
    selectizeInput("pt", "Məhsul tipi", sort(unique(cube$product_type)),
                   multiple = TRUE, options = list(placeholder = "Hamısı")),
    actionButton("reset", "Sıfırla", icon = icon("rotate-left"),
                 class = "btn-outline-secondary btn-sm")),
  
  nav_panel("Satış dinamikası", icon = icon("chart-line"),
            layout_columns(col_widths = c(3,3,3,3),
                           uiOutput("k1"), uiOutput("k2"), uiOutput("k3"), uiOutput("k4")),
            layout_columns(col_widths = c(5,7),
                           kart("Aylıq ümumi gəlir", plotlyOutput("d_ay", height = 320)),
                           kart("Həftəlik satış həcmi", plotlyOutput("d_hefte", height = 320))),
            kart("Günlər üzrə gəlir dinamikası", plotlyOutput("d_gun", height = 360)),
            kart("Gündəlik tranzaksiya sayı trendi", plotlyOutput("d_tx", height = 320)),
            kart("Aktiv satış nöqtələrinin sayı", plotlyOutput("d_pos", height = 320)),
            layout_columns(col_widths = c(6,6),
                           kart("Orta satış məbləği (çek)", plotlyOutput("d_atv", height = 300)),
                           kart("Dövr ərzində toplanan gəlir", plotlyOutput("d_cum", height = 300)))),
  
  nav_panel("Kateqoriyalar", icon = icon("layer-group"),
            kart("Kateqoriyalar üzrə gəlir və portfel səmərəliliyi",
                 plotlyOutput("c_gelir", height = 420)),
            layout_columns(col_widths = c(6,6),
                           kart("Çeşid başına düşən gəlir", plotlyOutput("c_cesid", height = 380)),
                           kart("Kateqoriyalar üzrə gəlir payı", plotlyOutput("c_pay", height = 380))),
            kart("Ən yüksək gəlirli TOP 10 alt kateqoriya", plotlyOutput("c_sub", height = 420)),
            kart("Kateqoriya və alt kateqoriyalar üzrə gəlir bölgüsü",
                 plotlyOutput("c_tree", height = 520)),
            layout_columns(col_widths = c(7,5),
                           kart("Kateqoriyalar üzrə satış sayı", plotlyOutput("c_stack", height = 380)),
                           kart("Kateqoriyalar üzrə orta satış məbləği (çek)", plotlyOutput("c_hm", height = 380)))),
  
  nav_panel("Məhsullar", icon = icon("tags"),
            layout_columns(col_widths = c(5,7),
                           kart("Ərzaq və qeyri-ərzaq müqayisəsi", plotlyOutput("m_pie", height = 320)),
                           kart("Məhsul tipləri üzrə göstəricilər", DTOutput("m_pie_t"))),
            kart("Gəlir gətirən məhsullar",
                 div(class = "chart-ctrl",
                     selectInput("m_top_fmt", "Satış formatı", c("Ədəd","Çəki (Kq)","Xidmət / Maliyyə / Digər"), "Ədəd", width = "200px"),
                     selectInput("m_top_n", "Neçə məhsul", c(5,10,15,20), 10, width = "110px"),
                     radioButtons("m_top_dir", "Sıralama",
                                  c("Ən çox gəlir"="cox","Ən az gəlir"="az"), inline = TRUE)),
                 plotlyOutput("m_top", height = 430)),
            kart("Satış nöqtələri üzrə lider məhsul satışı",
                 div(class = "chart-ctrl",
                     selectInput("m_pos_fmt", "Satış formatı", c("Ədəd","Çəki (Kq)","Xidmət / Maliyyə / Digər"), "Ədəd", width = "200px"),
                     selectInput("m_pos_n", "Neçə nöqtə", c(5,10,15,20), 10, width = "110px"),
                     radioButtons("m_pos_dir", "Sıralama",
                                  c("Ən çox gəlir"="cox","Ən az gəlir"="az"), inline = TRUE)),
                 plotlyOutput("m_pos", height = 430)),
            layout_columns(col_widths = c(6,6),
                           kart("Satış məbləğlərinin paylanması", plotlyOutput("m_d1", height = 300)),
                           kart("Məhsul qiymətlərinin paylanması", plotlyOutput("m_d2", height = 300))),
            kart("Ən çox gəlir gətirən 100 məhsul", DTOutput("m_tbl"))),
  
  nav_panel("Regionlar", icon = icon("map-location-dot"),
            layout_columns(col_widths = c(7,5),
                           kart("Gəlirin coğrafi paylanması", leafletOutput("r_map", height = 430)),
                           kart("Regionlar üzrə gəlir", plotlyOutput("r_bar", height = 430))),
            layout_columns(col_widths = c(6,6),
                           kart("Bakı və regionlarda kateqoriya quruluşu", plotlyOutput("r_cat", height = 400)),
                           kart("Regionlar üzrə orta satış məbləği", plotlyOutput("r_atv", height = 400))),
            layout_columns(col_widths = c(6,6),
                           kart("Regionlar üzrə satış sayı", plotlyOutput("r_tx", height = 360)),
                           kart("Region × qiymət seqmenti", plotlyOutput("r_seg", height = 360))),
            kart("Regionların gündəlik gəlir dinamikası", plotlyOutput("r_dyn", height = 380))),
  
  nav_panel("Anomaliyalar", icon = icon("triangle-exclamation"),
            sec("Maliyyə itkiləri"),
            kart("Zərərlə satılan məhsullar", DTOutput("a_zerer")),
            
            sec("Tarixə görə gəlir anomaliyaları"),
            kart("Günlük aktiv satış nöqtəsi sayı", plotlyOutput("a_pos", height = 330)),
            kart("Günlük ümumi gəlir analizi", plotlyOutput("a_gelir", height = 330)),
            
            sec("Həftənin günləri üzrə təhrif"),
            kart("Həftənin günləri üzrə ümumi gəlir paylanması",
                 plotlyOutput("a_hefte", height = 380)),
            
            sec("Məlumat keyfiyyəti"),
            layout_columns(col_widths = c(6,6),
                           kart("Mənfəət sütunlarında NA analizi", DTOutput("a_na")),
                           kart("Adı anomaliyalı məhsulların maliyyə göstəriciləri", DTOutput("a_ad"))),
            
            sec("Kritik uyğunsuzluqlar"),
            kart("Kritik sistem və qiymət anomaliyaları (TOP 15)", DTOutput("a_kritik")),
            kart("Kritik qiymət və məhsul uyğunsuzluqları (TOP 15)", DTOutput("a_amt")),
            kart("POS üzrə qiymət uçurumu analizi (TOP 15)", DTOutput("a_spread"))),
  
  nav_panel("Proqnoz", icon = icon("arrow-trend-up"),
            layout_columns(col_widths = c(3,3,3,3),
                           uiOutput("f1"), uiOutput("f2"), uiOutput("f3"), uiOutput("f4")),
            layout_columns(col_widths = c(9,3),
                           kart("Satış proqnozu və gəlir potensialı analizi",
                                plotlyOutput("f_main", height = 420)),
                           card(card_header("Proqnoz üfüqü"), card_body(
                             sliderInput("h", "Neçə gün irəli", 3, 14, 7, step = 1),
                             if (!is.null(D$fc_gelir))
                               div(style = "font-size:.82rem;color:#55697F;margin-top:.6rem;line-height:1.5;",
                                   tags$b("Model: "), D$fc_gelir$qalib_ad, tags$br(),
                                   tags$b("Etibarlı data: "), D$fc_gelir$n_train, " gün", tags$br(),
                                   tags$b("Orta dəqiqlik: "), sprintf("%.1f%%", 100 - D$fc_gelir$mape))))),
            layout_columns(col_widths = c(4,4,4),
                           kart("Gözlənilən satış nöqtəsi sayı", plotlyOutput("f_k1", height = 260)),
                           kart("Nöqtə başına gözlənilən satış", plotlyOutput("f_k2", height = 260)),
                           kart("Gözlənilən orta satış məbləği", plotlyOutput("f_k3", height = 260))),
            layout_columns(col_widths = c(6,6),
                           kart("Kateqoriyalar üzrə proqnoz", plotlyOutput("f_kat", height = 380)),
                           kart("Bakı və regionlar üzrə proqnoz", plotlyOutput("f_reg", height = 380))),
            kart("Gündəlik proqnoz cədvəli", DTOutput("f_tbl"))),
  
  nav_panel("Fərziyyələr", icon = icon("flask"),
            kart("Qiymət seqmentlərinin strateji rolu", plotlyOutput("h_seg", height = 420),
                 h = FALSE),
            uiOutput("h_seg_box"),
            kart("Məhsul formatı üzrə qazanc sıxlığı", plotlyOutput("h_fmt", height = 380),
                 h = FALSE),
            uiOutput("h_fmt_box"),
            kart("Zaman faktoru üzrə satış dinamikası", plotlyOutput("h_gun", height = 380),
                 h = FALSE),
            uiOutput("h_gun_box"),
            sec("Avtomatik yoxlanan digər fərziyyələr"),
            uiOutput("hyp_ui"))
)


server <- function(input, output, session) {
  
  auto_ping <- reactiveTimer(25000)
  observe({ auto_ping(); session$sendCustomMessage("ping", list()) })
  
  tarix <- reactive({
    dr <- input$dr
    if (is.null(dr) || length(dr) < 2 || any(is.na(dr))) range(cube$rec_date) else dr
  })
  
  flt <- function(x, gun = TRUE) {
    dr <- tarix()
    if ("rec_date" %in% names(x)) x <- x[rec_date >= dr[1] & rec_date <= dr[2]]
    if (gun && isTRUE(input$temiz) && "rec_date" %in% names(x))
      x <- x[rec_date %in% temiz_gun]
    if (length(input$ct)) x <- x[category     %in% input$ct]
    if (length(input$sc)) x <- x[subcategory  %in% input$sc]
    if (length(input$rg)) x <- x[region       %in% input$rg]
    if (length(input$pt)) x <- x[product_type %in% input$pt]
    if (length(input$ug)) x <- x[unit_grp     %in% input$ug]
    x
  }
  
  FC <- reactive({ x <- flt(cube)
  validate(need(nrow(x) > 0, "Seçimə uyğun məlumat yoxdur")); x })
  FA <- reactive({ x <- flt(cube, gun = FALSE)
  validate(need(nrow(x) > 0, "Seçimə uyğun məlumat yoxdur")); x })
  FS <- reactive(flt(smp))
  
  DD <- reactive({
    x <- FC()[, .(gelir = sum(gelir), setir = sum(setir), miqdar = sum(miqdar)), by = rec_date]
    merge(daily[, .(rec_date, gun, anom, tip, magaza)], x, by = "rec_date")[order(rec_date)]
  })
  DA <- reactive({
    x <- FA()[, .(gelir = sum(gelir), setir = sum(setir)), by = rec_date]
    x <- merge(daily[, .(rec_date, gun, anom, tip, magaza)], x, by = "rec_date", all.x = TRUE)
    x[is.na(gelir), `:=`(gelir = 0, setir = 0)][order(rec_date)]
  })
  
  observeEvent(input$ct, {
    ch <- if (length(input$ct)) sort(unique(cube[category %in% input$ct, subcategory]))
    else sort(unique(cube$subcategory))
    updateSelectizeInput(session, "sc", choices = ch,
                         selected = intersect(input$sc, ch), server = FALSE)
  }, ignoreNULL = FALSE)
  
  observeEvent(input$reset, {
    updateDateRangeInput(session, "dr", start = min(cube$rec_date), end = max(cube$rec_date))
    for (i in c("ct","sc","rg","pt","ug")) updateSelectizeInput(session, i, selected = character(0))
  })
  
  output$k1 <- renderUI(kpi("Ümumi gəlir", paste(fmt_qisa(sum(FA()$gelir)), "AZN"),
                            sprintf("%s satış əməliyyatı", fmt_qisa(sum(FA()$setir)))))
  output$k2 <- renderUI(kpi("Orta satış məbləği",
                            sprintf("%.2f AZN", sum(FA()$gelir) / max(1, sum(FA()$setir))),
                            "bir alışın ortalaması", "t"))
  output$k3 <- renderUI(kpi("Satış nöqtəsi", fmt_n(info$n_magaza),
                            sprintf("%s məhsul çeşidi", fmt_qisa(info$n_mehsul)), "p"))
  output$k4 <- renderUI({ d <- DA()[setir > 0]
  kpi("Gündəlik orta gəlir", paste(fmt_qisa(mean(d$gelir)), "AZN"),
      sprintf("%d gün üzrə", nrow(d)), "a") })
  
  output$d_ay <- renderPlotly({
    d <- FA()[, .(g = sum(gelir)), by = .(ay = fifelse(month(rec_date) == 4, "Aprel", "May"))]
    setorder(d, ay)
    v_bar(d$ay, d$g, c(PAL$grey, PAL$ink2)[seq_len(nrow(d))], "", "Gəlir (AZN)",
          paste(fmt_qisa(d$g), "AZN")) })
  
  output$d_hefte <- renderPlotly({
    x <- merge(FA(), daily[, .(rec_date, gun)], by = "rec_date")
    d <- x[, .(g = sum(gelir)), by = gun][match(GUN_AD, gun)][!is.na(gun)]
    v_bar(d$gun, d$g, PAL$teal, "Həftənin günü", "Gəlir (AZN)",
          paste(fmt_qisa(d$g), "AZN")) })
  
  output$d_gun <- renderPlotly({ d <- DA()
  seri_etiketli(d$rec_date, d$gelir, PAL$primary, "Gəlir (AZN)", vurgu = d$anom) })
  
  output$d_tx <- renderPlotly({ d <- DA()
  seri_etiketli(d$rec_date, d$setir, PAL$ink2, "Tranzaksiya sayı", vurgu = d$anom) })
  
  output$d_pos <- renderPlotly({
    d <- if (isTRUE(input$temiz)) daily[rec_date %in% temiz_gun] else daily
    dr <- tarix(); d <- d[rec_date >= dr[1] & rec_date <= dr[2]]
    seri_etiketli(d$rec_date, d$magaza, PAL$teal, "Aktiv satış nöqtəsi",
                  vurgu = d$anom, lab = fmt_n(d$magaza)) })
  
  output$d_atv <- renderPlotly({ d <- DA()[setir > 0]
  v_line(d$rec_date, d$gelir / d$setir, PAL$amber, "Tarix", "Orta çek (AZN)", lab = TRUE) })
  output$d_cum <- renderPlotly({ d <- copy(DA())[, cs := cumsum(gelir)]
  v_line(d$rec_date, d$cs, PAL$primary, "Tarix", "Toplanan gəlir (AZN)", fill = TRUE, lab = TRUE) })
  
  CAT <- reactive(FA()[, .(gelir = sum(gelir), setir = sum(setir)), by = category][order(-gelir)])
  
  output$c_gelir <- renderPlotly({
    d <- CAT()
    cs <- as.data.table(D$cat_stats)[, .(category, cesid)]
    d <- merge(d, cs, by = "category", all.x = TRUE)
    d[is.na(cesid), cesid := 1]
    h_bar(d$category, d$gelir, PAL$primary, "Ümumi gəlir (AZN)",
          sprintf("%s AZN  (%s çeşid)", fmt_qisa(d$gelir), fmt_n(d$cesid))) })
  
  output$c_cesid <- renderPlotly({
    d <- CAT()
    cs <- as.data.table(D$cat_stats)[, .(category, cesid)]
    d <- merge(d, cs, by = "category", all.x = TRUE)[!is.na(cesid)]
    d[, eff := gelir / pmax(cesid, 1)]
    h_bar(d$category, d$eff, PAL$teal, "Çeşid başına gəlir (AZN)") })
  
  output$c_pay <- renderPlotly({ d <- CAT(); donut(qisalt(d$category, 26), d$gelir) })
  
  output$c_sub <- renderPlotly({
    d <- FA()[, .(g = sum(gelir)), by = .(subcategory, category)][order(-g)][1:min(10, .N)]
    h_bar_qrup(d$subcategory, d$g, d$category, "Gəlir (AZN)", paste(fmt_qisa(d$g), "AZN")) })
  
  output$c_tree <- renderPlotly({
    d <- FA()[, .(g = sum(gelir)), by = .(category, subcategory)]
    cc <- d[, .(g = sum(g)), by = category]
    plot_ly(type = "treemap",
            ids = c(cc$category, paste(d$category, d$subcategory, sep = " / ")),
            labels = c(cc$category, d$subcategory),
            parents = c(rep("", nrow(cc)), d$category),
            values = c(cc$g, d$g), branchvalues = "total",
            marker = list(colors = c(PAL_SERIES, rep(PAL_SERIES, 20))[seq_len(nrow(cc) + nrow(d))]),
            textinfo = "label+value+percent parent",
            hovertemplate = "%{label}<br>%{value:,.2~f} AZN<extra></extra>") |>
      tema(legend = FALSE) })
  
  output$c_stack <- renderPlotly({
    d <- CAT()[order(-setir)]
    h_bar(d$category, d$setir, PAL$primary2, "Satış sayı (əməliyyat)", fmt_qisa(d$setir)) })
  
  output$c_hm <- renderPlotly({
    d <- FA()[, .(cek = sum(gelir) / pmax(sum(setir), 1)), by = category][order(-cek)]
    h_bar(d$category, d$cek, PAL$amber, "Orta satış məbləği (AZN)", sprintf("%.2f AZN", d$cek)) })
  
  output$m_pie <- renderPlotly({ d <- FA()[, .(g = sum(gelir)), by = product_type]
  donut(d$product_type, d$g, c(PAL$primary, PAL$teal)) })
  
  output$m_pie_t <- renderDT({
    d <- FA()[, .(gelir = sum(gelir), miqdar = sum(miqdar), setir = sum(setir)),
              by = product_type][order(-gelir)]
    tbl(d[, .(product_type, fmt_n(gelir, 2), fmt_n(miqdar, 1), fmt_n(setir),
              sprintf("%.2f", gelir / pmax(setir, 1)))], 4,
        c("Məhsul tipi", "Ümumi gəlir (AZN)", "Satış miqdarı", "Satış sayı", "Orta çek (AZN)")) })
  
  fmt_sec <- reactive(if (length(input$ug)) input$ug else sort(unique(cube$unit_grp)))
  
  output$m_top <- renderPlotly({
    src <- if (input$m_top_dir == "az") as.data.table(D$bottom_prod_fmt)
    else as.data.table(D$top_prod_fmt)
    d <- src[unit_grp == input$m_top_fmt]
    validate(need(nrow(d) > 0, "Məlumat yoxdur"))
    n <- as.integer(input$m_top_n)
    d <- head(d[order(if (input$m_top_dir == "az") gelir else -gelir)], n)
    h_bar(d$product_name, d$gelir, PAL$primary, "Gəlir (AZN)", paste(fmt_qisa(d$gelir), "AZN")) })
  
  output$m_pos <- renderPlotly({
    src <- if (input$m_pos_dir == "az") as.data.table(D$bottom_pos_fmt)
    else as.data.table(D$top_pos_fmt)
    d <- src[unit_grp == input$m_pos_fmt]
    validate(need(nrow(d) > 0, "Məlumat yoxdur"))
    n <- as.integer(input$m_pos_n)
    d <- head(d[order(if (input$m_pos_dir == "az") gelir else -gelir)], n)
    d <- d[order(gelir)]
    lb <- make.unique(qisalt(d$pos, 24), " ")
    plot_ly(y = ~factor(lb, lb), x = d$gelir, type = "bar", orientation = "h",
            marker = list(color = PAL$teal),
            text = sprintf("%s (%s)", qisalt(d$product_name, 24), fmt_qisa(d$gelir)),
            textposition = "outside", cliponaxis = FALSE,
            textfont = list(color = PAL$slate, size = 10),
            hovertemplate = "%{y}<br>%{x:,.2~f} AZN<extra></extra>") |>
      layout(xaxis = list(range = c(0, max(d$gelir) * 2.0))) |>
      tema(legend = FALSE, xt = "Gəlir (AZN)", yt = "") })
  
  band <- function(x, br, lb) { x <- x[is.finite(x)]
  t <- table(cut(x, br, lb, right = FALSE))
  data.frame(l = names(t), v = 100 * as.numeric(t) / sum(t)) }
  output$m_d1 <- renderPlotly({ b <- band(FS()$revenue, c(0,2,5,10,20,50,100,Inf),
                                          c("0–2","2–5","5–10","10–20","20–50","50–100","100+"))
  v_bar(b$l, b$v, PAL$primary, "Satış məbləği (AZN)", "Satışların payı (%)", sprintf("%.1f%%", b$v)) })
  output$m_d2 <- renderPlotly({ b <- band(FS()$unit_price, c(0,1,2,5,10,20,100,Inf),
                                          c("0–1","1–2","2–5","5–10","10–20","20–100","100+"))
  v_bar(b$l, b$v, PAL$teal, "Məhsulun qiyməti (AZN)", "Məhsulların payı (%)", sprintf("%.1f%%", b$v)) })
  output$m_tbl <- renderDT({ t <- as.data.table(D$top_prod)[1:100]
  tbl(t[, .(product_name, fmt_n(gelir, 2), fmt_n(setir), fmt_n(miqdar, 1),
            sprintf("%.2f", orta_q), n_pos)], 10,
      c("Məhsul","Gəlir (AZN)","Satış sayı","Miqdar","Orta qiymət (AZN)","Mağaza sayı")) })
  
  RG <- reactive({ d <- FA()[region_grp != "Naməlum",
                             .(gelir = sum(gelir), setir = sum(setir)), by = .(region, region_grp)]
  validate(need(nrow(d) > 0, "Məlumat yoxdur")); merge(d, GEO, by = "region") })
  
  output$r_map <- renderLeaflet({ d <- RG()
  m <- leaflet(d, options = leafletOptions(zoomControl = TRUE, attributionControl = FALSE)) |>
    addTiles(urlTemplate = "https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png",
             options = tileOptions(noWrap = TRUE, maxZoom = 18))
  if (nrow(d) == 1) m <- m |> setView(d$lon[1], d$lat[1], zoom = 9)
  else m <- m |> fitBounds(min(d$lon)-.6, min(d$lat)-.5, max(d$lon)+.6, max(d$lat)+.5)
  m |> addCircleMarkers(lng = ~lon, lat = ~lat,
                        radius = ~8 + 24 * sqrt(gelir / max(gelir)),
                        color = "#1F6FB8", fillColor = "#4D9BE0", fillOpacity = .62, weight = 2,
                        label = ~lapply(sprintf("<b>%s</b><br>Gəlir: %s AZN<br>Satış: %s<br>Orta çek: %.2f AZN",
                                                region, fmt_n(gelir, 2), fmt_n(setir), gelir/setir), htmltools::HTML)) })
  
  output$r_bar <- renderPlotly({ d <- RG()
  h_bar(d$region, d$gelir, PAL$primary, "Gəlir (AZN)", paste(fmt_qisa(d$gelir), "AZN")) })
  output$r_cat <- renderPlotly({
    d <- FA()[region_grp != "Naməlum", .(g = sum(gelir)), by = .(region_grp, category)]
    validate(need(nrow(d) > 0, "Məlumat yoxdur"))
    plot_ly(d, y = ~qisalt(category, 22), x = ~g, color = ~region_grp,
            colors = c(PAL$primary, PAL$teal), type = "bar", orientation = "h",
            hovertemplate = "%{y}<br>%{x:,.2~f} AZN<extra></extra>") |>
      layout(barmode = "group") |> tema(xt = "Gəlir (AZN)", yt = "") })
  output$r_atv <- renderPlotly({ d <- RG()
  h_bar(d$region, d$gelir / d$setir, PAL$amber, "Orta satış məbləği (AZN)", sprintf("%.2f", d$gelir / d$setir)) })
  output$r_tx <- renderPlotly({ d <- RG()
  h_bar(d$region, d$setir, PAL$purple, "Satış sayı", fmt_qisa(d$setir)) })
  output$r_seg <- renderPlotly({
    d <- FA()[region_grp != "Naməlum", .(g = sum(gelir)), by = .(region, price_seg)]
    validate(need(nrow(d) > 0, "Məlumat yoxdur"))
    d[, p := 100 * g / sum(g), by = region]
    plot_ly(d, y = ~qisalt(region, 24), x = ~p, color = ~price_seg,
            colors = PAL_SERIES[1:4], type = "bar", orientation = "h",
            hovertemplate = "%{y}<br>%{x:.1f}%<extra></extra>") |>
      layout(barmode = "stack", xaxis = list(range = c(0, 100))) |>
      tema(xt = "Gəlir payı (%)", yt = "") })
  output$r_dyn <- renderPlotly({
    d <- FA()[region_grp != "Naməlum", .(g = sum(gelir)), by = .(rec_date, region_grp)]
    validate(need(nrow(d) > 0, "Məlumat yoxdur"))
    plot_ly(d, x = ~rec_date, y = ~g, color = ~region_grp,
            colors = c(PAL$primary, PAL$teal), type = "scatter", mode = "lines+markers",
            hovertemplate = "%{x|%d.%m}<br>%{y:,.2~f} AZN<extra></extra>") |>
      tema(xt = "Tarix", yt = "Gəlir (AZN)") })
  
  output$a1 <- renderUI(kpi("Natamam gün", sprintf("%d / %d", n_anom, nrow(daily)), "məlumat tam gəlməyib", "r"))
  output$a2 <- renderUI(kpi("Zərərli satış", fmt_n(info$n_prof_neg), "mənfi mənfəətli sətir", "r"))
  output$a3 <- renderUI(kpi("Mənfəət > gəlir", fmt_n(info$n_prof_gt), "riyazi cəhətdən mümkünsüz", "a"))
  output$a4 <- renderUI(kpi("1 AZN qeydiyyatı", fmt_n(info$n_amt_qnt), paste(fmt_qisa(info$rev_amt_qnt), "AZN"), "a"))
  
  output$a_zerer <- renderDT({
    z <- as.data.table(D$an_zerer)
    d <- z[, .(pos, product_name, setir, round(gelir, 2), round(zerer, 2), zerer_pct)]
    datatable(as.data.frame(d), rownames = FALSE,
              colnames = c("Satış nöqtəsi","Məhsul adı","Sayı","Gəlir (₼)","Zərər (₼)","Zərər %"),
              options = list(pageLength = 12, scrollX = TRUE, dom = "tp",
                             language = list(info = "_START_–_END_ / _TOTAL_", infoEmpty = "0",
                                             paginate = list(previous = "‹", `next` = "›")))) |>
      formatStyle("zerer_pct", backgroundColor = styleInterval(c(-100, -60), c("#F5B8B3","#FAD4CF","transparent")),
                  fontWeight = "bold") })
  
  output$a_pos <- renderPlotly({
    d <- daily; dr <- tarix(); d <- d[rec_date >= dr[1] & rec_date <= dr[2]]
    sutun_etiketli(d$rec_date, d$magaza, PAL$ink2, "Say", vurgu = d$anom) })
  
  output$a_gelir <- renderPlotly({ d <- DA()
  seri_etiketli(d$rec_date, d$gelir, PAL$ink2, "Gəlir (AZN)", fill = FALSE, vurgu = d$anom) })
  
  output$a_hefte <- renderPlotly({
    x <- merge(FA(), daily[, .(rec_date, gun)], by = "rec_date")
    d <- x[, .(g = sum(gelir)), by = gun][match(GUN_AD, gun)][!is.na(gun)]
    hi <- d$g > 1.8 * median(d$g, na.rm = TRUE)
    v_bar(d$gun, d$g, ifelse(hi, PAL$red, PAL$ink2), "Həftənin günü",
          "Toplam gəlir (AZN)", paste(fmt_qisa(d$g), "AZN")) })
  
  output$a_na <- renderDT({ n <- as.data.table(D$na_xulase)
  tbl(n[, .(gosterici, fmt_n(na_say), sprintf("%.2f", faiz))], 3, c("Göstərici", "NA sayı", "Faiz %")) })
  
  output$a_ad <- renderDT({ a <- as.data.table(D$ad_xulase)
  tbl(data.frame("Adı boş və ya simvol olan məhsullar", fmt_n(a$setir),
                 fmt_n(a$miqdar, 1), sprintf("%.2f", a$orta_q),
                 fmt_n(a$gelir, 2), fmt_n(a$menfeet, 2)), 2,
      c("Kateqoriya","Sətir sayı","Satış miqdarı","Orta qiymət (₼)","Toplam gəlir (₼)","Toplam mənfəət (₼)")) })
  
  output$a_kritik <- renderDT({ k <- as.data.table(D$an_kritik)
  tbl(k[, .(pos, product_name, qebz, round(miqdar, 3), round(gelir, 2), round(menfeet, 2))], 10,
      c("Satış nöqtəsi","Məhsul adı","Qəbz sayı","Toplam miqdar","Toplam gəlir (₼)","Toplam mənfəət (₼)")) })
  
  output$a_amt <- renderDT({ a <- as.data.table(D$an_amt)
  tbl(a[, .(pos, product_name, qebz, fmt_n(miqdar), fmt_n(gelir, 2), sprintf("%.2f", orta_q))], 10,
      c("Satış nöqtəsi","Məhsul adı","Qəbz sayı","Satış miqdarı","Toplam gəlir (₼)","Vahid qiymət (₼)")) })
  
  output$a_spread <- renderDT({ s <- as.data.table(D$an_spread)[1:15]
  tbl(s[, .(product_name, pmin_pos, sprintf("%.2f", pmin), pmax_pos, fmt_n(pmax, 2), fmt_n(ferq, 2))], 10,
      c("Məhsul adı","Ən ucuz satılan POS","Min (₼)","Ən baha satılan POS","Max (₼)","Fərq (₼)")) })
  
  output$a_cov <- renderPlotly({
    cv <- copy(cover)[, p := pmin(ortuk, 2) * 100]
    cv[, col := fifelse(ortuk < PAR$min_coverage, PAL$red,
                        fifelse(ortuk > 1/PAR$min_coverage, PAL$amber, PAL$teal))]
    plot_ly(cv, x = ~rec_date, y = ~p, type = "bar", marker = list(color = ~col),
            hovertemplate = "%{x|%d.%m}<br>%{y:.1f}%<extra></extra>") |>
      layout(shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1,
                                y0 = 100, y1 = 100, line = list(color = PAL$muted, width = 1, dash = "dot")))) |>
      tema(legend = FALSE, xt = "Tarix", yt = "Məlumatın tamlığı (%)") })
  
  output$a_store <- renderPlotly({ s <- store[!is.na(if_skor)]
  plot_ly(s, x = ~log10(pmax(gelir,1)), y = ~orta_cek, type = "scatter", mode = "markers",
          color = ~factor(ifelse(if_anom, "Qeyri-adi", "Normal"), c("Normal","Qeyri-adi")),
          colors = c(PAL$primary, PAL$red), opacity = .55, size = ~if_skor, sizes = c(18, 150),
          text = ~paste0("<b>", pos, "</b><br>Gəlir: ", fmt_n(gelir, 2), " AZN"),
          hovertemplate = "%{text}<extra></extra>") |>
    layout(yaxis = list(type = "log")) |>
    tema(xt = "Ümumi gəlir (loqarifmik)", yt = "Orta satış məbləği (AZN)") })
  
  FR <- reactive(D$fc_gelir)
  FF <- reactive({ r <- FR(); validate(need(!is.null(r), "Proqnoz yoxdur"))
  as.data.table(r$fc)[h <= input$h] })
  
  output$f1 <- renderUI({ f <- FF()
  kpi(sprintf("Növbəti %d gün", input$h), paste(fmt_qisa(sum(f$tahmin)), "AZN"),
      "gözlənilən ümumi gəlir", "t") })
  output$f2 <- renderUI({ f <- FF()
  kpi("Gündəlik orta", paste(fmt_qisa(mean(f$tahmin)), "AZN"), "proqnoz", "t") })
  output$f3 <- renderUI({ f <- FF()
  kpi("Mümkün aralıq", paste0(fmt_qisa(sum(f$alt)), " – ", fmt_qisa(sum(f$ust))), "AZN", "a") })
  output$f4 <- renderUI({ r <- FR(); f <- FF()
  baza <- median(tail(r$hist$v, 7)) * input$h
  d <- 100 * (sum(f$tahmin) / baza - 1)
  col_ <- if (abs(d) < 0.5) "a" else if (d >= 0) "t" else "r"
  kpi("Son günlərə nisbətən", sprintf("%+.1f%%", d), "gözlənilən dəyişim", col_) })
  
  output$f_main <- renderPlotly({
    r <- FR(); validate(need(!is.null(r), "Proqnoz yoxdur"))
    tam <- as.data.table(r$tam)
    f <- FF()
    kec <- data.table(rec_date = c(tam$rec_date[nrow(tam)], f$rec_date[1]),
                      v = c(tam$v[nrow(tam)], f$tahmin[1]))
    an <- tam[ok == FALSE]
    ymax <- max(c(tam$v, f$ust), na.rm = TRUE)
    ann <- c(vlab(tam$rec_date, tam$v, fmt_qisa(tam$v), col = PAL$ink2),
             vlab(f$rec_date, f$tahmin, fmt_qisa(f$tahmin), col = PAL$amber))
    plot_ly() |>
      add_ribbons(data = f, x = ~rec_date, ymin = ~alt, ymax = ~ust,
                  name = "Mümkün aralıq", fillcolor = "rgba(208,135,5,.18)",
                  line = list(color = "transparent"),
                  hovertemplate = "%{x|%d.%m}<br>%{ymin:,.2~f} – %{ymax:,.2~f}<extra></extra>") |>
      add_trace(data = tam, x = ~rec_date, y = ~v, type = "scatter",
                mode = "lines+markers", name = "Faktiki satış",
                line = list(color = PAL$ink2, width = 2.2),
                marker = list(color = PAL$ink2, size = 6),
                hovertemplate = "%{x|%d.%m}<br>%{y:,.2~f} AZN<extra></extra>") |>
      add_markers(data = an, x = ~rec_date, y = ~v, name = "Modeldən çıxarılan gün",
                  marker = list(color = PAL$red, size = 9, symbol = "x"),
                  hovertemplate = "%{x|%d.%m}<br>%{y:,.2~f} AZN<extra></extra>") |>
      add_lines(data = kec, x = ~rec_date, y = ~v, showlegend = FALSE,
                line = list(color = PAL$amber, width = 2, dash = "dot"), hoverinfo = "skip") |>
      add_trace(data = f, x = ~rec_date, y = ~tahmin, type = "scatter",
                mode = "lines+markers", name = "Model proqnozu",
                line = list(color = PAL$amber, width = 3, dash = "dash"),
                marker = list(color = PAL$amber, size = 8),
                hovertemplate = "%{x|%d.%m}<br>%{y:,.2~f} AZN<extra></extra>") |>
      layout(annotations = ann,
             yaxis = list(rangemode = "tozero", range = c(0, ymax * 1.22))) |>
      tema(xt = "Tarix", yt = "Gündəlik gəlir (AZN)") })
  
  komp_plot <- function(k, col, yt) renderPlotly({
    x <- D$fc_komp[[k]]; validate(need(!is.null(x), "Məlumat yoxdur"))
    f <- as.data.table(x$fc)[h <= input$h]
    plot_ly() |>
      add_ribbons(data = f, x = ~rec_date, ymin = ~alt, ymax = ~ust, showlegend = FALSE,
                  fillcolor = "rgba(31,111,184,.14)", line = list(color = "transparent"),
                  hoverinfo = "skip") |>
      add_trace(data = f, x = ~rec_date, y = ~tahmin, type = "scatter",
                mode = "lines+markers+text", showlegend = FALSE,
                line = list(color = col, width = 3), marker = list(color = col, size = 7),
                text = ~fmt_qisa(tahmin), textposition = "top center",
                textfont = list(color = PAL$slate, size = 9),
                hovertemplate = "%{x|%d.%m}<br>%{y:,.2~f}<extra></extra>") |>
      layout(yaxis = list(rangemode = "tozero")) |> tema(legend = FALSE, xt = "", yt = yt) })
  
  output$f_k1 <- komp_plot("magaza",   PAL$purple, "Satış nöqtəsi")
  output$f_k2 <- komp_plot("setir_mg", PAL$teal,   "Satış / nöqtə")
  output$f_k3 <- komp_plot("orta_cek", PAL$amber,  "Orta məbləğ (AZN)")
  
  grp_bar <- function(L, col) renderPlotly({
    validate(need(length(L) > 0, "Məlumat yoxdur"))
    d <- rbindlist(lapply(names(L), function(k) { r <- L[[k]]; if (is.null(r)) return(NULL)
    f <- as.data.table(r$fc)[h <= input$h]
    data.table(ad = k, v = sum(f$tahmin), lo = sum(f$alt), hi = sum(f$ust)) }))
    validate(need(nrow(d) > 0, "Məlumat yoxdur")); setorder(d, v)
    lb <- qisalt(d$ad, 26)
    plot_ly(d, y = ~factor(lb, lb), x = ~v, type = "bar", orientation = "h",
            marker = list(color = col),
            error_x = list(type = "data", symmetric = FALSE,
                           array = d$hi - d$v, arrayminus = d$v - d$lo,
                           color = PAL$muted, thickness = 1.5, width = 4),
            text = paste(fmt_qisa(d$v), "AZN"), textposition = "outside",
            cliponaxis = FALSE, textfont = list(color = PAL$slate, size = 11),
            hovertemplate = "%{y}<br>%{x:,.2~f} AZN<extra></extra>") |>
      layout(xaxis = list(range = c(0, max(d$hi) * 1.3))) |>
      tema(legend = FALSE, xt = sprintf("Növbəti %d gün üçün gəlir (AZN)", input$h), yt = "") })
  
  output$f_kat <- grp_bar(D$fc_kat, PAL$primary)
  output$f_reg <- grp_bar(D$fc_reg, PAL$teal)
  
  output$f_tbl <- renderDT({ f <- FF()
  tbl(f[, .(format(rec_date, "%d.%m.%Y"), as.character(gun), fmt_n(tahmin, 2),
            fmt_n(alt, 2), fmt_n(ust, 2))], 14,
      c("Tarix","Həftənin günü","Proqnoz (AZN)","Aşağı hədd","Yuxarı hədd")) })
  
  SEG <- reactive({
    d <- FA()[, .(g = sum(gelir), r = sum(setir)), by = price_seg]
    d[, price_seg := factor(price_seg, levels = c("0–5 AZN", "5–20 AZN", "20–100 AZN", "100+ AZN"))]
    setorder(d, price_seg)
    d[, `:=`(gp = 100 * g / sum(g), rp = 100 * r / sum(r))]
    d[!is.na(price_seg)] })
  
  output$h_seg <- renderPlotly({ d <- SEG()
  sutun_xett(d$price_seg, d$rp, d$gp,
             "Satış həcmi (%)", "Gəlir payı (%)", "Faiz (%)", "Qiymət seqmenti") })
  output$h_seg_box <- renderUI({ d <- SEG()
  i <- which.max(d$rp); j <- nrow(d)
  div(class = "konklu", tags$b("FƏRZİYYƏ: "),
      sprintf("Alış-verişin %.1f%%-i «%s» seqmentindədir, lakin cəmi %.1f%% təşkil edən «%s» satışları gəlirin %.1f%%-ni təmin edir. Az sayda bahalı satış minlərlə xırda satışı balanslayır — aşağı seqment trafik yaradır, yuxarı seqment əsas gəliri formalaşdırır.",
              d$rp[i], d$price_seg[i], d$rp[j], d$price_seg[j], d$gp[j])) })
  
  FMT <- reactive({
    d <- FA()[, .(g = sum(gelir), r = sum(setir)), by = unit_grp]
    d[, `:=`(gp = 100 * g / sum(g), rp = 100 * r / sum(r))]
    d[, indeks := gp / pmax(rp, 1e-9)]
    setorder(d, -gp); d })
  
  output$h_fmt <- renderPlotly({ d <- FMT()
  h_bar(d$unit_grp, d$gp, ifelse(d$indeks >= 1, PAL$primary, PAL$grey),
        "Ümumi gəlirdəki payı (%)", sprintf("%.1f%%  (%.2f×)", d$gp, d$indeks)) })
  output$h_fmt_box <- renderUI({ d <- FMT()
  e <- d[which.max(indeks)]; b <- d[which.max(gp)]
  div(class = "konklu", tags$b("FƏRZİYYƏ: "),
      sprintf("«%s» formatı ümumi gəlirin %.1f%%-ni verir və ən böyük həcmdir. Lakin səmərəlilik baxımından «%s» lider: satış sayındakı payından %.2f dəfə çox gəlir gətirir. Həcm bir formatdadır, əməliyyat səmərəliliyi başqasında.",
              b$unit_grp, b$gp, e$unit_grp, e$indeks)) })
  
  GUNP <- reactive({
    ft <- FA()[rec_date %in% temiz_gun]
    validate(need(nrow(ft) > 0, "Seçilən tarixdə təmiz gün yoxdur"))
    x <- merge(ft, daily[, .(rec_date, gun)], by = "rec_date")
    d <- x[, .(g = sum(gelir), r = sum(setir)), by = gun][match(GUN_AD, gun)][!is.na(gun)]
    d[, `:=`(gp = 100 * g / sum(g), rp = 100 * r / sum(r))]
    d[, indeks := gp / pmax(rp, 1e-9)]; d })
  
  output$h_gun <- renderPlotly({ d <- GUNP()
  gf <- factor(d$gun, levels = GUN_AD)
  plot_ly() |>
    add_bars(x = gf, y = d$gp, name = "Gəlir payı (%)",
             marker = list(color = PAL$primary2),
             text = sprintf("%.1f%%", d$gp), textposition = "outside",
             textfont = list(color = PAL$ink, size = 11)) |>
    add_trace(x = gf, y = d$indeks * max(d$gp) / max(d$indeks),
              type = "scatter", mode = "lines+markers+text",
              name = "Səbət səmərəliliyi (indeks)",
              line = list(color = PAL$amber, width = 3),
              marker = list(color = PAL$amber, size = 8),
              text = sprintf("%.2f×", d$indeks), textposition = "top center",
              textfont = list(color = PAL$amber, size = 11)) |>
    layout(yaxis = list(range = c(0, max(d$gp) * 1.3))) |>
    tema(xt = "Həftənin günü", yt = "Gəlir payı (%)") })
  output$h_gun_box <- renderUI({ d <- GUNP()
  we <- d[gun %in% c("Şənbə","Bazar")]; wi <- d[!gun %in% c("Şənbə","Bazar")]
  div(class = "konklu", tags$b("FƏRZİYYƏ: "),
      sprintf("Həftəsonu günlərdə səbət səmərəliliyi orta %.2f×, həftəiçi %.2f×-dir. %s alış-verişləri daha yüksək həcmli «stok» xarakteri daşıyır, %s satışlar isə gündəlik və təcili ehtiyaclara fokuslanıb.",
              mean(we$indeks), mean(wi$indeks),
              if (mean(we$indeks) >= mean(wi$indeks)) "Həftəsonu" else "Həftəiçi",
              if (mean(we$indeks) >= mean(wi$indeks)) "həftəiçi" else "həftəsonu")) })
  
  HY <- reactive({
    h <- copy(hyp)
    h[, nis := pmax(deyer_a, deyer_b) / pmax(1e-9, pmin(deyer_a, deyer_b))]
    h <- h[tip == "korrelyasiya" | nis >= 1.05]
    setorder(h, -effekt_hecm); h[1:min(8, .N)]
  })
  
  output$hyp_ui <- renderUI({
    h <- HY()
    kl <- lapply(seq_len(nrow(h)), function(i) { r <- h[i]
    card(fill = FALSE, card_header(hyp_basliq(r)), card_body(fillable = FALSE,
                                                             div(style = "color:#8296AC;font-size:.82rem;margin:-.2rem 0 .4rem", hyp_alt(r)),
                                                             plotlyOutput(paste0("hp", i), height = 240),
                                                             div(class = "konklu", tags$b("FƏRZİYYƏ: "), hyp_ferziyye(r)))) })
    do.call(layout_columns, c(list(col_widths = c(6, 6)), kl))
  })
  
  lapply(1:8, function(i) output[[paste0("hp", i)]] <- renderPlotly({
    h <- HY(); validate(need(nrow(h) >= i, "")); r <- h[i]
    if (r$tip == "korrelyasiya") {
      s <- smp[is.finite(qnt_net) & qnt_net > 0 & amt_as_qnt == FALSE]
      b <- cut(s$unit_price, c(0,1,2,5,20,100,Inf),
               c("0–1","1–2","2–5","5–20","20–100","100+"), right = FALSE)
      m <- tapply(s$qnt_net, b, mean)
      v_bar(names(m), as.numeric(m), PAL$primary, "Məhsulun qiyməti (AZN)",
            "Bir satışda alınan orta miqdar", sprintf("%.2f", as.numeric(m)))
    } else {
      yt <- if (r$tip == "pay") "Pay (%)" else
        if (r$vahid == "AZN/gün") "Gündəlik gəlir (AZN)" else
          if (r$vahid == "ədəd/kq") "Bir satışda miqdar" else "Tipik satış məbləği (AZN)"
      v_bar(c(r$qrup_a, r$qrup_b), c(r$deyer_a, r$deyer_b),
            c(PAL$primary, PAL$primary2), "", yt,
            sprintf(if (r$vahid == "%") "%.1f%%" else "%.2f", c(r$deyer_a, r$deyer_b)))
    }
  }))
}

shinyApp(ui, server)