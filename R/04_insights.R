cliffs_delta <- function(a, b) {
  n1 <- length(a); n2 <- length(b)
  if (n1 < 2 || n2 < 2) return(NA_real_)
  U <- tryCatch(stats::wilcox.test(a, b, exact = FALSE)$statistic,
                error = function(e) NA_real_)
  if (is.na(U)) return(NA_real_)
  as.numeric(2 * U / (n1 * n2) - 1)
}

delta_ad <- function(d) {
  ad <- abs(d)
  fcase(is.na(ad), "–",
        ad < 0.15, "cüzi",
        ad < 0.33, "kiçik",
        ad < 0.47, "orta",
        default   = "böyük")
}

test_two <- function(sual, x, val, grp, a, b, la, lb, vahid = "AZN",
                     maxn = 20000L) {
  va <- x[[val]][x[[grp]] == a]; va <- va[is.finite(va)]
  vb <- x[[val]][x[[grp]] == b]; vb <- vb[is.finite(vb)]
  if (length(va) < 50 || length(vb) < 50) return(NULL)

  set.seed(11)
  sa <- if (length(va) > maxn) sample(va, maxn) else va
  sb <- if (length(vb) > maxn) sample(vb, maxn) else vb

  p <- tryCatch(stats::wilcox.test(sa, sb, exact = FALSE)$p.value,
                error = function(e) NA_real_)
  d <- cliffs_delta(sa, sb)
  if (is.na(p)) return(NULL)

  data.table(
    sual = sual, tip = "iki_qrup",
    qrup_a = la, qrup_b = lb,
    deyer_a = median(va), deyer_b = median(vb),
    n_a = length(va), n_b = length(vb),
    p = p, delta = d, vahid = vahid)
}

run_hypotheses <- function(smp, daily_an, cube) {

  x <- copy(smp)
  x <- x[is.finite(revenue) & revenue > 0]
  L <- list()


  olculer <- list(
    list(col = "product_type", ad = "Məhsul tipi",     k = 2,
         val = "revenue",  vahid = "AZN",   sual = "satışlarının tipik məbləği"),
    list(col = "region_grp",   ad = "Coğrafi qrup",    k = 2,
         val = "revenue",  vahid = "AZN",   sual = "satışlarının tipik məbləği"),
    list(col = "unit_grp",     ad = "Satış formatı",   k = 3,
         val = "revenue",  vahid = "AZN",   sual = "satışlarının tipik məbləği"),
    list(col = "category",     ad = "Kateqoriya",      k = 4,
         val = "revenue",  vahid = "AZN",   sual = "satışlarının tipik məbləği"),
    list(col = "price_seg",    ad = "Qiymət seqmenti", k = 3,
         val = "qnt_net",  vahid = "ədəd/kq", sual = "bir satışda alınan tipik miqdar"))

  for (o in olculer) {
    xx <- if (o$val == "qnt_net")
            x[is.finite(qnt_net) & qnt_net > 0 & amt_as_qnt == FALSE] else x
    if (nrow(xx) < 200) next

    lv <- xx[, .N, by = c(o$col)][order(-N)][[o$col]]
    lv <- as.character(lv[!is.na(lv) & lv != "Naməlum"])
    lv <- head(lv, o$k)
    if (length(lv) < 2) next

    cmb <- utils::combn(lv, 2)
    for (i in seq_len(ncol(cmb))) {
      a <- cmb[1, i]; b <- cmb[2, i]
      L[[length(L) + 1]] <- test_two(
        sprintf("%s: «%s» və «%s» üçün %s fərqlidirmi?", o$ad, a, b, o$sual),
        xx, o$val, o$col, a, b, a, b, vahid = o$vahid)
    }
  }

  d <- daily_an[anom == FALSE & setir > 0]
  if (nrow(d) >= 8) {
    we <- d$gelir[d$gun %in% c("Şənbə", "Bazar")]
    wi <- d$gelir[!d$gun %in% c("Şənbə", "Bazar")]
    if (length(we) >= 3 && length(wi) >= 3) {
      p <- tryCatch(stats::wilcox.test(we, wi, exact = FALSE)$p.value,
                    error = function(e) NA_real_)
      if (!is.na(p))
        L[[length(L) + 1]] <- data.table(
          sual = "Həftəsonu gündəlik gəlir həftəiçindən fərqlidirmi?",
          tip = "gun", qrup_a = "Həftəsonu", qrup_b = "Həftəiçi",
          deyer_a = median(we), deyer_b = median(wi),
          n_a = length(we), n_b = length(wi),
          p = p, delta = cliffs_delta(we, wi), vahid = "AZN/gün")
    }
  }

  s <- x[is.finite(qnt_net) & qnt_net > 0 & amt_as_qnt == FALSE]
  if (nrow(s) > 2000) {
    set.seed(12)
    s2 <- s[sample(.N, min(30000L, .N))]
    ct <- tryCatch(stats::cor.test(s2$unit_price, s2$qnt_net,
                                   method = "spearman", exact = FALSE),
                   error = function(e) NULL)
    if (!is.null(ct))
      L[[length(L) + 1]] <- data.table(
        sual = "Qiymət artdıqca alınan miqdar azalırmı?",
        tip = "korrelyasiya", qrup_a = "Qiymət", qrup_b = "Miqdar",
        deyer_a = unname(ct$estimate), deyer_b = 0,
        n_a = nrow(s2), n_b = nrow(s2),
        p = ct$p.value, delta = unname(ct$estimate), vahid = "rho")
  }

  y <- x[region_grp %in% c("Bakı", "Regionlar")]
  if (nrow(y) > 500) {
    for (k in head(y[, .N, by = category][order(-N)]$category, 4)) {
      h <- y$category == k
      b <- y$region_grp == "Bakı"
      if (sum(h & b) < 20 || sum(h & !b) < 20) next
      pt <- tryCatch(stats::prop.test(c(sum(h & !b), sum(h & b)),
                                      c(sum(!b), sum(b))),
                     error = function(e) NULL)
      if (is.null(pt)) next
      pr <- mean(h[!b]); pb <- mean(h[b])
      ch <- abs(2 * asin(sqrt(pr)) - 2 * asin(sqrt(pb)))
      L[[length(L) + 1]] <- data.table(
        sual = sprintf("«%s» kateqoriyasının payı regionlarda Bakıdan fərqlidirmi?", k),
        tip = "pay", qrup_a = "Regionlar", qrup_b = "Bakı",
        deyer_a = 100 * pr, deyer_b = 100 * pb,
        n_a = sum(!b), n_b = sum(b),
        p = pt$p.value, delta = ch / 2, vahid = "%")
    }
  }

  H <- rbindlist(Filter(Negate(is.null), L), fill = TRUE)
  if (!nrow(H)) return(H)

  H[, p_fdr := stats::p.adjust(p, method = "BH")]
  H[, effekt := delta_ad(delta)]
  H[, netice := fcase(
    p_fdr >= PAR$fdr_alpha,                               "yox",
    abs(delta) < PAR$min_effect_delta,                    "cuzi",
    default = "var")]
  H[, netice_ad := fcase(
    netice == "var",  "Bəli, aydın fərq var",
    netice == "cuzi", "Fərq statistik olaraq var, amma praktiki əhəmiyyəti yoxdur",
    default           = "Fərq tapılmadı")]

  H[, izah := vapply(seq_len(.N), function(i) hipotez_izah(H[i]), character(1))]
  H[, effekt_hecm := abs(delta)]
  setorder(H, -effekt_hecm, na.last = TRUE)
  H[]
}

hipotez_izah <- function(r) {
  ehtimal <- if (r$p_fdr < 0.001) "Nəticənin təsadüf olma ehtimalı 0.1%-dən azdır."
             else sprintf("Nəticənin təsadüf olma ehtimalı təxminən %.1f%%-dir.",
                          100 * r$p_fdr)

  if (r$tip == "korrelyasiya") {
    isti <- if (r$deyer_a < 0) "azalır" else "artır"
    return(sprintf(
      "Qiymət ilə miqdar arasında əlaqənin gücü %.2f-dir (0 = əlaqə yoxdur, ±1 = tam əlaqə). Yəni qiymət artdıqca miqdar %s. Effektin həcmi: %s. %s",
      r$deyer_a, isti, r$effekt, ehtimal))
  }
  if (r$tip == "pay") {
    return(sprintf(
      "%s: %.1f%%, %s: %.1f%%. Effektin həcmi: %s. %s",
      r$qrup_a, r$deyer_a, r$qrup_b, r$deyer_b, r$effekt, ehtimal))
  }
  nis <- max(r$deyer_a, r$deyer_b) / max(1e-9, min(r$deyer_a, r$deyer_b))
  sprintf("%s: median %.2f %s (%s müşahidə). %s: median %.2f %s (%s müşahidə). Fərq %.2f dəfə, effektin həcmi: %s. %s",
          r$qrup_a, r$deyer_a, r$vahid, fmt_n(r$n_a),
          r$qrup_b, r$deyer_b, r$vahid, fmt_n(r$n_b),
          nis, r$effekt, ehtimal)
}


tapinti <- function(kod, kateqoriya, ciddilik, baslik, izah,
                    reqem = NA_character_, tesir = NA_real_,
                    tovsiye = NA_character_, bolme = NA_character_) {
  data.table(kod = kod, kateqoriya = kateqoriya, ciddilik = ciddilik,
             baslik = baslik, izah = izah, reqem = reqem,
             tesir = tesir, tovsiye = tovsiye, bolme = bolme)
}

build_findings <- function(P, A) {

  info <- P$info
  d    <- A$day$daily
  cov  <- A$cov$coverage
  F    <- list()


  anom <- d[anom == TRUE]
  if (nrow(anom)) {

    norm <- d[anom == FALSE, .(norm = median(gelir)), by = gun]
    gen  <- median(d[anom == FALSE]$gelir)
    an2  <- merge(anom, norm, by = "gun", all.x = TRUE)
    an2[is.na(norm), norm := gen]
    itki <- sum(pmax(0, an2$norm - an2$gelir))

    kes <- d[tip %in% c("kesinti", "qismi", "bos")]
    if (nrow(kes))
      F[[length(F) + 1]] <- tapinti(
        "DATA_KESINTI", "Məlumat keyfiyyəti", "kritik",
        sprintf("%d gündə məlumat axını pozulub", nrow(kes)),
        paste0("Süni intellekt modeli ", nrow(kes), " gündə həm mağaza sayının, ",
               "həm də əməliyyat sayının eyni anda kəskin düşdüyünü aşkar etdi. ",
               "Bu, satışın azalması deyil — kassa sistemlərindən məlumatın gəlməməsidir. ",
               "Ən uzun kəsinti: ", format(min(kes$rec_date), "%d.%m"), " – ",
               format(max(kes$rec_date), "%d.%m"), ". ",
               "Bu günlər bütün trend və proqnoz hesablamalarından avtomatik çıxarılıb."),
        sprintf("%d gün", nrow(kes)), itki,
        "Kassa məlumat ötürmə sistemini yoxlayın. Bu günlərin satış rəqəmlərini hesabatlarda istifadə etməyin.",
        "Məlumat keyfiyyəti")

    bl <- d[tip == "backlog"]
    if (nrow(bl))
      F[[length(F) + 1]] <- tapinti(
        "DATA_BACKLOG", "Məlumat keyfiyyəti", "kritik",
        sprintf("%s tarixində toplu yükləmə aşkarlanıb", format(bl$rec_date[1], "%d %B")),
        paste0("Bu bir gündə ", fmt_n(bl$setir[1]), " qeyd var — normal günün ",
               sprintf("%.1f", bl$setir[1] / median(d[anom == FALSE]$setir)),
               " qatı. Bu, bir günün satışı deyil, sistemə yığılmış köhnə məlumatın ",
               "bir tarixə yazılmasıdır. Ümumi datanın ",
               fmt_faiz(bl$setir[1] / info$n_setir), "-i bu bir günə düşür."),
        fmt_n(bl$setir[1]), NA_real_,
        "Bu günü «ən yaxşı satış günü» kimi təqdim etməyin — texniki artefaktdır.",
        "Məlumat keyfiyyəti")

    if (nrow(bl)) {
      g <- as.character(bl$gun[1])
      F[[length(F) + 1]] <- tapinti(
        "DATA_WD_BIAS", "Məlumat keyfiyyəti", "yüksək",
        sprintf("«Ən güclü gün %s-dir» nəticəsi yanlışdır", g),
        paste0("Toplu yükləmə ", g, " gününə düşdüyü üçün filtrlənməmiş datada ",
               "bu gün süni şəkildə ən güclü görünür. Anomal günlər çıxarıldıqda ",
               "həftə günləri arasında real fərq tamam başqa olur. Dashboard-da ",
               "bütün həftə günü qrafikləri avtomatik təmizlənmiş data üzərində qurulur."),
        NA_character_, NA_real_,
        "Həftə günü müqayisələrində mütləq «təmizlənmiş» göstəricidən istifadə edin.",
        "Satış dinamikası")
    }
  }

  F[[length(F) + 1]] <- tapinti(
    "PROFIT_NA", "Məlumat keyfiyyəti", "yüksək",
    sprintf("Mənfəət sütununun %s-i boşdur", fmt_faiz(info$profit_na)),
    paste0("10 milyon sətirdən yalnız ", fmt_n(round(info$n_setir * (1 - info$profit_na))),
           "-də mənfəət qeyd olunub. Qalan sətirlər üçün mənfəət hesablamaq mümkün deyil. ",
           "Ona görə bu dashboard-da bütün əsas göstəricilər GƏLİR üzərində qurulub; ",
           "mənfəət yalnız ayrıca bölmədə və məhdudiyyət qeydi ilə göstərilir."),
    fmt_faiz(info$profit_na), NA_real_,
    "Mənfəət əsaslı qərar vermədən əvvəl bu sütunun niyə boş olduğunu təchizatçıdan soruşun.",
    "Məlumat keyfiyyəti")

  if (info$n_prof_gt > 0)
    F[[length(F) + 1]] <- tapinti(
      "PROFIT_GT", "Məlumat keyfiyyəti", "orta",
      sprintf("%s sətirdə mənfəət gəlirdən böyükdür", fmt_n(info$n_prof_gt)),
      "Riyazi cəhətdən mümkün deyil: məhsul satılıb gəlirdən çox qazanc gətirə bilməz. Bu, mənfəət hesablamasında sistem səhvinə işarə edir.",
      fmt_n(info$n_prof_gt), NA_real_,
      "Mənfəət hesablama düsturunu yoxlayın (ehtimal ki, endirim və ya qaytarma səhv işlənir).",
      "Anomaliyalar")


  F[[length(F) + 1]] <- tapinti(
    "AMT_AS_QNT", "Məlumat keyfiyyəti", "yüksək",
    "Bəzi qeydlərdə məbləğ «miqdar» sütununa yazılıb",
    paste0("Model ", fmt_n(info$n_amt_qnt), " sətirdə sistematik bir yazılış üsulu tapdı: ",
           "vahid qiymət ~1 AZN qoyulub, satışın MƏBLƏĞİ isə miqdar sütununa yazılıb ",
           "(məsələn «XƏSTƏDƏN AVANS», miqdar = 150 001, qiymət = 1.01). ",
           "Bunlar 150 min ədəd mal deyil — 150 min manatlıq əməliyyatdır. ",
           "Toplam gəlir ", fmt_qisa(info$rev_amt_qnt), " AZN. ",
           "Dashboard bu sətirləri «satılan miqdar» hesablamalarından avtomatik çıxarır."),
    fmt_n(info$n_amt_qnt), info$rev_amt_qnt,
    "Bu əməliyyatlar üçün ayrıca «xidmət/avans» qeyd tipi yaradılsın.",
    "Anomaliyalar")

  if (info$rev_region_namelum > 0.3)
    F[[length(F) + 1]] <- tapinti(
      "REGION_NA", "Məlumat keyfiyyəti", "yüksək",
      sprintf("Gəlirin %s-i üçün region naməlumdur", fmt_faiz(info$rev_region_namelum)),
      paste0("Satışların böyük hissəsində region «Digər» kimi qeyd olunub. ",
             "Bu o deməkdir ki, xəritə və region müqayisələri bütün biznesi deyil, ",
             "yalnız ", fmt_faiz(1 - info$rev_region_namelum), "-ni əks etdirir. ",
             "Dashboard bunu hər region qrafikində açıq göstərir."),
      fmt_faiz(info$rev_region_namelum), NA_real_,
      "Mağaza kartoçkalarında ünvan sahəsinin doldurulması tələb olunsun.",
      "Regionlar")

  sa <- A$store[if_anom == TRUE][order(-gelir)]
  if (nrow(sa)) {
    top <- sa[1:min(3, nrow(sa))]
    F[[length(F) + 1]] <- tapinti(
      "STORE_IF", "Anomaliya", "yüksək",
      sprintf("İzolyasiya Meşəsi %d mağazanı qeyri-adi davranış kimi işarələdi", nrow(sa)),
      paste0("Nəzarətsiz maşın öyrənməsi modeli 4 136 mağazanın 12 davranış ",
             "göstəricisini təhlil etdi və heç bir əvvəlcədən verilmiş qayda olmadan ",
             nrow(sa), " nöqtəni kənar kimi ayırdı. Ən böyükləri: ",
             paste(sprintf("%s (%s)", top$pos, top$sebeb), collapse = "; "), "."),
      sprintf("%d mağaza", nrow(sa)), sum(sa$gelir),
      "Siyahının ilk 10 mağazasını əl ilə yoxlayın: ya real xüsusi iş modelidir, ya da qeydiyyat səhvi.",
      "Mağaza kəşfiyyatı")
  }


  pa <- A$price
  if (nrow(pa)) {
    bah <- pa[istiqamet == "Bahadır"]
    F[[length(F) + 1]] <- tapinti(
      "PRICE_OUT", "Anomaliya", "yüksək",
      sprintf("%s mağaza–məhsul cütündə qiymət bazar medianından kəskin fərqlənir",
              fmt_n(nrow(pa))),
      paste0("Model hər məhsul üçün bazar median qiymətini və dağılımını öyrəndi, ",
             "sonra hər mağazanın qiymətini bu normaya görə yoxladı. ",
             fmt_n(nrow(bah)), " halda qiymət normadan yüksək, ",
             fmt_n(nrow(pa) - nrow(bah)), " halda aşağıdır. ",
             "Ən böyük fərq: ", sprintf("%.1f", max(pa$nisbet, na.rm = TRUE)), " dəfə. ",
             "Hədd manatla deyil, statistik olaraq təyin olunur — ona görə həm ",
             "2 manatlıq çörəkdə, həm 2 000 manatlıq texnikada işləyir."),
      fmt_n(nrow(pa)), sum(pa$gelir),
      "Ən yüksək fərqli 20 halı yoxlayın: qiymət siyasəti fərqidirmi, yoxsa kassada səhv daxiletmə?",
      "Qiymət kəşfiyyatı")
  }


  if (nrow(P$an_zerer)) {
    z <- sum(P$an_zerer$zerer, na.rm = TRUE)
    F[[length(F) + 1]] <- tapinti(
      "LOSS", "Anomaliya", "orta",
      sprintf("Mənfəəti mənfi olan satışlar aşkarlanıb"),
      paste0("Mənfəət məlumatı olan sətirlərin bir hissəsində satış zərərlə bağlanıb. ",
             "Ən böyük zərər verən 40 mağaza–məhsul cütünün toplam zərəri ",
             fmt_qisa(abs(z)), " AZN-dir. Nəzərə alın ki, mənfəət sütununun yalnız ",
             fmt_faiz(1 - info$profit_na), "-i doludur, ona görə real rəqəm daha böyük ola bilər."),
      fmt_n(info$n_prof_neg), abs(z),
      "Zərərlə satılan məhsulların alış qiymətini və endirim qaydalarını yoxlayın.",
      "Anomaliyalar")
  }


  dg <- A$digit$store[supheli == TRUE]
  if (nrow(dg))
    F[[length(F) + 1]] <- tapinti(
      "DIGIT", "Anomaliya", "orta",
      sprintf("%d mağazanın məbləğ yazılış profili digərlərindən sistematik fərqlənir",
              nrow(dg)),
      paste0("Benford məntiqli test: hər mağazanın satış məbləğlərinin ilk rəqəm ",
             "paylanması bütün şəbəkənin paylanması ilə müqayisə olundu. ",
             "Çoxlu test düzəlişindən (FDR) sonra ", nrow(dg), " mağaza fərqli çıxdı. ",
             "Bu, avtomatik olaraq «fırıldaq» demək deyil — qiymət siyasəti, ",
             "çeşid və ya kassa proqramı fərqi də ola bilər. Audit üçün başlanğıc nöqtəsidir."),
      sprintf("%d mağaza", nrow(dg)), NA_real_,
      "Bu mağazaların kassa jurnalını seçmə qaydada yoxlayın.",
      "Mağaza kəşfiyyatı")


  sp <- A$store[order(-gelir)]
  sp[, kum := cumsum(gelir) / sum(gelir)]
  n80 <- which(sp$kum >= 0.8)[1]
  if (!is.na(n80))
    F[[length(F) + 1]] <- tapinti(
      "PARETO", "Biznes", "məlumat",
      sprintf("Gəlirin 80%%-i %s mağazadan gəlir", fmt_n(n80)),
      paste0(fmt_n(nrow(sp)), " aktiv satış nöqtəsindən yalnız ", fmt_n(n80),
             "-i (", fmt_faiz(n80 / nrow(sp)), ") ümumi gəlirin 80%-ni verir. ",
             "Bu, pərakəndədə normal Pareto paylanmasıdır, lakin risk mənbəyidir: ",
             "bu nöqtələrdən birində problem ümumi rəqəmə dərhal təsir edir."),
      fmt_n(n80), NA_real_,
      "Bu nöqtələr üçün ayrıca monitorinq qurulsun.",
      "Mağaza kəşfiyyatı")


  fr <- A$fc_gelir
  if (!is.null(fr)) {
    cid <- fcase(fr$etibar == "aşağı", "yüksək",
                 fr$etibar == "orta",  "orta",
                 default = "məlumat")
    F[[length(F) + 1]] <- tapinti(
      "FC_REL", "Proqnoz", cid,
      sprintf("Proqnoz üçün cəmi %d etibarlı gün var", fr$n_train),
      paste0("43 təqvim günündən yalnız ", fr$n_train, "-i modelə verilə bilən ",
             "keyfiyyətdədir. Bu, həftəlik dövrü öyrənmək üçün minimum həddədir ",
             "(təxminən 3 həftə). Model ", nrow(fr$models), " namizəd arasından ",
             "keçmiş sınaqla seçilib: «", fr$qalib_ad, "», MASE = ",
             sprintf("%.2f", fr$mase), ". ",
             if (fr$mase < 1) "Model sadəlövh proqnozdan yaxşıdır. "
             else "Diqqət: model sadəlövh proqnozdan yaxşı deyil. ",
             "Proqnoz intervalları geniş götürülüb — bu, qeyri-müəyyənliyin ",
             "gizlədilməməsi deməkdir."),
      sprintf("%d gün", fr$n_train), NA_real_,
      "Proqnozu dəqiq rəqəm kimi deyil, aralıq kimi oxuyun. Data axını sabitləşdikdən sonra yenidən öyrədin.",
      "Proqnoz")
  }


  if (info$n_ad_bos > 0)
    F[[length(F) + 1]] <- tapinti(
      "NAME_BAD", "Məlumat keyfiyyəti", "aşağı",
      sprintf("%s sətirdə məhsul adı boş və ya simvoldur", fmt_n(info$n_ad_bos)),
      paste0("Bu qeydlərin toplam gəliri ", fmt_qisa(info$rev_ad_bos),
             " AZN-dir. Məhsul səviyyəsində təhlildə bu sətirlər qruplaşdırıla bilmir."),
      fmt_n(info$n_ad_bos), info$rev_ad_bos,
      "Kassa proqramında məhsul adı üçün icbari sahə tətbiq edilsin.",
      "Məlumat keyfiyyəti")

  out <- rbindlist(F, fill = TRUE)

  sira <- c("kritik" = 1, "yüksək" = 2, "orta" = 3, "aşağı" = 4, "məlumat" = 5)
  out[, sira := sira[ciddilik]]
  setorder(out, sira, -tesir, na.last = TRUE)
  out[, nomre := .I]
  out[]
}
