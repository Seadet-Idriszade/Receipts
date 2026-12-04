Live app: https://seadetidriszade.shinyapps.io/satis-analitikasi/

# Pərakəndə Satış Kəşfiyyatı — AI əsaslı analitik dashboard

10 milyon sətirlik pərakəndə tranzaksiya datası üzərində qurulmuş R Shiny
dashboard-u. Fərqləndirici cəhəti: **analizi istifadəçi deyil, model aparır.**
Dashboard açılanda birinci ekran süni intellektin özünün tapdığı və əhəmiyyət
sırasına düzdüyü nəticələrdir.

---

## 1. Sürətli başlanğıc

```r
# Lazımi paketlər (bir dəfə)
install.packages(c("shiny","bslib","plotly","DT","data.table",
                   "forecast","mgcv","MASS","leaflet"))
```

```bash
# 1) Modelləri qur (bir dəfə, ~15–25 dəqiqə)
Rscript build.R
```

```r
# 2) Dashboard-u aç (hər dəfə, 2–3 saniyə)
shiny::runApp()
```

İki addımın ayrı olmasının səbəbi: İzolyasiya Meşəsi, backtest və
klasterizasiya dəqiqələrlə vaxt aparır. Bunları hər açılışda yenidən hesablamaq
mənasızdır — nəticə eynidir, amma istifadəçi gözləyir. `build.R` ağır işi
bir dəfə görür və nəticəni kiçik `output/app_data.rds` faylına yazır.

---

## 2. Fayl quruluşu

```
Receipts/
├── app.R                  Shiny interfeysi (UI + server)
├── build.R                Pipeline orkestratoru (bir dəfə işlədilir)
├── R/
│   ├── 00_config.R        Sabitlər, palitra, formatlama, lüğətlər
│   ├── 01_prepare.R       Xam data → təmiz analitik kublar
│   ├── 02_anomaly.R       Anomaliya mühərriki (6 üsul)
│   ├── 03_forecast.R      Proqnoz mühərriki (11 model + backtest)
│   ├── 04_insights.R      Hipotez mühərriki + nəticə generatoru
│   ├── ui_helpers.R       Qrafik və kart komponentləri
│   └── _disable_autoload.R  Shiny-nin avtomatik source() etməsini söndürür
├── www/styles.css         Dashboard üslubu
├── output/app_data.rds    Hazır model nəticələri (build.R yaradır)
├── fp_final.csv.gz        Xam data (10 mln sətir)
└── TEHLIL.md              Tam analitik hesabat
```

---

## 3. Süni intellekt nə edir?

| Modul | Üsul | Nəyi avtomatik tapır |
|---|---|---|
| Gün anomaliyası | Robust Mahalanobis (MCD) | Göstəricilərin birləşməsi qeyri-mümkün olan günləri |
| Məlumat örtüyü | Sabit mağaza paneli | Məlumatın neçə faizinin gəldiyini |
| Mağaza anomaliyası | **İzolyasiya Meşəsi** (nəzarətsiz ML) | Qeyri-adi davranışlı satış nöqtələrini |
| Seqmentasiya | k-means + siluet ilə avtomatik *k* | Mağazaların neçə tipə bölündüyünü |
| Rəqəm profili | Benford məntiqli χ² + FDR | Məbləğ yazılışı fərqlənən mağazaları |
| Qiymət | Məhsul daxilində robust z-skor | Bazar normasından kənar qiymətləri |
| Proqnoz | 11 model + rolling-origin backtest | Hansı modelin bu seriyaya uyğun olduğunu |
| Hipotez | Avtomatik test + FDR + effekt həcmi | Hansı fərqlərin real olduğunu |

Heç bir tapıntı kodda əl ilə sadalanmır. Hədlər ya statistik nəzəriyyədən
gəlir (xi-kvadrat kvantili), ya da datanın özündən öyrənilir (median, MAD,
kvantil).

---

## 4. Əsas metodoloji qərarlar

**Niyə tək ARIMA deyil?**
ARIMA və ETS bərabər aralıqlı tam seriya tələb edir. Bu datada günlərin bir
hissəsi texniki səbəbdən etibarsızdır. Boşluqları süni doldurub ARIMA qurmaq
modelə uydurma məlumat vermək deməkdir. Reqressiya əsaslı modellər (loq-xətti,
GAM) boşluqlarla təbii işləyir. Ona görə 11 namizəd yarışdırılır və qalibi
keçmiş üzərində sınaq seçir.

**Niyə MASE, MAPE yox?**
MAPE kiçik dəyərlərdə partlayır və asimmetrikdir. MASE miqyasdan asılı deyil
və 1 ilə müqayisə oluna bilir: `MASE < 1` — model mövsümi sadəlövh proqnozdan
yaxşıdır.

**Niyə p-dəyər tək başına kifayət etmir?**
10 milyon sətirdə istənilən cüzi fərq `p < 0.05` verir. Ona görə hər test
əlavə olaraq **effekt həcmi** (Cliff's delta) süzgəcindən keçir və bütün
testlərə **Benjamini-Hochberg FDR** düzəlişi tətbiq olunur.

**Niyə nəzəri Benford paylanması istifadə edilmir?**
Pərakəndə qiymətləri psixoloji təyin olunur (2.99, 1.65). Nəticədə bütün sağlam
pərakəndə datası nəzəri Benford qanununu "pozur". Düzgün sual budur: bu mağaza
**digər mağazalardan** fərqlənirmi? Müqayisə baza kimi populyasiyanın öz
profili götürülür.

---

## 5. Datanın məhdudiyyətləri

Dashboard bu məhdudiyyətləri gizlətmir, «Metodologiya» bölməsində açıq göstərir:

- Dövr qısadır — mövsümi (aylıq/illik) təhlil mümkün deyil.
- Mənfəət sütununun ~94%-i boşdur.
- Gəlirin böyük hissəsində region «Digər»dir.
- `rec_id` hər sətir üçün unikaldır — **qəbz/səbət təhlili mümkün deyil**.
- Bəzi «mağazalar» ümumiləşdirilmiş adlardır (`MAGAZA`, `APTEK`).
- Bütün testlər əlaqə göstərir, səbəb yox.

---

## 6. Yenidən qurma

Data yeniləndikdə sadəcə `Rscript build.R` işə salın — bütün modellər,
hədlər və tapıntılar yeni data üzərində avtomatik yenidən öyrədilir.
Dashboard kodunda heç bir dəyişiklik tələb olunmur.
