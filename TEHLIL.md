# Pərakəndə Satış Datasının Ətraflı Təhlili

**Data:** 10 000 909 satış sətri · 4 136 satış nöqtəsi · 629 776 məhsul adı
**Dövr:** 19 aprel 2024 – 31 may 2024 (43 təqvim günü)
**Ümumi gəlir:** 144.3 milyon AZN

---

## 0. Xülasə — ən vacib üç nəticə

> **Süni intellektin işi bir baxışda:** 6 müstəqil aşkarlama üsulu, 11 proqnoz
> modelinin yarışı, 19 avtomatik hipotez testi. Nəticə: **14 tapıntı**
> (2 kritik), **22 problemli gün**, **27 qeyri-adi mağaza**, **885 qiymət
> anomaliyası**. Heç biri kodda əl ilə sadalanmayıb.

1. **Gündəlik satış seriyası biznes trendini deyil, məlumat ötürmə sisteminin
   iş rejimini əks etdirir.** 19 aprel bütün datanın 22.6%-ni (2.26 mln sətir)
   təşkil edir — bu, bir günün satışı deyil, sistemə yığılmış köhnə məlumatın
   bir tarixə yazılmasıdır. 30 aprel – 9 may arasında gündəlik qeyd sayı
   normadan ~85% aşağı düşür. 28–30 may tamamilə yoxdur.
   **Nəticə:** bu seriyanı birbaşa "satış trendi" kimi oxumaq ciddi səhvdir.

2. **Filtrlənməmiş data yanlış biznes nəticələrinə aparır.** Ən bariz nümunə:
   xam datada cümə günü ən güclü gün görünür (49.9 mln AZN, ikinci yerdən
   2.7 dəfə çox). Səbəb — toplu yükləmə günü (19 aprel) cüməyə düşüb.
   Anomal günlər çıxarıldıqda həftə günləri mənzərəsi tamam dəyişir.

3. **`rec_id` qəbz nömrəsi deyil.** 10 000 909 sətirdə 10 000 909 unikal
   `rec_id` var — yəni hər sətir öz "qəbzi"dir. Bu o deməkdir ki, **səbət
   təhlili (bir alışda hansı məhsullar birlikdə alınır) bu data ilə mümkün
   deyil.** Əvvəlki versiyada bu sütun "qəbz nömrəsi" kimi təqdim olunurdu —
   bu, metodoloji səhvdir.

---

## 1. Datanın strukturu

| Sütun | Tip | Boş (%) | Unikal | Qeyd |
|---|---|---|---|---|
| `pos` | mətn | 0 | 4 136 | Satış nöqtəsi; bəziləri ümumiləşdirilmiş ad |
| `rec_date` | tarix | 0 | 40 | 43 təqvim günündən 40-ında qeyd var |
| `rec_id` | mətn | 0 | 10 000 909 | **Sətir nömrəsi, qəbz deyil** |
| `product_name` | mətn | 0 | 629 776 | |
| `qnt` | ədəd | 0 | 10 981 | Maks. 300 001 — bax §3.2 |
| `unit_price` | ədəd | 0 | 17 361 | Min 1.00, maks 132 301 |
| `revenue` | ədəd | 0 | 307 653 | = qnt × unit_price |
| `profit_margin` | ədəd | **94.31** | 149 | |
| `profit` | ədəd | **94.31** | 2 514 | |
| `region` | mətn | 0 | 14 | 74%-i "Digər" |
| `category` | mətn | 0 | 11 | |
| `subcategory` | mətn | 0 | 36 | |
| `unit_grp` | mətn | 0 | 3 | Çəki / Ədəd / Xidmət |

`period`, `ay`, `weekday_name` sütunları `rec_date`-dən tam çıxarıla bilir —
analizdə təkrar məlumatdır.

---

## 2. Vaxt ölçüsü: məlumat axınının anatomiyası

### 2.1 Gündəlik mənzərə

| Tarix | Sətir | Aktiv mağaza | Qiymətləndirmə |
|---|---|---|---|
| 19.04 (cümə) | **2 258 096** | 3 539 | Toplu yükləmə — normanın ~7.5 qatı |
| 20.04 – 29.04 | 190 000 – 376 000 | 2 547 – 2 777 | Normal rejim |
| **30.04 – 09.05** | **42 000 – 60 000** | 1 772 – 1 978 | **10 günlük kəsinti (~85% itki)** |
| 10.05 | 121 316 | 2 281 | Bərpa dövrü |
| 11.05 – 24.05 | 145 000 – 379 000 | 2 369 – 2 871 | Normal rejim |
| 25.05 | 20 576 | 1 361 | Kəsinti |
| 26.05 | 6 787 | 875 | Kəsinti |
| 27.05 | **1** | 1 | Praktiki olaraq boş |
| 28.05 – 30.05 | **0** | 0 | Qeyd yoxdur |
| 31.05 | 98 782 | 2 223 | Qismən |

43 təqvim günündən **21-i** modelə verilə bilən keyfiyyətdədir
(21–28 aprel, 11–19 may, 21–24 may).

### 2.2 Niyə bu, "satış düşüb" demək deyil?

Üç müstəqil sübut:

1. **Orta əməliyyat dəyəri sabit qalır.** Kəsinti günlərində də 13–15 AZN
   aralığındadır. Real tələb düşsəydi, əvvəlcə bahalı alışlar azalar və orta
   çek də dəyişərdi.
2. **Aktiv mağaza sayı eyni anda düşür.** Bazar hadisəsi bütün mağazaları
   eyni gündə birdən bağlaya bilməz.
3. **Bərpa qəfildir.** 10 may-dan sonra səviyyə bir-iki gün ərzində əvvəlki
   həddə qayıdır. Tələb belə davranmır — texniki sistem belə davranır.

### 2.3 Dashboard bunu necə həll edir

İki müstəqil detektor işləyir və nəticələri birləşdirilir:

- **Robust Mahalanobis (MCD)** — günün dörd göstəricisinə (əməliyyat sayı,
  mağaza sayı, mağaza başına gəlir, orta çek) *birlikdə* baxır. Tək-tək normal,
  birlikdə qeyri-mümkün olan günləri tapır. Hədd xi-kvadrat paylanmasının
  97.5% kvantilidir — nəzəri əsası olan hədd, təsadüfi seçilmiş rəqəm deyil.
- **Məlumat örtüyü (panel üsulu)** — normal günlərin 80%-ində işləyən
  mağazalardan sabit panel qurulur, həmin panelin gündəlik qeyd sayı normaya
  nisbətdə ölçülür.

**Niyə iki detektor?** Mahalanobis tək günlük sıçrayışları əla tutur, lakin
10 günlük fasiləsiz kəsintidə zəifləyir — həmin günlər artıq "kənar nöqtə"
deyil, ikinci bir yığın təşkil edir (maskalanma effekti). Örtük detektoru
məhz bunu tutur. Ansambl hər iki tipli problemi əhatə edir.

**Qeyd — real layihədən çıxan metodoloji dərs.** İlk versiyada çoxölçülü model
birbaşa bütün 43 gün üzərində MCD ilə qurulmuşdu. Nəticə: **43 gündən 43-ü**
anomal çıxdı və proqnoz üçün sıfır gün qaldı. Səbəb: MCD nəzəri olaraq 50%-ə
qədər çirklənməyə davam gətirir, bu datada isə günlərin ~49%-i pozulub — yəni
üsul məhz öz dayanıqlıq həddindədir. Belə vəziyyətdə robust kovariasiya
həddən artıq sıxılır və hər şey "kənar" görünür.

Həll: "normal nədir" sualına cavabı MÜSTƏQİL mənbədən (örtük detektorundan)
almaq. Çoxölçülü model yalnız örtüyü ağlabatan olan günlərdən öyrənilir, sonra
bütün günləri qiymətləndirir. Bu, həm dairəvi asılılığı aradan qaldırır, həm
də modelin "normal" anlayışının çirklənməsinin qarşısını alır.

**Nəticə (faktiki iş):** 22 gün işarələndi, 21 gün etibarlı qaldı.
İki detektor 21 gündə üst-üstə düşdü. 20 aprel yalnız Mahalanobis tərəfindən
tutuldu — örtüyü 70% (hədddən yuxarı), lakin aktiv mağaza sayı normadan
əhəmiyyətli dərəcədə aşağı idi, yəni göstəricilərin BİRLƏŞMƏSİ qeyri-adi idi.
Məhz bu, çoxölçülü detektorun tək başına örtük üzərində əlavə dəyəridir.

| Tip | Gün sayı | Tarixlər |
|---|---|---|
| Toplu yükləmə | 1 | 19.04 |
| Məlumat kəsintisi | 15 | 30.04–10.05, 25.05–27.05, 31.05 |
| Qismən ötürülmə | 2 | 29.04, 20.05 |
| Qeyd yoxdur | 3 | 28.05–30.05 |
| Çoxölçülü kənarlaşma | 1 | 20.04 |

---

## 3. Məlumat keyfiyyəti problemləri

### 3.1 Mənfəət sütunu (94.3% boş)

Mənfəət 10 milyon sətirdən yalnız ~570 min-də qeyd olunub və kateqoriyalar
arasında qeyri-bərabər paylanıb (Şəbəkə Supermarketlər 7.7%, Geyim və Moda 0%).

**Praktiki nəticə:** mənfəət əsaslı istənilən ümumi nəticə yanlışdır, çünki
mövcud 5.7% təsadüfi nümunə deyil — müəyyən kateqoriyalara meyllidir. Ona görə
dashboard-da bütün əsas göstəricilər **gəlir** üzərində qurulub, mənfəət isə
yalnız ayrıca bölmədə və məhdudiyyət qeydi ilə göstərilir.

### 3.2 "Məbləğ miqdar kimi" yazılış konvensiyası

Datada sistematik bir yazılış üsulu var:

| Mağaza | Məhsul | Miqdar | Vahid qiymət | Gəlir |
|---|---|---|---|---|
| EMBAWOOD MEBEL SALONU | STOL STUL (ƏD) | 300 001 | 1.01 | 303 001 |
| EGE HOSPITAL | XƏSTƏDƏN AVANS | 150 001 | 1.01 | 151 501 |
| OPTIMAL | SOYUDUCU LG (ƏD) | 150 001 | 1.01 | 151 501 |

Bunlar 300 min ədəd stul-masa deyil — **300 min manatlıq bir əməliyyatdır.**
Vahid qiymət süni şəkildə ~1 AZN qoyulub, məbləğ isə miqdar sütununa yazılıb.

**Təsiri:** düzəliş edilməsə, "satılan miqdar" göstəricisi tamamilə yanlış olur.
Dashboard bu sətirləri avtomatik tanıyır və miqdar hesablamalarından çıxarır
(gəlir isə düzgün olduğu üçün saxlanılır).

**Qeyd:** əvvəlki versiya bu halları "1 AZN-lik şübhəli satış" kimi təqdim
edirdi. Bu, yanlış şərhdir — fırıldaq deyil, qeydiyyat konvensiyasıdır.

### 3.3 Mənfəət > gəlir

Bir hissə sətirdə mənfəət gəliri aşır — riyazi olaraq mümkün deyil. Mənfəət
hesablama düsturunda sistem səhvinə işarədir (ehtimal ki, endirim və ya
qaytarma səhv işlənir).

### 3.4 Region örtüyü

7.4 milyon sətirdə (74%) region "Digər"dir. Yəni **xəritələr və region
müqayisələri biznesin yalnız ~21%-ni əks etdirir.** Dashboard bunu hər region
səhifəsinin başında açıq şəkildə bildirir.

### 3.5 Mağaza adlarının keyfiyyəti

Ən böyük "mağazalar" ümumiləşdirilmiş adlardır:

| pos | Sətir | Gəlir (AZN) |
|---|---|---|
| MAGAZA | 549 641 | 16 153 231 |
| ARAZ MARKET | 1 328 862 | 10 397 971 |
| APTEK | 325 727 | 6 781 851 |
| ANBAR | 28 811 | 2 832 583 |

"MAGAZA", "APTEK", "MARKET", "ANBAR" tək fiziki nöqtə deyil — qrupdur.
Mağaza səviyyəsindəki nəticələr bu nəzərə alınaraq oxunmalıdır.

### 3.6 Mağaza dövriyyəsi

4 136 mağazadan yalnız **1-i** bütün 40 gündə qeyd edib; 599-u 39 gün aktivdir.
798 mağaza isə cəmi ≤5 gün görünür. Bu uzun quyruq həm real dövriyyəni, həm də
qeydiyyat qeyri-sabitliyini əks etdirir.

---

## 4. Rəqəm paylanması və Benford qanunu

Bütün datanın ilk rəqəm paylanması nəzəri Benford qanunundan ciddi fərqlənir:

| İlk rəqəm | Faktiki (%) | Benford (%) | Fərq |
|---|---|---|---|
| 1 | 17.57 | 30.10 | −12.53 |
| 2 | 10.53 | 17.61 | −7.08 |
| 3 | **18.34** | 12.49 | **+5.85** |
| 4 | 13.81 | 9.69 | +4.12 |
| 5 | 12.23 | 7.92 | +4.31 |

χ² testi p < 0.001.

**Bu fırıldaq demək DEYİL.** Pərakəndə qiymətləri psixoloji təyin olunur
(2.99, 3.50, 1.65) və dar aralıqda cəmlənir. Nəticədə **istənilən sağlam
pərakəndə datası** nəzəri Benford qanununu "pozur". Nəzəri paylanmanı belə
dataya tətbiq etmək metodoloji səhvdir.

**Düzgün sual:** bu mağazanın məbləğ yazılışı *digər mağazalardan* sistematik
fərqlənirmi? Dashboard müqayisə bazası kimi nəzəri qanunu deyil, **populyasiyanın
öz faktiki profilini** götürür və nəticələrə Benjamini-Hochberg FDR düzəlişi
tətbiq edir (1 000+ mağaza yoxlandıqda təsadüfən ~5%-i "əhəmiyyətli" çıxacağı
üçün).

---

## 5. Biznes strukturu

### 5.1 Kateqoriyalar

| Kateqoriya | Gəlir (AZN) | Sətir | Çeşid | Mağaza |
|---|---|---|---|---|
| Şəbəkə Supermarketlər | 55 420 692 | 6 876 222 | 184 729 | 776 |
| Yerli/Kiçik Marketlər | 45 930 370 | 2 155 333 | 363 561 | 736 |
| Səhiyyə və Tibb | 17 600 062 | 574 817 | 107 571 | 1 184 |
| Məişət və Elektronika | 8 826 065 | 27 138 | 6 301 | 224 |
| Hobbi, İdman və Əyləncə | 3 926 506 | 54 091 | 20 135 | 153 |
| Geyim və Moda | 3 140 143 | 22 446 | 7 649 | 185 |

Diqqətçəkən: **Məişət və Elektronika** cəmi 27 min sətirlə 8.8 mln AZN gəlir
verir — orta əməliyyat dəyəri 325 AZN, ümumi ortadan (14.4 AZN) **22 dəfə**
yüksək. Bu, qiymət seqmentasiyasının aydın nümunəsidir.

### 5.2 Satış formatı

| Format | Sətir | Gəlir (AZN) |
|---|---|---|
| Ədəd | 4 608 107 | 88 737 245 |
| Çəki (Kq) | 5 287 200 | 44 531 886 |
| Xidmət / Maliyyə / Digər | 105 602 | 11 058 502 |

"Xidmət" sətirlərin cəmi 1%-ni təşkil etsə də gəlirin 7.7%-ni verir —
orta əməliyyat dəyəri 105 AZN.

### 5.3 Məhsul tipi

Ərzaq 5.78 mln sətirlə 65.8 mln AZN, qeyri-ərzaq 4.22 mln sətirlə 78.6 mln AZN.
Yəni **qeyri-ərzaq daha az əməliyyatla daha çox gəlir gətirir.**

---

## 6. Proqnoz metodologiyası

### 6.1 Problemin dəqiq qoyuluşu

Əlimizdə **21 etibarlı gün** var. Bu:
- həftəlik dövrü qiymətləndirmək üçün **minimum həddədir** (≈3 həftə);
- aylıq/mövsümi dövr üçün **kifayət deyil**;
- uzunmüddətli trend üçün **kifayət deyil**.

Bunu gizlətmək yox, açıq demək lazımdır. Dashboard proqnoz səhifəsində etibarlı
gün sayını və modelin sınaq nəticəsini birinci sətirdə göstərir.

### 6.2 Niyə tək ARIMA səhv olardı

| Problem | İzah |
|---|---|
| Tam seriya tələbi | ARIMA/ETS bərabər aralıqlı, boşluqsuz seriya tələb edir. Bizdə 20 gün etibarsızdır. |
| Süni doldurma | Boşluqları interpolyasiya edib ARIMA qurmaq modelə uydurma müşahidə vermək deməkdir — model özünün yaratdığı məlumata uyğunlaşır. |
| Həftəlik dövr | Əvvəlki versiyada `auto.arima(seasonal = FALSE)` istifadə olunurdu — pərakəndə datasında ən güclü siqnal olan həftəlik dövr tamamilə nəzərə alınmırdı. |
| Az müşahidə | 23 müşahidədə ARIMA parametrlərini etibarlı qiymətləndirmək mümkün deyil. |

**Həll:** reqressiya əsaslı modellər (loq-xətti, GAM, robust xətti) boşluqlarla
təbii işləyir — sadəcə müşahidə olunan günlər üzrə qurulur. ARIMA və ETS də
namizəd kimi saxlanılır, lakin qalib *keçmiş sınaq nəticəsinə görə* seçilir.

### 6.3 Namizəd modellər

1. Mövsümi sadəlövh (keçən eyni həftə günü) — **etalon**
2. Həftə günü medianı (son 3 eyni gün)
3. Son günlərin səviyyəsi
4. Loq-xətti: həftə günü + trend
5. Loq-xətti: yalnız həftə günü
6. Loq-xətti: həftəsonu + trend (az parametr)
7. Robust xətti model (Huber M-qiymətləndirmə)
8. GAM: əyri trend + həftə günü
9. ETS
10. ARIMA + həftəlik Fourier harmonikası
11. Ansambl (ən yaxşı 3-ün çəkili ortası)

### 6.4 Backtest: rolling-origin

Zaman seriyasında adi k-fold çarpaz yoxlama **səhvdir** — gələcəkdən keçmişə
məlumat sızır. Düzgün üsul:

```
təlim [1..12]  →  sınaq 13,14,...,19
təlim [1..13]  →  sınaq 14,15,...,20
təlim [1..14]  →  sınaq 15,16,...,21
...
```

Model hər dəfə yalnız o ana qədərki məlumatı görür — real istifadə şəraiti
məhz budur. Qiymətləndirmə **yalnız etibarlı günlərdə** aparılır: kəsinti
gününü düzgün proqnozlaşdırmamaq modelin günahı deyil.

### 6.5 Niyə MASE?

| Ölçü | Problem |
|---|---|
| MAE / RMSE | Miqyasdan asılıdır — kateqoriyalar arasında müqayisə edilə bilmir |
| MAPE | Kiçik dəyərlərdə partlayır, asimmetrikdir (aşağı qiymətləndirməni az cəzalandırır) |
| **MASE** | Miqyasdan asılı deyil və **1 ilə müqayisə oluna bilir** |

`MASE < 1` → model mövsümi sadəlövh proqnozdan yaxşıdır.
`MASE > 1` → model heç nə qazandırmır; belə halda dashboard bunu açıq yazır.

### 6.6 Proqnoz intervalı: nəzəri yox, empirik

Modelin öz intervalı qalıqların normal paylandığını və modelin düzgün
spesifikasiya edildiyini fərz edir. 23 müşahidədə bu fərziyyələri yoxlamaq
mümkün deyil və nəticədə nəzəri intervallar həddindən artıq dar (nikbin) olur.
21 müşahidədə bu xüsusilə kəskindir.

**Əvəzinə:** backtest-də həmin modelin **faktiki** nisbi səhvləri
(faktiki ÷ proqnoz) toplanır və onların kvantilləri interval kimi istifadə
olunur. Bu, modelin keçmişdə nə qədər yanıldığını birbaşa əks etdirir.
Backtest üfüqündən kənara çıxarkən interval √h qaydası ilə genişləndirilir.

### 6.7 Loq çevrilməsi və Duan düzəlişi

Gəlir çarpan şəklində dəyişir (±20% kimi), ona görə modellər log şkalasında
qurulur. Lakin `exp()` ilə geri qayıtmaq sistematik **aşağı** qiymət verir
(Jensen bərabərsizliyi). Duan (1983) "smearing" qiymətləndiricisi —
qalıqların eksponentinin ortası — bu meyli kompensasiya edir.

### 6.8 Komponent dekompozisiyası

```
Gəlir = aktiv mağaza × mağaza başına əməliyyat × orta çek
```

Hər komponent ayrıca proqnozlaşdırılır. İki faydası var:
- **İzahlılıq:** qeyri-texniki istifadəçi rəqəmin hardan gəldiyini görür.
- **Diaqnostika:** orta çek çox sabitdir, mağaza sayı isə məhz kəsintilərdən
  əziyyət çəkir — komponentləri ayrı görmək problemin mənbəyini göstərir.

---

## 7. Hipotez testləri: iki süzgəc

### 7.1 Süzgəc 1 — çoxlu test düzəlişi (FDR)

20 test aparılırsa, heç bir real fərq olmasa belə, təsadüfən ~1 test
"əhəmiyyətli" (p < 0.05) çıxacaq. Benjamini-Hochberg üsulu p-dəyərləri bu
riski nəzərə alaraq düzəldir.

### 7.2 Süzgəc 2 — effektin həcmi

**Bu, 10 milyon sətirlik datada ən vacib metodoloji məqamdır.**

Bu ölçüdə datada **istənilən** cüzi fərq statistik əhəmiyyətli çıxır. 1 qəpiklik
median fərqi də `p = 0.000` verəcək. Yəni p-dəyər tək başına **heç nə demir**.

Ona görə hər test əlavə olaraq **Cliff's delta** effekt həcmi tələb edir:

| |delta| | Şərh |
|---|---|
| < 0.15 | cüzi |
| 0.15 – 0.33 | kiçik |
| 0.33 – 0.47 | orta |
| > 0.47 | böyük |

Nəticə yalnız **həm** FDR-dən keçdikdə, **həm də** effekt praktiki həddi
aşdıqda "fərq var" kimi təqdim olunur.

### 7.3 Dairəvi məntiqdən qaçınma

Əvvəlki versiyada qiymət seqmentləri **satış məbləğinə** görə müqayisə edilirdi.
Bu tavtologiyadır: qruplar məhz vahid qiymətə görə qurulub, ona görə məbləğ
fərqi tərifə görə olmalıdır və nəticə heç nə öyrətmir. Yeni versiyada bu ölçüdə
müqayisə edilən göstərici **miqdardır** ("bahalı məhsullar daha az miqdarda
alınırmı?") — bu, mənalı iqtisadi sualdır.

---

## 8. Nəzarətsiz maşın öyrənməsi

### 8.1 İzolyasiya Meşəsi (mağaza anomaliyaları)

**Problem:** 4 136 mağazadan hansının davranışı qeyri-adidir? Heç kim onları
əl ilə etiketləməyib, ona görə nəzarətli (supervised) model qurmaq mümkün deyil.

**Üsul (Liu, Ting & Zhou, 2008):** təsadüfi bölmələrlə data parçalanır.
Anomal nöqtələr qalanlardan uzaqda olduğu üçün ağacda **tez təklənir**; normal
nöqtələr isə sıx yığında olduğuna görə dərinə gedir. Anomaliya skoru = nöqtənin
ağaclardakı orta dərinliyi.

**Girişlər (12 davranış göstəricisi):** ümumi gəlir, əməliyyat sayı, orta çek,
qiymət dağılımı (IQR/median), kateqoriya cəmlənməsi (HHI), həftəsonu payı,
gündəlik gəlirin qərarsızlığı, "məbləğ-miqdar" qeydlərinin payı, boş ad payı,
yuvarlaq qiymət payı, aktiv gün nisbəti, çeşid/əməliyyat nisbəti.

Göstəricilər qəsdən **miqyasdan az asılı** seçilib — böyük mağaza sırf böyük
olduğu üçün "anomal" sayılmamalıdır.

**"Niyə anomal?" izahı:** İzolyasiya Meşəsi skor verir, səbəb vermir. Səbəb
robust z-skorla əlavə olunur: mağazanın hansı göstəricisi populyasiyadan ən
çox fərqlənir.

### 8.2 k-means seqmentasiyası

Anomaliya "kim fərqlidir" sualına cavab verir. Seqmentasiya isə "mağazalar neçə
**tipə** bölünür" sualına. Qeyri-texniki istifadəçi üçün 4 136 mağaza
anlaşılmazdır; 4–5 davranış tipi dərhal başa düşüləndir.

**k avtomatik seçilir** — siluet (silhouette) əmsalı maksimumlaşdırılır. Bu,
"qoy 5 klaster olsun" deyib keçməkdən fərqli olaraq datanın öz strukturuna
əsaslanır. Dashboard seçim prosesini (hər k üçün siluet qiymətini) göstərir.

### 8.3 Qiymət anomaliyaları

Hər məhsul üçün bazar median qiyməti və MAD öyrənilir, sonra hər mağazanın
qiyməti robust z-skorla yoxlanılır.

**Həddin datadan gəlməsi vacibdir:** "qiymət 50 AZN-dən çox fərqlənirsə"
qaydası 2 manatlıq çörəkdə heç vaxt, 2 000 manatlıq televizorda isə həmişə
işləyərdi. Statistik hədd hər iki halda düzgün işləyir.

**Əlavə şərt:** ən azı 25% nisbi fərq. Statistik əhəmiyyət tək başına kifayət
deyil — fərq praktiki olaraq da əhəmiyyətli olmalıdır.

---

## 8A. Faktiki nəticələr (son icra)

### Aşkarlanan tapıntılar: 14 (2-si kritik)

| # | Ciddilik | Tapıntı |
|---|---|---|
| 1 | kritik | 20 gündə məlumat axını pozulub |
| 2 | kritik | 19 aprel tarixində toplu yükləmə |
| 3 | yüksək | Məbləğ «miqdar» sütununa yazılıb (1 141 sətir, 10.6 mln AZN) |
| 4 | yüksək | İzolyasiya Meşəsi 27 mağazanı işarələdi |
| 5 | yüksək | 885 mağaza–məhsul cütündə qiymət anomaliyası |
| 6 | yüksək | «Ən güclü gün Cümə» nəticəsi yanlışdır |
| 7 | yüksək | Mənfəət sütununun 94.3%-i boşdur |
| 8 | yüksək | Gəlirin 78.9%-i üçün region naməlumdur |
| 9 | yüksək | Proqnoz üçün cəmi 21 etibarlı gün var |
| 10 | orta | Mənfi mənfəətli satışlar |
| 11 | orta | 871 sətirdə mənfəət gəlirdən böyükdür |
| 12 | orta | 70 mağazanın rəqəm profili fərqlənir |
| 13 | aşağı | 22 212 sətirdə məhsul adı boş/simvoldur |
| 14 | məlumat | Gəlirin 80%-i 378 mağazadan gəlir |

Qiymətləndirilmiş maliyyə təsiri: **~101.6 mln AZN** (əsasən kəsinti günlərində
qeyd olunmamış satışlar).

### Modellərin yarışı — ümumi gündəlik gəlir

39 rolling-origin sınağı, 11 namizəd:

| Model | MASE | MAPE | Orta səhv (AZN) |
|---|---|---|---|
| **Ansambl (ən yaxşı 3)** | **1.032** | 15.4% | 628 371 |
| Son günlərin səviyyəsi | 1.035 | 15.6% | 629 886 |
| Loq-xətti (həftəsonu + trend) | 1.086 | 16.5% | 661 240 |
| ARIMA + həftəlik harmonika | 1.092 | 15.8% | 664 898 |
| Mövsümi sadəlövh *(etalon)* | 1.142 | 16.9% | 695 255 |
| ETS | 1.163 | 16.9% | 708 019 |
| Loq-xətti (yalnız həftə günü) | 1.277 | 18.1% | 777 331 |
| Loq-xətti (həftə günü + trend) | 1.337 | 19.6% | 813 566 |
| Həftə günü medianı | 1.344 | 19.2% | 818 160 |
| Robust xətti model | 1.355 | 19.7% | 824 788 |
| GAM | 1.528 | 21.9% | 930 228 |

**Bu cədvəlin ən vacib sətri qalib deyil — etalondur.** Qalib ansamblın MASE-i
1.03-dür, yəni **1-dən böyük**. Dashboard bunu gizlətmir: proqnozun
etibarlılığını avtomatik olaraq «aşağı» qeyd edir və istifadəçiyə proqnozu
planlaşdırma üçün əsas götürməməyi yazır.

Niyə belə oldu? Cəmi 21 müşahidə ilə həftəlik dövrü və trendi eyni anda
qiymətləndirmək mümkün deyil. Diqqətçəkən odur ki, **ən sadə modellər**
(son günlərin səviyyəsi) mürəkkəb modelləri (GAM, ARIMA) üstələdi — qısa
seriyada az parametrli model həmişə üstündür. Bu, model seçimini backtest-ə
tapşırmağın niyə doğru olduğunun birbaşa sübutudur: əgər «GAM daha müasirdir»
deyib onu seçsəydik, səhvimiz 48% çox olardı.

### Kateqoriya səviyyəsində proqnoz daha yaxşı işləyir

| Kateqoriya | Seçilmiş model | MASE |
|---|---|---|
| Məişət və Elektronika | Son günlərin səviyyəsi | **0.23** |
| Hobbi, İdman və Əyləncə | Ansambl | **0.29** |
| Səhiyyə və Tibb | Son günlərin səviyyəsi | **0.62** |
| Şəbəkə Supermarketlər | Ansambl | **0.78** |
| Yerli/Kiçik Marketlər | Loq-xətti (həftəsonu + trend) | 1.10 |

Dörd kateqoriyada MASE 1-dən xeyli kiçikdir — yəni həmin seriyalar üçün
proqnoz real dəyər verir. **Hər seriya üçün model AYRICA seçilir**; bir model
bütün seriyalara tətbiq edilsəydi, bu fərqlər itərdi.

### Nəzarətsiz öyrənmənin nəticələri

| Modul | Nəticə |
|---|---|
| Sabit panel | 2 299 mağaza |
| İzolyasiya Meşəsi | 2 800+ mağazadan 27-si kənar |
| k-means | k = 6 (siluet ilə avtomatik seçildi) |
| Rəqəm profili | 1 390 mağaza yoxlandı, FDR-dən sonra 70 şübhəli |
| Qiymət anomaliyası | 885 mağaza–məhsul cütü |

Klaster profili: gəlirin **80.4%-i** bir klasterdə (597 mağaza, «çox sabit
gündəlik gəlir») cəmlənib.

### Hipotez testləri: 19 test, FDR-dən sonra 13 əhəmiyyətli

Ən güclü nəticələr:

- **Çəki ilə satış ↔ Xidmət/Maliyyə:** median 6.00 AZN ↔ 28.86 AZN,
  Cliff's delta = −0.73 (**böyük** effekt).
- **Ədədlə satış ↔ Xidmət/Maliyyə:** 6.30 ↔ 28.86 AZN, delta = −0.66 (böyük).
- **Qiymət ↔ miqdar:** Spearman rho = **−0.44** (orta effekt). Yəni qiymət
  artdıqca alınan miqdar azalır — datadan çıxan real tələb əyrisi siqnalı.
- **Qiymət seqmentləri ↔ miqdar:** 0–5 AZN seqmentində median 2.00 ədəd/kq,
  5–20 AZN seqmentində 2.00, delta = 0.45 (orta).

Qalan 6 test FDR və ya effekt həcmi süzgəcindən keçmədi və «fərq tapılmadı»
kimi təqdim olunur — bu, uğursuzluq deyil, dürüstlükdür.


---

## 9. Əvvəlki versiya ilə müqayisə

| Aspekt | Əvvəlki | İndiki |
|---|---|---|
| Anomaliya | Əl ilə yazılmış hədlər (`skor > 3.5`, `unit_price <= 1.02 & qnt >= 1000`) | 6 üsul, hədlər nəzəriyyədən və ya datadan |
| Mağaza analizi | Yoxdur | İzolyasiya Meşəsi + k-means + rəqəm profili |
| Proqnoz modeli | 5 namizəd, `auto.arima(seasonal = FALSE)` — həftəlik dövr nəzərə alınmır | 11 namizəd, həftəlik dövr 6 modeldə açıq verilir |
| Model seçimi | MAE (miqyasdan asılı) | MASE (miqyasdan asılı deyil, 1 ilə müqayisə olunur) |
| Boş günlər | Xətti interpolyasiya ilə doldurulur, sonra ARIMA | Reqressiya modelləri boşluqlarla təbii işləyir |
| Proqnoz intervalı | Modelin nəzəri intervalı | Backtest-dəki faktiki səhvlərin kvantilləri |
| Hipotezlər | 8 sabit sual, yalnız p-dəyər | Avtomatik yaradılır, FDR + effekt həcmi |
| Dairəvi məntiq | Qiymət seqmenti × məbləğ (tavtologiya) | Qiymət seqmenti × miqdar |
| `rec_id` | "Qəbz nömrəsi" kimi təqdim olunur | Sətir nömrəsi olduğu açıq yazılır |
| Miqdar | "Məbləğ-miqdar" sətirləri toplanır | Avtomatik tanınır və çıxarılır |
| Açılış ekranı | Statistik cədvəllər | AI-nin yazdığı, sıralanmış tapıntılar |
| Kod | 447 sətir sıxılmış tək fayl | 7 modul, sənədləşdirilmiş |

---

## 10. Məhdudiyyətlər — açıq siyahı

1. **Qısa dövr.** 43 təqvim günü, cəmi 21 etibarlı gün. Mövsümi (aylıq, illik)
   təhlil mümkün deyil.
2. **Mənfəət məlumatı.** 94.3% boş və kateqoriyalar arasında qeyri-bərabər.
   Mənfəət əsaslı nəticələr ümumiləşdirilə bilməz.
3. **Region örtüyü.** Gəlirin 74%-i "Digər" regionundadır.
4. **Qəbz anlayışı yoxdur.** Səbət/çarpaz satış təhlili mümkün deyil.
5. **Mağaza adları.** Bəziləri qrup adıdır, tək nöqtə deyil.
6. **Örtük ikililiyi.** "Məlumat gəlmədi" ilə "mağaza bağlı idi" datadan
   ayrıla bilmir. Panel üsulu bunu azaldır, tamamilə həll etmir.
7. **Səbəb-nəticə.** Bütün testlər **əlaqə** göstərir, **səbəb** yox.

---

## 11. Tövsiyələr

**Məlumat infrastrukturu (ən yüksək prioritet)**
1. Kassa məlumat ötürmə sistemində monitorinq qurulsun — gündəlik örtük 90%-dən
   aşağı düşəndə avtomatik xəbərdarlıq.
2. Toplu yükləmələr real satış tarixi ilə yazılsın, yükləmə tarixi ilə yox.
3. Qəbz nömrəsi üçün ayrıca sahə əlavə edilsin — səbət təhlilinin açarı budur.

**Qeydiyyat keyfiyyəti**
4. "Xidmət / avans" əməliyyatları üçün ayrıca qeyd tipi yaradılsın ki, məbləğ
   miqdar sütununa yazılmasın.
5. Mağaza kartoçkalarında ünvan sahəsi icbari edilsin.
6. Məhsul adı üçün icbari sahə tətbiq edilsin.
7. Mənfəət hesablama düsturu yoxlanılsın (mənfəət > gəlir halları).

**Analitik istifadə**
8. Həftə günü müqayisələrində mütləq təmizlənmiş göstəricidən istifadə edilsin.
9. Proqnoz dəqiq rəqəm kimi deyil, aralıq kimi oxunsun.
10. İzolyasiya Meşəsinin işarələdiyi mağazalar və qiymət anomaliyaları əl ilə
    yoxlanılsın — model başlanğıc nöqtəsi verir, son qərarı insan verir.
