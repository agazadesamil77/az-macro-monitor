# Azərbaycan makroiqtisadi monitoru

**[Canlı dashboard-a bax](https://HESAB_ADINIZ.shinyapps.io/az-macro-monitor/)**

Neft qiyməti və valyuta məzənnələri Azərbaycanda inflyasiyadan **neçə ay əvvəl** hərəkət edir?

Bu layihə Brent neftinin qiymətini, Mərkəzi Bankın rəsmi məzənnələrini və Statistika Komitəsinin
aylıq istehlak qiymətləri indeksini bir araya gətirir, gecikməli əlaqəni araşdırır və nəticəni
interaktiv dashboard-da göstərir.
**Texnologiyalar:** R, tidyverse, ggplot2, Shiny, bslib, plotly, renv, Git/GitHub

## Əsas tapıntılar (2020-2025)

1. **Neft.** Neftin illik qiymət dəyişməsi inflyasiya ilə təxminən **7 ay gecikmə** ilə birgə hərəkət edir.
   İlkin üsulda birgə hərəkət dərəcəsi (r) ≈ 0.75, ortaq trend çıxarıldıqdan sonra r ≈ 0.4.
2. **Avro/manat.** 4 ay gecikmə ilə **əks istiqamətdə** uyğun gəlir (r ≈ −0.5). Bu əlaqə neft təsirindən
   müstəqildir (ikisi arasında r ≈ −0.13). Səbəbini izah edə bilmirəm.
3. **Rubl və lirə.** Rubl üçün orta müsbət (r ≈ 0.4), lirə üçün zəif əlaqə. Dollar bağlı olduğu üçün (1.70 ₼)
   analizə daxil edilməyib.

![İnflyasiya və göstəricilər](outputs/01_zaman_seriyasi.png)
![Gecikmə xəritəsi](outputs/02_gecikme_xeritesi.png)

> **Əlaqə səbəb demək deyil.** Bu, birgə hərəkətin ölçüsüdür, səbəb-nəticə sübutu deyil.

## Yoxlamalar

- **İki alt dövr:** 2020-2022 (ən güclü gecikmə 7 ay, r = 0.76) və 2023-2025 (10 ay, r = 0.94).
  Əlaqə hər ikisində müsbətdir.
- **Trend çıxarılmış variant:** hər iki seriyanın 3 aylıq dəyişmələri götürüldü. Əlaqə zəifləsə də qalır
  (7 ay, r = 0.41), yəni ilkin rəqəmlərin bir hissəsi ortaq trenddən gəlirmiş.
- **Mənbə ilə uyğunluq:** hesabladığım aylıq və illik inflyasiya dəyişməsi (noyabr 2024: 0.73% və 4.37%)
  Statistika Komitəsinin press-relizi ilə (0.7% və 4.4%) uyğun gəlir.
  
  ![Trend çıxarıldıqdan sonra gecikmə əlaqəsi](outputs/06_trend_cixarilmis.png)

## Məhdudiyyətlər

- Səbəb-nəticə sübutu deyil.
- Nümunə 72 aydır və COVID, 2022-ci il kimi qeyri-adi dövrləri əhatə edir.
- 2021-ci ildəki neft sıçrayışı **baza effektidir** (2020-ci ilin aprelində Brent 18.4 dollar idi).
- Gecikmə 0-12 ay arasından seçilib, ona görə ən yüksək korrelyasiya bir qədər şişmiş ola bilər.
- İnflyasiya datası mənbə faylında 2025-ci ilin dekabrında bitir.
- Məzənnə hər ayın 15-nin dəyəridir (aylıq ortalama deyil). Cari ay üçün Brent ortalaması natamamdır.
- Aylıq inflyasiya yalnız 2019-dan mövcuddur, illik dəyişmə 2020-dən hesablanır.

## Data mənbələri

| Göstərici | Mənbə | Tezlik |
|---|---|---|
| Brent neftinin qiyməti | [FRED, DCOILBRENTEU](https://fred.stlouisfed.org/series/DCOILBRENTEU) (ABŞ Enerji İnformasiya İdarəsi) | Gündəlik |
| Rəsmi məzənnələr | Azərbaycan Mərkəzi Bankı (cbar.az, hər gün üçün ayrı XML) | Gündəlik, ayda bir gün |
| İstehlak qiymətləri indeksi | [Azərbaycan Dövlət Statistika Komitəsi](https://www.stat.gov.az/source/price_tarif/?lang=en), cədvəl 1.2 (2010=100) | Aylıq |
| İllik inflyasiya və ÜDM artımı | Dünya Bankı (WDI) | İllik |

Bütün data açıq mənbələrdən götürülüb və hüquqları mənbə təşkilatlarına məxsusdur. Bu repozitoriyada yalnız
təhlil kodu və emal olunmuş aylıq cədvəl var.

## Layihənin quruluşu

```
az-macro-monitor/
├── R/                  # skriptlər (data çəkmə, təmizləmə, analiz)
├── data/raw/           # xam data (toxunulmaz)
├── data/clean/         # təmizlənmiş data
├── outputs/            # qrafiklər
├── app/                # Shiny dashboard
└── renv.lock           # paket versiyaları
```

## Necə işlətmək

1. Layihəni klonlayın və RStudio-da `az-macro-monitor.Rproj` faylını açın.
2. `renv::restore()` ilə paketləri qurun.
3. FRED üçün pulsuz API açarı alın və layihənin `.Renviron` faylına yazın: `FRED_API_KEY=...`
4. Statistika Komitəsindən `001_2en.xlsx` faylını yükləyib `data/raw/` qovluğuna qoyun
   ([səhifə](https://www.stat.gov.az/source/price_tarif/?lang=en)).
5. Skriptləri ardıcıl işlədin: `R/01_fetch_brent.R`, `02_fetch_worldbank.R`, `03_fetch_cbar.R`,
   `04_parse_cpi.R`, `10_clean.R`, `20_analiz.R`.
6. Dashboard: `shiny::runApp("app")`.

## Müəllif

**Şamil Ağazadə**, data analitik
[LinkedIn](https://www.linkedin.com/in/shamil-aghazada-81095543b/) · 
[E-poçt](mailto:aghazadashamil7@gmail.com)


