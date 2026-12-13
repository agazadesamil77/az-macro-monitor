# =====================================================================
# 20_analiz.R
# Sual: Brent və tərəfdaş valyutaları inflyasiyadan neçə ay əvvəl hərəkət edir?
# Giriş: data/clean/monitor_ayliq.csv
# =====================================================================

install.packages(setdiff(c("dplyr", "tidyr", "purrr", "readr", "ggplot2", "scales", "here"),
                         rownames(installed.packages())))
library(dplyr); library(tidyr); library(purrr); library(readr)
library(ggplot2); library(scales); library(here)

monitor <- read_csv(here("data", "clean", "monitor_ayliq.csv"), show_col_types = FALSE) |>
  arrange(ay)

# --- Zaman seriyası: inflyasiya və 4 "amil" dəyişən -------------
adlar <- c(cpi_umumi_yoy   = "Inflyasiya",
           brent_usd_yoy   = "Brent neftinin qiyməti",
           azn_per_eur_yoy = "1 avronun manat qiyməti",
           azn_per_try_yoy = "1 lirənin manat qiyməti",
           azn_per_rub_yoy = "1 rublun manat qiyməti")

p_seriya <- monitor |>
  filter(ay >= as.Date("2020-01-01"), ay <= as.Date("2025-12-01")) |>
  select(ay, all_of(names(adlar))) |>
  pivot_longer(-ay, names_to = "gosterici", values_to = "deyer") |>
  mutate(gosterici = factor(adlar[gosterici], levels = adlar)) |>   # panelləri sıraya sal
  ggplot(aes(ay, deyer)) +
  geom_hline(yintercept = 0, color = "grey70") +
  geom_line(color = "#2C7FB8", linewidth = 0.8) +
  facet_wrap(~ gosterici, ncol = 1, scales = "free_y") +
  labs(title    = str_wrap("Inflyasiya və onu izah edə biləcək göstəricilər", 45),
       subtitle = str_wrap("Hər göstəricinin əvvəlki ilin eyni ayı ilə müqayisədə dəyişməsi, %. Mənfi dəyər: göstərici ucuzlaşıb.", 70),
       x = NULL, y = NULL,
       caption = "Mənbə: Statistika Komitəsi, Mərkəzi Bank, FRED (EIA)") +
  theme_minimal(base_size = 12) +
  theme(strip.text = element_text(face = "bold", hjust = 0))

p_seriya
ggsave(here("outputs", "01_zaman_seriyasi.png"), p_seriya, width = 8, height = 10, dpi = 200, bg = "white")

# --- Gecikməli korrelyasiya: amil (t-k) və inflyasiya (t) -------
amiller <- c("brent_usd_yoy", "azn_per_eur_yoy", "azn_per_try_yoy", "azn_per_rub_yoy")

gecikme <- expand_grid(amil = amiller, lag = 0:12) |>
  mutate(
    r = map2_dbl(amil, lag, \(s, k)
                 cor(monitor$cpi_umumi_yoy, lag(monitor[[s]], k), use = "complete.obs")),
    n = map2_int(amil, lag, \(s, k)
                 sum(complete.cases(monitor$cpi_umumi_yoy, lag(monitor[[s]], k))))
  )

# Hər amil üçün ən güclü gecikmə
en_guclu <- gecikme |>
  group_by(amil) |>
  slice_max(abs(r), n = 1) |>
  ungroup()
print(en_guclu)

p_isti <- gecikme |>
  mutate(amil = recode(amil,
                        brent_usd_yoy = "Brent (USD)", azn_per_eur_yoy = "EUR/AZN",
                        azn_per_try_yoy = "TRY/AZN", azn_per_rub_yoy = "RUB/AZN")) |>
  ggplot(aes(lag, amil, fill = r)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(r, 2)), size = 3) +
  scale_fill_gradient2(low = "#B2182B", mid = "white", high = "#2166AC",
                       limits = c(-1, 1), name = "Korrelyasiya") +
  scale_x_continuous(breaks = 0:12) +
  labs(title    = "Hansı göstərici inflyasiyadan neçə ay əvvəl hərəkət edir?",
       subtitle = "Hər xana: göstəricinin illik dəyişməsi ilə inflyasiyanın birgə hərəkət dərəcəsi (+1 tam birgə, 0 əlaqə yoxdur, −1 əks)",
       x = "Göstəricinin dəyişməsindən neçə ay sonra inflyasiyaya baxırıq",
       y = NULL) +
  theme_minimal(base_size = 12)

p_isti
ggsave(here("outputs", "02_gecikme_xeritesi.png"), p_isti, width = 9, height = 4, dpi = 200, bg = "white")

library(lubridate)

# --- (a) Nəticə hər iki dövrdə eyni qalırmı? ------------------------
dovr_neticesi <- expand_grid(dovr = c("2020-2022", "2023-2025"), lag = 0:12) |>
  mutate(r = map2_dbl(dovr, lag, \(d, k) {
    pencere <- if (d == "2020-2022") monitor$ay <= as.Date("2022-12-01")
    else monitor$ay >= as.Date("2023-01-01")
    x <- lag(monitor$brent_usd_yoy, k)                     # Brent-i k ay geriyə çək
    cor(monitor$cpi_umumi_yoy[pencere], x[pencere], use = "complete.obs")
  }))

# Hər dövrdə ən güclü gecikmə
dovr_neticesi |> group_by(dovr) |> slice_max(abs(r), n = 1) |> ungroup() |> print()

p_dovr <- ggplot(dovr_neticesi, aes(lag, r, color = dovr)) +
  geom_hline(yintercept = 0, color = "grey50") +
  geom_line(linewidth = 1) + geom_point() +
  scale_x_continuous(breaks = 0:12) +
  labs(title = "Neft və inflyasiya arasındakı əlaqə iki dövrdə eynidirmi?",
       subtitle = "Hər xətt bir dövr üçün: gecikməyə görə birgə hərəkət dərəcəsi",
       x = "Gecikmə (ay)", y = "Birgə hərəkət dərəcəsi", color = "Dövr") +
  theme_minimal(base_size = 12)
p_dovr
ggsave(here("outputs", "04_dovrler.png"), p_dovr, width = 8, height = 5, dpi = 200, bg = "white")

# --- (b) Nöqtə qrafiki: 8 ay əvvəlki Brent dəyişməsi və indiki inflyasiya ---
p_nokte <- monitor |>
  mutate(brent_8_ay_evvel = lag(brent_usd_yoy, 8)) |>
  filter(!is.na(cpi_umumi_yoy), !is.na(brent_8_ay_evvel)) |>
  ggplot(aes(brent_8_ay_evvel, cpi_umumi_yoy, color = year(ay))) +
  geom_point(size = 2.5) +
  scale_color_viridis_c(name = "İl", breaks = 2020:2025) +
  labs(title = "Hər nöqtə bir aydır",
       subtitle = "X: 8 ay əvvəlki neft qiyməti dəyişməsi (%). Y: həmin ayın inflyasiyası (%)",
       x = "Brent-in illik dəyişməsi, 8 ay əvvəl (%)", y = "Inflyasiya (%)") +
  theme_minimal(base_size = 12)
p_nokte
ggsave(here("outputs", "05_nokte.png"), p_nokte, width = 8, height = 5, dpi = 200, bg = "white")

# --- (c) Trendi çıxar: 3 aylıq dəyişmələrin dəyişməsi ----------------
# İdeya: hər iki seriyadan "yavaş trendi" çıxarırıq, yalnız qısa dalğalanmalar qalır
monitor_d <- monitor |>
  mutate(cpi_d   = cpi_umumi_yoy - lag(cpi_umumi_yoy, 3),
         brent_d = brent_usd_yoy - lag(brent_usd_yoy, 3))

fark_neticesi <- tibble(lag = 0:12) |>
  mutate(r = map_dbl(lag, \(k)
                     cor(monitor_d$cpi_d, lag(monitor_d$brent_d, k), use = "complete.obs")))

print(fark_neticesi, n = 13)

p_fark <- ggplot(fark_neticesi, aes(lag, r)) +
  geom_hline(yintercept = 0, color = "grey50") +
  geom_col(fill = "#2C7FB8", width = 0.7) +
  scale_x_continuous(breaks = 0:12) +
  scale_y_continuous(limits = c(-1, 1)) +
  labs(title = "Trend çıxarıldıqdan sonra da əlaqə qalırmı?",
       subtitle = str_wrap("Hər iki göstəricinin 3 aylıq dəyişmələri götürülüb. Yavaş ortaq trend çıxarılıb, yalnız qısa dalğalanmalar qalıb.", 80),
       x = "Gecikmə (ay)", y = "Birgə hərəkət dərəcəsi") +
  theme_minimal(base_size = 12)
p_fark
ggsave(here("outputs", "06_trend_cixarilmis.png"), p_fark, width = 8, height = 5, dpi = 200, bg = "white")

# 2020-ci ilin ən aşağı Brent qiyməti (baza effekti yoxlaması)
monitor |> filter(year(ay) == 2020) |> slice_min(brent_usd, n = 1) |> select(ay, brent_usd)


fark_hamisi <- expand_grid(amil = amiller, lag = 0:12) |>
  mutate(r = map2_dbl(amil, lag, \(a, k) {
    x <- monitor[[a]] - lag(monitor[[a]], 3)            # amilin 3 aylıq dəyişməsi
    cor(monitor_d$cpi_d, lag(x, k), use = "complete.obs")
  }))

fark_hamisi |> group_by(amil) |> slice_max(abs(r), n = 1) |> ungroup()

# --- (d) Brent və avro bir-birini izah edirmi? ------------------------
monitor_d <- monitor_d |>
  mutate(eur_d = azn_per_eur_yoy - lag(azn_per_eur_yoy, 3))

# 1) Bu iki göstərici bir-biri ilə əlaqəlidirmi? (gecikməsiz)
cor(monitor_d$brent_d, monitor_d$eur_d, use = "complete.obs")

# 2) İkisi birlikdə: standartlaşdırılmış (müqayisə oluna bilən) əmsallar
model_df <- monitor_d |>
  transmute(ay, cpi_d, brent_7 = lag(brent_d, 7), eur_4 = lag(eur_d, 4)) |>
  drop_na() |>
  mutate(across(-ay, \(x) as.numeric(scale(x))))

nrow(model_df)
fit <- lm(cpi_d ~ brent_7 + eur_4, data = model_df)
round(summary(fit)$coefficients[, "Estimate"], 3)