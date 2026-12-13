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

# --- Zaman seriyası: inflyasiya və 4 "sürücü" dəyişən -------------
adlar <- c(cpi_umumi_yoy      = "Inflyasiya (ümumi, YoY %)",
           brent_usd_yoy      = "Brent (USD, YoY %)",
           azn_per_eur_yoy    = "EUR/AZN (YoY %)",
           azn_per_try_yoy    = "TRY/AZN (YoY %)",
           azn_per_rub_yoy    = "RUB/AZN (YoY %)")

p_seriya <- monitor |>
  filter(ay >= as.Date("2020-01-01"), ay <= as.Date("2025-12-01")) |>
  select(ay, all_of(names(adlar))) |>
  pivot_longer(-ay, names_to = "gosterici", values_to = "deyer") |>
  mutate(gosterici = factor(adlar[gosterici], levels = adlar)) |>   # panelləri sıraya sal
  ggplot(aes(ay, deyer)) +
  geom_hline(yintercept = 0, color = "grey70") +
  geom_line(color = "#2C7FB8", linewidth = 0.8) +
  facet_wrap(~ gosterici, ncol = 1, scales = "free_y") +
  labs(title = "İnflyasiya və onu izah edə biləcək göstəricilər",
       subtitle = "İllik dəyişmə (%), 2020-2025",
       x = NULL, y = NULL,
       caption = "Mənbə: Statistika Komitəsi, Mərkəzi Bank, FRED (EIA)") +
  theme_minimal(base_size = 12) +
  theme(strip.text = element_text(face = "bold", hjust = 0))

p_seriya
ggsave(here("outputs", "01_zaman_seriyasi.png"), p_seriya, width = 8, height = 10, dpi = 200, bg = "white")