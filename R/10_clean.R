# =====================================================================
# 10_clean.R
# Məqsəd : Brent, məzənnə və CPI datasını aylıq tək cədvəldə birləşdirmək
# Giriş  : data/raw/brent.csv, data/raw/cbar_mezenne.csv, data/clean/cpi_ayliq.csv
# Çıxış  : data/clean/monitor_ayliq.csv
# =====================================================================

install.packages(setdiff(c("dplyr", "tidyr", "readr", "lubridate", "stringr", "here"),
                         rownames(installed.packages())))
library(dplyr); library(tidyr); library(readr)
library(lubridate); library(stringr); library(here)

# --- 1) Brent: gündəlikdən aylıq ortalamaya ---------------------------
brent_ay <- read_csv(here("data", "raw", "brent.csv"), show_col_types = FALSE) |>
  mutate(ay = floor_date(tarix, "month")) |>
  group_by(ay) |>
  summarise(
    brent_gun = sum(!is.na(brent_usd)),                 # neçə gün data var (bayramlar NA idi)
    brent_usd = mean(brent_usd, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(brent_usd = if_else(brent_gun == 0, NA_real_, brent_usd))

# --- 2) Məzənnə: uzun formadan geniş formaya --------------------------
fx_ay <- read_csv(here("data", "raw", "cbar_mezenne.csv"), show_col_types = FALSE) |>
  mutate(ay = floor_date(tarix, "month")) |>
  select(ay, kod, azn_per_vahid) |>
  pivot_wider(names_from = kod, values_from = azn_per_vahid,
              names_prefix = "azn_per_") |>
  rename_with(str_to_lower)                              # azn_per_usd, azn_per_eur, ...

# --- 3) CPI (Addım 6-da hazırladığımız fayl) --------------------------
cpi_ay <- read_csv(here("data", "clean", "cpi_ayliq.csv"), show_col_types = FALSE) |>
  rename(ay = tarix) |>
  rename_with(\(x) paste0("cpi_", x), .cols = -ay)       # cpi_umumi, cpi_umumi_yoy, ...

# --- 4) Birləşdir və aylar arasında boşluq olmasın --------------------
monitor <- full_join(brent_ay, fx_ay, by = "ay") |>
  complete(ay = seq(min(ay), max(ay), by = "month")) |>  # çatışmayan ayı boş sətir kimi əlavə et
  arrange(ay) |>
  left_join(cpi_ay, by = "ay") |>
  mutate(across(c(brent_usd, azn_per_eur, azn_per_try, azn_per_rub),
                \(x) (x / lag(x, 12) - 1) * 100,         # illik dəyişmə, %
                .names = "{.col}_yoy"))

# --- 5) Yoxlamalar ----------------------------------------------------
stopifnot("Təkrar aylar var!" = !anyDuplicated(monitor$ay))

write_csv(monitor, here("data", "clean", "monitor_ayliq.csv"))
message("Hazırdır: ", nrow(monitor), " ay, ", min(monitor$ay), " → ", max(monitor$ay))