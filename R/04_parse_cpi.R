# =====================================================================
# 04_parse_cpi.R
# Məqsəd : Statistika Komitəsinin Excel faylından aylıq CPI indeksini
#          çıxarmaq və aylıq (MoM) / illik (YoY) dəyişməni hesablamaq
# Mənbə  : stat.gov.az, "Years and months" cədvəli
# Çıxış  : data/clean/cpi_ayliq.csv
# =====================================================================

install.packages(setdiff(c("readxl", "dplyr", "tidyr", "stringr", "purrr", "readr", "lubridate", "here"),
                         rownames(installed.packages())))
library(readxl); library(dplyr); library(tidyr); library(stringr)
library(purrr); library(readr); library(lubridate); library(here)

fayl <- here("data", "raw", "001_2en.xlsx")      # lazım olsa 001_2en.xlsx ilə əvəz edin
excel_sheets(fayl)                               # vərəqlərin adlarına baxın
vereq <- 1                                       # "Years and months" cədvəli başqa vərəqdədirsə dəyişin

romanlar <- c("I", "II", "III", "IV", "V", "VI", "VII", "VIII", "IX", "X", "XI", "XII")

# 1) Hər şeyi mətn kimi oxu (Excel-in tip təxminlərinə güvənmirik)
raw <- read_excel(fayl, sheet = vereq, col_names = FALSE, col_types = "text")

# 2) Aylar (I, II, ...) hansı sütundadır? Ən çox Roma rəqəmi olan sütun
etiket_sutun <- which.max(map_int(raw, \(s) sum(str_trim(s) %in% romanlar, na.rm = TRUE)))

# 3) Etiket sütunu + yanındakı 4 dəyər sütunu
d <- tibble(
  etiket      = str_trim(raw[[etiket_sutun]]),
  umumi       = suppressWarnings(as.numeric(raw[[etiket_sutun + 1]])),
  erzaq       = suppressWarnings(as.numeric(raw[[etiket_sutun + 2]])),
  qeyri_erzaq = suppressWarnings(as.numeric(raw[[etiket_sutun + 3]])),
  xidmet      = suppressWarnings(as.numeric(raw[[etiket_sutun + 4]]))
)

# 4) Yalnız "Years and months" cədvəlindən sonrakı hissəni götür
bas <- which(str_detect(d$etiket, "Years and months"))[1]
stopifnot("'Years and months' sətri tapılmadı" = !is.na(bas))
d <- d[(bas + 1):nrow(d), ]

# 5) İli aşağıya doğru doldur, sonra yalnız ay sətirlərini saxla
cpi <- d |>
  mutate(il = if_else(str_detect(etiket, "^\\d{4}$"), as.integer(etiket), NA_integer_)) |>
  fill(il, .direction = "down") |>
  filter(etiket %in% romanlar) |>
  mutate(ay_no = match(etiket, romanlar),
         tarix = make_date(il, ay_no, 1)) |>
  select(tarix, umumi, erzaq, qeyri_erzaq, xidmet) |>
  arrange(tarix)

# 6) Aylıq (MoM) və illik (YoY) dəyişmə, faizlə
cpi <- cpi |>
  mutate(across(c(umumi, erzaq, qeyri_erzaq, xidmet),
                list(mom = \(x) (x / lag(x) - 1) * 100,
                     yoy = \(x) (x / lag(x, 12) - 1) * 100),
                .names = "{.col}_{.fn}"))

write_csv(cpi, here("data", "clean", "cpi_ayliq.csv"))
message("Hazırdır: ", nrow(cpi), " ay, ", min(cpi$tarix), " → ", max(cpi$tarix))