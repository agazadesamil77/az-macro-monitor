# =====================================================================
# 01_fetch_brent.R
# Məqsəd : Brent xam neftinin gündəlik qiymətini FRED-dən çəkmək
# Mənbə  : FRED, seriya DCOILBRENTEU (ABŞ Enerji İnformasiya İdarəsi)
# Çıxış  : data/raw/brent.csv
# =====================================================================

install.packages(setdiff(c("fredr", "dplyr", "readr", "here"),
                         rownames(installed.packages())))   # çatışan paketləri quraşdır
library(fredr); library(dplyr); library(readr); library(here)

# 1) Açarı yoxla və qoş
api_key <- Sys.getenv("FRED_API_KEY")
stopifnot("FRED_API_KEY tapılmadı (.Renviron-u yoxlayın)" = nzchar(api_key))
fredr_set_key(api_key)

# 2) Datanı çək (2015-dən bu günə qədər)
brent <- fredr(
  series_id         = "DCOILBRENTEU",
  observation_start = as.Date("2015-01-01")
) |>
  select(tarix = date, brent_usd = value)       # yalnız lazım olan 2 sütun

# 3) Xam data kimi yadda saxla (toxunulmaz)
write_csv(brent, here("data", "raw", "brent.csv"))

message("Hazırdır: ", nrow(brent), " sətir, son tarix: ", max(brent$tarix))

