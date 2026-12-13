# =====================================================================
# 02_fetch_worldbank.R
# Məqsəd : Azərbaycan üçün illik inflyasiya və ÜDM artımını Dünya Bankından çəkmək
# Mənbə  : World Bank Open Data (WDI paketi vasitəsilə)
# Göstəricilər:
#   FP.CPI.TOTL.ZG    - İstehlak qiymətləri inflyasiyası (illik, %)
#   NY.GDP.MKTP.KD.ZG - ÜDM artımı (illik, %)
# Çıxış  : data/raw/worldbank.csv
# =====================================================================

install.packages(setdiff(c("WDI", "dplyr", "readr", "here"),
                         rownames(installed.packages())))   # çatışan paketləri quraşdır
library(WDI); library(dplyr); library(readr); library(here)

# 1) Datanı çək (Azərbaycan = "AZ", 2000-dən bu günə)
wb <- WDI(
  country   = "AZ",
  indicator = c(inflyasiya = "FP.CPI.TOTL.ZG",     # sol tərəf = bizim verdiyimiz ad
                gdp_artim  = "NY.GDP.MKTP.KD.ZG"),
  start     = 2000,
  end       = as.integer(format(Sys.Date(), "%Y"))
)

# 2) Lazım olan sütunları saxla və il üzrə sırala
wb <- wb |>
  select(il = year, inflyasiya, gdp_artim) |>
  arrange(il)

# 3) Xam data kimi yadda saxla
write_csv(wb, here("data", "raw", "worldbank.csv"))

message("Hazırdır: ", nrow(wb), " sətir, illər: ", min(wb$il), "-", max(wb$il))