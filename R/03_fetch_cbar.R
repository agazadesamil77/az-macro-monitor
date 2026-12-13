# =====================================================================
# 03_fetch_cbar.R
# Məqsəd : Azərbaycan Mərkəzi Bankının rəsmi məzənnələrini çəkmək
# Mənbə  : cbar.az/currencies/GG.AA.İİİİ.xml (hər gün üçün ayrı XML)
# Çıxış  : data/raw/cbar_mezenne.csv
# Qeyd   : Hər ayın 15-i (A variantı). Nominal nəzərə alınır.
# =====================================================================

install.packages(setdiff(c("httr2", "xml2", "dplyr", "purrr", "readr", "here", "lubridate"),
                         rownames(installed.packages())))
library(httr2); library(xml2); library(dplyr); library(purrr)
library(readr); library(here); library(lubridate)

valyutalar <- c("USD", "EUR", "TRY", "RUB")      # maraqlandığımız valyutalar

# --- Bir tarix üçün məzənnələri çəkən funksiya ------------------------
cek_mezenne <- function(tarix) {
  url <- paste0("https://www.cbar.az/currencies/", format(tarix, "%d.%m.%Y"), ".xml")
  
  # Sorğu göndər. Fayl yoxdursa (bayram və s.) xəta verir, onu aşağıda tuturuq
  metn <- request(url) |>
    req_user_agent("az-macro-monitor (portfolio layihəsi)") |>   # kim olduğumuzu bildiririk
    req_retry(max_tries = 2) |>
    req_perform() |>
    resp_body_string(encoding = "UTF-8")
  
  sened <- read_xml(metn)
  dugumler <- xml_find_all(sened, ".//Valute")           # bütün valyuta düyünləri
  
  tibble(
    tarix       = tarix,
    kod         = xml_attr(dugumler, "Code"),
    nominal_txt = xml_text(xml_find_first(dugumler, "./Nominal")),
    deyer       = as.numeric(xml_text(xml_find_first(dugumler, "./Value")))
  ) |>
    filter(kod %in% valyutalar) |>
    mutate(
      nominal      = parse_number(nominal_txt),          # "1" → 1, "100" → 100
      azn_per_vahid = deyer / nominal                    # 1 vahid xarici valyuta neçə AZN
    ) |>
    select(tarix, kod, nominal, deyer, azn_per_vahid)
}

# --- Hər ay üçün məzənnəni çək -------------------------------------
# Aylar: 2015-01-01-dən cari aya qədər
aylar <- seq(as.Date("2015-01-01"), floor_date(Sys.Date(), "month"), by = "month")

# Bir ay üçün: əvvəlcə 15-ni yoxla; fayl yoxdursa 14, 16, 13, 17-ni sına
cek_ay <- function(ay_baslangic) {
  namizedler <- ay_baslangic + c(14, 13, 15, 12, 16)    # 15-i, 14-ü, 16-sı, 13-ü, 17-si
  namizedler <- namizedler[namizedler < Sys.Date()]      # gələcək tarixləri atırıq
  
  for (i in seq_along(namizedler)) {
    netice <- tryCatch(cek_mezenne(namizedler[i]), error = function(e) NULL)
    Sys.sleep(0.3)                                       # saytı yormamaq üçün kiçik fasilə
    if (!is.null(netice) && nrow(netice) > 0) return(netice)
  }
  NULL                                                   # heç bir gün tapılmadı
}

neticeler <- map(seq_along(aylar), \(i) {
  message("Çəkilir: ", format(aylar[i], "%Y-%m"))
  cek_ay(aylar[i])
})

mezenne <- list_rbind(neticeler)                         # NULL-lar avtomatik atılır

# --- Yadda saxla və hesabat ----------------------------------------
write_csv(mezenne, here("data", "raw", "cbar_mezenne.csv"))

eksik <- aylar[map_lgl(neticeler, is.null)]
message("Hazırdır: ", nrow(mezenne), " sətir. Tapılmayan aylar: ", length(eksik))
if (length(eksik) > 0) message("Tapılmayan: ", paste(format(eksik, "%Y-%m"), collapse = ", "))

