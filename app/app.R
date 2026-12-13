# =====================================================================
# app.R: Azərbaycan makroiqtisadi monitoru (2-ci versiya)
# Data  : monitor_ayliq.csv (bu qovluqda)
# Qeyd  : "Run App" düyməsi və ya shiny::runApp(here::here("app")) ilə işlədin
# =====================================================================

library(shiny)
library(bslib)
library(dplyr)
library(readr)
library(ggplot2)
library(scales)
library(plotly)

# --- Data (tətbiq açılanda bir dəfə oxunur) --------------------------
monitor <- read_csv("monitor_ayliq.csv", show_col_types = FALSE) |> arrange(ay)

gostericiler <- c(
  "İnflyasiya (ümumi)"      = "cpi_umumi_yoy",
  "Brent neftinin qiyməti"  = "brent_usd_yoy",
  "1 avronun manat qiyməti" = "azn_per_eur_yoy",
  "1 lirənin manat qiyməti" = "azn_per_try_yoy",
  "1 rublun manat qiyməti"  = "azn_per_rub_yoy"
)
amiller <- gostericiler[gostericiler != "cpi_umumi_yoy"]    # inflyasiyanı izah edə biləcək göstəricilər

# --- Köməkçi funksiyalar ---------------------------------------------
# Bir sütunun ən son dolu sətri
son_deyer <- function(sutun) {
  i <- max(which(!is.na(monitor[[sutun]])))
  monitor[i, ]
}
ay_yaz <- function(x) format(x, "%m.%Y")

# Gecikmə analizi: göstəricinin (t - k) dəyişməsi ilə inflyasiyanın (t) korrelyasiyası
gecikme_hesabla <- function(amil, usul) {
  y <- monitor$cpi_umumi_yoy
  x <- monitor[[amil]]
  if (usul == "trend") {                       # trend çıxar: 3 aylıq dəyişmələr
    y <- y - lag(y, 3)
    x <- x - lag(x, 3)
  }
  r <- vapply(0:12, function(k) {
    tryCatch(cor(y, lag(x, k), use = "complete.obs"), error = function(e) NA_real_)
  }, numeric(1))
  data.frame(lag = 0:12, r = r)
}

# Nəticədən avtomatik başlıq: zəif əlaqəni "güclü" kimi təqdim etmirik
ozet_cumle <- function(d, ad) {
  z <- d[which.max(abs(d$r)), ]
  if (abs(z$r) < 0.3) {
    return(paste0(ad, " ilə inflyasiya arasında güclü gecikməli əlaqə tapılmadı"))
  }
  istiqamet <- if (z$r > 0) "birgə" else "əks istiqamətdə"
  gecikme   <- if (z$lag == 0) "gecikməsiz" else paste0(z$lag, " ay gecikmə ilə")
  paste0(ad, " dəyişməsi inflyasiya ilə ən çox ", gecikme, " ", istiqamet,
         " hərəkət edir (r = ", sprintf("%.2f", z$r), ")")
}

# --- İcmal kartları üçün dəyərlər ------------------------------------
k_cpi   <- son_deyer("cpi_umumi_yoy")
k_brent <- son_deyer("brent_usd")
k_eur   <- son_deyer("azn_per_eur")
k_usd   <- son_deyer("azn_per_usd")

# --- UI --------------------------------------------------------------
ui <- page_navbar(
  title = "Azərbaycan makroiqtisadi monitoru",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  
  # ---------- 1) İCMAL ----------
  nav_panel(
    "İcmal",
    layout_columns(
      fill = FALSE, col_widths = c(3, 3, 3, 3),
      value_box("Son rəsmi inflyasiya",
                sprintf("%.1f %%", k_cpi$cpi_umumi_yoy),
                p("Əvvəlki ilin eyni ayı ilə müqayisədə, ", ay_yaz(k_cpi$ay)),
                theme = "primary"),
      value_box("Brent neftinin qiyməti",
                sprintf("%.1f $", k_brent$brent_usd),
                p(ay_yaz(k_brent$ay), ", ayın ", k_brent$brent_gun, " günü əsasında"),
                theme = "success"),
      value_box("1 avro",
                sprintf("%.4f ₼", k_eur$azn_per_eur),
                p("Mərkəzi Bankın rəsmi məzənnəsi, ", ay_yaz(k_eur$ay)),
                theme = "info"),
      value_box("1 dollar",
                sprintf("%.2f ₼", k_usd$azn_per_usd),
                p("Manat dollara bağlıdır, ", ay_yaz(k_usd$ay)),
                theme = "secondary")
    ),
    card(
      card_header("Bu monitor nəyi göstərir?"),
      p("Neft qiyməti və valyuta məzənnələri ilə Azərbaycanda inflyasiya arasında əlaqəni izləyir.",
        "Əsas sual: bu göstəricilər inflyasiyadan neçə ay əvvəl hərəkət edir?"),
      p(strong("Datanın son tarixləri: "),
        "inflyasiya ", ay_yaz(k_cpi$ay), " · Brent ", ay_yaz(k_brent$ay),
        " · məzənnə ", ay_yaz(k_eur$ay), "."),
      p(em("Əlaqə səbəb demək deyil. Ətraflı: \"Metod və məhdudiyyətlər\" tabı."))
    )
  ),
  
  # ---------- 2) ZAMAN SERİYASI ----------
  nav_panel(
    "Zaman seriyası",
    layout_sidebar(
      sidebar = sidebar(
        selectInput("gosterici", "Göstərici:", choices = gostericiler),
        sliderInput("dovr", "Dövr:",
                    min = min(monitor$ay), max = max(monitor$ay),
                    value = c(as.Date("2020-01-01"), max(monitor$ay)),
                    timeFormat = "%m.%Y")
      ),
      card(card_header(textOutput("basliq")),
           plotlyOutput("grafik", height = 420),
           div(class = "text-muted small", textOutput("kaynak")))
    )
  ),
  
  # ---------- 3) GECİKMƏ ANALİZİ ----------
  nav_panel(
    "Gecikmə analizi",
    layout_sidebar(
      sidebar = sidebar(
        selectInput("amil", "Hansı göstərici?", choices = amiller),
        radioButtons("usul", "Hesablama üsulu:",
                     choices = c("İllik dəyişmələr (ilkin)"       = "seviyye",
                                 "Trend çıxarılmış (ehtiyatlı)"   = "trend")),
        helpText("Trend çıxarılmış üsul yavaş ortaq trendi aradan qaldırır və yalnız qısa dalğalanmalara baxır.",
                 "Əlaqə hər iki üsulda qalırsa, daha inandırıcıdır.")
      ),
      card(card_header(textOutput("lag_basliq")), plotlyOutput("lag_grafik", height = 400)),
      card(p("Hər çubuq göstəricinin dəyişməsi ilə inflyasiyanın birgə hərəkət dərəcəsini göstərir:",
             "+1 tam birgə, 0 əlaqə yoxdur, −1 əks istiqamət."),
           p(em("Əlaqə səbəb demək deyil. Gecikmə 0-12 ay arasından seçilib, ona görə ən yüksək dəyər bir qədər şişmiş ola bilər.")))
    )
  ),
  
  # ---------- 4) METOD VƏ MƏHDUDİYYƏTLƏR ----------
  nav_panel(
    "Metod və məhdudiyyətlər",
    card(
      card_header("Mənbələr"),
      tags$ul(
        tags$li("İnflyasiya: Azərbaycan Respublikası Dövlət Statistika Komitəsi, istehlak qiymətləri indeksi (2010=100), aylıq."),
        tags$li("Neft: Brent xam neftinin gündəlik qiyməti, FRED (ABŞ Enerji İnformasiya İdarəsi), aylıq ortalama."),
        tags$li("Məzənnə: Azərbaycan Mərkəzi Bankının rəsmi məzənnələri, hər ayın 15-nin dəyəri (tapılmasa yaxın gün).")
      )
    ),
    card(
      card_header("Metod"),
      tags$ul(
        tags$li("Hər göstəricinin əvvəlki ilin eyni ayı ilə müqayisədə dəyişməsi hesablanır."),
        tags$li("Göstəricinin 0-12 ay əvvəlki dəyişməsi ilə indiki inflyasiyanın korrelyasiyası ölçülür."),
        tags$li("Yoxlama: iki alt dövr (2020-2022, 2023-2025) və ortaq trend çıxarılmış variant (3 aylıq dəyişmələr).")
      )
    ),
    card(
      card_header("Tapıntılar (2020-2025)"),
      tags$ul(
        tags$li("Neftin dəyişməsi inflyasiya ilə təxminən 7 ay gecikmə ilə birgə hərəkət edir (trend çıxarıldıqdan sonra r ≈ 0.4; ilkin üsulda r ≈ 0.75)."),
        tags$li("Avro/manat məzənnəsi 4 ay gecikmə ilə əks istiqamətdə uyğun gəlir (r ≈ −0.5). Bu əlaqə neft təsirindən müstəqildir (ikisi arasında r ≈ −0.13)."),
        tags$li("Rubl üçün orta müsbət (r ≈ 0.4), lirə üçün zəif əlaqə tapıldı. Dollar sabit olduğu üçün analizə daxil edilməyib.")
      )
    ),
    card(
      card_header("Məhdudiyyətlər"),
      tags$ul(
        tags$li("Bu, səbəb-nəticə sübutu deyil. Avronun mənfi əlaqəsini izah edə bilmirəm."),
        tags$li("Nümunə 72 aydır və COVID, 2022-ci il kimi qeyri-adi dövrləri əhatə edir."),
        tags$li("2021-ci ildəki neft sıçrayışı baza effektidir: 2020-ci ilin aprelində Brent 18.4 dollar idi."),
        tags$li("İnflyasiya datası 2025-ci ilin dekabrında bitir (mənbə faylı o vaxta qədərdir)."),
        tags$li("Cari ay üçün Brent ortalaması natamamdır. Məzənnə ayın 15-nin dəyəridir, aylıq ortalama deyil."),
        tags$li("Gecikmə 13 variantdan seçildiyi üçün ən yüksək korrelyasiya bir qədər şişmiş ola bilər.")
      )
    )
  )
)


# --- Server ----------------------------------------------------------
server <- function(input, output, session) {
  
  # ===== Zaman seriyası =====
  secilmis <- reactive({
    d <- monitor[monitor$ay >= input$dovr[1] & monitor$ay <= input$dovr[2], ]
    data.frame(ay = d$ay, deyer = d[[input$gosterici]])
  })
  
  output$basliq <- renderText({
    ad <- names(gostericiler)[gostericiler == input$gosterici]
    paste0(ad, ": əvvəlki ilin eyni ayı ilə müqayisədə dəyişmə, %")
  })
  
  output$grafik <- renderPlotly({
    d <- secilmis()
    validate(need(sum(!is.na(d$deyer)) > 1,
                  "Seçilmiş dövr üçün bu göstəricinin datası yoxdur."))
    d$metn <- paste0(ay_yaz(d$ay), ": ", sprintf("%.1f %%", d$deyer))
    
    p <- ggplot(d, aes(ay, deyer, text = metn, group = 1)) +
      geom_hline(yintercept = 0, color = "grey60") +
      geom_line(color = "#2C7FB8", linewidth = 1) +
      scale_y_continuous(labels = label_number(suffix = " %")) +
      scale_x_date(date_labels = "%Y") +
      labs(x = NULL, y = NULL) +
      theme_minimal(base_size = 13)
    
    ggplotly(p, tooltip = "text") |> config(displayModeBar = FALSE)
  })
  
  output$kaynak <- renderText({
    d <- secilmis()
    validate(need(sum(!is.na(d$deyer)) > 1, ""))
    paste0("Bu göstərici üçün son data: ", ay_yaz(max(d$ay[!is.na(d$deyer)])),
           ". Mənbə: Statistika Komitəsi, Mərkəzi Bank, FRED (EIA).")
  })
  
  # ===== Gecikmə analizi =====
  gecikme_neticesi <- reactive({
    gecikme_hesabla(input$amil, input$usul)
  })
  
  output$lag_basliq <- renderText({
    d <- gecikme_neticesi()
    validate(need(any(!is.na(d$r)), "Bu seçim üçün hesablama mümkün olmadı."))
    ad <- names(gostericiler)[gostericiler == input$amil]
    ozet_cumle(d, ad)
  })
  
  output$lag_grafik <- renderPlotly({
    d <- gecikme_neticesi()
    validate(need(any(!is.na(d$r)), "Bu seçim üçün hesablama mümkün olmadı."))
    zirve   <- d$lag[which.max(abs(d$r))]
    d$vurgu <- d$lag == zirve
    d$metn  <- paste0("Gecikmə: ", d$lag, " ay\nBirgə hərəkət: ", sprintf("%.2f", d$r))
    
    p <- ggplot(d, aes(lag, r, fill = vurgu, text = metn)) +
      geom_col(show.legend = FALSE, width = 0.7) +
      geom_hline(yintercept = 0, color = "grey30") +
      scale_fill_manual(values = c(`TRUE` = "#D95F0E", `FALSE` = "grey78")) +
      scale_x_continuous(breaks = 0:12) +
      scale_y_continuous(limits = c(-1, 1)) +
      labs(x = "Göstəricinin dəyişməsindən neçə ay sonra inflyasiyaya baxırıq",
           y = "Birgə hərəkət dərəcəsi") +
      theme_minimal(base_size = 13) +
      theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank())
    
    ggplotly(p, tooltip = "text") |> config(displayModeBar = FALSE)
  })
}

shinyApp(ui, server)

shinyApp(ui, server)