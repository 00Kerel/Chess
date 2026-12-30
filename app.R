library(shiny)
library(ggplot2)

czyste_partie <- readRDS("dane/szachy_twic.rds")
czyste_partie$rodzina_eco <- substr(czyste_partie$eco, 1, 1)
poziom_ufnosci <- 0.95

przedzial_sredniej <- function(x, poziom) {
  m <- mean(x)
  if (length(x) < 2 || length(unique(x)) == 1) {
    return(c(m, m))
  }
  t.test(x, conf.level = poziom)$conf.int
}

motyw_szachy <- function(rozmiar = 13, pozycja_legendy = "top") {
  theme_minimal(base_size = rozmiar) +
    theme(
      plot.background = element_rect(fill = "#FFFFFF", color = NA),
      panel.background = element_rect(fill = "#FFFFFF", color = NA),
      panel.grid.major = element_line(color = "#E2E8F0", linewidth = 0.55),
      panel.grid.minor = element_blank(),
      plot.title = element_text(
        face = "bold",
        color = "#0F172A",
        size = rozmiar + 2.5,
        margin = margin(b = 5)
      ),
      plot.subtitle = element_text(
        color = "#475569",
        size = rozmiar - 1,
        margin = margin(b = 12)
      ),
      plot.caption = element_text(
        color = "#64748B",
        size = rozmiar - 3,
        face = "italic",
        margin = margin(t = 10)
      ),
      axis.title = element_text(color = "#334155", face = "bold", size = rozmiar - 0.5),
      axis.text = element_text(color = "#475569", size = rozmiar - 1),
      strip.background = element_rect(fill = "#F1F5F9", color = "#E2E8F0"),
      strip.text = element_text(face = "bold", color = "#1E293B", size = rozmiar - 0.5),
      legend.position = pozycja_legendy,
      legend.title = element_text(face = "bold", color = "#334155", size = rozmiar - 1),
      legend.text = element_text(color = "#475569", size = rozmiar - 1),
      plot.margin = margin(14, 16, 12, 12)
    )
}

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body {
        background-color: #F4F6F9;
        color: #1E293B;
        font-family: 'Segoe UI', -apple-system, BlinkMacSystemFont, Roboto, Helvetica, Arial, sans-serif;
      }
      .container-fluid {
        max-width: 1460px;
        padding: 18px 24px 32px 24px;
      }
      .naglowek-aplikacji {
        background: linear-gradient(135deg, #0F172A 0%, #1E293B 100%);
        color: #FFFFFF;
        padding: 20px 26px;
        border-radius: 12px;
        margin-bottom: 20px;
        box-shadow: 0 4px 14px rgba(15, 23, 42, 0.14);
      }
      .naglowek-aplikacji h2 {
        margin: 0 0 6px 0;
        font-weight: 700;
        font-size: 24px;
        letter-spacing: -0.2px;
      }
      .naglowek-aplikacji p {
        margin: 0;
        color: #CBD5E1;
        font-size: 14px;
      }
      .well {
        background-color: #FFFFFF;
        border: 1px solid #E2E8F0;
        border-radius: 12px;
        box-shadow: 0 2px 8px rgba(15, 23, 42, 0.04);
        padding: 18px 20px;
      }
      .well h4 {
        color: #0F172A;
        font-weight: 700;
        font-size: 15px;
        text-transform: uppercase;
        letter-spacing: 0.4px;
        margin-top: 2px;
        margin-bottom: 12px;
      }
      .well hr {
        border-top: 1px solid #E2E8F0;
        margin: 16px 0;
      }
      .control-label {
        color: #334155;
        font-weight: 600;
        font-size: 13px;
      }
      .licznik-partii {
        background: linear-gradient(135deg, #EFF6FF 0%, #F8FAFC 100%);
        border: 1px solid #BFDBFE;
        border-radius: 10px;
        padding: 12px 15px;
        margin-bottom: 16px;
      }
      .licznik-etykieta {
        color: #475569;
        font-size: 11.5px;
        font-weight: 700;
        text-transform: uppercase;
        letter-spacing: 0.4px;
        margin-bottom: 2px;
      }
      .licznik-wartosc {
        color: #0F172A;
        font-size: 24px;
        font-weight: 700;
        line-height: 1.15;
      }
      .karta-zakladki {
        background-color: #FFFFFF;
        border: 1px solid #E2E8F0;
        border-radius: 12px;
        padding: 18px 22px 22px 22px;
        box-shadow: 0 2px 10px rgba(15, 23, 42, 0.05);
      }
      .nav-tabs {
        border-bottom: 2px solid #E2E8F0;
        margin-bottom: 6px;
      }
      .nav-tabs > li > a {
        color: #475569;
        font-weight: 600;
        font-size: 13.5px;
        border: none;
        border-bottom: 3px solid transparent;
        border-radius: 0;
        padding: 10px 14px;
        margin-right: 4px;
        transition: all 0.15s ease;
      }
      .nav-tabs > li > a:hover,
      .nav-tabs > li > a:focus {
        background-color: #F8FAFC;
        color: #0F172A;
        border: none;
        border-bottom: 3px solid #CBD5E1;
      }
      .nav-tabs > li.active > a,
      .nav-tabs > li.active > a:hover,
      .nav-tabs > li.active > a:focus {
        color: #2563EB;
        background-color: transparent;
        border: none;
        border-bottom: 3px solid #2563EB;
      }
      .tytul-tabeli {
        color: #0F172A;
        font-weight: 700;
        font-size: 14.5px;
        margin: 14px 0 10px 0;
      }
      .shiny-table-output, table.table {
        width: 100%;
        border-collapse: collapse;
        font-size: 13.5px;
        border: 1px solid #E2E8F0;
      }
      table.table thead th {
        background-color: #F1F5F9;
        color: #1E293B;
        font-weight: 700;
        border-bottom: 2px solid #CBD5E1;
        padding: 9px 12px;
      }
      table.table tbody td {
        padding: 8px 12px;
        border-color: #E2E8F0;
        color: #334155;
      }
      table.table-striped > tbody > tr:nth-of-type(odd) {
        background-color: #F8FAFC;
      }
      table.table-hover > tbody > tr:hover {
        background-color: #EFF6FF;
      }
      .irs--shiny .irs-bar {
        background: #2563EB;
        border-top: 1px solid #2563EB;
        border-bottom: 1px solid #2563EB;
      }
      .irs--shiny .irs-from,
      .irs--shiny .irs-to,
      .irs--shiny .irs-single {
        background-color: #2563EB;
      }
    "))
  ),
  
  div(
    class = "naglowek-aplikacji",
    h2("Analiza oficjalnych partii szachowych (TWIC)"),
    p("Interaktywne badanie wyników, remisów i debiutów z przedziałami ufności • Archiwa The Week in Chess (1665–1675)")
  ),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      uiOutput("licznik_partii"),
      h4("Kontekst partii"),
      
      checkboxGroupInput(
        inputId = "rodziny_eco",
        label = "Rodzina debiutów (kod ECO):",
        choices = c(
          "A – flankowe" = "A",
          "B – półotwarte" = "B",
          "C – otwarte" = "C",
          "D – zamknięte" = "D",
          "E – indyjskie" = "E"
        ),
        selected = c("A", "B", "C", "D", "E")
      ),
      
      radioButtons(
        inputId = "faza_turnieju",
        label = "Faza turnieju (numer rundy):",
        choices = c(
          "Wszystkie" = "wszystkie",
          "Początek (1–3)" = "poczatek",
          "Środek (4–6)" = "srodek",
          "Końcówka (7+)" = "koncowka"
        ),
        selected = "wszystkie"
      ),
      
      sliderInput(
        inputId = "zakres_ruchow",
        label = "Długość partii (liczba ruchów):",
        min = 2,
        max = 150,
        value = c(2, 150)
      ),
      
      checkboxInput(
        inputId = "pokaz_srednia",
        label = "Pokaż średnią ogólną (linia odniesienia)",
        value = TRUE
      )
    ),
    
    mainPanel(
      width = 9,
      div(
        class = "karta-zakladki",
        tabsetPanel(
          tabPanel(
            title = "Odsetek remisów",
            br(),
            plotOutput("wykres_remisy", height = "460px"),
            h5(class = "tytul-tabeli", "Podsumowanie liczbowe grup"),
            tableOutput("tabela_remisy")
          ),
          tabPanel(
            title = "Przewaga białych",
            br(),
            plotOutput("wykres_biale", height = "460px"),
            h5(class = "tytul-tabeli", "Średni wynik białych w grupach"),
            tableOutput("tabela_biale")
          ),
          tabPanel(
            title = "Długość partii",
            br(),
            plotOutput("wykres_rozklad", height = "540px"),
            h5(class = "tytul-tabeli", "Statystyki rozkładu liczby ruchów wg wyniku"),
            tableOutput("tabela_rozklad")
          ),
          tabPanel(
            title = "Mapa debiutów (2D)",
            br(),
            plotOutput("wykres_mapa", height = "480px"),
            h5(class = "tytul-tabeli", "Charakterystyka rodzin debiutów (ECO)"),
            tableOutput("tabela_mapa")
          ),
          tabPanel(
            title = "Top 15 debiutów (ECO)",
            br(),
            plotOutput("wykres_eco", height = "520px"),
            h5(class = "tytul-tabeli", "Najpopularniejsze kody ECO w wybranym podzbiorze"),
            tableOutput("tabela_eco")
          ),
          tabPanel(
            title = "Różnica Elo (regresja)",
            br(),
            plotOutput("wykres_kalibracja", height = "480px"),
            h5(class = "tytul-tabeli", "Wyniki białych w przedziałach różnicy Elo (z dopasowaniem lm)"),
            tableOutput("tabela_kalibracja")
          )
        )
      )
    )
  )
)

server <- function(input, output) {
  
  dane_filtrowane <- reactive({
    df <- subset(
      czyste_partie,
      liczba_ruchow >= input$zakres_ruchow[1] &
        liczba_ruchow <= input$zakres_ruchow[2] &
        rodzina_eco %in% input$rodziny_eco
    )
    
    if (input$faza_turnieju == "poczatek") {
      df <- subset(df, !is.na(nr_rundy) & nr_rundy <= 3)
    } else if (input$faza_turnieju == "srodek") {
      df <- subset(df, !is.na(nr_rundy) & nr_rundy >= 4 & nr_rundy <= 6)
    } else if (input$faza_turnieju == "koncowka") {
      df <- subset(df, !is.na(nr_rundy) & nr_rundy >= 7)
    }
    
    df
  })
  
  output$licznik_partii <- renderUI({
    n <- nrow(dane_filtrowane())
    div(
      class = "licznik-partii",
      div(class = "licznik-etykieta", "Liczba partii w próbie (N)"),
      div(class = "licznik-wartosc", format(n, big.mark = " ", scientific = FALSE))
    )
  })
  
  statystyki_remisy <- reactive({
    df <- dane_filtrowane()
    req(nrow(df) > 0)
    
    grupy <- levels(df$grupa_elo)
    poziom <- poziom_ufnosci
    
    wyniki <- lapply(grupy, function(g) {
      podzbior <- df[df$grupa_elo == g, ]
      n <- nrow(podzbior)
      if (n == 0) return(NULL)
      
      k <- sum(podzbior$czy_remis)
      test <- suppressWarnings(prop.test(k, n, conf.level = poziom, correct = FALSE))
      
      data.frame(
        grupa_elo = g,
        n = n,
        remisy = k,
        odsetek = k / n,
        dolny = test$conf.int[1],
        gorny = test$conf.int[2],
        stringsAsFactors = FALSE
      )
    })
    
    res <- do.call(rbind, wyniki)
    req(!is.null(res), nrow(res) > 0)
    res$grupa_elo <- factor(res$grupa_elo, levels = grupy)
    res
  })
  
  output$wykres_remisy <- renderPlot({
    st <- statystyki_remisy()
    df <- dane_filtrowane()
    poziom_proc <- poziom_ufnosci * 100
    srednia_ogolna <- mean(df$czy_remis)
    
    p <- ggplot(st, aes(x = grupa_elo, y = odsetek)) +
      geom_errorbar(
        aes(ymin = dolny, ymax = gorny),
        width = 0.18,
        linewidth = 0.9,
        color = "#2C3E50"
      ) +
      geom_point(size = 3.5, color = "#E74C3C") +
      geom_text(
        aes(y = dolny, label = paste0("n = ", n)),
        vjust = 1.8,
        size = 3.5,
        color = "#555555"
      ) +
      scale_y_continuous(
        labels = function(x) paste0(round(x * 100), "%"),
        limits = c(0, min(1, max(st$gorny) + 0.08))
      ) +
      labs(
        title = "Odsetek remisów w zależności od poziomu rankingowego (Elo)",
        subtitle = sprintf(
          "Przedziały ufności Wilsona (%g%%) | Łącznie N = %d partii",
          poziom_proc, nrow(df)
        ),
        x = "Przedział Elo (obaj gracze w tej samej grupie)",
        y = "Odsetek remisów",
        caption = "Źródło: opracowanie własne na podstawie archiwów The Week in Chess (TWIC)"
      ) +
      motyw_szachy(rozmiar = 13, pozycja_legendy = "none")
    
    if (input$pokaz_srednia) {
      p <- p +
        geom_hline(
          yintercept = srednia_ogolna,
          linetype = "dashed",
          color = "#7F8C8D",
          linewidth = 0.8
        ) +
        annotate(
          "text",
          x = 1,
          y = srednia_ogolna,
          label = sprintf("Średnia ogólna: %.1f%%", srednia_ogolna * 100),
          vjust = -0.7,
          hjust = 0,
          size = 3.8,
          color = "#555555"
        )
    }
    
    p
  })
  
  output$tabela_remisy <- renderTable({
    st <- statystyki_remisy()
    data.frame(
      "Grupa Elo" = st$grupa_elo,
      "Liczba partii (n)" = st$n,
      "Remisy" = st$remisy,
      "Odsetek (%)" = sprintf("%.1f%%", st$odsetek * 100),
      "Dolna granica CI" = sprintf("%.1f%%", st$dolny * 100),
      "Górna granica CI" = sprintf("%.1f%%", st$gorny * 100),
      check.names = FALSE
    )
  }, striped = TRUE, hover = TRUE, bordered = TRUE)
  
  statystyki_biale <- reactive({
    df <- dane_filtrowane()
    req(nrow(df) > 0)
    
    grupy <- levels(df$grupa_elo)
    poziom <- poziom_ufnosci
    
    wyniki <- lapply(grupy, function(g) {
      podzbior <- df[df$grupa_elo == g, ]
      n <- nrow(podzbior)
      if (n == 0) return(NULL)
      
      ci <- przedzial_sredniej(podzbior$punkty_bialy, poziom)
      
      data.frame(
        grupa_elo = g,
        n = n,
        wynik_bialy = mean(podzbior$punkty_bialy),
        dolny = max(0, ci[1]),
        gorny = min(1, ci[2]),
        stringsAsFactors = FALSE
      )
    })
    
    res <- do.call(rbind, wyniki)
    req(!is.null(res), nrow(res) > 0)
    res$grupa_elo <- factor(res$grupa_elo, levels = grupy)
    res
  })
  
  output$wykres_biale <- renderPlot({
    st <- statystyki_biale()
    df <- dane_filtrowane()
    poziom_proc <- poziom_ufnosci * 100
    srednia_ogolna <- mean(df$punkty_bialy)
    
    p <- ggplot(st, aes(x = grupa_elo, y = wynik_bialy)) +
      geom_hline(
        yintercept = 0.5,
        linetype = "dotted",
        color = "#2C3E50",
        linewidth = 0.8
      ) +
      geom_errorbar(
        aes(ymin = dolny, ymax = gorny),
        width = 0.18,
        linewidth = 0.9,
        color = "#2C3E50"
      ) +
      geom_point(size = 3.5, color = "#27AE60") +
      geom_text(
        aes(y = dolny, label = paste0("n = ", n)),
        vjust = 1.8,
        size = 3.5,
        color = "#555555"
      ) +
      scale_y_continuous(
        labels = function(x) paste0(round(x * 100), "%"),
        limits = c(max(0, min(st$dolny, 0.45) - 0.04), min(1, max(st$gorny, 0.55) + 0.04))
      ) +
      labs(
        title = "Przewaga białych bierek (średni wynik punktowy)",
        subtitle = sprintf(
          "Przedziały ufności t-Studenta (%g%%) | Linia kropkowana: równowaga 50%% (N = %d)",
          poziom_proc, nrow(df)
        ),
        x = "Przedział Elo (obaj gracze w tej samej grupie)",
        y = "Średni wynik białych (%)",
        caption = "Źródło: opracowanie własne na podstawie archiwów The Week in Chess (TWIC)"
      ) +
      motyw_szachy(rozmiar = 13, pozycja_legendy = "none")
    
    if (input$pokaz_srednia) {
      p <- p +
        geom_hline(
          yintercept = srednia_ogolna,
          linetype = "dashed",
          color = "#7F8C8D",
          linewidth = 0.8
        ) +
        annotate(
          "text",
          x = 1,
          y = srednia_ogolna,
          label = sprintf("Średnia ogólna: %.1f%%", srednia_ogolna * 100),
          vjust = -0.7,
          hjust = 0,
          size = 3.8,
          color = "#555555"
        )
    }
    
    p
  })
  
  output$tabela_biale <- renderTable({
    st <- statystyki_biale()
    data.frame(
      "Grupa Elo" = st$grupa_elo,
      "Liczba partii (n)" = st$n,
      "Wynik białych (%)" = sprintf("%.1f%%", st$wynik_bialy * 100),
      "Dolna granica CI" = sprintf("%.1f%%", st$dolny * 100),
      "Górna granica CI" = sprintf("%.1f%%", st$gorny * 100),
      check.names = FALSE
    )
  }, striped = TRUE, hover = TRUE, bordered = TRUE)
  
  statystyki_eco <- reactive({
    df <- subset(dane_filtrowane(), !is.na(eco) & eco != "")
    req(nrow(df) > 0)
    
    poziom <- poziom_ufnosci
    czestosc <- sort(table(df$eco), decreasing = TRUE)
    top_kody <- names(czestosc)[seq_len(min(15, length(czestosc)))]
    
    wyniki <- lapply(top_kody, function(kod) {
      podzbior <- df[df$eco == kod, ]
      n <- nrow(podzbior)
      k <- sum(podzbior$wynik == "1-0")
      test <- suppressWarnings(prop.test(k, n, conf.level = poziom, correct = FALSE))
      
      data.frame(
        eco = kod,
        n = n,
        wygrane_biale = k,
        odsetek = k / n,
        dolny = test$conf.int[1],
        gorny = test$conf.int[2],
        stringsAsFactors = FALSE
      )
    })
    
    do.call(rbind, wyniki)
  })
  
  output$wykres_eco <- renderPlot({
    st <- statystyki_eco()
    df <- dane_filtrowane()
    poziom_proc <- poziom_ufnosci * 100
    srednia_ogolna <- mean(df$wynik == "1-0")
    
    p <- ggplot(st, aes(x = reorder(eco, odsetek), y = odsetek)) +
      geom_errorbar(
        aes(ymin = dolny, ymax = gorny),
        width = 0.25,
        linewidth = 0.9,
        color = "#2C3E50"
      ) +
      geom_point(size = 3.5, color = "#8E44AD") +
      geom_text(
        aes(y = gorny, label = paste0("n = ", n)),
        hjust = -0.2,
        size = 3.5,
        color = "#555555"
      ) +
      coord_flip() +
      scale_y_continuous(
        labels = function(x) paste0(round(x * 100), "%"),
        limits = c(0, min(1, max(st$gorny) + 0.12))
      ) +
      labs(
        title = "Odsetek wygranych białych dla 15 najpopularniejszych kodów ECO",
        subtitle = sprintf(
          "Przedziały ufności Wilsona (%g%%) | Posortowane wg odsetka wygranych białych",
          poziom_proc
        ),
        x = "Kod debiutu (ECO)",
        y = "Odsetek wygranych białych",
        caption = "Źródło: opracowanie własne na podstawie archiwów The Week in Chess (TWIC)"
      ) +
      motyw_szachy(rozmiar = 13, pozycja_legendy = "none")
    
    if (input$pokaz_srednia) {
      p <- p +
        geom_hline(
          yintercept = srednia_ogolna,
          linetype = "dashed",
          color = "#7F8C8D",
          linewidth = 0.8
        )
    }
    
    p
  })
  
  output$tabela_eco <- renderTable({
    st <- statystyki_eco()
    st <- st[order(-st$odsetek), ]
    data.frame(
      "Kod ECO" = st$eco,
      "Liczba partii (n)" = st$n,
      "Wygrane białych" = st$wygrane_biale,
      "Odsetek wygranych białych (%)" = sprintf("%.1f%%", st$odsetek * 100),
      "Dolna granica CI" = sprintf("%.1f%%", st$dolny * 100),
      "Górna granica CI" = sprintf("%.1f%%", st$gorny * 100),
      check.names = FALSE
    )
  }, striped = TRUE, hover = TRUE, bordered = TRUE)
  
  statystyki_mapa <- reactive({
    df <- dane_filtrowane()
    req(nrow(df) > 0)
    
    poziom <- poziom_ufnosci
    nazwy_eco <- c(
      A = "A – flankowe",
      B = "B – półotwarte",
      C = "C – otwarte",
      D = "D – zamknięte",
      E = "E – indyjskie"
    )
    
    wyniki <- lapply(names(nazwy_eco), function(r) {
      podzbior <- df[df$rodzina_eco == r, ]
      n <- nrow(podzbior)
      if (n == 0) return(NULL)
      
      k <- sum(podzbior$czy_remis)
      test_rem <- suppressWarnings(prop.test(k, n, conf.level = poziom, correct = FALSE))
      ci_biale <- przedzial_sredniej(podzbior$punkty_bialy, poziom)
      
      data.frame(
        kod = r,
        rodzina = nazwy_eco[[r]],
        n = n,
        wynik_bialy = mean(podzbior$punkty_bialy),
        dolny_x = max(0, ci_biale[1]),
        gorny_x = min(1, ci_biale[2]),
        odsetek_remis = k / n,
        dolny_y = test_rem$conf.int[1],
        gorny_y = test_rem$conf.int[2],
        stringsAsFactors = FALSE
      )
    })
    
    res <- do.call(rbind, wyniki)
    req(!is.null(res), nrow(res) > 0)
    res
  })
  
  output$wykres_mapa <- renderPlot({
    st <- statystyki_mapa()
    df <- dane_filtrowane()
    poziom_proc <- poziom_ufnosci * 100
    
    p <- ggplot(st, aes(x = wynik_bialy, y = odsetek_remis, color = rodzina)) +
      geom_vline(
        xintercept = 0.5,
        linetype = "dotted",
        color = "#2C3E50",
        linewidth = 0.8
      ) +
      geom_linerange(aes(ymin = dolny_y, ymax = gorny_y), linewidth = 0.9) +
      geom_linerange(aes(xmin = dolny_x, xmax = gorny_x), linewidth = 0.9) +
      geom_point(size = 3.5) +
      geom_text(
        aes(label = paste0(kod, " (n=", n, ")")),
        vjust = -1.1,
        hjust = 0.5,
        size = 3.6,
        show.legend = FALSE
      ) +
      scale_x_continuous(
        labels = function(x) paste0(round(x * 100, 1), "%"),
        expand = expansion(mult = 0.12)
      ) +
      scale_y_continuous(
        labels = function(x) paste0(round(x * 100, 1), "%"),
        expand = expansion(mult = 0.12)
      ) +
      labs(
        title = "Mapa charakteru debiutów: wynik białych vs odsetek remisów",
        subtitle = sprintf(
          "Krzyże błędu (%g%% CI: t-Studenta w poziomie, Wilsona w pionie) | N = %d",
          poziom_proc, nrow(df)
        ),
        x = "Średni wynik białych (%)",
        y = "Odsetek remisów (%)",
        color = "Rodzina ECO",
        caption = "Źródło: opracowanie własne na podstawie archiwów The Week in Chess (TWIC)"
      ) +
      motyw_szachy(rozmiar = 13, pozycja_legendy = "right")
    
    if (input$pokaz_srednia) {
      p <- p +
        geom_vline(
          xintercept = mean(df$punkty_bialy),
          linetype = "dashed",
          color = "#7F8C8D",
          linewidth = 0.7
        ) +
        geom_hline(
          yintercept = mean(df$czy_remis),
          linetype = "dashed",
          color = "#7F8C8D",
          linewidth = 0.7
        )
    }
    
    p
  })
  
  output$tabela_mapa <- renderTable({
    st <- statystyki_mapa()
    data.frame(
      "Rodzina ECO" = st$rodzina,
      "Liczba partii (n)" = st$n,
      "Wynik białych (%)" = sprintf("%.1f%%", st$wynik_bialy * 100),
      "CI wynik białych" = sprintf("%.1f%% – %.1f%%", st$dolny_x * 100, st$gorny_x * 100),
      "Odsetek remisów (%)" = sprintf("%.1f%%", st$odsetek_remis * 100),
      "CI remisy" = sprintf("%.1f%% – %.1f%%", st$dolny_y * 100, st$gorny_y * 100),
      check.names = FALSE
    )
  }, striped = TRUE, hover = TRUE, bordered = TRUE)
  
  output$wykres_rozklad <- renderPlot({
    df <- dane_filtrowane()
    req(nrow(df) > 0)
    
    df$wynik_opis <- factor(
      df$wynik,
      levels = c("1-0", "1/2-1/2", "0-1"),
      labels = c("Wygrana białych", "Remis", "Wygrana czarnych")
    )
    
    poziomy_aktywne <- levels(droplevels(df$grupa_elo))
    liczebnosci <- table(factor(df$grupa_elo, levels = poziomy_aktywne))
    etykiety_paneli <- sprintf(
      "%s  (n = %s)",
      poziomy_aktywne,
      format(as.integer(liczebnosci), big.mark = " ", scientific = FALSE)
    )
    
    df$etykieta_grupy <- factor(
      as.character(df$grupa_elo),
      levels = poziomy_aktywne,
      labels = etykiety_paneli
    )
    
    mediany <- aggregate(liczba_ruchow ~ etykieta_grupy + wynik_opis, data = df, FUN = median)
    mediana_ogolna <- median(df$liczba_ruchow)
    
    p <- ggplot(df, aes(x = liczba_ruchow, fill = wynik_opis, color = wynik_opis)) +
      geom_density(alpha = 0.14, linewidth = 0.95) +
      geom_vline(
        data = mediany,
        aes(xintercept = liczba_ruchow, color = wynik_opis),
        linetype = "dashed",
        linewidth = 0.75,
        alpha = 0.9
      ) +
      facet_wrap(~ etykieta_grupy, scales = "free_y", ncol = 3) +
      scale_x_continuous(breaks = seq(0, 160, by = 20)) +
      scale_fill_manual(
        values = c(
          "Wygrana białych" = "#16A34A",
          "Remis" = "#2563EB",
          "Wygrana czarnych" = "#DC2626"
        )
      ) +
      scale_color_manual(
        values = c(
          "Wygrana białych" = "#16A34A",
          "Remis" = "#2563EB",
          "Wygrana czarnych" = "#DC2626"
        )
      ) +
      labs(
        title = "Rozkład długości partii w podziale na wynik i poziom Elo",
        subtitle = sprintf(
          "Linie przerywane: mediany dla wyników | Łącznie N = %s partii (mediana ogólna: %.0f ruchów)",
          format(nrow(df), big.mark = " ", scientific = FALSE),
          mediana_ogolna
        ),
        x = "Liczba ruchów",
        y = "Gęstość rozkładu",
        fill = "Wynik partii",
        color = "Wynik partii",
        caption = "Źródło: opracowanie własne na podstawie archiwów The Week in Chess (TWIC)"
      ) +
      motyw_szachy(rozmiar = 12.5, pozycja_legendy = "top") +
      theme(
        panel.spacing = grid::unit(1.1, "lines"),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank()
      )
    
    if (input$pokaz_srednia) {
      p <- p +
        geom_vline(
          xintercept = mediana_ogolna,
          linetype = "dotted",
          color = "#475569",
          linewidth = 0.8
        )
    }
    
    p
  })
  
  output$tabela_rozklad <- renderTable({
    df <- dane_filtrowane()
    req(nrow(df) > 0)
    
    df$wynik_opis <- factor(
      df$wynik,
      levels = c("1-0", "1/2-1/2", "0-1"),
      labels = c("Wygrana białych", "Remis", "Wygrana czarnych")
    )
    
    poziom <- poziom_ufnosci
    poziomy <- levels(df$wynik_opis)
    wyniki <- lapply(poziomy, function(w) {
      podzbior <- df[df$wynik_opis == w, ]
      n <- nrow(podzbior)
      if (n == 0) return(NULL)
      
      q <- quantile(podzbior$liczba_ruchow, probs = c(0.25, 0.5, 0.75))
      ci <- przedzial_sredniej(podzbior$liczba_ruchow, poziom)
      data.frame(
        "Wynik partii" = w,
        "Liczba partii (n)" = n,
        "Mediana ruchów" = sprintf("%.1f", q[2]),
        "Rozstęp kwartylowy (Q1–Q3)" = sprintf("%.0f – %.0f", q[1], q[3]),
        "Średnia ruchów" = sprintf("%.1f", mean(podzbior$liczba_ruchow)),
        "Dolna granica CI" = sprintf("%.1f", max(0, ci[1])),
        "Górna granica CI" = sprintf("%.1f", ci[2]),
        check.names = FALSE
      )
    })
    
    do.call(rbind, wyniki)
  }, striped = TRUE, hover = TRUE, bordered = TRUE)
  
  statystyki_kalibracja <- reactive({
    df <- subset(dane_filtrowane(), !is.na(roznica_elo) & roznica_elo >= -200 & roznica_elo <= 200)
    req(nrow(df) > 0)
    
    poziom <- poziom_ufnosci
    model_lm <- lm(punkty_bialy ~ roznica_elo, data = df)
    progi_roznic <- seq(-200, 200, by = 50)
    etykiety_roznic <- c(
      "-200 do -150", "-150 do -100", "-100 do -50", "-50 do 0",
      "0 do 50", "50 do 100", "100 do 150", "150 do 200"
    )
    
    przedzial <- cut(
      df$roznica_elo,
      breaks = progi_roznic,
      labels = etykiety_roznic,
      include.lowest = TRUE,
      right = FALSE
    )
    
    wyniki <- lapply(etykiety_roznic, function(et) {
      podzbior <- df[!is.na(przedzial) & przedzial == et, ]
      n <- nrow(podzbior)
      if (n == 0) return(NULL)
      
      sr_roznica <- mean(podzbior$roznica_elo)
      ci <- przedzial_sredniej(podzbior$punkty_bialy, poziom)
      prognoza <- as.numeric(predict(model_lm, newdata = data.frame(roznica_elo = sr_roznica)))
      
      data.frame(
        przedzial = et,
        n = n,
        srednia_roznica = sr_roznica,
        wynik_bialy = mean(podzbior$punkty_bialy),
        dolny = max(0, ci[1]),
        gorny = min(1, ci[2]),
        prognoza_lm = prognoza,
        stringsAsFactors = FALSE
      )
    })
    
    res <- do.call(rbind, wyniki)
    req(!is.null(res), nrow(res) > 0)
    res
  })
  
  output$wykres_kalibracja <- renderPlot({
    st <- statystyki_kalibracja()
    df <- subset(dane_filtrowane(), !is.na(roznica_elo) & roznica_elo >= -200 & roznica_elo <= 200)
    poziom_proc <- poziom_ufnosci * 100
    
    model_lm <- lm(punkty_bialy ~ roznica_elo, data = df)
    wyraz_wolny <- coef(model_lm)[1] * 100
    nachylenie_100 <- coef(model_lm)[2] * 100 * 100
    
    p <- ggplot() +
      geom_hline(
        yintercept = 0.5,
        linetype = "dotted",
        color = "#7F8C8D",
        linewidth = 0.7
      ) +
      geom_vline(
        xintercept = 0,
        linetype = "dotted",
        color = "#7F8C8D",
        linewidth = 0.7
      ) +
      geom_smooth(
        data = df,
        aes(x = roznica_elo, y = punkty_bialy, linetype = "Prosta regresji liniowej (lm)"),
        method = "lm",
        formula = y ~ x,
        se = TRUE,
        color = "#2C3E50",
        fill = "#94A3B8",
        alpha = 0.25,
        linewidth = 1
      ) +
      geom_errorbar(
        data = st,
        aes(x = srednia_roznica, ymin = dolny, ymax = gorny),
        width = 8,
        linewidth = 0.85,
        color = "#C0392B"
      ) +
      geom_point(
        data = st,
        aes(x = srednia_roznica, y = wynik_bialy, color = "Wynik empiryczny białych"),
        size = 3.5
      ) +
      geom_text(
        data = st,
        aes(x = srednia_roznica, y = dolny, label = paste0("n=", n)),
        vjust = 1.8,
        size = 3.3,
        color = "#555555"
      ) +
      scale_color_manual(
        name = NULL,
        values = c("Wynik empiryczny białych" = "#E74C3C")
      ) +
      scale_linetype_manual(
        name = NULL,
        values = c("Prosta regresji liniowej (lm)" = "solid")
      ) +
      scale_x_continuous(breaks = seq(-200, 200, by = 50)) +
      scale_y_continuous(labels = function(x) paste0(round(x * 100), "%")) +
      coord_cartesian(
        xlim = c(-210, 210),
        ylim = c(
          max(0, min(st$dolny, st$prognoza_lm) - 0.06),
          min(1, max(st$gorny, st$prognoza_lm) + 0.06)
        )
      ) +
      labs(
        title = "Wpływ różnicy Elo na wynik białych (regresja liniowa)",
        subtitle = sprintf(
          "Prosta lm: %.1f%% przy ΔElo = 0, %+.1f pkt proc. na +100 Elo | %g%% CI (t-Studenta) | N = %d",
          wyraz_wolny, nachylenie_100, poziom_proc, nrow(df)
        ),
        x = "Różnica Elo (biały − czarny)",
        y = "Średni wynik białych (%)",
        caption = "Źródło: opracowanie własne na podstawie archiwów The Week in Chess (TWIC)"
      ) +
      motyw_szachy(rozmiar = 13, pozycja_legendy = "top")
    
    if (input$pokaz_srednia) {
      srednia_ogolna <- mean(df$punkty_bialy)
      p <- p +
        geom_hline(
          yintercept = srednia_ogolna,
          linetype = "dashed",
          color = "#7F8C8D",
          linewidth = 0.8
        ) +
        annotate(
          "text",
          x = -205,
          y = srednia_ogolna,
          label = sprintf("Średnia ogólna: %.1f%%", srednia_ogolna * 100),
          vjust = -0.7,
          hjust = 0,
          size = 3.6,
          color = "#555555"
        )
    }
    
    p
  })
  
  output$tabela_kalibracja <- renderTable({
    st <- statystyki_kalibracja()
    data.frame(
      "Przedział różnicy Elo" = st$przedzial,
      "Liczba partii (n)" = st$n,
      "Śr. różnica Elo" = sprintf("%.1f", st$srednia_roznica),
      "Wynik białych (%)" = sprintf("%.1f%%", st$wynik_bialy * 100),
      "Dolna granica CI" = sprintf("%.1f%%", st$dolny * 100),
      "Górna granica CI" = sprintf("%.1f%%", st$gorny * 100),
      "Regresja lm (%)" = sprintf("%.1f%%", st$prognoza_lm * 100),
      check.names = FALSE
    )
  }, striped = TRUE, hover = TRUE, bordered = TRUE)
}

shinyApp(ui = ui, server = server)