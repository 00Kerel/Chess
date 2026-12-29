library(shiny)
library(ggplot2)

czyste_partie <- readRDS("dane/szachy_twic.rds")
czyste_partie$rodzina_eco <- substr(czyste_partie$eco, 1, 1)

przedzial_sredniej <- function(x, poziom) {
  m <- mean(x)
  if (length(x) < 2 || length(unique(x)) == 1) {
    return(c(m, m))
  }
  t.test(x, conf.level = poziom)$conf.int
}

ui <- fluidPage(
  titlePanel("Analiza oficjalnych partii szachowych (TWIC)"),
  
  sidebarLayout(
    sidebarPanel(
      h4("Parametry marginesu błędu"),
      radioButtons(
        inputId = "poziom_ufnosci",
        label = "Poziom ufności:",
        choices = c("90%" = 0.90, "95%" = 0.95, "99%" = 0.99),
        selected = 0.95,
        inline = TRUE
      ),
      
      hr(),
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
      
      radioButtons(
        inputId = "tytuly_fide",
        label = "Tytuły FIDE graczy:",
        choices = c(
          "Wszystkie partie" = "wszystkie",
          "Obaj z tytułem" = "obaj",
          "Obaj bez tytułu" = "brak"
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
      tabsetPanel(
        tabPanel(
          title = "Odsetek remisów",
          br(),
          plotOutput("wykres_remisy", height = "460px"),
          br(),
          h5("Podsumowanie liczbowe grup"),
          tableOutput("tabela_remisy")
        ),
        tabPanel(
          title = "Przewaga białych",
          br(),
          plotOutput("wykres_biale", height = "460px"),
          br(),
          h5("Średni wynik białych w grupach"),
          tableOutput("tabela_biale")
        ),
        tabPanel(
          title = "Długość partii",
          br(),
          plotOutput("wykres_ruchy", height = "460px"),
          br(),
          h5("Średnia liczba ruchów (remisy vs rozstrzygnięcia)"),
          tableOutput("tabela_ruchy")
        ),
        tabPanel(
          title = "Top 15 debiutów (ECO)",
          br(),
          plotOutput("wykres_eco", height = "520px"),
          br(),
          h5("Najpopularniejsze kody ECO w wybranym podzbiorze"),
          tableOutput("tabela_eco")
        ),
        tabPanel(
          title = "Mapa debiutów (2D)",
          br(),
          plotOutput("wykres_mapa", height = "480px"),
          br(),
          h5("Charakterystyka rodzin debiutów (ECO)"),
          tableOutput("tabela_mapa")
        ),
        tabPanel(
          title = "Rozkład długości partii",
          br(),
          plotOutput("wykres_rozklad", height = "520px"),
          br(),
          h5("Statystyki rozkładu liczby ruchów wg wyniku"),
          tableOutput("tabela_rozklad")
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
    
    if (input$tytuly_fide == "obaj") {
      df <- subset(
        df,
        !(tytul_bialy %in% c("Bez tytułu", "Brak danych")) &
          !(tytul_czarny %in% c("Bez tytułu", "Brak danych"))
      )
    } else if (input$tytuly_fide == "brak") {
      df <- subset(df, tytul_bialy == "Bez tytułu" & tytul_czarny == "Bez tytułu")
    }
    
    df
  })
  
  statystyki_remisy <- reactive({
    df <- dane_filtrowane()
    req(nrow(df) > 0)
    
    grupy <- levels(df$grupa_elo)
    poziom <- as.numeric(input$poziom_ufnosci)
    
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
    poziom_proc <- as.numeric(input$poziom_ufnosci) * 100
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
      theme_minimal(base_size = 14) +
      theme(
        plot.title = element_text(face = "bold"),
        panel.grid.minor = element_blank()
      )
    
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
    poziom <- as.numeric(input$poziom_ufnosci)
    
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
    poziom_proc <- as.numeric(input$poziom_ufnosci) * 100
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
      theme_minimal(base_size = 14) +
      theme(
        plot.title = element_text(face = "bold"),
        panel.grid.minor = element_blank()
      )
    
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
  
  statystyki_ruchy <- reactive({
    df <- dane_filtrowane()
    req(nrow(df) > 0)
    
    grupy <- levels(df$grupa_elo)
    poziom <- as.numeric(input$poziom_ufnosci)
    
    wyniki <- list()
    for (g in grupy) {
      for (remis_val in c(TRUE, FALSE)) {
        podzbior <- df[df$grupa_elo == g & df$czy_remis == remis_val, ]
        n <- nrow(podzbior)
        if (n == 0) next
        
        ci <- przedzial_sredniej(podzbior$liczba_ruchow, poziom)
        wyniki[[length(wyniki) + 1]] <- data.frame(
          grupa_elo = g,
          typ = ifelse(remis_val, "Remis", "Rozstrzygnięta"),
          n = n,
          srednia = mean(podzbior$liczba_ruchow),
          dolny = max(0, ci[1]),
          gorny = ci[2],
          stringsAsFactors = FALSE
        )
      }
    }
    
    res <- do.call(rbind, wyniki)
    req(!is.null(res), nrow(res) > 0)
    res$grupa_elo <- factor(res$grupa_elo, levels = grupy)
    res
  })
  
  output$wykres_ruchy <- renderPlot({
    st <- statystyki_ruchy()
    df <- dane_filtrowane()
    poziom_proc <- as.numeric(input$poziom_ufnosci) * 100
    srednia_ogolna <- mean(df$liczba_ruchow)
    
    p <- ggplot(st, aes(x = grupa_elo, y = srednia, color = typ)) +
      geom_errorbar(
        aes(ymin = dolny, ymax = gorny),
        width = 0.2,
        linewidth = 0.9,
        position = position_dodge(width = 0.45)
      ) +
      geom_point(
        size = 3.5,
        position = position_dodge(width = 0.45)
      ) +
      scale_color_manual(
        values = c("Remis" = "#2980B9", "Rozstrzygnięta" = "#E67E22")
      ) +
      labs(
        title = "Średnia długość partii: remisy vs partie rozstrzygnięte",
        subtitle = sprintf(
          "Przedziały ufności t-Studenta (%g%%) | Łącznie N = %d partii",
          poziom_proc, nrow(df)
        ),
        x = "Przedział Elo (obaj gracze w tej samej grupie)",
        y = "Średnia liczba ruchów",
        color = "Typ zakończenia",
        caption = "Źródło: opracowanie własne na podstawie archiwów The Week in Chess (TWIC)"
      ) +
      theme_minimal(base_size = 14) +
      theme(
        plot.title = element_text(face = "bold"),
        legend.position = "top",
        panel.grid.minor = element_blank()
      )
    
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
          label = sprintf("Średnia ogólna: %.1f ruchów", srednia_ogolna),
          vjust = -0.7,
          hjust = 0,
          size = 3.8,
          color = "#555555"
        )
    }
    
    p
  })
  
  output$tabela_ruchy <- renderTable({
    st <- statystyki_ruchy()
    data.frame(
      "Grupa Elo" = st$grupa_elo,
      "Typ" = st$typ,
      "Liczba partii (n)" = st$n,
      "Średnia ruchów" = sprintf("%.1f", st$srednia),
      "Dolna granica CI" = sprintf("%.1f", st$dolny),
      "Górna granica CI" = sprintf("%.1f", st$gorny),
      check.names = FALSE
    )
  }, striped = TRUE, hover = TRUE, bordered = TRUE)
  
  statystyki_eco <- reactive({
    df <- subset(dane_filtrowane(), !is.na(eco) & eco != "")
    req(nrow(df) > 0)
    
    poziom <- as.numeric(input$poziom_ufnosci)
    czestosc <- sort(table(df$eco), decreasing = TRUE)
    top_kody <- names(czestosc)[seq_len(min(15, length(czestosc)))]
    
    wyniki <- lapply(top_kody, function(kod) {
      podzbior <- df[df$eco == kod, ]
      n <- nrow(podzbior)
      k <- sum(podzbior$czy_remis)
      test <- suppressWarnings(prop.test(k, n, conf.level = poziom, correct = FALSE))
      
      data.frame(
        eco = kod,
        n = n,
        remisy = k,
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
    poziom_proc <- as.numeric(input$poziom_ufnosci) * 100
    srednia_ogolna <- mean(df$czy_remis)
    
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
        title = "Odsetek remisów dla 15 najpopularniejszych kodów ECO",
        subtitle = sprintf(
          "Przedziały ufności Wilsona (%g%%) | Posortowane wg odsetka remisów",
          poziom_proc
        ),
        x = "Kod debiutu (ECO)",
        y = "Odsetek remisów",
        caption = "Źródło: opracowanie własne na podstawie archiwów The Week in Chess (TWIC)"
      ) +
      theme_minimal(base_size = 14) +
      theme(
        plot.title = element_text(face = "bold"),
        panel.grid.minor = element_blank()
      )
    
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
      "Remisy" = st$remisy,
      "Odsetek remisów (%)" = sprintf("%.1f%%", st$odsetek * 100),
      "Dolna granica CI" = sprintf("%.1f%%", st$dolny * 100),
      "Górna granica CI" = sprintf("%.1f%%", st$gorny * 100),
      check.names = FALSE
    )
  }, striped = TRUE, hover = TRUE, bordered = TRUE)
  
  statystyki_mapa <- reactive({
    df <- dane_filtrowane()
    req(nrow(df) > 0)
    
    poziom <- as.numeric(input$poziom_ufnosci)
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
    poziom_proc <- as.numeric(input$poziom_ufnosci) * 100
    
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
      theme_minimal(base_size = 14) +
      theme(
        plot.title = element_text(face = "bold"),
        legend.position = "right",
        panel.grid.minor = element_blank()
      )
    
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
    
    mediany <- aggregate(liczba_ruchow ~ grupa_elo + wynik_opis, data = df, FUN = median)
    
    ggplot(df, aes(x = liczba_ruchow, fill = wynik_opis, color = wynik_opis)) +
      geom_density(alpha = 0.25, linewidth = 0.8) +
      geom_vline(
        data = mediany,
        aes(xintercept = liczba_ruchow, color = wynik_opis),
        linetype = "dashed",
        linewidth = 0.7
      ) +
      facet_wrap(~ grupa_elo, scales = "free_y") +
      scale_fill_manual(
        values = c("Wygrana białych" = "#27AE60", "Remis" = "#2980B9", "Wygrana czarnych" = "#E74C3C")
      ) +
      scale_color_manual(
        values = c("Wygrana białych" = "#27AE60", "Remis" = "#2980B9", "Wygrana czarnych" = "#E74C3C")
      ) +
      labs(
        title = "Rozkład długości partii w podziale na wynik i poziom Elo",
        subtitle = sprintf("Linie przerywane oznaczają medianę liczby ruchów | N = %d partii", nrow(df)),
        x = "Liczba ruchów",
        y = "Gęstość rozkładu",
        fill = "Wynik partii",
        color = "Wynik partii",
        caption = "Źródło: opracowanie własne na podstawie archiwów The Week in Chess (TWIC)"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        plot.title = element_text(face = "bold"),
        legend.position = "top",
        panel.grid.minor = element_blank()
      )
  })
  
  output$tabela_rozklad <- renderTable({
    df <- dane_filtrowane()
    req(nrow(df) > 0)
    
    df$wynik_opis <- factor(
      df$wynik,
      levels = c("1-0", "1/2-1/2", "0-1"),
      labels = c("Wygrana białych", "Remis", "Wygrana czarnych")
    )
    
    poziomy <- levels(df$wynik_opis)
    wyniki <- lapply(poziomy, function(w) {
      podzbior <- df[df$wynik_opis == w, ]
      n <- nrow(podzbior)
      if (n == 0) return(NULL)
      
      q <- quantile(podzbior$liczba_ruchow, probs = c(0.25, 0.5, 0.75))
      data.frame(
        "Wynik partii" = w,
        "Liczba partii (n)" = n,
        "Mediana ruchów" = sprintf("%.1f", q[2]),
        "Średnia ruchów" = sprintf("%.1f", mean(podzbior$liczba_ruchow)),
        "Rozstęp kwartylowy (Q1–Q3)" = sprintf("%.0f – %.0f", q[1], q[3]),
        check.names = FALSE
      )
    })
    
    do.call(rbind, wyniki)
  }, striped = TRUE, hover = TRUE, bordered = TRUE)
}

shinyApp(ui = ui, server = server)