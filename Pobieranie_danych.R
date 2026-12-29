wydania <- 1665:1675
wymus_pobieranie <- FALSE
naglowek_ua <- c("User-Agent" = "Mozilla/5.0 (Projekt Wizualizacja Danych)")

pobieranie <- function(nr_wydania, folder_wyj = "dane_surowe", wymus = FALSE) {
  if (!dir.exists(folder_wyj)) dir.create(folder_wyj, recursive = TRUE)
  sciezka_zip <- file.path(folder_wyj, paste0("twic", nr_wydania, "g.zip"))
  adres_url <- paste0("https://theweekinchess.com/zips/twic", nr_wydania, "g.zip")
  
  if (wymus || !file.exists(sciezka_zip)) {
    tryCatch({
      download.file(
        url = adres_url,
        destfile = sciezka_zip,
        mode = "wb",
        method = "libcurl",
        headers = naglowek_ua,
        quiet = TRUE
      )
      Sys.sleep(0.5)
    }, error = function(e) {
      if (file.exists(sciezka_zip)) unlink(sciezka_zip)
    })
  }
  
  if (file.exists(sciezka_zip) && file.size(sciezka_zip) > 0) {
    pliki <- unzip(sciezka_zip, exdir = folder_wyj)
    return(pliki[grepl("\\.pgn$", pliki, ignore.case = TRUE)])
  }
  character(0)
}

parsuj_pgn <- function(sciezka_pgn) {
  linie <- readLines(sciezka_pgn, warn = FALSE, encoding = "latin1")
  linie <- iconv(linie, from = "latin1", to = "UTF-8", sub = "")
  
  id_partii <- cumsum(startsWith(linie, "[Event "))
  poprawne <- id_partii > 0
  linie <- linie[poprawne]
  id_partii <- id_partii[poprawne]
  
  if (length(linie) == 0) return(NULL)
  
  liczba_partii <- max(id_partii)
  czy_naglowek <- startsWith(linie, "[")
  
  tagi_pgn <- c(
    "Event", "Date", "Round", "White", "Black", "Result",
    "WhiteTitle", "BlackTitle", "WhiteElo", "BlackElo", "ECO"
  )
  
  nazwy_kolumn <- c(
    "turniej", "data", "runda", "bialy", "czarny", "wynik",
    "tytul_bialy", "tytul_czarny", "elo_bialy", "elo_czarny", "eco"
  )
  
  linie_nag <- linie[czy_naglowek]
  id_nag <- id_partii[czy_naglowek]
  
  pasujace <- grepl('^\\[[A-Za-z0-9_]+\\s+".*"\\]$', linie_nag)
  linie_nag <- linie_nag[pasujace]
  id_nag <- id_nag[pasujace]
  
  tagi <- sub('^\\[([A-Za-z0-9_]+)\\s+".*$', "\\1", linie_nag)
  wartosci <- sub('^\\[[A-Za-z0-9_]+\\s+"(.*)"\\]$', "\\1", linie_nag)
  
  indeks_kol <- match(tagi, tagi_pgn)
  zachowaj <- !is.na(indeks_kol)
  
  macierz <- matrix(
    NA_character_,
    nrow = liczba_partii,
    ncol = length(tagi_pgn),
    dimnames = list(NULL, nazwy_kolumn)
  )
  macierz[cbind(id_nag[zachowaj], indeks_kol[zachowaj])] <- wartosci[zachowaj]
  
  ramka <- as.data.frame(macierz, stringsAsFactors = FALSE)
  
  linie_ruchow <- linie[!czy_naglowek]
  id_ruchow <- id_partii[!czy_naglowek]
  niepuste <- nzchar(trimws(linie_ruchow))
  
  liczba_ruchow <- rep(NA_integer_, liczba_partii)
  
  if (any(niepuste)) {
    tekst_ruchow <- tapply(linie_ruchow[niepuste], id_ruchow[niepuste], paste, collapse = " ")
    tekst_czysty <- gsub("\\{[^}]*\\}", "", tekst_ruchow)
    
    dopasowania <- gregexpr("(^|\\s)[0-9]+(?=\\.)", tekst_czysty, perl = TRUE)
    wszystkie_numery <- regmatches(tekst_czysty, dopasowania)
    
    ostatni_numer <- vapply(wszystkie_numery, function(x) {
      if (length(x) > 0) as.integer(trimws(x[length(x)])) else NA_integer_
    }, integer(1))
    
    liczba_ruchow[as.integer(names(tekst_ruchow))] <- ostatni_numer
  }
  
  ramka$liczba_ruchow <- liczba_ruchow
  ramka$plik_zrodlowy <- basename(sciezka_pgn)
  ramka
}

sciezki_pgn <- unique(unlist(lapply(
  wydania,
  pobieranie,
  wymus = wymus_pobieranie
)))

lista_partii <- lapply(sciezki_pgn, parsuj_pgn)
surowe_partie <- do.call(rbind, lista_partii)

surowe_partie$elo_bialy <- suppressWarnings(as.integer(surowe_partie$elo_bialy))
surowe_partie$elo_czarny <- suppressWarnings(as.integer(surowe_partie$elo_czarny))
surowe_partie$nr_rundy <- suppressWarnings(as.integer(sub("^([0-9]+).*", "\\1", surowe_partie$runda)))

turnieje_z_tytulami <- unique(surowe_partie$turniej[
  (!is.na(surowe_partie$tytul_bialy) & surowe_partie$tytul_bialy != "") |
    (!is.na(surowe_partie$tytul_czarny) & surowe_partie$tytul_czarny != "")
])

ma_tytuly <- surowe_partie$turniej %in% turnieje_z_tytulami

surowe_partie$tytul_bialy <- ifelse(
  !is.na(surowe_partie$tytul_bialy) & surowe_partie$tytul_bialy != "",
  surowe_partie$tytul_bialy,
  ifelse(ma_tytuly, "Bez tytułu", "Brak danych")
)

surowe_partie$tytul_czarny <- ifelse(
  !is.na(surowe_partie$tytul_czarny) & surowe_partie$tytul_czarny != "",
  surowe_partie$tytul_czarny,
  ifelse(ma_tytuly, "Bez tytułu", "Brak danych")
)

wzorzec_silniki <- "TCEC|Computer|Engine|Stockfish|Lc0|Komodo|CCC"

czyste_partie <- subset(
  surowe_partie,
  !is.na(elo_bialy) &
    !is.na(elo_czarny) &
    elo_bialy <= 2900 &
    elo_czarny <= 2900 &
    !grepl(wzorzec_silniki, turniej, ignore.case = TRUE) &
    !grepl(wzorzec_silniki, bialy, ignore.case = TRUE) &
    !grepl(wzorzec_silniki, czarny, ignore.case = TRUE) &
    wynik %in% c("1-0", "0-1", "1/2-1/2") &
    !is.na(liczba_ruchow) &
    liczba_ruchow >= 2
)

czyste_partie$srednie_elo <- (czyste_partie$elo_bialy + czyste_partie$elo_czarny) / 2
czyste_partie$roznica_elo <- czyste_partie$elo_bialy - czyste_partie$elo_czarny
czyste_partie$punkty_bialy <- ifelse(
  czyste_partie$wynik == "1-0", 1,
  ifelse(czyste_partie$wynik == "1/2-1/2", 0.5, 0)
)
czyste_partie$czy_remis <- czyste_partie$wynik == "1/2-1/2"

progi <- c(-Inf, 1800, 2000, 2200, 2400, 2600, Inf)
etykiety <- c("<1800", "1800-2000", "2000-2200", "2200-2400", "2400-2600", "2600+")

grupa_bialy <- cut(czyste_partie$elo_bialy, breaks = progi, labels = etykiety, right = FALSE)
grupa_czarny <- cut(czyste_partie$elo_czarny, breaks = progi, labels = etykiety, right = FALSE)

czyste_partie$grupa_elo <- grupa_bialy
czyste_partie <- czyste_partie[grupa_bialy == grupa_czarny, ]

if (!dir.exists("dane")) dir.create("dane")
saveRDS(czyste_partie, "dane/szachy_twic.rds")