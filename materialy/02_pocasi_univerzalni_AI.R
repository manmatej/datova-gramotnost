# ============================================================================
# TEPLOTA A SRÁŽKY | Univerzální zpracování denních dat ČHMÚ v R
# Vychází z obou původních skriptů: měsíční a roční agregace, kontrola kvality,
# denní + měsíční graf, roční graf, export CSV, PNG a SVG.
# Jeden vstupní soubor dly-*.json, jedna stanice. Uložte jako UTF-8.
# V RStudio nastavte pracovní složku na složku se souborem a spusťte Source.
# ============================================================================

# 1. NASTAVENÍ – při změně stanice stačí vybrat jiný JSON ------------------------
soubor <- "./materialy/dly-0-203-0-11686.json"
# soubor <- file.choose()  # alternativa: vyberte JSON v dialogu
# Pokud necháte NA, použije se známý název podle ID, jinak samotné ID stanice.
nazev_stanice <- "Bystřice nad Pernštejnem"
# Volitelný výřez dat; NA = celé dostupné období. Formát YYYY-MM-DD.
od <- NA_character_
do <- NA_character_
kvalita_ok <- 0L             # stejně jako v původních skriptech
pokryti_mesice <- 0.90
pokryti_roku <- 0.95
# SRA/06:00: ranní měření za předchozích 24 hodin. Připisujeme předchozímu dni.
# https://www.chmi.cz/namerena-data/data-z-mericich-stanic/hodinovy-uhrn-srazek
# https://opendata.chmi.cz/meteorology/climate/Klimatologicka_data_popis.pdf
# 0 použijte jen tehdy, pokud jiný export již obsahuje klimatologické datum.
posun_srazek <- -1L
vystupni_slozka <- "vystupy_pocasi"

# 2. BALÍČKY -----------------------------------------------------------------
balicky <- c("jsonlite", "dplyr", "tidyr", "lubridate", "ggplot2", "patchwork", "svglite")
chybi <- balicky[!vapply(balicky, requireNamespace, logical(1), quietly = TRUE)]
if (length(chybi)) install.packages(chybi, repos = "https://cloud.r-project.org")
library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)
library(patchwork)

if (length(soubor) != 1L || is.na(soubor) || !file.exists(soubor)) {
  stop("Vyberte jeden existující JSON v proměnné 'soubor'.", call. = FALSE)
}
stopifnot(pokryti_mesice > 0, pokryti_mesice <= 1,
          pokryti_roku > 0, pokryti_roku <= 1, posun_srazek %in% c(-1L, 0L))

# 3. NAČTENÍ A KONTROLA STRUKTURY ---------------------------------------------
# Záměrně čteme matici, ne 1,4 milionu řádků samostatně přes bind_rows.
# Číselné sloupce mohou být po načtení textové kvůli prázdným hodnotám VAL.
cti_chmu <- function(soubor) {
  j <- jsonlite::fromJSON(soubor, simplifyVector = TRUE, simplifyMatrix = TRUE)
  d <- j$data$data
  hlavicka <- strsplit(d$header, ",", fixed = TRUE)[[1]]
  ocekavana <- c("STATION", "ELEMENT", "VTYPE", "DT", "VAL", "FLAG", "QUALITY")
  if (!identical(hlavicka, ocekavana)) stop("Neočekávaná hlavička JSONu.")
  m <- d$values
  # Záložní větev pro export s JSON null či jinými kombinacemi typů.
  if (!is.matrix(m)) {
    if (!is.list(m) || !length(m)) stop("JSON neobsahuje tabulku hodnot.")
    m <- t(vapply(m, function(r) {
      if (length(r) != 7L) stop("Neočekávaná délka řádku.")
      vapply(r, function(x) if (is.null(x) || !length(x)) NA_character_
             else as.character(x), character(1))
    }, character(7)))
  }
  if (ncol(m) != 7L || nrow(m) == 0L) stop("Neplatná tabulka hodnot.")
  id <- unique(m[, 1L])
  if (length(id) != 1L || anyNA(id) || !nzchar(id)) {
    stop("Vstup musí obsahovat právě jednu stanici s platným ID.")
  }
  # Zachování všech teplotních prvků z původního skriptu + SRA pro export.
  vyber <- m[, 2L] %in% c("T", "TMA", "TMI", "TPM", "TMInoc", "SRA")
  tab <- as.data.frame(m[vyber, , drop = FALSE], stringsAsFactors = FALSE)
  names(tab) <- hlavicka
  if (!nrow(tab)) stop("V souboru nejsou teplotní ani srážkové prvky.")
  tab
}

zaznamy <- cti_chmu(soubor) %>%
  mutate(datum_mereni = as.Date(substr(DT, 1, 10), format = "%Y-%m-%d"),
         datum = datum_mereni + if_else(ELEMENT == "SRA" & VTYPE == "06:00",
                                       posun_srazek, 0L),
         hodnota = suppressWarnings(as.numeric(VAL)),
         QUALITY = suppressWarnings(as.numeric(QUALITY)),
         kvalitni = is.finite(hodnota) & QUALITY %in% kvalita_ok &
           (ELEMENT != "SRA" | hodnota >= 0)) %>%
  arrange(datum, ELEMENT, VTYPE)
if (anyNA(zaznamy$datum)) stop("Některý záznam nemá platné datum.")
id_stanice <- unique(zaznamy$STATION)
# Volitelný slovník názvů, nikoli omezení podporovaných stanic.
# ČHMÚ: https://opendata.chmi.cz/meteorology/climate/historical/metadata/meta1.json
stanice_nazvy <- c("0-203-0-11686" = "Bystřice nad Pernštejnem",
                   "0-203-0-11661" = "Jihlava",
                   "0-203-0-41601049001" = "Jihlava – Hruškové Dvory")
if (is.na(nazev_stanice) || !nzchar(nazev_stanice)) {
  nazev_stanice <- if (id_stanice %in% names(stanice_nazvy))
    unname(stanice_nazvy[id_stanice]) else paste("Stanice", id_stanice)
}
vystup <- file.path(vystupni_slozka, gsub("[^A-Za-z0-9_-]", "_", id_stanice))
dir.create(vystup, recursive = TRUE, showWarnings = FALSE)
uloz_csv <- function(tab, nazev) {
  write.csv2(tab, file.path(vystup, paste0(nazev, ".csv")),
             row.names = FALSE, na = "", fileEncoding = "UTF-8")
}
uloz_csv(zaznamy, "zaznamy_teploty_srazky")

# 4. DENNÍ DATA --------------------------------------------------------------
# T/AVG je denní průměr, nikoli průměr ze tří termínů vypočtený znovu.
# SRA/06:00 je denní úhrn v mm; API30, SNO ani jiné prvky nejsou srážky.
# Duplicity se nesmějí sčítat: shodné hodnoty sjednotíme, rozpory zastaví skript.
vyber_denni <- function(prvek, typ, nazev) {
  x <- zaznamy %>% filter(ELEMENT == prvek, VTYPE == typ) %>%
    transmute(datum, hodnota = if_else(kvalitni, hodnota, NA_real_)) %>%
    distinct()
  # Pokud pro stejný den existuje platný a neplatný údaj, použije se platný.
  if (anyDuplicated(x$datum[!is.na(x$hodnota)])) {
    stop("Rozporné platné denní záznamy: ", prvek, "/", typ)
  }
  x <- x %>% group_by(datum) %>%
    summarise(hodnota = if (all(is.na(hodnota))) NA_real_ else
      hodnota[!is.na(hodnota)][1L], .groups = "drop")
  names(x)[2L] <- nazev
  x
}
teploty <- vyber_denni("T", "AVG", "teplota_C")
srazky <- vyber_denni("SRA", "06:00", "srazky_mm")
if (any(zaznamy$ELEMENT == "SRA") && !nrow(srazky)) {
  warning("SRA existuje, ale nikoli ve známém denním termínu 06:00; neagreguji jej.")
}
# Rozsah určí skutečně použitelné údaje obou veličin, ne prázdné záznamy.
platna_data <- c(teploty$datum[!is.na(teploty$teplota_C)],
                 srazky$datum[!is.na(srazky$srazky_mm)])
if (!length(platna_data)) stop("Žádné platné hodnoty T/AVG ani SRA/06:00.")
# Volitelný výřez omezuje skutečný dostupný rozsah, nevytváří budoucí měření.
prevod_data <- function(x) {
  d <- as.Date(x, format = "%Y-%m-%d")
  if (!is.na(x) && is.na(d)) stop("Neplatné datum v nastavení od/do.")
  d
}
od_data <- prevod_data(od); do_data <- prevod_data(do)
zacatek <- min(platna_data); konec <- max(platna_data)
if (!is.na(od_data)) zacatek <- max(zacatek, od_data)
if (!is.na(do_data)) konec <- min(konec, do_data)
if (zacatek > konec) stop("Zvolené období neobsahuje dostupná data.")
denne <- data.frame(datum = seq.Date(zacatek, konec, by = "day")) %>%
  left_join(teploty, by = "datum") %>% left_join(srazky, by = "datum") %>%
  mutate(stanice = id_stanice, rok = year(datum), mesic = floor_date(datum, "month")) %>%
  arrange(datum)
ma_teploty <- any(!is.na(denne$teplota_C))
ma_srazky <- any(!is.na(denne$srazky_mm))
if (!ma_teploty && !ma_srazky) stop("Ve zvoleném období nejsou platná data.")
if (!ma_teploty) message("Teploty nejsou dostupné, vytvářím srážkové grafy.")
if (!ma_srazky) message("Srážky nejsou dostupné, vytvářím pouze teplotní grafy.")
uloz_csv(denne, "pocasi_denni")

# 5. MĚSÍČNÍ A ROČNÍ AGREGACE ------------------------------------------------
# Teplota: průměr z platných denních průměrů. Stejné limity jako dříve.
# Srážky: součet, pouze při 100% pokrytí celého kalendářního období.
# Neúplné srážky neodhadujeme ani nepřepočítáváme. Nula je platné měření.
bezpecny_prumer <- function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
mesicni <- denne %>% group_by(rok, mesic) %>%
  summarise(dnu_ocekavano = as.integer(days_in_month(first(mesic))),
            dnu_T = sum(!is.na(teplota_C)), dnu_SRA = sum(!is.na(srazky_mm)),
            prumer_raw = bezpecny_prumer(teplota_C),
            soucet_raw = sum(srazky_mm, na.rm = TRUE), .groups = "drop") %>%
  mutate(pokryti_T = dnu_T / dnu_ocekavano, pokryti_SRA = dnu_SRA / dnu_ocekavano,
         prumer_C = if_else(pokryti_T >= pokryti_mesice, prumer_raw, NA_real_),
         uhrn_mm = if_else(dnu_SRA == dnu_ocekavano, soucet_raw, NA_real_),
         datum = mesic + floor(dnu_ocekavano / 2), stanice = id_stanice) %>%
  select(-prumer_raw, -soucet_raw) %>% arrange(mesic)
mesice_ok <- mesicni %>% group_by(rok) %>%
  summarise(pocet_mesicu_T_ok = sum(!is.na(prumer_C)), .groups = "drop")
rocni <- denne %>% group_by(rok) %>%
  summarise(dnu_ocekavano = if (leap_year(first(rok))) 366L else 365L,
            dnu_T = sum(!is.na(teplota_C)), dnu_SRA = sum(!is.na(srazky_mm)),
            prumer_raw = bezpecny_prumer(teplota_C),
            soucet_raw = sum(srazky_mm, na.rm = TRUE), .groups = "drop") %>%
  left_join(mesice_ok, by = "rok") %>%
  mutate(pokryti_T = dnu_T / dnu_ocekavano, pokryti_SRA = dnu_SRA / dnu_ocekavano,
         prumer_C = if_else(pokryti_T >= pokryti_roku & pocet_mesicu_T_ok == 12L,
                           prumer_raw, NA_real_),
         uhrn_mm = if_else(dnu_SRA == dnu_ocekavano, soucet_raw, NA_real_),
         datum = make_date(rok, 7, 1), stanice = id_stanice) %>%
  select(-prumer_raw, -soucet_raw) %>% arrange(rok)
uloz_csv(mesicni, "pocasi_mesicni")
uloz_csv(rocni, "pocasi_rocni")

# 6. AUDIT -------------------------------------------------------------------
# Výstup uvádí skutečný počet využitelných hodnot a počet úplných agregací.
prehled <- data.frame(stanice = id_stanice, nazev = nazev_stanice,
  od = zacatek, do = konec, dnu_celkem = nrow(denne),
  dnu_T_ok = sum(!is.na(denne$teplota_C)), dnu_SRA_ok = sum(!is.na(denne$srazky_mm)),
  dnu_T_chybi = sum(is.na(denne$teplota_C)), dnu_SRA_chybi = sum(is.na(denne$srazky_mm)),
  mesice_T_ok = sum(!is.na(mesicni$prumer_C)), mesice_SRA_ok = sum(!is.na(mesicni$uhrn_mm)),
  roky_T_ok = sum(!is.na(rocni$prumer_C)), roky_SRA_ok = sum(!is.na(rocni$uhrn_mm)),
  posun_SRA_dny = posun_srazek)
print(prehled)
uloz_csv(prehled, "kontrola_dat")

# 7. GRAFICKÝ STYL -----------------------------------------------------------
# Jeden obrázek, dvě svisle zarovnané osy (°C a mm), bez zkreslující dvojité osy.
# Explicitní skupiny čar zabrání propojení přes chybějící den/měsíc/rok.
segmenty <- function(x, sloupec) {
  x$usek <- cumsum(is.na(x[[sloupec]]))
  x[!is.na(x[[sloupec]]), , drop = FALSE]
}
barva_T <- "#B84C32"
barva_T_den <- "#D6A28D"
barva_SRA <- "#2878A5"
tema_prace <- theme_minimal(base_size = 12, base_family = "sans") +
  theme(plot.title = element_text(face = "bold", size = 17, colour = "#172A3A"),
        plot.subtitle = element_text(size = 11, colour = "#475569"),
        plot.title.position = "plot", plot.caption.position = "plot",
        plot.caption = element_text(size = 9, hjust = 0, colour = "#52616B"),
        axis.title = element_text(face = "bold", colour = "#283746"),
        axis.text = element_text(colour = "#344054"),
        panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = "#E2E7EB", linewidth = 0.35),
        axis.line = element_line(colour = "#A5AFB9", linewidth = 0.3),
        legend.position = "top", legend.justification = "left",
        plot.margin = margin(8, 15, 8, 10),
        plot.background = element_rect(fill = "white", colour = NA))
obdobi <- paste(format(zacatek, "%d. %m. %Y"), "–", format(konec, "%d. %m. %Y"))
# Rozsah x musí být shodný v obou panelech; zaokrouhlení na celé kalendářní roky
# pro roční graf a měsíce pro měsíční graf, nikoli ručně zadané letopočty.

osa_x <- function(meritko) {
  lim <- switch(meritko,
                den = c(zacatek, konec),
                mesic = c(
                  floor_date(zacatek, "month"),
                  floor_date(konec, "month") +
                    as.integer(days_in_month(konec)) - 1L
                ),
                rok = c(
                  make_date(year(zacatek), 1, 1),
                  make_date(year(konec), 12, 31)
                )
  )
  
  delka <- as.numeric(diff(lim))
  znacky <- pretty(lim, n = 9)
  
  list(
    scale_x_date(
      expand = expansion(mult = 0.015, add = 0.5),
      breaks = znacky,
      date_labels = if (delka <= 90) {
        "%d.%m.%Y"
      } else if (delka <= 730) {
        "%m/%Y"
      } else {
        "%Y"
      }
    ),
    coord_cartesian(xlim = lim)
  )
}

prazdny_panel <- function(p, datum, text) {
  p + annotate("text", x = datum, y = 0, label = text, colour = "#64748B", size = 4)
}
teplotni_panel <- function(meritko) {
  p <- ggplot() + geom_hline(yintercept = 0, colour = "#9AA4AE",
      linewidth = 0.35, linetype = "dashed") + osa_x(meritko) + tema_prace +
    labs(x = NULL, y = "Teplota vzduchu (°C)")
  if (meritko == "den") {
    p <- p + geom_line(data = segmenty(denne, "teplota_C"),
      aes(datum, teplota_C, group = usek, colour = "Denní průměr"),
      linewidth = 0.25, alpha = 0.5) +
      geom_line(data = segmenty(mesicni, "prumer_C"),
        aes(datum, prumer_C, group = usek, colour = "Měsíční průměr"), linewidth = 0.7) +
      scale_colour_manual(name = NULL, values = c("Denní průměr" = barva_T_den,
        "Měsíční průměr" = barva_T), breaks = c("Denní průměr", "Měsíční průměr"))
    # Izolovaná denní měření nesmějí zmizet, pokud nemají sousední den.
    d <- segmenty(denne, "teplota_C") %>% group_by(usek) %>% filter(n() == 1) %>% ungroup()
    p <- p + geom_point(data = d, aes(datum, teplota_C), colour = barva_T, size = 1)
  } else {
    d <- segmenty(if (meritko == "mesic") mesicni else rocni, "prumer_C")
    p <- p + geom_line(data = d, aes(datum, prumer_C, group = usek),
      colour = barva_T, linewidth = 0.8) +
      geom_point(data = d, aes(datum, prumer_C), colour = barva_T,
                 size = if (meritko == "rok") 1.9 else 0.8)
    if (!nrow(d)) p <- prazdny_panel(p, zacatek + floor(as.numeric(konec-zacatek)/2),
      "Žádné období nesplnilo požadované pokrytí")
    p <- p + labs(y = if (meritko == "rok") "Roční průměr (°C)" else "Měsíční průměr (°C)")
  }
  p
}
srazkovy_panel <- function(meritko) {
  d <- switch(meritko, den = denne %>% mutate(uhrn_mm = srazky_mm),
              mesic = mesicni, rok = rocni)
  p <- ggplot(d, aes(datum, uhrn_mm)) +
    geom_col(fill = barva_SRA, width = switch(meritko, den = 0.9, mesic = 25, rok = 300),
             na.rm = TRUE) + osa_x(meritko) + tema_prace +
    scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.08))) +
    labs(x = NULL, y = switch(meritko, den = "Denní úhrn (mm)",
         mesic = "Měsíční úhrn (mm)", rok = "Roční úhrn (mm)"))
  # Chybějící období odlišíme šedou značkou u nuly; skutečná nula zůstává bez značky.
  chyb <- d[is.na(d$uhrn_mm), , drop = FALSE]
  if (nrow(chyb)) p <- p + geom_point(data = chyb, aes(datum, 0),
    inherit.aes = FALSE, shape = 4, size = if (meritko == "den") 0.7 else 1.4,
    colour = "#9CA3AF", alpha = 0.7)
  if (all(is.na(d$uhrn_mm))) p <- prazdny_panel(p,
    zacatek + floor(as.numeric(konec-zacatek)/2), "Žádný úplný srážkový úhrn")
  p
}

# 8. SESTAVENÍ A EXPORT GRAFŮ ------------------------------------------------
vytvor_graf <- function(meritko) {
  panely <- list()
  if (ma_teploty) panely <- c(panely, list(teplotni_panel(meritko)))
  if (ma_srazky) panely <- c(panely, list(srazkovy_panel(meritko)))
  # Časové popisky jen dole; měřítko je stejné v obou panelech.
  if (length(panely) > 1L) panely[[1L]] <- panely[[1L]] +
    theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
  n <- length(panely)
  panely[[n]] <- panely[[n]] + labs(x = "Rok / datum")
  titul <- switch(meritko, den = "Denní průběh počasí", mesic = "Měsíční průběh počasí",
                  rok = "Dlouhodobý vývoj počasí")
  veliciny <- paste(c(if (ma_teploty) "teplota vzduchu", if (ma_srazky) "srážky"), collapse = " a ")
  metodika_T <- if (ma_teploty && meritko == "rok") {
    sprintf("Teplota: pokrytí roku ≥ %.0f %% a každého měsíce ≥ %.0f %%.",
            100*pokryti_roku, 100*pokryti_mesice)
  } else if (ma_teploty) {
    sprintf("Měsíční teplota: pokrytí ≥ %.0f %%.", 100*pokryti_mesice)
  } else ""
  metodika_SRA <- if (ma_srazky) paste0(
    if (meritko != "den") "Srážkové úhrny pouze při 100% pokrytí. " else "",
    "Šedé křížky = chybějící údaje. SRA: posun data ", posun_srazek, " den/dny.") else ""
  wrap_plots(panely, ncol = 1, heights = rep(1, n)) +
    plot_annotation(title = paste(titul, "–", nazev_stanice),
      subtitle = paste0(veliciny, " | ", obdobi, " | ", id_stanice),
      caption = paste(c(paste0("Zdroj: ČHMÚ, denní klimatologická data; vlastní zpracování v R. QUALITY = ",
        paste(kvalita_ok, collapse = ", "), ". Chybějící data nejsou interpolována."),
        metodika_T, metodika_SRA)[nzchar(c("zdroj", metodika_T, metodika_SRA))], collapse = "\n"),
      theme = tema_prace)
}
uloz_graf <- function(graf, nazev, sirka = 12, vyska = if (ma_teploty && ma_srazky) 7.4 else 4.8) {
  ggsave(file.path(vystup, paste0(nazev, ".png")), plot = graf,
         width = sirka, height = vyska, units = "in", dpi = 300, bg = "white")
  ggsave(file.path(vystup, paste0(nazev, ".svg")), plot = graf,
         device = svglite::svglite, width = sirka, height = vyska, units = "in", bg = "white")
}
graf_denni <- vytvor_graf("den")
graf_mesicni <- vytvor_graf("mesic")
graf_rocni <- vytvor_graf("rok")
uloz_graf(graf_denni, "graf_denni")
uloz_graf(graf_mesicni, "graf_mesicni")
uloz_graf(graf_rocni, "graf_rocni")
writeLines(capture.output(sessionInfo()), file.path(vystup, "sessionInfo.txt"))
print(graf_denni)
print(graf_mesicni)
print(graf_rocni) # hlavní graf zůstane zobrazený v RStudio
message("Hotovo. Výstupy: ", normalizePath(vystup))
