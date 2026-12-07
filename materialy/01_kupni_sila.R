# ============================================================
# Co si můžeme koupit za průměrnou mzdu?
# Data: Český statistický úřad | 1993–2025
# ============================================================
# Ctrl+Enter spustí aktuální řádek nebo výběr.
# Source spustí celý skript. Postupujte nejprve po jednotlivých blocích.
# Console = příkazy a výsledky; Environment = objekty; Plots = grafy.
# Text za znakem # je komentář, R ho nevykonává.

# 1. Seznámení s R ------------------------------------
2 + 3
100 / 4
mzda <- 5904                  # <- uloží hodnotu pod zvoleným názvem
cena_chleba <- 9.60           # R používá desetinnou tečku
mzda / cena_chleba            # kolik kilogramů chleba?

ceny <- c(10, 20, 40)         # c() spojí hodnoty do vektoru
mzda / ceny                   # jeden příkaz, tři výpočty najednou!
mean(ceny)                    # aritmetický průměr
ceny[ceny > 15]               # výběr hodnot podle podmínky
round(mzda / ceny, 1)         # zaokrouhlení na jedno desetinné místo

ukazka <- data.frame(rok = 1993:1995, mzda = c(5904, 7004, 8307))
ukazka
ukazka$mzda                   # $ vybere sloupec tabulky
plot(ukazka$rok, ukazka$mzda, type = "b")  # graf bez knihoven

# 2. KNIHOVNY ------------------------------------------------
# Instalace pouze poprvé; internet je potřeba při instalaci.
# Následující příkaz nainstaluje jen chybějící balíčky.
balicky <- c("openxlsx", "ggplot2")
chybi <- balicky[!balicky %in% rownames(installed.packages())]
if (length(chybi) > 0) install.packages(chybi, repos = "https://cloud.r-project.org")
library(openxlsx)            # načítání souborů Excel
library(ggplot2)             # tvorba grafů

# NAČTENÍ DAT ------------------------------------------------
getwd()
list.files()
soubory <- c("32018122_0503.xlsx", "32018126_0506.xlsx", "32018126_0304.xlsx")
if (!all(file.exists(soubory))) stop("Nastavte pracovní složku se třemi XLSX soubory ČSÚ.")

stare <- read.xlsx(soubory[1], sheet = 1, startRow = 3) # Načtení starších mezd od třetího řádku
View(stare)                                             # Zobrazení tabulky

nove <- read.xlsx(soubory[2], sheet = 1, startRow = 3)  # Načtení novějších mezd od třetího řádku
View(nove)                                              # Zobrazení tabulky

surove <- read.xlsx(soubory[3], sheet = 1,              # Načtení surových dat, tečky nahradíme NA  
                    na.strings = ".", startRow = 3)                      
View(surove)                                            # Zobrazení tabulky


# ZPRACOVÁNÍ STARŠÍCH MEZD -----------------------------------

roky1 <- names(stare)[2:18]     # Výběr názvů sloupců obsahujících roky
roky1 <- trimws(roky1)          # Odstranění mezer na začátku a konci textu
roky1 <- substr(roky1, 1, 4)    # Ponechání prvních čtyř znaků
roky1 <- as.integer(roky1)      # Převod textu na celá čísla

mzdy1 <- stare[1, 2:18]         # Výběr mezd z prvního řádku a sloupců 2 až 18
mzdy1 <- unlist(mzdy1)          # Převod jednořádkové tabulky na vektor
mzdy1 <- as.numeric(mzdy1)      # Převod hodnot na čísla

tabulka1 <- data.frame(rok = roky1, mzda = mzdy1) # Vytvoření tabulky se dvěma sloupci
View(tabulka1)                                  # Zobrazení výsledné tabulky


# 6. ZPRACOVÁNÍ NOVĚJŠÍCH MEZD ----------------------------------

roky2 <- names(nove)[3:23]      # Výběr názvů sloupců obsahujících roky
roky2 <- trimws(roky2)          # Odstranění mezer na začátku a konci textu
roky2 <- substr(roky2, 1, 4)    # Ponechání prvních čtyř znaků
roky2 <- as.integer(roky2)      # Převod textu na celá čísla

mzdy2 <- nove[1, 3:23]          # Výběr mezd z prvního řádku a sloupců 3 až 23
mzdy2 <- unlist(mzdy2)          # Převod jednořádkové tabulky na vektor
mzdy2 <- as.numeric(mzdy2)      # Převod hodnot na čísla

tabulka2 <- data.frame(rok = roky2, mzda = mzdy2) # Vytvoření tabulky se dvěma sloupci
View(tabulka2)                                  # Zobrazení výsledné tabulky

#  SPOJENÍ OBOU TABULEK ---------------------------------------

mzdy <- rbind(tabulka1, tabulka2)  # Spojení obou tabulek pod sebe
View(mzdy)                         # Zobrazení spojené tabulky

mzdy[mzdy$rok %in% 2005:2009, ]    # Zobrazení let, pro které máme dva údaje

mzdy <- aggregate(mzda ~ rok, mzdy, mean) # Seskupení podle roku a výpočet průměru
View(mzdy)                                # Zobrazení výsledné tabulky


# KONTROLA VÝSLEDKŮ -----------------------------------------

range(mzdy$rok)                  # Nejstarší a nejnovější rok (1993 a 2025)
nrow(mzdy)                       # Počet řádků (očekáváme 33)
sum(is.na(mzdy$mzda))            # Počet chybějících hodnot (očekáváme 0)

# ZPRACOVÁNÍ CEN VÝROBKŮ ---------------------------------------

roky <- names(surove)[7:39]       # Výběr názvů sloupců obsahujících roky
roky <- trimws(roky)              # Odstranění případných mezer
roky <- substr(roky, 1, 4)        # Ponechání prvních čtyř znaků
roky <- as.integer(roky)          # Převod textu na celá čísla

polozky <- surove[2:64, 1]        # Výběr názvů výrobků z prvního sloupce
polozky <- as.character(polozky)  # Převod na text
polozky <- trimws(polozky)        # Odstranění případných mezer

jednotky <- surove[2:64, 2]        # Výběr měrných jednotek z druhého sloupce
jednotky <- as.character(jednotky) # Převod na text

ceny <- surove[2:64, 7:39]        # Výběr části tabulky obsahující ceny
View(ceny)                       # Zobrazení tabulky cen

roky                             # Zobrazení všech roků
polozky                          # Zobrazení všech výrobků
jednotky                         # Zobrazení měrných jednotek

length(roky)                     # Počet roků
length(polozky)                  # Počet výrobků
anyDuplicated(polozky)           # Kontrola duplicitních názvů (očekáváme 0)


# PŘEVOD CEN DO DLOUHÉ TABULKY ---------------------------------

matice_cen <- sapply(ceny, as.numeric) # Převod všech sloupců cen na čísla
View(matice_cen)                       # Zobrazení matice cen

pocet_roku <- length(roky)             # Zjištění počtu roků
pocet_polozek <- length(polozky)       # Zjištění počtu výrobků

rok <- rep(roky, each = pocet_polozek) # Každý rok zopakujeme pro všechny výrobky
polozka <- rep(polozky, pocet_roku)    # Seznam výrobků zopakujeme pro každý rok
jednotka <- rep(jednotky, pocet_roku)  # Stejně zopakujeme měrné jednotky
cena <- as.vector(matice_cen)          # Převedeme matici cen na jediný vektor

data <- data.frame(rok, polozka, jednotka, cena) # Vytvoření dlouhé tabulky
View(data)                                      # Zobrazení výsledné tabulky

dim(data)                        # Počet řádků a sloupců
head(data)                       # Zobrazení prvních šesti řádků


# PŘIPOJENÍ ÚDAJŮ O MZDÁCH -------------------------------------

data <- merge(data, mzdy, by = "rok", all.x = TRUE) # Připojení mezd podle roku
View(data)                                          # Zobrazení spojené tabulky

sum(is.na(data$mzda))             # Počet chybějících mezd (očekáváme 0)


# VÝPOČET KUPNÍ SÍLY ------------------------------------------

data$cena[data$cena <= 0] <- NA   # Nulové a záporné ceny nahradíme NA
data$cena[!is.finite(data$cena)] <- NA # Odstranění neplatných číselných hodnot

data$mnozstvi <- data$mzda / data$cena # Kolik výrobků lze koupit za jednu mzdu

View(data)                       # Zobrazení tabulky s kupní silou

data[data$rok == 1993, ]         # Zobrazení kupní síly v roce 1993
data[data$rok == 2025, ]         # Zobrazení kupní síly v roce 2025

data[data$polozka == "Chléb konzumní kmínový", ] # Vývoj kupní síly u chleba


# VÝPOČET INDEXU KUPNÍ SÍLY ------------------------------------
zakladni_rok <- 1993                       # Nejstarší možný základní rok

zaklad <- data[data$rok >= zakladni_rok, ]  # Výběr údajů od základního roku
zaklad <- zaklad[!is.na(zaklad$mnozstvi), ] # Odstranění chybějících hodnot
zaklad <- zaklad[order(zaklad$rok), ]      # Seřazení od nejstaršího roku

View(zaklad)                              # Zobrazení dostupných hodnot

zaklad <- zaklad[!duplicated(zaklad$polozka), ] # Ponechání prvního záznamu každého výrobku

zaklad <- zaklad[, c("polozka", "rok", "mnozstvi")] # Výběr potřebných sloupců

names(zaklad)[2] <- "rok_zakladu"          # Přejmenování sloupce s rokem
names(zaklad)[3] <- "zaklad"               # Přejmenování sloupce s množstvím

View(zaklad)                              # Zobrazení referenčních hodnot a jejich roků

pozice <- match(data$polozka, zaklad$polozka) # Vyhledání odpovídajících výrobků

data$zaklad <- zaklad$zaklad[pozice]           # Přiřazení referenční hodnoty
data$rok_zakladu <- zaklad$rok_zakladu[pozice] # Přiřazení skutečného základního roku

data$index <- data$mnozstvi / data$zaklad  # Výpočet poměru vůči základní hodnotě
data$index <- data$index * 100            # Převod poměru na index se základem 100

data$index[!is.finite(data$index)] <- NA   # Neplatné hodnoty nahradíme NA

View(data)                                # Zobrazení kompletní výsledné tabulky

# KONTROLA VÝSLEDKŮ -------------------------------------------

kontrola <- data[data$rok == zakladni_rok, ] # Výběr základního roku
View(kontrola)                              # Kontrola vypočtených hodnot

unique(kontrola$index)            # V základním roce očekáváme 100 nebo NA

chleb <- data[data$polozka == "Chléb konzumní kmínový", ] # Výběr chleba
View(chleb)                                            # Zobrazení vývoje kupní síly

chleb[chleb$rok == 1993, ]       # Kontrola hodnoty v roce 1993

# Příklad: 5904 Kč / 9,60 Kč = 615 kg chleba
# Index 100 znamená stejnou kupní sílu jako v základním roce.
# Index 200 znamená dvojnásobnou kupní sílu.
# Index 50 znamená poloviční kupní sílu.


# VÝBĚR VÝROBKŮ PRO GRAF --------------------------------------

data$polozka <- gsub("[0-9]+\\)", "", data$polozka) # Odstranění odkazů na poznámky (6), 12) apod.)
data$polozka <- trimws(data$polozka)               # Odstranění přebytečných mezer na okrajích

platne <- data[!is.na(data$index), ] # Výběr řádků s dostupným indexem

dostupne <- unique(platne$polozka)   # Výběr výrobků bez opakování
dostupne <- sort(dostupne)           # Seřazení výrobků podle abecedy

dostupne                            # Zobrazení všech dostupných výrobků

seznam <- shQuote(dostupne, type = "cmd") # Uzavření názvů do dvojitých uvozovek
seznam <- paste0(seznam, ",")             # Přidání čárky za každý název
cat(seznam, sep = "\n")                   # Vypsání každého výrobku na samostatný řádek# Zkopírujte vypsaný seznam do funkce c().

# Pomocí komentářů (#) vybírejte výrobky, které chcete zobrazit.

vyber <- c(
  # "Máslo čerstvé",
  "Chléb konzumní kmínový",
  "Konzumní brambory",
  "Kuře kuchané celé",
  # "Motorová nafta",
  "Vepřová pečeně",
  # "Vstupenka do kina",
  NULL
)

vyber                              # Zobrazení vybraných výrobků
vyber %in% dostupne                # Kontrola dostupnosti vybraných výrobků

graf_data <- data[data$polozka %in% vyber, ] # Výběr odpovídajících řádků
View(graf_data)                             # Zobrazení dat pro graf


graf <- ggplot(graf_data, aes(x = rok, y = index, colour = polozka)) # Nastavení os a barev

graf <- graf + geom_line()        # Přidání spojnicového grafu
graf                             # Zobrazení grafu


# VÝBĚR VÝROBKŮ S NEJVĚTŠÍ ZMĚNOU -----------------------------

posledni_rok <- max(data$rok)                  # Zjištění posledního dostupného roku

zmeny <- data[data$rok == posledni_rok, ]      # Výběr údajů z posledního roku
zmeny <- zmeny[!is.na(zmeny$index), ]          # Odstranění chybějících hodnot

zmeny$zmena <- zmeny$index - 100              # Procentní změna kupní síly
View(zmeny)                                   # Zobrazení výsledků

pocet <- 3                                    # Počet výrobků (zkuste 3, 5 nebo 10)

# Výrobky, které relativně ke mzdě nejvíce zdražily

zdrazily <- zmeny[zmeny$index < 100, ]         # Výrobky s poklesem kupní síly
zdrazily <- zdrazily[order(zdrazily$index), ]   # Seřazení od nejnižšího indexu
zdrazily <- head(zdrazily, pocet)             # Výběr prvních N výrobků
View(zdrazily)                                # Zobrazení výsledků

# Výrobky, které relativně ke mzdě nejvíce zlevnily

zlevnily <- zmeny[zmeny$index > 100, ]         # Výrobky s růstem kupní síly
zlevnily <- zlevnily[order(zlevnily$index, decreasing = TRUE), ] # Seřazení sestupně
zlevnily <- head(zlevnily, pocet)             # Výběr prvních N výrobků
View(zlevnily)                                # Zobrazení výsledků

# VÝBĚR VÝROBKŮ PRO GRAF --------------------------------------

# vyber <- zdrazily$polozka                   # Pouze nejvíce zdražující výrobky
# vyber <- zlevnily$polozka                   # Pouze nejvíce zlevňující výrobky
vyber <- c(zdrazily$polozka, zlevnily$polozka) # Obě skupiny dohromady

vyber                                        # Zobrazení vybraných výrobků

graf_data <- data[data$polozka %in% vyber, ]  # Výběr dat pro graf
View(graf_data)                               # Zobrazení dat pro graf

# TVORBA SPOJNICOVÉHO GRAFU ------------------------------------

graf <- ggplot(graf_data, aes(x = rok, y = index, colour = polozka)) # Nastavení os a barev

graf <- graf + geom_line()        # Přidání spojnicového grafu
graf                             # Zobrazení grafu

graf <- graf + geom_hline(yintercept = 100, linetype = "dashed") # Referenční čára
graf                             # Zobrazení grafu s referenční čárou

graf <- graf + scale_x_continuous(breaks = seq(1995, 2025, 5)) # Popisky osy X po 5 letech

graf <- graf + labs(title = "Jak se změnila kupní síla průměrné mzdy?") # Nadpis

podnadpis <- paste("Srovnání s rokem", zakladni_rok, "(100)") # Vytvoření podnadpisu
graf <- graf + labs(subtitle = podnadpis) # Přidání podnadpisu

graf <- graf + labs(x = "Rok", y = "Index kupní síly") # Popisky os
graf <- graf + labs(colour = "Výrobek")               # Nadpis legendy

graf <- graf + labs(caption = "Zdroj: ČSÚ | Hrubé měsíční mzdy, prosincové ceny; metodiky mezd spojeny didakticky.") # Zdroj dat

graf <- graf + theme_minimal()    # Nastavení jednoduchého vzhledu
graf <- graf + theme(legend.position = "bottom") # Přesunutí legendy dolů

graf                             # Zobrazení výsledného grafu


# EXPERIMENTOVÁNÍ S GRAFEM -------------------------------------

graf + geom_point()               # Přidání bodů k jednotlivým hodnotám

graf + geom_point(size = 3)       # Zvětšení bodů

graf + theme_bw()                 # Černobílý vzhled grafu

graf + theme_classic()            # Klasický vzhled grafu

graf + facet_wrap(~ polozka)      # Samostatný graf pro každý výrobek

graf + theme(legend.position = "none") # Skrytí legendy

graf + facet_wrap(~ polozka) + theme(legend.position = "none") # Kombinace úprav


# EXPERIMENTOVÁNÍ S BARVAMI ------------------------------------

graf + scale_colour_brewer(palette = "Set1")    # Výrazné a kontrastní barvy
graf + scale_colour_brewer(palette = "Set2")    # Jemnější pastelové barvy
graf + scale_colour_brewer(palette = "Dark2")   # Tmavší výrazné barvy
graf + scale_colour_brewer(palette = "Paired")  # Dvojice příbuzných barev

graf + scale_colour_viridis_d()                # Barvy vhodné i pro barvoslepé
graf + scale_colour_viridis_d(option = "turbo") # Výrazná duhová paleta

graf + scale_colour_hue()                      # Rovnoměrně rozložené odstíny

# ULOŽENÍ VÝSLEDKŮ --------------------------------------------

getwd()                          # Zobrazení pracovní složky

ggsave("kupni_sila.png", plot = graf, width = 11, height = 6) # Uložení obrázku PNG

ggsave("kupni_sila.pdf", plot = graf, width = 11, height = 6,device = cairo_pdf) # Uložení grafu jako PDF

write.xlsx(data, "vysledky_kupni_sila.xlsx") # Export výsledné tabulky do Excelu


# BONUS: INTERAKTIVNÍ GRAF -------------------------------------

bonus <- c("plotly", "htmlwidgets") # Seznam potřebných balíčků

chybi <- bonus[!bonus %in% rownames(installed.packages())] # Zjištění chybějících balíčků

if (length(chybi) > 0) install.packages(chybi, repos = "https://cloud.r-project.org")

library(plotly)                   # Knihovna pro interaktivní grafy
library(htmlwidgets)              # Knihovna pro ukládání interaktivního obsahu

interaktivni <- ggplotly(graf)     # Převod grafu na interaktivní graf

interaktivni                      # Zobrazení interaktivního grafu

saveWidget(interaktivni, "kupni_sila_interaktivni.html",
           selfcontained = FALSE) # Uložení interaktivního grafu jako HTML

# Při sdílení HTML přiložte i složku kupni_sila_interaktivni_files.
# Najetím myší na graf zobrazíte konkrétní hodnoty.
# Kliknutím na výrobky v legendě je můžete skrývat a zobrazovat.