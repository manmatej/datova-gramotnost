
# ============================================================
# HISTORICKÝ VÝVOJ TEPLOTY VZDUCHU – JIHLAVA
# Zdroj dat: ČHMÚ
# ============================================================

# 1. Instalace balíčků (stačí provést jednou)

 install.packages(c("jsonlite", "dplyr", "tidyr",
                    "lubridate", "ggplot2"))

library(jsonlite)
library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)


# 2. Nastavení pracovní složky
# Uprav cestu podle umístění svých souborů

# setwd("C:/Data/CHMU")


# 3. Funkce pro načtení a vyčištění dat

nacti_data <- function(soubor) {
  
  json <- fromJSON(soubor)
  
  # Extrakce dat a názvů sloupců
  data <- as.data.frame(
    json$data$data$values,
    stringsAsFactors = FALSE
  )
  
  names(data) <- strsplit(
    json$data$data$header, ","
  )[[1]]
  
  # Výběr průměrných denních teplot
  data <- data %>%
    filter(ELEMENT == "T", VTYPE == "AVG") %>%
    transmute(
      stanice = STATION,
      datum = as.Date(substr(DT, 1, 10)),
      teplota = as.numeric(VAL),
      kvalita = as.numeric(QUALITY)
    ) %>%
    filter(
      !is.na(datum),
      is.finite(teplota),
      kvalita == 0
    ) %>%
    distinct() %>%
    arrange(datum)
  
  return(data)
}


# 4. Načtení obou souborů

data_stara <- nacti_data(
  "dly-0-203-0-11661.json"
)

data_nova <- nacti_data(
  "dly-0-203-0-41601049001.json"
)


# 5. Spojení dat

teploty <- bind_rows(data_stara, data_nova) %>%
  arrange(datum)

# Kontrola duplicitních dnů
stopifnot(!anyDuplicated(teploty$datum))


# 6. Kontrola výsledného datasetu

summary(teploty)

teploty %>%
  group_by(stanice) %>%
  summarise(
    od = min(datum),
    do = max(datum),
    pocet_dni = n(),
    prumer = mean(teplota),
    minimum = min(teplota),
    maximum = max(teplota)
  ) %>%
  print()


# 7. Doplnění chybějících dat v časové ose
# Chybějící teploty zůstanou jako NA.
# Nedochází k interpolaci ani odhadování hodnot.

teploty <- teploty %>%
  complete(
    datum = seq.Date(
      min(datum),
      max(datum),
      by = "day"
    )
  ) %>%
  arrange(datum)


# 8. Výpočet měsíčních průměrů
# Použijeme pouze měsíce s alespoň 90 % platných dnů.

mesicni <- teploty %>%
  mutate(mesic = floor_date(datum, "month")) %>%
  group_by(mesic) %>%
  summarise(
    pocet_dni = sum(!is.na(teplota)),
    pokryti = pocet_dni / days_in_month(first(mesic)),
    teplota = if (
      pokryti >= 0.9
    ) mean(teplota, na.rm = TRUE) else NA_real_,
    .groups = "drop"
  )


# 9. Výpočet ročních průměrů
# Použijeme pouze roky s alespoň 95 % platných dnů.

rocni <- teploty %>%
  mutate(rok = year(datum)) %>%
  group_by(rok) %>%
  summarise(
    pocet_dni = sum(!is.na(teplota)),
    pokryti = pocet_dni / ifelse(
      leap_year(first(rok)), 366, 365
    ),
    teplota = if (
      pokryti >= 0.95
    ) mean(teplota, na.rm = TRUE) else NA_real_,
    .groups = "drop"
  ) %>%
  mutate(datum = make_date(rok, 7, 1))


# 10. Graf denních a měsíčních teplot

graf_denni <- ggplot() +
  
  geom_hline(
    yintercept = 0,
    colour = "grey50",
    linetype = "dashed"
  ) +
  
  geom_line(
    data = teploty,
    aes(datum, teplota, colour = "Denní průměr"),
    linewidth = 0.25,
    alpha = 0.4,
    na.rm = TRUE
  ) +
  
  geom_line(
    data = mesicni,
    aes(mesic, teplota, colour = "Měsíční průměr"),
    linewidth = 0.7,
    na.rm = TRUE
  ) +
  
  scale_colour_manual(
    name = NULL,
    values = c(
      "Denní průměr" = "#90B6D8",
      "Měsíční průměr" = "#17558C"
    )
  ) +
  
  scale_x_date(
    date_breaks = "5 years",
    date_labels = "%Y"
  ) +
  
  labs(
    title = "Historický vývoj teploty vzduchu v Jihlavě",
    subtitle = "Denní a měsíční průměry teploty | 1961–2025",
    x = "Rok",
    y = "Teplota vzduchu (°C)",
    caption = "Zdroj: ČHMÚ | Chybějící data nejsou interpolována"
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    plot.title = element_text(face = "bold", size = 17),
    panel.grid.minor = element_blank(),
    legend.position = "top",
    plot.caption = element_text(colour = "grey40")
  )

print(graf_denni)


# 11. Graf ročních průměrů teploty

graf_rocni <- ggplot(
  rocni, aes(x = datum, y = teplota)
) +
  
  geom_line(
    colour = "#B84C32",
    linewidth = 1,
    na.rm = TRUE
  ) +
  
  geom_point(
    colour = "#B84C32",
    size = 2.5,
    na.rm = TRUE
  ) +
  
  scale_x_date(
    date_breaks = "5 years",
    date_labels = "%Y"
  ) +
  
  labs(
    title = "Průměrná roční teplota vzduchu v Jihlavě",
    subtitle = "Vývoj teploty v letech 1961–2025",
    x = "Rok",
    y = "Průměrná roční teplota (°C)",
    caption = "Zdroj: ČHMÚ | Zobrazeny pouze dostatečně úplné roky"
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    plot.title = element_text(face = "bold", size = 17),
    panel.grid.minor = element_blank()
  )

print(graf_rocni)


# 12. Uložení grafů ve vysokém rozlišení

ggsave(
  "Jihlava_denni_teploty.png",
  plot = graf_denni,
  width = 16,
  height = 7,
  dpi = 300
)

ggsave(
  "Jihlava_rocni_teploty.png",
  plot = graf_rocni,
  width = 14,
  height = 6,
  dpi = 300
)


# 13. Export vyčištěných dat do CSV

write.csv2(
  teploty,
  "Jihlava_denni_teploty.csv",
  row.names = FALSE
)

write.csv2(
  mesicni,
  "Jihlava_mesicni_teploty.csv",
  row.names = FALSE
)

write.csv2(
  rocni,
  "Jihlava_rocni_teploty.csv",
  row.names = FALSE
)
