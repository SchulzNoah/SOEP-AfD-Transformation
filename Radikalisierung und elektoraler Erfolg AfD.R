# Entwicklung des Zweitstimmenanteils der AfD -----------------------------

suppressMessages(library(tidyverse)) # Data Cleaning, Visualisierungen
library(sf)                          # Einlesen von shp-Files
library(extrafont)                   # Fonts
library(scales)                      # Prozentformatierung
library(grid)                        # unit()-Funktion für theme-Abstände
library(patchwork)                   # Kombination mehrerer Plots


# Einlesen der Datensätze -------------------------------------------------

# Einlesen BTW2025 Ergebnisse
btw25 <- readr::read_delim(
  file = "Data/BTW2025.csv",            # Name des Dokuments
  delim = ";",                          # Delimiter
  trim_ws = TRUE,                       # White Space (Leertasten werden entfernt bei variablenbezeichnung)
  skip = 9,                             # Ersten 9 Zeilen werden übersprungen, da nicht Bestandteil der Tabelle
  locale = locale(decimal_mark = ","),  # , als Dezimaltrennzeichen wurde verwendet
  show_col_types = FALSE)               # keine Ausgabe der Variablen


# Datensatz für AfD-Zweitstimmenanteile BTW2025 und 2021
afd_wk = btw25 %>% 
  filter(Gebietsart == "Wahlkreis",
         Stimme == 2,
         Gruppenart == "Partei",
         Gruppenname == "AfD") %>% 
  select(Gebietsnummer, Gebietsname, Gruppenname, DiffProzentPkt, Prozent)


# Einlesen LTW 2026 Sachsen-Anhalt Ergebnisse

ltw26 = readr::read_delim("Data/LTW_2026_Sachsen-Anhalt.csv",
                          delim = ";",
                          show_col_types = FALSE) |> 
  # nur relevante Zeile (Ergebnisse für ganz Sachsen-Anhalt)
  slice(3)

# Einlesen der Geodaten

# Wahlkreise
wk = st_read("Geodaten/btw25_geometrie_wahlkreise_shp_geo.shp",
             quiet = T)

# Länder
bundeslaender <- wk %>%
  group_by(LAND_NAME) %>% 
  summarise(geometry = st_union(geometry)) %>%
  ungroup()


# Datenaufbereitung -------------------------------------------------------

# Klassifikation der AfD-Landesverbände: Stand 1.12.2026

status_df <- tibble(
  bundesland = c(
    "Baden-Württemberg",
    "Bayern",
    "Berlin",
    "Brandenburg",
    "Bremen",
    "Hamburg",
    "Hessen",
    "Mecklenburg-Vorpommern",
    "Niedersachsen",
    "Nordrhein-Westfalen",
    "Rheinland-Pfalz",
    "Saarland",
    "Sachsen",
    "Sachsen-Anhalt",
    "Schleswig-Holstein",
    "Thüringen"
  ),
  status = c(
    "Verdachtsfall",
    "Verdachtsfall",
    "Keine öffentliche Einstufung",
    "Gesichert rechtsextremistisch",
    "Verdachtsfall",
    "Keine öffentliche Einstufung",
    "Verdachtsfall",
    "Keine öffentliche Einstufung",
    "Gesichert rechtsextremistisch",
    "Keine öffentliche Einstufung",
    "Keine öffentliche Einstufung",
    "Keine öffentliche Einstufung",
    "Gesichert rechtsextremistisch",
    "Gesichert rechtsextremistisch",
    "Keine öffentliche Einstufung",
    "Gesichert rechtsextremistisch"))

# Laden der Bundesländer-Geodaten
germany <- geodata::gadm(
  country = "DEU",
  level = 1,
  path = "Geodaten") %>%
  st_as_sf()


# Bundesländer umbenennen
germany <- germany %>%
  mutate(
    bundesland = recode(
      NAME_1,
      "Bavaria" = "Bayern",
      "Hesse" = "Hessen",
      "Lower Saxony" = "Niedersachsen",
      "North Rhine-Westphalia" = "Nordrhein-Westfalen",
      "Rhineland-Palatinate" = "Rheinland-Pfalz",
      "Saxony" = "Sachsen",
      "Saxony-Anhalt" = "Sachsen-Anhalt",
      "Thuringia" = "Thüringen",
      "Mecklenburg-Western Pomerania" =
        "Mecklenburg-Vorpommern",
      .default = NAME_1))


# Zweitstimmen nach Partei aufbereiten 
ltw_df <- ltw26 %>%
  select(
    F.Gültige.Zweitstimmen,
    starts_with("F")
  ) %>%
  select(-F.Gültige.Zweitstimmen) %>%
  pivot_longer(
    cols = everything(),
    names_to = "partei",
    values_to = "stimmen"
  ) %>%
  mutate(
    partei = str_remove(partei, "^F\\d+\\."),
    stimmen = as.numeric(stimmen),
    anteil = stimmen / as.numeric(ltw26$F.Gültige.Zweitstimmen) * 100
  ) %>%
  mutate(
    partei = if_else(anteil > 3, partei, "Sonstige")
  ) %>%
  group_by(partei) %>%
  summarise(
    stimmen = sum(stimmen),
    anteil = sum(anteil),
    .groups = "drop"
  ) %>%
  arrange(desc(anteil)) |> 
  mutate(
    partei = factor(
      partei,
      levels = c(
        "AfD", "CDU", "SPD", "GRÜNE",
        "Die Linke", "BSW", "Sonstige"
      )
    )
  )

# Geodaten einheitlich projizieren
map_verf_afd <- germany |>
  left_join(status_df, by = "bundesland") |>
  st_transform(crs = 3035)

map_afd_wk <- wk |>
  left_join(afd_wk, by = c("WKR_NR" = "Gebietsnummer")) |>
  st_transform(crs = 3035)

bundeslaender_3035 <- bundeslaender |>
  st_transform(crs = 3035)


# Erstellen eines einheitlichen Themes ---------------------------

theme_pub_base <- function() {
  theme_minimal(base_size = 11.5, base_family = "Arial") +
    theme(
      plot.title.position = "plot",
      plot.title = element_text(
        face = "bold",
        size = 13,
        colour = "grey10",
        hjust = 0,
        margin = margin(b = 3)
      ),
      plot.subtitle = element_text(
        size = 10,
        colour = "grey35",
        hjust = 0,
        margin = margin(b = 10)
      ),
      legend.position = "bottom",
      legend.title = element_text(
        face = "bold",
        size = 9.5,
        colour = "grey15"
      ),
      legend.text = element_text(
        size = 9,
        colour = "grey20"
      )
    )
}

# Kreisförmige Panel-Tags (A–D)
element_circle_tag <- function(
    size = 13.5,
    face = "bold",
    colour = "black",
    fill = "white",
    border_colour = "black",
    linewidth = 0.75,
    diameter = unit(0.74, "cm"),
    margin = ggplot2::margin(t = 1, r = 10, b = 0, l = 0)
) {
  structure(
    list(
      size = size,
      face = face,
      colour = colour,
      fill = fill,
      border_colour = border_colour,
      linewidth = linewidth,
      diameter = diameter,
      margin = margin
    ),
    class = c("element_circle_tag", "element_text", "element")
  )
}

element_grob.element_circle_tag <- function(element, label = "", ...) {
  if (is.null(label) || is.na(label) || identical(label, "")) {
    return(grid::nullGrob())
  }
  badge <- grid::grobTree(
    grid::circleGrob(
      x = 0.5, y = 0.5, r = 0.5,
      gp = grid::gpar(
        col = element$border_colour,
        fill = element$fill,
        lwd = element$linewidth * ggplot2::.pt
      )
    ),
    grid::textGrob(
      label = label,
      x = 0.5, y = 0.5,
      just = c("center", "center"),
      gp = grid::gpar(
        fontsize = element$size,
        fontface = element$face,
        col = element$colour
      )
    )
  )
  gt <- gtable::gtable(
    widths = grid::unit.c(element$margin[4], element$diameter, element$margin[2]),
    heights = grid::unit.c(element$margin[1], element$diameter, element$margin[3])
  )
  gtable::gtable_add_grob(gt, badge, t = 2, l = 2, clip = "off")
}

merge_element.element_circle_tag <- function(new, old) {
  new
}

# Festlegen einer Blau-Skala für Maps
seq_blues <- c("#F2F6FA", "#9ECAE1", "#2185CF", "#12366B")


# 1. AfD als rechtsextremer Verdachtsfall ---------------------------------

# Farbpalette
farben_afd <- c(
  "Gesichert rechtsextremistisch" = "#12366B",
  "Verdachtsfall"                 = "#2185CF",
  "Keine öffentliche Einstufung"   = "#D9D9D9"
)

# Erstellung der Karte
p1 <- ggplot(map_verf_afd) +
  geom_sf(aes(fill = status), colour = "grey15", linewidth = 0.25) +
  scale_fill_manual(
    values = farben_afd,
    name = NULL,
    breaks = c(
      "Gesichert rechtsextremistisch",
      "Verdachtsfall",
      "Keine öffentliche Einstufung"
    ),
    labels = c(
      "Gesichert rechtsextrem",
      "Verdachtsfall",
      "Keine Einstufung"
    ),
    drop = FALSE
  ) +
  guides(fill = guide_legend(nrow = 1, byrow = TRUE)) +
  labs(
    title = "Einstufung der AfD-Landesverbände",
    subtitle = "Landesämter für Verfassungsschutz (Stand: 12/2026)"
  ) +
  coord_sf(crs = 3035, datum = NA, expand = FALSE) +
  theme_pub_base() +
  theme(
    axis.text = element_blank(),
    axis.title = element_blank(),
    panel.grid = element_blank(),
    legend.key.height = unit(0.4, "cm"),
    legend.key.width = unit(0.4, "cm"),
    legend.margin = margin(t = 6),
    plot.margin = margin(10, 24, 16, 8)
  )


# 2. Landtagswahlergebnisse Sachsen-Anhalt --------------------------------

# Parteifarben
farben_parteien <- c(
  "AfD"       = "#009EE0",
  "CDU"       = "#1A1A1A",
  "SPD"       = "#E3000F",
  "GRÜNE"     = "#46962B",
  "Die Linke" = "#BE3075",
  "BSW"       = "#8C2C5E",
  "Sonstige"  = "#9AA0A6"
)

# Plot
p2 <- ggplot(ltw_df, aes(x = partei, y = anteil, fill = partei)) +
  geom_col(width = 0.62, show.legend = FALSE) +
  geom_hline(yintercept = 0, colour = "grey30", linewidth = 0.4) +
  geom_text(
    aes(label = paste0(number(anteil, accuracy = 0.1, decimal.mark = ","), " %")),
    vjust = -0.45,
    size = 3.7,
    fontface = "bold",
    colour = "grey15"
  ) +
  scale_fill_manual(values = farben_parteien) +
  scale_x_discrete(labels = c("Die Linke" = "Linke")) +
  scale_y_continuous(
    limits = c(0, 50),
    breaks = seq(0, 50, 10),
    labels = \(y) paste0(y, " %"),
    expand = expansion(mult = c(0, 0.06))
  ) +
  labs(
    title = "Landtagswahl Sachsen-Anhalt 2026",
    subtitle = "Zweitstimmenanteile in Prozent",
    x = NULL,
    y = NULL
  ) +
  theme_pub_base() +
  theme(
    axis.text.x = element_text(face = "bold", size = 9.5, colour = "grey15"),
    axis.text.y = element_text(size = 9.5, colour = "grey30"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(colour = "grey90", linewidth = 0.4),
    plot.margin = margin(10, 8, 16, 24)
  )


# 3. Zweitstimmenanteil AfD: BTW 2025 -------------------------------------

# AfD-Ergebnis BTW 2025
p3 <- ggplot(map_afd_wk) +
  geom_sf(aes(fill = Prozent), colour = "grey45", linewidth = 0.15) +
  geom_sf(data = bundeslaender_3035, fill = NA, colour = "grey15", linewidth = 0.3) +
  scale_fill_gradientn(
    colours = seq_blues,
    limits = c(0, 50),
    oob = squish,
    breaks = seq(10, 40, 10),
    labels = \(x) paste0(x, " %"),
    name = "Zweitstimmenanteil"
  ) +
  guides(
    fill = guide_colorbar(
      title.position = "top",
      title.hjust = 0.5,
      barwidth = unit(5.8, "cm"),
      barheight = unit(0.32, "cm"),
      frame.colour = "grey20",
      ticks.colour = "black"
    )
  ) +
  labs(
    title = "AfD-Zweitstimmenanteil (BTW 2025)",
    subtitle = "Ergebnisse nach Wahlkreis in Prozent"
  ) +
  coord_sf(crs = 3035, datum = NA, expand = FALSE) +
  theme_pub_base() +
  theme(
    axis.text = element_blank(),
    axis.title = element_blank(),
    panel.grid = element_blank(),
    legend.margin = margin(t = 4),
    plot.margin = margin(16, 24, 10, 8)
  )


# 4. Hinzugewinne AfD (BTW2025 – BTW2021) ---------------------------------

# Hinzugewinne AfD 2025–2021
p4 <- ggplot(map_afd_wk) +
  geom_sf(aes(fill = DiffProzentPkt), colour = "grey45", linewidth = 0.15) +
  geom_sf(data = bundeslaender_3035, fill = NA, colour = "grey15", linewidth = 0.3) +
  scale_fill_gradientn(
    colours = seq_blues,
    breaks = pretty_breaks(n = 4),
    labels = \(x) ifelse(x > 0, paste0("+", x, " PP"), paste0(x, " PP")),
    name = "Veränderung (2025–2021)"
  ) +
  guides(
    fill = guide_colorbar(
      title.position = "top",
      title.hjust = 0.5,
      barwidth = unit(5.8, "cm"),
      barheight = unit(0.32, "cm"),
      frame.colour = "grey20",
      ticks.colour = "black"
    )
  ) +
  labs(
    title = "AfD-Zweitstimmenzuwächse (BTW 2025–2021)",
    subtitle = "Veränderung nach Wahlkreis in Prozentpunkten"
  ) +
  coord_sf(crs = 3035, datum = NA, expand = FALSE) +
  theme_pub_base() +
  theme(
    axis.text = element_blank(),
    axis.title = element_blank(),
    panel.grid = element_blank(),
    legend.margin = margin(t = 4),
    plot.margin = margin(16, 8, 10, 24)
  )


# Zusammenfassung der Plots & Export ----------------------------------------------

combined_plot <- wrap_plots(p1, p2, p3, p4, ncol = 2) +
  plot_annotation(
    title = "Elektoraler Aufstieg und ideologische Radikalisierung der AfD im regionalen Vergleich",
    subtitle = "Verfassungsschutz-Einstufung (A), Landtagswahl Sachsen-Anhalt 2026 (B) sowie Bundestagswahl 2025 nach Wahlkreisen (C, D)",
    tag_levels = "A",
    theme = theme(
      plot.title = element_text(
        face = "bold",
        size = 18,
        colour = "black",
        hjust = 0,
        margin = margin(t = 6, b = 6)
      ),
      plot.subtitle = element_text(
        size = 13,
        colour = "grey25",
        hjust = 0,
        margin = margin(b = 28)
      ),
      plot.margin = margin(14, 14, 12, 14)
    )
  ) &
  theme(
    plot.tag = element_circle_tag(
      size = 13.5,
      face = "bold",
      colour = "black",
      fill = "white",
      border_colour = "black",
      linewidth = 0.75,
      diameter = unit(0.74, "cm"),
      margin = margin(t = 1, r = 10, b = 0, l = 0)
    )
  )

combined_plot

# Export
ggsave(
  filename = "Abbildungen/abb1_afd_radikalisierung_erfolg.png",
  plot = combined_plot,
  width = 11.8,
  height = 15.6,
  dpi = 300,
  bg = "white"
)
