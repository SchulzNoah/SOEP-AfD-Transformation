# Deskriptive Analysen (SOEP 2014–2023) -------------------------------------
#
# Abbildungen 2, 3, 4 und 7 sowie die Tabellen 3 bis 8
# Vorher "Data Cleaning.R" laufen lassen

library(tidyverse)
library(survey)
library(scales)
library(patchwork)
library(haven)
library(ggrepel)

soep <- read_sav("Data/soep_cleaned.sav") |>
  zap_labels()

options(survey.lonely.psu = "adjust")

# Survey-Design mit Gewicht, Strata und PSU
soep_svy <- svydesign(
  ids     = ~psu,
  strata  = ~strat,
  weights = ~weight,
  data    = soep |> filter(!is.na(weight), weight > 0),
  nest    = TRUE)


# Festlegung des Themes ---------------------------------------------------------------

jahre        <- 2014:2023
jahre_breaks <- seq(2014, 2023, 1)

# Blau: AfD-Anhänger bzw. Gesamtdeutschland, Grau: Nicht-AfD-Anhänger bzw. West, Rot: Ost
stil_blau <- list(col = "#009EE0", shape = 18, lty = "solid",  size = 3.0)
stil_grau <- list(col = "#7F7F7F", shape = 16, lty = "dashed", size = 2.3)
stil_rot  <- list(col = "#C8102E", shape = 17, lty = "solid",  size = 2.3)

make_scales <- function(stile) {
  list(
    scale_colour_manual(values = map_chr(stile, "col")),
    scale_fill_manual(values = map_chr(stile, "col")),
    scale_shape_manual(values = map_dbl(stile, "shape")),
    scale_linetype_manual(values = map_chr(stile, "lty")),
    scale_size_manual(values = map_dbl(stile, "size"))
  )
}

# Festlegung des Farbschemas
stile_afd    <- list("AfD-Anhänger" = stil_blau, "Nicht-AfD-Anhänger" = stil_grau)
stile_region <- list("Gesamtdeutschland" = stil_blau,
                     "Westdeutschland"   = stil_grau,
                     "Ostdeutschland"    = stil_rot)

# Definition eines einheitlichen ggplot-Themes
theme_soep <- function(base_size = 11) {
  theme_bw(base_size = base_size, base_family = "Arial") +
    theme(
      plot.title.position = "plot",
      plot.margin   = margin(t = 14, r = 22, b = 12, l = 14),
      plot.title    = element_text(face = "bold", size = 16, colour = "black",
                                   hjust = 0.5, margin = margin(t = 6, b = 6)),
      plot.subtitle = element_text(size = 12, colour = "grey25",
                                   hjust = 0.5, margin = margin(b = 18)),
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(colour = "grey90", linewidth = 0.35),
      panel.border  = element_rect(colour = "grey30", linewidth = 0.5),
      panel.spacing = unit(1.1, "lines"),
      strip.background = element_rect(fill = "grey92", colour = "grey30", linewidth = 0.5),
      strip.text    = element_text(face = "bold", size = rel(0.95), colour = "grey10",
                                   margin = margin(4, 4, 4, 4)),
      axis.title.x  = element_blank(),
      axis.title.y  = element_text(size = rel(0.9), colour = "grey20", margin = margin(r = 10)),
      axis.text     = element_text(size = rel(0.8), colour = "grey25"),
      axis.text.x   = element_text(angle = 45, hjust = 1, vjust = 1),
      legend.position  = "bottom",
      legend.title     = element_blank(),
      legend.text      = element_text(size = rel(0.9)),
      legend.key.width = unit(1.4, "cm"),
      legend.background = element_rect(fill = "white", colour = "grey30", linewidth = 0.4),
      legend.margin    = margin(4, 10, 4, 6),
      legend.box.spacing = unit(14, "pt")
    )
}

# Prozentwert-Formatierung
pct_lab <- \(x) paste0(number(x * 100, accuracy = 1), " %")
# Achsenwerte mit Dezimalkomma, glatte Zahlen ohne ",0"
achse_lab <- function(x) {
  y <- x[!is.na(x)]
  d <- detect(0:3, \(k) all(abs(y - round(y, k)) < 1e-9), .default = 3)
  if_else(is.na(x), NA_character_, formatC(round(x, d) + 0, format = "f", digits = d, big.mark = ".", decimal.mark = ","))
}


# Gewichtete Mittelwerte (oder Mediane) mit Konfidenzintervall ---------------
calc_svy_mean <- function(design_obj, var, by_vars, conf_level = 0.83, stat = "mean") {
  args <- list(
    formula = as.formula(paste0("~", var)),
    by      = as.formula(paste0("~", paste(by_vars, collapse = " + "))),
    design  = design_obj,
    na.rm   = TRUE
  )
  # svyby() kennt kein Konfidenzniveau und rechnet sonst immer mit 95 %. Deshalb wird es beim
  # Median über alpha an svyquantile() übergeben und beim Mittelwert über confint() gesetzt
  if (stat == "median") {
    est <- do.call(svyby, c(args, list(FUN = svyquantile, quantiles = 0.5, ci = TRUE,
                                       alpha = 1 - conf_level, vartype = "ci")))
  } else {
    est <- do.call(svyby, c(args, list(FUN = svymean)))
    ki  <- confint(est, level = conf_level)
    est$ci_l <- ki[, 1]
    est$ci_u <- ki[, 2]
  }
  est <- as_tibble(est)
  names(est)[names(est) == var] <- "mean"
  est
}


# Abbildung 2: Anteil der AfD-Anhänger im Zeitverlauf ------------------------

df_abb2_ges <- calc_svy_mean(soep_svy, "AfD", "syear", conf_level = 0.95) |>
  mutate(gruppe = "Gesamtdeutschland", facet = "Gesamtdeutschland")

df_abb2_reg <- calc_svy_mean(subset(soep_svy, !is.na(ost)), "AfD", c("syear", "ost"),
                             conf_level = 0.83) |>
  mutate(
    gruppe = if_else(ost == 1, "Ostdeutschland", "Westdeutschland"),
    facet  = "Ost-/Westdeutschland"
  ) |>
  select(-ost)

lab_pct <- \(x) paste0(number(x * 100, accuracy = 0.1, decimal.mark = ","), " %")

df_abb2 <- bind_rows(df_abb2_ges, df_abb2_reg) |>
  mutate(
    gruppe = factor(gruppe, levels = names(stile_region)),
    facet  = factor(facet, levels = c("Gesamtdeutschland", "Ost-/Westdeutschland")),
    # Werte für West unter die Linie, sonst darüber
    lab_nudge = if_else(gruppe == "Westdeutschland", -0.017, 0.019)
  )

y_max_abb2 <- max(df_abb2$ci_u, na.rm = TRUE) * 1.05

abb2 <- ggplot(df_abb2, aes(x = syear, y = mean, colour = gruppe, fill = gruppe,
                            shape = gruppe, linetype = gruppe)) +
  geom_ribbon(aes(ymin = ci_l, ymax = ci_u), alpha = 0.16, colour = NA) +
  geom_line(linewidth = 0.8) +
  geom_point(aes(size = gruppe)) +
  geom_text_repel(
    aes(label = lab_pct(mean)),
    nudge_y = df_abb2$lab_nudge,
    size = 2.5, show.legend = FALSE, seed = 1,
    direction = "y", min.segment.length = Inf, box.padding = 0.15
  ) +
  facet_wrap(~facet) +
  make_scales(stile_region) +
  scale_x_continuous(breaks = jahre_breaks) +
  scale_y_continuous(labels = pct_lab, expand = expansion(mult = c(0, 0.02))) +
  coord_cartesian(ylim = c(0, y_max_abb2), clip = "off") +
  labs(
    title    = "Anteil der AfD-Anhänger im SOEP (2014–2023)",
    subtitle = "Gewichtete Anteile unter wahlberechtigten Befragten mit Parteineigung",
    y        = "Anteil AfD-Anhänger"
  ) +
  theme_soep()

ggsave("Abbildungen/abb2_afd_anteil_zeitverlauf.png", abb2,
       width = 11, height = 5.2, dpi = 300, bg = "white")


# Plot-Funktion für Abbildung 3 (Gesamt, West, Ost) --------------------------

plot_afd_comparison_facets <- function(var_name, y_label, plot_title, plot_subtitle,
                                       y_limits = NULL, y_breaks = waiver(),
                                       y_labels = achse_lab, back_transform = NULL,
                                       stat = "mean") {

  svy_sub <- subset(soep_svy, !is.na(AfD) & !is.na(ost))

  df_ges <- calc_svy_mean(svy_sub, var_name, c("syear", "AfD"), stat = stat) |>
    mutate(region = "Gesamtdeutschland")

  df_reg <- calc_svy_mean(svy_sub, var_name, c("syear", "AfD", "ost"), stat = stat) |>
    mutate(region = if_else(ost == 1, "Ostdeutschland", "Westdeutschland")) |>
    select(-ost)

  df_plot <- bind_rows(df_ges, df_reg) |>
    mutate(
      gruppe = factor(if_else(AfD == 1, "AfD-Anhänger", "Nicht-AfD-Anhänger"),
                      levels = names(stile_afd)),
      region = factor(region, levels = c("Gesamtdeutschland", "Westdeutschland", "Ostdeutschland"))
    )

  if (!is.null(back_transform)) {
    df_plot <- df_plot |> mutate(across(c(mean, ci_l, ci_u), back_transform))
  }

  # Konfidenzintervalle nicht über die Skala hinaus zeichnen
  if (!is.null(y_limits)) {
    df_plot <- df_plot |>
      mutate(ci_l = pmax(ci_l, y_limits[1]), ci_u = pmin(ci_u, y_limits[2]))
  }

  ggplot(df_plot, aes(x = syear, y = mean, colour = gruppe, fill = gruppe,
                      shape = gruppe, linetype = gruppe)) +
    geom_ribbon(aes(ymin = ci_l, ymax = ci_u), alpha = 0.18, colour = NA) +
    geom_line(linewidth = 0.8) +
    geom_point(aes(size = gruppe)) +
    facet_wrap(~region, ncol = 3) +
    make_scales(stile_afd) +
    scale_x_continuous(breaks = jahre_breaks) +
    scale_y_continuous(breaks = y_breaks, labels = y_labels) +
    coord_cartesian(ylim = y_limits, expand = TRUE) +
    labs(title = plot_title, subtitle = plot_subtitle, y = y_label) +
    theme_soep()
}

sub_ki <- "Gewichtete Mittelwerte mit 83%-Konfidenzintervallen"


# Abbildung 3: Sorgen über Zuwanderung ---------------------------------------
abb3 <- plot_afd_comparison_facets(
  var_name      = "sorge_zuw",
  y_label       = "Sorgen über Zuwanderung (1–3)",
  plot_title    = "Sorgen über Zuwanderung nach Parteineigung und Region (2014–2023)",
  plot_subtitle = paste0(sub_ki, " (1 = keine Sorgen, 3 = große Sorgen)"),
  y_limits      = c(1, 3), y_breaks = seq(1, 3, 0.5)
)
ggsave("Abbildungen/abb3_sorge_zuwanderung.png", abb3, width = 11, height = 4.8, dpi = 300, bg = "white")


# Plot-Funktion für Abbildungen 4 und 7 (Variablen in Zeilen, Region in Spalten) ----

calc_afd_region <- function(var_name, stat = "mean") {
  svy_sub <- subset(soep_svy, !is.na(AfD) & !is.na(ost))
  bind_rows(
    calc_svy_mean(svy_sub, var_name, c("syear", "AfD"), stat = stat) |>
      mutate(region = "Gesamtdeutschland"),
    calc_svy_mean(svy_sub, var_name, c("syear", "AfD", "ost"), stat = stat) |>
      mutate(region = if_else(ost == 1, "Ostdeutschland", "Westdeutschland")) |>
      select(-ost)
  ) |>
    select(syear, AfD, region, mean, ci_l, ci_u)
}

plot_afd_multi <- function(spec, plot_title, plot_subtitle) {
  df_plot <- pmap_dfr(spec, function(var, label, stat, faktor, einheit) {
    calc_afd_region(var, stat) |>
      mutate(across(c(mean, ci_l, ci_u), \(x) x * faktor), variable = label)
  }) |>
    mutate(
      gruppe   = factor(if_else(AfD == 1, "AfD-Anhänger", "Nicht-AfD-Anhänger"), levels = names(stile_afd)),
      region   = factor(region, levels = c("Gesamtdeutschland", "Westdeutschland", "Ostdeutschland")),
      variable = factor(variable, levels = spec$label)
    )

  ggplot(df_plot, aes(x = syear, y = mean, colour = gruppe, fill = gruppe,
                      shape = gruppe, linetype = gruppe)) +
    geom_ribbon(aes(ymin = ci_l, ymax = ci_u), alpha = 0.18, colour = NA) +
    geom_line(linewidth = 0.8) +
    geom_point(aes(size = gruppe)) +
    facet_grid(variable ~ region, scales = "free_y", switch = "y") +
    make_scales(stile_afd) +
    scale_x_continuous(breaks = jahre_breaks) +
    # jede Zeile bekommt ihre eigene Einheit (% oder €)
    ggh4x::facetted_pos_scales(y = map(spec$einheit, \(e) scale_y_continuous(
      labels = label_number(big.mark = ".", decimal.mark = ",",
                            suffix = if (e == "") "" else paste0(" ", e)),
      expand = expansion(mult = 0.08)))) +
    labs(title = plot_title, subtitle = plot_subtitle, y = NULL) +
    theme_soep() +
    theme(strip.placement = "outside",
          strip.text.y.left = element_text(angle = 0, hjust = 1, face = "bold", size = rel(0.85)),
          strip.background.y = element_blank())
}


# Abbildung 4: Ökonomische Deprivation ---------------------------------------

spec_abb4 <- tribble(
  ~var,       ~label,                                   ~stat,    ~faktor, ~einheit,
  "aeq_eink", "Monatliches\nÄquivalenzeinkommen\n(Median)", "median", 1,       "€",
  "subj_dep", "Deprivationsindex\n(Mittelwert, 0–10)",      "mean",   1,       ""
)
abb4 <- plot_afd_multi(
  spec_abb4,
  plot_title    = "Objektive und subjektive ökonomische Deprivation nach Parteineigung und Region (2014–2023)",
  plot_subtitle = "Gewichtete Mediane bzw. Mittelwerte mit 83%-Konfidenzintervallen"
)
ggsave("Abbildungen/abb4_oekonomische_deprivation.png", abb4, width = 12, height = 7.5, dpi = 300, bg = "white")


# Abbildung 7: Kontrollvariablen ---------------------------------------------

soep_svy <- update(
  soep_svy,
  frau_d      = sex,
  erwerbst    = as.numeric(employment %in% 1:2),
  mig_d       = as.numeric(mig %in% 2:3)
)
spec_abb7 <- tribble(
  ~var,         ~label,                                      ~stat,  ~faktor, ~einheit,
  "age",        "Alter
(in Jahren)",                        "mean", 1,       "",
  "frau_d",     "Frauenanteil",                              "mean", 100,     "%",
  "bildung",    "Formeller
Bildungsabschluss (1–8)",        "mean", 1,       "",
  "erwerbst",   "Erwerbstätig
(Voll-/Teilzeit)",            "mean", 100,     "%",
  "mig_d",      "(In-)direkter
Migrationshintergrund",      "mean", 100,     "%",
  "pol_int",    "Politisches
Interesse (1–4)",              "mean", 1,       "",
  "zuf_leben",  "Lebens-
zufriedenheit (0–10)",             "mean", 1,       "",
  "sorge_krim", "Sorge um
Kriminalität (1–3)",              "mean", 1,       ""
)
abb7 <- plot_afd_multi(
  spec_abb7,
  plot_title    = "Kontrollvariablen nach Parteineigung und Region (2014–2023)",
  plot_subtitle = "Gewichtete Anteile bzw. Mittelwerte mit 83%-Konfidenzintervallen"
)
ggsave("Abbildungen/abb7_kontrollvariablen.png", abb7, width = 12, height = 19, dpi = 300, bg = "white")

# Tabellen für den Anhang ----------------------------------------------------

library(psych)
library(openxlsx)

soep_voll <- soep |> filter(weight > 0)                  # alle Wahlberechtigten
ana       <- readRDS("Data/soep_analysesample.rds")$ana  # Sample der Regressionen

# Einheitliches Tabellenformat (in beiden Analyseskripten gleich)
# Gruppen: zweite Kopfzeile, Linien: Trennlinie über diesen Zeilen, links: linksbündige Spalten
tabellenblatt <- function(wb, blatt, tab, titel, notiz, breiten, gruppen = NULL, linien = NULL, links = 1) {
  tab <- tab |> mutate(across(everything(), \(x) replace_na(as.character(x), "")))
  addWorksheet(wb, blatt, gridLines = FALSE)
  n_sp <- ncol(tab)
  kopf <- if (is.null(gruppen)) 2 else 3
  ende <- kopf + nrow(tab)
  stil <- \(rows, cols, ...) addStyle(wb, blatt, createStyle(...), rows = rows, cols = cols, gridExpand = TRUE, stack = TRUE)
  # Zeilenhöhe aus Textlänge und Spaltenbreite schätzen
  n_zeilen <- \(text, breite) map_dbl(str_split(text, "\n"), \(z) sum(if_else(nchar(z) * 0.92 <= breite, 1, ceiling(nchar(z) * 1.08 / breite))))
  writeData(wb, blatt, titel, startRow = 1)
  stil(1, 1, textDecoration = "bold", fontSize = 11)
  if (!is.null(gruppen)) {
    start <- n_sp - sum(gruppen) + 1
    for (g in seq_along(gruppen)) {
      sp <- start:(start + gruppen[[g]] - 1)
      writeData(wb, blatt, names(gruppen)[g], startRow = 2, startCol = sp[1])
      if (length(sp) > 1) mergeCells(wb, blatt, cols = sp, rows = 2)
      if (str_trim(names(gruppen)[g]) != "") stil(2, sp, border = "bottom", borderStyle = "thin")
      start <- max(sp) + 1
    }
  }
  writeData(wb, blatt, tab, startRow = kopf)
  stil(2:ende, 1:n_sp, valign = "center", wrapText = TRUE, halign = "center", fontSize = 10)
  stil(2:ende, links, halign = "left")
  stil(2:kopf, 1:n_sp, textDecoration = "bold")
  stil((kopf + 1):ende, 1, textDecoration = "bold")
  if (!is.null(linien)) stil(kopf + linien, 1:n_sp, border = "top", borderStyle = "thin")
  stil(2, 1:n_sp, border = "top", borderStyle = "medium")
  stil(kopf, 1:n_sp, border = "bottom", borderStyle = "medium")
  stil(ende, 1:n_sp, border = "bottom", borderStyle = "medium")
  hoehen <- do.call(pmax, map2(as.list(tab), breiten, n_zeilen))
  setRowHeights(wb, blatt, rows = (kopf + 1):ende, heights = 13.5 * hoehen + if (max(hoehen) > 1) 5 else 1.5)
  setRowHeights(wb, blatt, rows = kopf, heights = 13.5 * max(map2_dbl(names(tab), breiten * 0.9, n_zeilen)) + 3)
  notiz <- paste("Anmerkungen:", paste(notiz, collapse = " "))
  writeData(wb, blatt, notiz, startRow = ende + 1)
  mergeCells(wb, blatt, cols = 1:n_sp, rows = ende + 1)
  stil(ende + 1, 1, wrapText = TRUE, valign = "top", halign = "left", fontSize = 9)
  setRowHeights(wb, blatt, rows = ende + 1, heights = 12.5 * n_zeilen(notiz, sum(breiten) * 1.1) + 6)
  setColWidths(wb, blatt, cols = 1:n_sp, widths = breiten)
  pageSetup(wb, blatt, orientation = if (sum(breiten) > 95) "landscape" else "portrait",
            paperSize = 9, fitToWidth = TRUE, fitToHeight = FALSE)
}
neue_mappe <- function() {
  wb <- createWorkbook()
  modifyBaseFont(wb, fontName = "Arial", fontSize = 10)
  wb
}
# Falls die Datei gerade in Excel offen ist, unter "_neu" speichern
speichere <- function(wb, datei) {
  frei <- !file.exists(datei) || suppressWarnings(tryCatch({ con <- file(datei, "r+b"); close(con); TRUE }, error = \(e) FALSE))
  ziel <- if (frei) datei else str_replace(datei, "[.]xlsx$", "_neu.xlsx")
  if (!frei) message("ACHTUNG: ", datei, " ist geöffnet; gespeichert als ", ziel)
  saveWorkbook(wb, ziel, overwrite = TRUE)
}
excel_tabelle <- function(tab, datei, ...) {
  wb <- neue_mappe()
  tabellenblatt(wb, "Tabelle", tab, ...)
  speichere(wb, datei)
}
quelle <- "Eigene Berechnungen auf Basis des SOEP-Core v40.1, Teaching Edition, 2014–2023 (DIW Berlin 2025)."

# Hilfsfunktionen ------------------------------------------------------------

komma <- \(x, d = 2) formatC(round(x, d), format = "f", digits = d, big.mark = ".", decimal.mark = ",")
tsd   <- \(x) formatC(x, format = "d", big.mark = ".", decimal.mark = ",")
n_pz  <- \(n, anteil, sep = " ") paste0(tsd(n), sep, "(", komma(100 * anteil), " %)")

w_median <- function(x, w) {
  o <- order(x); x <- x[o]; w <- w[o]
  cw <- cumsum(w) / sum(w)
  x[which(cw >= 0.5)[1]]
}

# Wahlberechtigte mit Parteineigung, bevor Fälle mit fehlenden Werten rausfliegen
basis <- soep_voll |> filter(!is.na(AfD)) |> mutate(eink = eink_log2, unzuf_eink = 10 - zuf_eink)
ana   <- ana |> mutate(unzuf_eink = 10 - zuf_eink)
n_aus <- nrow(basis) - nrow(ana)

# Gewichtete Kennwerte einer metrischen Variable
kennwerte <- function(d, b, var) {
  des <- svydesign(ids = ~psu, strata = ~strat, weights = ~weight, nest = TRUE, data = d)
  m   <- svymean(as.formula(paste0("~", var)), des)
  ki  <- confint(m)
  x <- d[[var]]; w <- d$weight
  mw <- sum(w * x) / sum(w)
  stopifnot(!anyNA(x))
  tibble(
    Mittelwert = komma(mw),
    `95%-KI`   = paste0("[", komma(ki[1]), "; ", komma(ki[2]), "]"),
    Median     = komma(w_median(x, w)),
    SD         = komma(sqrt(sum(w * (x - mw)^2) / sum(w))),
    Min        = komma(min(x)),
    Max        = komma(max(x)),
    N          = tsd(nrow(d)),
    `NAs (%)`  = if (var == "AfD") "–" else n_pz(sum(is.na(b[[var]])), mean(is.na(b[[var]])))
  )
}

# Definition der metrischen und binären Variablen 
metrisch <- c(
  AfD            = "AfD-Neigung",
  sorge_zuw      = "Sorge über Zuwanderung",
  aeq_eink       = "Äquivalenzeinkommen",
  eink           = "Log. Äquivalenzeinkommen",
  subj_dep       = "Subjektive ökonomische Deprivation",
  sorge_eig_wirt = "Sorge um eigene wirtschaftliche Situation",
  unzuf_eink     = "Unzufriedenheit mit persönlichem Einkommen",
  age            = "Alter",
  sex            = "Frau",
  bildung        = "Formeller Bildungsabschluss",
  ost            = "Ostdeutschland",
  pol_int        = "Politisches Interesse",
  zuf_leben      = "Lebenszufriedenheit",
  sorge_krim     = "Sorge um Kriminalität"
)
kategorial <- list(
  employment = list(label = "Erwerbsstatus",
                    stufen = c("1" = "Vollzeit", "2" = "Teilzeit",
                               "3" = "Sonstige Erwerbstätigkeit", "4" = "Nicht erwerbstätig")),
  mig        = list(label = "Migrationshintergrund",
                    stufen = c("1" = "Kein", "2" = "Indirekt", "3" = "Direkt"))
)
jahre_tab <- c(as.character(2014:2023), "Gesamt")
im_jahr   <- \(d, j) if (j == "Gesamt") d else d[d$syear == as.integer(j), ]

# Tabellen 7 und 8: Deskriptive Statistiken -----------------------------------

# Metrische und dichotome Variablen
desk_metrisch <- map_dfr(names(metrisch), \(v) map_dfr(jahre_tab, \(j)
  bind_cols(tibble(Variable = if (j == "2014") metrisch[[v]] else "", Jahr = j),
            kennwerte(im_jahr(ana, j), im_jahr(basis, j), v))))

# Kategoriale Variablen: n und gewichteter Anteil
desk_kategorial <- map_dfr(names(kategorial), function(v) {
  k <- kategorial[[v]]
  map_dfr(jahre_tab, function(j) {
    d <- im_jahr(ana, j); b <- im_jahr(basis, j)
    tibble(Jahr = j, Kategorie = c(unname(k$stufen), "NAs"),
           wert = c(map_chr(names(k$stufen), \(s) {
             t <- d[[v]] == as.numeric(s)
             n_pz(sum(t), sum(d$weight[t]) / sum(d$weight), "\n")
           }), n_pz(sum(is.na(b[[v]])), mean(is.na(b[[v]])), "\n")))
  }) |>
    pivot_wider(names_from = Jahr, values_from = wert) |>
    mutate(Variable = c(k$label, rep("", n() - 1)), .before = 1)
})

h_nas <- paste0("NAs: fehlende Werte unter den Befragten mit gültiger Parteineigung (N = ", tsd(nrow(basis)),
                "), die listenweise ausgeschlossen wurden; in Klammern Anteil in %. Insgesamt wurden ",
                tsd(n_aus), " (", komma(100 * n_aus / nrow(basis), 1), " %) Beobachtungen ausgeschlossen.")
wb <- neue_mappe()
tabellenblatt(wb, "Metrisch", desk_metrisch,
              titel = "Tabelle 7: Deskriptive Statistiken der metrischen und dichotomen Variablen",
              breiten = c(28, 9, 12, 22, 11, 11, 10, 13, 10, 16), linien = seq(12, nrow(desk_metrisch), 11),
              notiz = c(quelle, "Gewichtete Mittelwerte mit designbasierten 95%-Konfidenzintervallen. Min, Max und N ungewichtet.",
                        "Dichotome Variablen (AfD-Neigung, Frau, Ostdeutschland): Mittelwert = Anteil.",
                        "Logarithmiertes Äquivalenzeinkommen pro Monat wurde zur Vermeidung von Ausreißern am 1. und 99. Perzentil winsorisiert.", h_nas))
tabellenblatt(wb, "Kategorial", desk_kategorial,
              titel = "Tabelle 8: Deskriptive Statistiken der kategorialen Variablen",
              breiten = c(22, 25, rep(12, 10), 13), links = 1:2, linien = 6,
              notiz = c(quelle, "Ungewichtete Fallzahlen, in Klammern gewichtete Anteile an den gültigen Fällen.", h_nas))
speichere(wb, "Tabellen/Deskriptive_Statistik.xlsx")

# Tabellen 4 und 5: Fallzahlen und Anzahl an Teilnahmen im SOEP ---------------------------------

fallzahlen <- map_dfr(jahre_tab, function(j) {
  d <- im_jahr(ana, j)
  tibble(Jahr = j, Beobachtungen = tsd(nrow(d)), `AfD-Anhänger` = tsd(sum(d$AfD == 1)),
         `AfD-Anteil\n(gewichtet)` = paste(komma(100 * weighted.mean(d$AfD, d$weight)), "%"),
         Westdeutschland = tsd(sum(d$ost == 0)), Ostdeutschland = tsd(sum(d$ost == 1)))
})
wellen <- ana |>
  distinct(pid, n_wellen) |>
  count(n_wellen) |>
  transmute(`Teilnahmen je Person` = as.character(n_wellen), `Personen (%)` = n_pz(n, n / sum(n)))

n_text <- paste0("N = ", tsd(n_distinct(ana$pid)), " Personen.")
wb <- neue_mappe()
tabellenblatt(wb, "Fallzahlen_pro_Jahr", fallzahlen,
              titel = "Tabelle 4: Fallzahlen des Analysesamples pro Jahr",
              breiten = c(12, 16, 16, 16, 18, 18), linien = 11,
              notiz = c(quelle, "Wahlberechtigte Befragte mit Parteineigung und vollständigen Angaben in allen Modellvariablen.", n_text))
tabellenblatt(wb, "Teilnahmen_je_Person", wellen,
              titel = "Tabelle 5: Anzahl der Teilnahmen je Person",
              breiten = c(30, 30), notiz = c(quelle, "Anzahl der Jahre, in denen eine Person im Analysesample beobachtet wird.", n_text))
speichere(wb, "Tabellen/Fallzahlen_Analysesample.xlsx")

# Tabelle 6: Cronbachs Alpha --------------------------------------------------
# Beide Items zeigen in dieselbe Richtung (hoher Wert = hohe Deprivation)

alpha_tab <- map_dfr(jahre_tab, function(j) {
  items <- im_jahr(ana, j) |> transmute(sorge = sorge_eig_wirt, unzuf = unzuf_eink)
  a <- suppressWarnings(psych::alpha(items, warnings = FALSE))
  tibble(Jahr = j, `Cronbachs α\n(standardisiert)` = komma(a$total$std.alpha), N = tsd(nrow(items)))
})
excel_tabelle(alpha_tab, "Tabellen/Cronbachs_Alpha.xlsx",
              titel = "Tabelle 6: Cronbachs Alpha (Index subjektive ökonomische Deprivation)",
              breiten = c(14, 22, 14), linien = 11,
              notiz = c(quelle, "Index aus zwei Items: Sorge um die eigene wirtschaftliche Situation und Unzufriedenheit mit dem persönlichen Einkommen."))

# Tabelle 3: Operationalisierung ----------------------------------------------

sorgen_stamm <- "Wie ist es mit den folgenden Gebieten – machen Sie sich da Sorgen?"
sorgen_skala <- "1 (keine Sorgen) –\n3 (große Sorgen)"

operationalisierung <- tribble(
  ~Variable, ~Item, ~`Frage/Aussage`, ~`Skala (umkodiert)`, ~Variablentyp,
  "AfD-Neigung", "plh0011_h, plh0012_h",
  "Viele Leute in der Bundesrepublik neigen längere Zeit einer bestimmten Partei zu, obwohl sie auch ab und zu eine andere Partei wählen. Wie ist das bei Ihnen: Neigen Sie einer bestimmten Partei in Deutschland zu? Welcher Partei neigen Sie zu?",
  "0 (andere Partei)\n1 (AfD)", "AV",
  "Sorge über Zuwanderung", "plj0046", paste(sorgen_stamm, "Über die Zuwanderung nach Deutschland"), sorgen_skala, "UV",
  "Log. Äquivalenzeinkommen", "hghinc, hhgr",
  "Wenn man mal alle Einkünfte zusammennimmt: Wie hoch ist das monatliche Haushaltseinkommen aller Haushaltsmitglieder heute?",
  "Haushaltsnettoeinkommen / √Haushaltsgröße, logarithmiert (Basis 2)", "UV",
  "Subjektive ökonomische Deprivation", "plh0033, plh0176",
  paste0("Additiver, ungewichteter Index auf Basis der zwei folgenden Items:\n1. ", sorgen_stamm,
         " Um Ihre eigene wirtschaftliche Situation (plh0033; 1 = keine Sorgen, 3 = große Sorgen)\n",
         "2. Wie zufrieden sind Sie gegenwärtig mit den folgenden Bereichen Ihres Lebens? […] mit Ihrem persönlichen Einkommen? ",
         "(plh0176; umgepolt: 0 = ganz und gar zufrieden, 10 = ganz und gar unzufrieden)"),
  "0 (keine Deprivation) –\n10 (maximale Deprivation)", "UV",
  "Migrationssorgen-Kontext", "plj0046", "Mittlere Sorge über Zuwanderung aller wahlberechtigten Befragten je Region und Jahr",
  "1 (keine Sorgen) –\n3 (große Sorgen), zentriert", "Moderator",
  "Ostdeutschland", "sampreg", "Wohnregion", "0 (Westdeutschland)\n1 (Ostdeutschland)", "Moderator, Kontrollvariable",
  "Alter", "gebjahr", "Erhebungsjahr minus Geburtsjahr",
  paste0(min(ana$age), "–", max(ana$age), " Jahre"), "Kontrollvariable",
  "Geschlecht", "sex", "Geschlecht", "0 (Mann)\n1 (Frau)", "Kontrollvariable",
  "Formeller Bildungsabschluss", "pgisced11", "Höchster Bildungsabschluss nach ISCED 2011",
  "1 (Primarbereich) –\n8 (Promotion)", "Kontrollvariable",
  "Erwerbsstatus", "pgemplst", "Erwerbsstatus",
  "1 (Vollzeit)\n2 (Teilzeit)\n3 (sonstige Erwerbstätigkeit)\n4 (nicht erwerbstätig)", "Kontrollvariable",
  "Migrationshintergrund", "migback", "Migrationshintergrund", "1 (kein)\n2 (indirekt)\n3 (direkt)", "Kontrollvariable",
  "Politisches Interesse", "plh0007", "Einmal ganz allgemein gesprochen: Wie stark interessieren Sie sich für Politik?",
  "1 (überhaupt nicht) –\n4 (sehr stark)", "Kontrollvariable",
  "Lebenszufriedenheit", "plh0182", "Wie zufrieden sind Sie gegenwärtig, alles in allem, mit Ihrem Leben?",
  "0 (ganz und gar unzufrieden) –\n10 (ganz und gar zufrieden)", "Kontrollvariable",
  "Sorge um Kriminalität", "plh0040", paste(sorgen_stamm, "Über die Entwicklung der Kriminalität in Deutschland"), sorgen_skala, "Kontrollvariable"
)
excel_tabelle(operationalisierung, "Tabellen/Operationalisierung.xlsx",
              titel = "Tabelle 3: Operationalisierung der Variablen",
              breiten = c(26, 13, 50, 33, 18), links = 1:5,
              notiz = c("Eigene Darstellung auf Basis des SOEP-Core v40.1, Teaching Edition, 2014–2023 (DIW Berlin 2025).",
                        "AV = abhängige Variable; UV = unabhängige Variable. Skalen wurden zum Teil umkodiert.",
                        "Andere Partei: SPD, CDU/CSU, FDP, Grüne, Die Linke sowie deren Kombinationen.",
                        "Alternative Operationalisierung der AfD-Neigung (Robustheitsprüfung): 1 = jede Nennung der AfD (auch in Kombination mit CDU/CSU oder SPD); 0 = jede andere Parteineigung."))
