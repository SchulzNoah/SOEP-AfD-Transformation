# Forschungsarbeit SOEP: Transformation der AfD-Wählerschaft --------------


# Das Working Directory muss der Projektordner sein (mit dem Unterordner "Data")

# Laden relevanter Packages -----------------------------------------------


suppressMessages(library(tidyverse, quietly = T))
library(haven)

# Einlesen der SOEP-Datensätze --------------------------------------------


# Schlüsselvariablen als integer, damit die Merges klappen
clean_keys <- function(df, keys) {
  df |> mutate(across(all_of(keys), ~ as.integer(zap_labels(.x))))
}

# 1) ppathl: Basis (Teilnahmestatus, Gewichte, Demografie) ----
ppathl <- readRDS("Data/ppathl.rds") |>
  select(
    pid,      # Personennummer
    hid,      # Haushaltsnummer der jeweiligen Welle
    cid,      # Haushaltsnummer im ursprünglichen Sample
    syear,    # Erhebungsjahr
    sex,      # Geschlecht
    gebjahr,  # Geburtsjahr
    migback,  # Migrationshintergrund
    netto,    # Interviewstatus (10-19 = erfolgreiches Interview)
    pop,      # Zugehörigkeit zur Grundgesamtheit
    phrf,     # Hochrechnungsfaktor
    sampreg   # Region (West/Ost)
  ) |>
  clean_keys(c("pid", "hid", "cid", "syear")) |>
  filter(
    # AfD gibt es im SOEP erst ab 2014
    syear >= 2014, syear <= 2023,
    netto >= 10, netto < 20,
    pop %in% 1:4
  )


# 2) pl: Fragebogenvariablen (Personenebene) ----
pl <- readRDS("Data/pl.rds") |>
  select(
    pid, syear,
    plj0014_v3, # Deutsche Staatsangehörigkeit
    plh0012_h,  # Parteineigung: welche Partei (AfD = 27)
    plh0033,    # Sorgen: eigene wirtschaftliche Situation
    plj0046,    # Sorgen: Zuwanderung nach Deutschland
    plh0040,    # Sorgen: Kriminalitätsentwicklung in Deutschland
    plh0176,    # Zufriedenheit: persönliches Einkommen (0-10)
    plh0007,    # Politisches Interesse
    plh0182     # Allgemeine Lebenszufriedenheit
  ) |>
  clean_keys(c("pid", "syear")) |>
  filter(syear >= 2014, syear <= 2023)


# 3) pgen: generierte Variablen (Personenebene) ----
pgen <- readRDS("Data/pgen.rds") |>
  select(
    pid, syear,
    pgisced11,  # Bildung nach ISCED 2011
    pgemplst    # Erwerbsstatus
  ) |>
  clean_keys(c("pid", "syear")) |>
  filter(syear >= 2014, syear <= 2023)

# 4) hgen: generierte Variablen (Haushaltsebene) ----
hgen <- readRDS("Data/hgen.rds") |>
  select(
    hid, syear,
    hghinc     # Haushaltsnettoeinkommen (Monat)
  ) |>
  clean_keys(c("hid", "syear")) |>
  filter(syear >= 2014, syear <= 2023)

# 5) hbrutto: Bruttodatei Haushaltsebene ----
hbrutto <- readRDS("Data/hbrutto.rds") |>
  select(
    hid, syear,
    hhgr       # Haushaltsgröße (für das Äquivalenzeinkommen)
  ) |>
  clean_keys(c("hid", "syear")) |>
  filter(syear >= 2014, syear <= 2023)

# 6) design: Stichprobendesign, zeitkonstant pro cid (kein syear) ----
design <- readRDS("Data/design.rds") |>
  select(
    cid,
    strat,     # Stratum
    psu        # Primary Sampling Unit (Cluster)
  ) |>
  clean_keys("cid")

# 7) Sind die Schlüssel eindeutig? ----
stopifnot(
  !anyDuplicated(ppathl[c("pid", "syear")]),
  !anyDuplicated(pl[c("pid", "syear")]),
  !anyDuplicated(pgen[c("pid", "syear")]),
  !anyDuplicated(hgen[c("hid", "syear")]),
  !anyDuplicated(hbrutto[c("hid", "syear")]),
  !anyDuplicated(design["cid"])
)

# 8) Merge: ppathl als Basis ----
dat <- ppathl |>
  left_join(pl,      by = c("pid", "syear")) |>
  left_join(pgen,    by = c("pid", "syear")) |>
  left_join(hgen,    by = c("hid", "syear")) |>
  left_join(hbrutto, by = c("hid", "syear")) |>
  left_join(design,  by = "cid")

# 9) Checks ----
stopifnot(nrow(dat) == nrow(ppathl))   # beim Mergen dürfen keine Zeilen dazukommen
dat |> count(syear)                    # Fallzahl pro Jahr

# Data Cleaning -----------------------------------------------------------


soep = dat |>
  filter(
    # nur deutsche Staatsangehörige
    plj0014_v3 == 1,
    # Befragte ohne Parteineigung bleiben erstmal drin (AfD = NA), weil sie
    # für den Migrationssorgen-Kontext gebraucht werden
    strat > 0,
    psu > 0
  ) |>
  mutate(
    # Alter
    gebjahr = ifelse(gebjahr > 0, gebjahr, NA),
    age = syear - gebjahr,
    # Geschlecht (0: männlich, 1: weiblich)
    sex = case_when(
      sex == 1 ~ 0,
      sex == 2 ~ 1,
      T ~ NA
    ),
    # Migrationshintergrund (im SOEP: 2 = direkt, 3 = indirekt, hier getauscht)
    mig = case_when(
      migback == 1 ~ 1,
      migback == 2 ~ 3,
      migback == 3 ~ 2,
      T ~ NA_integer_),
    mig = factor(
      mig,
      levels = c(1, 2, 3),
      labels = c(
        "Kein Migrationshintergrund",
        "Indirekter Migrationshintergrund",
        "Direkter Migrationshintergrund")),
    # Ost-/Westdeutschland (0: West, 1: Ost)
    ost = case_when(
      sampreg == 1 ~ 0,
      sampreg == 2 ~ 1,
      T ~ NA_integer_
    ),
    # AfD-Neigung: 1 = AfD, 0 = SPD, CDU/CSU, FDP, Grüne, Linke und deren Kombinationen;
    # alles andere (keine Parteineigung, NPD, Sonstige, AfD-Kombinationen) = NA
    AfD = case_when(
      plh0012_h == 27 ~ 1,
      plh0012_h %in% c(1:6, 9:11, 13:17, 20, 22:24) ~ 0,
      TRUE ~ NA_real_
    ),
    # Alternative AfD-Variable für den Robustheitscheck:
    # 1 = jede Nennung der AfD (auch mit CDU/CSU oder SPD), 0 = jede andere Partei
    AfD_alt = case_when(
      plh0012_h %in% c(27, 30, 31) ~ 1,
      plh0012_h %in% 1:26 ~ 0,
      TRUE ~ NA_real_
    ),
    # Sorgen, umgepolt (1: keine, 3: große)
    sorge_eig_wirt = ifelse(plh0033 > 0, 4 - plh0033, NA),
    sorge_zuw      = ifelse(plj0046 > 0, 4 - plj0046, NA),
    sorge_krim     = ifelse(plh0040 > 0, 4 - plh0040, NA),
    # Zufriedenheit mit dem persönlichen Einkommen
    zuf_eink = ifelse(plh0176 >= 0, plh0176, NA),
    # Subjektive ökonomische Deprivation (0: keine, 10: maximal): Mittelwert aus der Sorge
    # um die eigene wirtschaftliche Situation (auf 0-10 gebracht) und der Unzufriedenheit
    # mit dem persönlichen Einkommen
    subj_dep = ((sorge_eig_wirt - 1) * 5 + (10 - zuf_eink)) / 2,
    # Politisches Interesse, umgepolt (1: gar nicht, 4: sehr stark)
    pol_int = ifelse(plh0007 > 0, 5 - plh0007, NA),
    # Lebenszufriedenheit
    zuf_leben = ifelse(plh0182 >= 0, plh0182, NA),
    # Formeller Bildungsabschluss (ISCED 2011, 1-8)
    bildung = ifelse(pgisced11 > 0, pgisced11, NA),
    # Erwerbsstatus
    employment = case_when(
      pgemplst == 1 ~ "Vollzeit",
      pgemplst == 2 ~ "Teilzeit",
      pgemplst %in% c(3, 4, 6, 7) ~ "Sonstige Erwerbstätigkeit",
      pgemplst == 5 ~ "Nicht erwerbstätig",
      TRUE ~ NA_character_),
    employment = factor(
      employment,
      levels = c(
        "Vollzeit",
        "Teilzeit",
        "Sonstige Erwerbstätigkeit",
        "Nicht erwerbstätig")),
    # Äquivalenzeinkommen in € (Haushaltsnettoeinkommen / Wurzel der Haushaltsgröße)
    hghinc = if_else(hghinc <= 0, NA_real_, hghinc),
    hhgr   = if_else(hhgr <= 0,  NA_real_, hhgr),
    aeq_eink = hghinc / sqrt(hhgr),
    # logarithmiert zur Basis 2 (1 Einheit = Verdopplung des Einkommens)
    eink_log2 = log2(aeq_eink)
  ) |>
  # nur Wahlberechtigte
  filter(age > 17) |>
  # Auswahl relevanter Variablen
  select(
    # Person und Jahr
    pid, syear,
    # Gewichtung und Stichprobendesign
    weight = phrf, strat, psu,
    # Abhängige Variable
    AfD, AfD_alt,
    # Soziokulturelle Dimension (H1)
    sorge_zuw,
    # Ökonomische Dimension (H2)
    aeq_eink, eink_log2, sorge_eig_wirt, zuf_eink, subj_dep,
    # Region (H1c)
    ost,
    # Kontrollvariablen
    age, sex, bildung, employment, mig, pol_int, zuf_leben, sorge_krim)

# Export der SOEP-Daten
soep |> haven::write_sav("Data/soep_cleaned.sav")


# Analysesample für die Regressionsmodelle --------------------------------
#
# Wahlberechtigte mit Parteineigung und gültigen Werten in allen Modellvariablen,
# damit alle Modelle auf denselben Fällen beruhen.
# Endungen: _b = Personenmittelwert (between), _w = Abweichung davon (within)

soep_voll <- read_sav("Data/soep_cleaned.sav") |>
  zap_labels() |>
  filter(weight > 0)

# Migrationssorgen-Kontext (H1b): mittlere Sorge über Zuwanderung je Region und Jahr,
# hier zählen auch die Befragten ohne Parteineigung mit
kontext <- soep_voll |>
  filter(!is.na(sorge_zuw), !is.na(ost)) |>
  group_by(syear, ost) |>
  summarise(kontext = weighted.mean(sorge_zuw, weight), .groups = "drop")
kontext_mittel <- mean(kontext$kontext)

modellvars <- c("AfD", "sorge_zuw", "eink_log2", "subj_dep", "age", "sex", "bildung",
                "employment", "mig", "pol_int", "zuf_leben", "sorge_krim", "ost")

# Gewichteter Personenmittelwert und Abweichung davon
pmittel   <- function(x, id, w) ave(x * w, id) / ave(w, id)
zentriere <- function(x, id, w) x - pmittel(x, id, w)

# Einkommen am 1. und 99. Perzentil kappen, weil einzelne Angaben unplausibel sind
# (z. B. 1 € oder über 1 Mio. € im Monat)
grenzen_eink <- quantile(soep_voll$eink_log2, c(0.01, 0.99), na.rm = TRUE)

# Als Funktion, damit die Varianten für die Robustheitschecks genauso aufbereitet werden
bilde_sample <- function(daten, winsor = TRUE) {
  ana <- daten |>
    drop_na(all_of(modellvars), psu, strat) |>
    arrange(pid, syear) |>
    group_by(pid) |>
    mutate(ost_p = first(ost)) |>                 # Region bei der ersten Beobachtung
    ungroup() |>
    left_join(kontext, by = c("syear", "ost_p" = "ost")) |>
    mutate(
      afd    = 100 * AfD,                         # für die LPM: Prozentpunkte
      eink   = if (winsor) pmin(pmax(eink_log2, grenzen_eink[1]), grenzen_eink[2]) else eink_log2,
      zuw    = sorge_zuw,
      subj   = subj_dep,
      jahr   = factor(syear),
      jahr_z = syear - 2019,                      # 0 = 2019
      k      = (kontext - kontext_mittel) / 0.1,  # 1 Einheit = 0,1 Skalenpunkte
      erw_teil  = as.integer(employment == 2),
      erw_sonst = as.integer(employment == 3),
      erw_nicht = as.integer(employment == 4),
      alter   = age / 10,                         # Alter in Dekaden
      alter_q = alter^2
    ) |>
    group_by(pid) |>
    mutate(
      # Geschlecht und Migrationshintergrund sind zeitkonstant
      frau     = first(sex),
      migr     = factor(first(mig), levels = 1:3, labels = c("kein", "indirekt", "direkt")),
      n_wellen = n()
    ) |>
    ungroup() |>
    mutate(
      across(c(zuw, eink, subj, alter, alter_q, bildung, pol_int, zuf_leben, sorge_krim,
               erw_teil, erw_sonst, erw_nicht),
             list(b = \(x) pmittel(x, pid, weight), w = \(x) zentriere(x, pid, weight))),
      t_w = zentriere(jahr_z, pid, weight),
      k_w = zentriere(k, pid, weight)
    )

  # Personenmittelwerte der Zeitterme für die Hybridmodelle. Nötig, weil nicht alle
  # Personen in denselben Jahren befragt wurden (unbalanciertes Panel)
  for (j in 2015:2023) ana[[paste0("jb", j)]] <- pmittel(as.numeric(ana$syear == j), ana$pid, ana$weight)
  ana |> mutate(
    jz_b = pmittel(jahr_z, pid, weight), k_b = pmittel(k, pid, weight),
    # Personenmittelwerte der Within-Interaktionen: So bleiben die Interaktionen
    # reine Within-Schätzer (entspricht der doppelten Zentrierung)
    zwt_b = pmittel(zuw_w * t_w, pid, weight), ewt_b = pmittel(eink_w * t_w, pid, weight),
    swt_b = pmittel(subj_w * t_w, pid, weight), zwk_b = pmittel(zuw_w * k_w, pid, weight),
    w = weight / mean(weight))                    # Gewichte mit Mittelwert 1
}

ana <- bilde_sample(soep_voll)

# Varianten: ohne gekapptes Einkommen und mit der alternativen AfD-Variable
sensitivitaet <- list(
  ohne_winsor = bilde_sample(soep_voll, winsor = FALSE),
  afd_alt     = bilde_sample(soep_voll |> mutate(AfD = AfD_alt))
)

saveRDS(list(ana = ana, kontext = kontext, kontext_mittel = kontext_mittel,
             sensitivitaet = sensitivitaet),
        "Data/soep_analysesample.rds")
