# Inferenzstatistische Analysen (SOEP 2014–2023) ------------------------------
#
# Modelle (jeweils als Fixed-Effects- und als Hybridmodell spezifiziert):
#   M1: Prädiktoren
#   M2: + Jahres-FE und Prädiktoren × Jahr (H1a, H2a, H2b)
#   M3: + Kontrollvariablen (H1a, H2a, H2b)
#   M4: M3 + Ost × Sorge über Zuwanderung × Jahr (H1c)
#   M5: M3 + Sorge über Zuwanderung × Migrationssorgen-Kontext (H1b)
# Hauptanalyse mit Logit-Modellen, zur Robustheit lineare Wahrscheinlichkeitsmodelle (LPM)
# und eine alternative AfD-Variable. Standardfehler überall nach PSU geclustert.
#
# Abbildungen 5 und 6 sowie die Tabellen 1, 2 und 9 bis 13 (Nummern wie in der Arbeit)
# Vorher "Data Cleaning.R" laufen lassen

library(tidyverse)
library(fixest)
library(survival)
library(plm)
library(car)
library(marginaleffects)
library(stargazer)
library(openxlsx)
library(patchwork)
library(scales)
library(ggrepel)

daten <- readRDS("Data/soep_analysesample.rds")
ana            <- daten$ana
kontext        <- daten$kontext
kontext_mittel <- daten$kontext_mittel
n_pers         <- n_distinct(ana$pid)

fmt   <- \(x, d = 3) formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ",")
tsd   <- \(x) formatC(x, format = "d", big.mark = ".", decimal.mark = ",")
wsd   <- \(x, w) sqrt(sum(w * (x - weighted.mean(x, w))^2) / sum(w))
p_txt <- \(p) if_else(p < 0.001, "< 0,001", fmt(p, 3))

# R dreht die Reihenfolge in Interaktionen manchmal um (a:b = b:a), deshalb einheitlich sortieren
norm_term <- \(x) map_chr(strsplit(x, ":"), \(p) paste(sort(p), collapse = ":"))


# Einheitliches Tabellenformat (in beiden Analyseskripten gleich)
#   gruppen: zweite Kopfzeile, linien: Trennlinie über diesen Zeilen, links: linksbündige Spalten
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


# Hausman- und Mundlak-Test (Tabelle 9) ----------------------------------------
# Hausman-Test im LPM über die Hilfsregression, weil die klassische Variante bei M2 bis M5
# negative Werte liefern kann. Mundlak-Test im gewichteten Logit mit geclusterten
# Standardfehlern: Sind die Personenmittelwerte gemeinsam gleich null?

tv_ktrl <- c("alter_q", "bildung", "pol_int", "zuf_leben", "sorge_krim", "erw_teil", "erw_sonst", "erw_nicht")
hd <- ana |>
  mutate(zuw_t = zuw * jahr_z, eink_t = eink * jahr_z, subj_t = subj * jahr_z,
         ost_zuw = ost_p * zuw, ost_zuw_t = ost_p * zuw * jahr_z, zuw_k = zuw * k,
         mig_ind = as.numeric(migr == "indirekt"), mig_dir = as.numeric(migr == "direkt"))
for (j in 2015:2023) {
  hd[[paste0("J", j)]]  <- as.numeric(hd$syear == j)
  hd[[paste0("OJ", j)]] <- hd$ost_p * hd[[paste0("J", j)]]
}
h_praed <- c("zuw", "eink", "subj")
h_zeit  <- c("zuw_t", "eink_t", "subj_t")
h_tv <- list(M1 = h_praed,
             M2 = c(h_praed, h_zeit),
             M3 = c(h_praed, h_zeit, tv_ktrl),
             M4 = c(h_praed, h_zeit, tv_ktrl, "ost_zuw", "ost_zuw_t"),
             M5 = c(h_praed, h_zeit, tv_ktrl, "zuw_k"))
h_jahr <- list(M1 = NULL,
               M2 = paste0("J", 2015:2023),
               M3 = paste0("J", 2015:2023),
               M4 = paste0(rep(c("J", "OJ"), each = 9), 2015:2023),
               M5 = paste0(rep(c("J", "OJ"), each = 9), 2015:2023))
h_konst <- c("alter_b", "frau", "mig_ind", "mig_dir", "ost_p")        # zeitkonstant
for (v in unique(unlist(c(h_tv, h_jahr)))) {
  hd[[paste0("pm_", v)]] <- ave(hd[[v]] * hd$w, hd$pid) / ave(hd$w, hd$pid)
}
hd_p <- pdata.frame(as.data.frame(hd), index = c("pid", "syear"))

hausman_tab <- map_dfr(names(h_tv), function(m) {
  x <- c(h_tv[[m]], h_jahr[[m]])
  z <- if (m %in% c("M1", "M2")) NULL else h_konst
  h  <- phtest(reformulate(c(x, z), "afd"), data = hd_p, method = "aux")
  mu <- feglm(reformulate(c(x, paste0("pm_", x), z), "AfD"), data = hd,
              weights = ~w, vcov = ~psu, family = binomial())
  pm  <- paste0("pm_", h_tv[[m]])
  b   <- coef(mu)[pm]
  chi <- as.numeric(t(b) %*% solve(vcov(mu)[pm, pm]) %*% b)
  tibble(Modell = m, h_chi = unname(h$statistic), h_df = unname(h$parameter), h_p = unname(h$p.value),
         m_chi = chi, m_df = length(pm), m_p = pchisq(chi, length(pm), lower.tail = FALSE))
})
hausman_tab |>
  mutate(h_chi = fmt(h_chi, 1), m_chi = fmt(m_chi, 1), h_p = p_txt(h_p), m_p = p_txt(m_p)) |>
  set_names(c("Modell", "χ²", "df", "p", "χ² ", "df ", "p ")) |>
  excel_tabelle("Tabellen/Hausman_Test.xlsx", titel = "Tabelle 9: Ergebnisse des Hausman- und Mundlak-Tests",
                gruppen = c("Hausman-Test" = 3, "Mundlak-Test (cluster-robust)" = 3),
                breiten = c(10, 12, 8, 12, 12, 8, 12),
                notiz = c(quelle, "H0: Die Personeneffekte sind nicht mit den Regressoren korreliert (Random Effects konsistent).",
                          paste0("N = ", tsd(nrow(ana)), " Beobachtungen, ", tsd(n_pers), " Personen.")))


# Modellformeln ----------------------------------------------------------------
# Endungen: _w = within, _b = between

jahre_f <- 2015:2023
jb     <- paste0("jb", jahre_f)
pred_w <- "zuw_w + eink_w + subj_w"
pred_b <- "zuw_b + eink_b + subj_b"
zeit_w <- "zuw_w:t_w + eink_w:t_w + subj_w:t_w"
zeit_b <- "zuw_b:jahr_z + eink_b:jahr_z + subj_b:jahr_z"
ktrl_w <- "alter_q_w + bildung_w + pol_int_w + zuf_leben_w + sorge_krim_w + erw_teil_w + erw_sonst_w + erw_nicht_w"
ktrl_b <- paste("alter_b + alter_q_b + frau + migr + ost_p + bildung_b + pol_int_b +",
                "zuf_leben_b + sorge_krim_b + erw_teil_b + erw_sonst_b + erw_nicht_b")
ost_w  <- "ost_p:zuw_w + ost_p:zuw_w:t_w"
ost_b  <- "ost_p:zuw_b + ost_p:zuw_b:jahr_z"
kont_w <- "zuw_w:k_w"
kont_b <- "zuw_b:k"
# Personenmittelwerte der Zeitterme (nur Hybridmodelle, stehen nicht in den Tabellen)
mund_t <- paste(c("zwt_b + ewt_b + swt_b", jb, "zuw_b:jz_b + eink_b:jz_b + subj_b:jz_b"), collapse = " + ")
mund_o <- paste(c(paste0("ost_p:", jb), "ost_p:zwt_b + ost_p:zuw_b:jz_b"), collapse = " + ")
mund_k <- paste(c(paste0("ost_p:", jb), "zwk_b + zuw_b:k_b"), collapse = " + ")

# Alter geht linear nur als Personenmittelwert ein: Within läuft es parallel zu den Jahren
plus <- \(...) paste(..., sep = " + ")
w3 <- plus(pred_w, zeit_w, ktrl_w)
h3 <- plus(pred_w, pred_b, zeit_w, zeit_b, ktrl_w, ktrl_b, mund_t)
spez <- tribble(
  ~modell, ~fe_rhs,              ~hy_rhs,                                       ~region, ~jahr_fe, ~ktrl,
  "M1",    pred_w,               plus(pred_w, pred_b),                          FALSE,   FALSE,    FALSE,
  "M2",    plus(pred_w, zeit_w), plus(pred_w, pred_b, zeit_w, zeit_b, mund_t),  FALSE,   TRUE,     FALSE,
  "M3",    w3,                   h3,                                            FALSE,   TRUE,     TRUE,
  "M4",    plus(w3, ost_w),      plus(h3, ost_w, ost_b, mund_o),                TRUE,    TRUE,     TRUE,
  "M5",    plus(w3, kont_w),     plus(h3, kont_w, kont_b, mund_k),              TRUE,    TRUE,     TRUE
)

# Jahresdummies, in M4 und M5 getrennt nach Region
dummies <- \(jahr_fe, region) if (!jahr_fe) "" else if (region) " + jahr + jahr:ost_p" else " + jahr"


# Schätzung --------------------------------------------------------------------

# Hybrid-Logit (gewichtet)
schaetze_hyb_logit <- function(d, sp) pmap(sp, function(hy_rhs, region, jahr_fe, ...) {
  feglm(as.formula(paste("AfD ~", hy_rhs, dummies(jahr_fe, region))), data = d,
        weights = ~w, vcov = ~psu, family = binomial())
}) |> set_names(sp$modell)

# FE-Logit (konditionales Logit, ungewichtet): Hier zählen nur Personen, deren AfD-Neigung wechselt
nur_wechsler <- \(d) d |> group_by(pid) |> filter(n_distinct(AfD) > 1) |> ungroup()

# clogit() kann bei method = "exact" keine geclusterten Standardfehler, deshalb von Hand:
# Score je Person, nach PSU aufsummiert, dann Sandwich-Formel
vcov_clogit <- function(m, d) {
  ok <- !is.na(coef(m)); b <- coef(m)[ok]
  X  <- model.matrix(m)[, ok, drop = FALSE]
  zeilen <- split(seq_len(nrow(d)), d$pid)
  S <- t(vapply(zeilen, function(i) {
    Xi  <- X[i, , drop = FALSE]
    anordnung <- combn(length(i), sum(d$AfD[i]))
    Z   <- matrix(apply(anordnung, 2, \(j) colSums(Xi[j, , drop = FALSE])), nrow = length(b))
    eta <- drop(b %*% Z); p <- exp(eta - max(eta)); p <- p / sum(p)
    colSums(Xi[d$AfD[i] == 1, , drop = FALSE]) - drop(Z %*% p)
  }, numeric(length(b))))
  stopifnot(max(abs(colSums(S))) < 1e-3)                  # im Optimum summieren sich die Scores zu 0
  U <- rowsum(S, d$psu[match(names(zeilen), d$pid)]); G <- nrow(U)
  A <- m$var[ok, ok]
  V <- A %*% crossprod(U) %*% A * G / (G - 1)
  dimnames(V) <- list(names(b), names(b))
  V
}
schaetze_fe_logit <- function(d, sp) {
  dw <- nur_wechsler(d)
  pmap(sp, function(fe_rhs, region, jahr_fe, ...) {
    f <- as.formula(paste("AfD ~", fe_rhs, dummies(jahr_fe, region), "+ strata(pid)"))
    m <- clogit(f, data = dw, method = "exact")
    list(modell = m, V = vcov_clogit(m, dw), pers = n_distinct(dw$pid), g = n_distinct(dw$psu))
  }) |> set_names(sp$modell)
}

# Lineare Wahrscheinlichkeitsmodelle (gewichtet). fixef.rm = "none", damit auch Personen
# mit nur einer Welle mitgezählt werden und die Fallzahl gleich bleibt
schaetze_fe_lpm <- function(d, sp) pmap(sp, function(fe_rhs, region, jahr_fe, ...) {
  fe <- if (!jahr_fe) "pid" else if (region) "pid + jahr^ost_p" else "pid + jahr"
  feols(as.formula(paste("afd ~", fe_rhs, "|", fe)), data = d, weights = ~w, vcov = ~psu, fixef.rm = "none")
}) |> set_names(sp$modell)
schaetze_hyb_lpm <- function(d, sp) pmap(sp, function(hy_rhs, region, jahr_fe, ...) {
  feols(as.formula(paste("afd ~", hy_rhs, dummies(jahr_fe, region))), data = d, weights = ~w, vcov = ~psu)
}) |> set_names(sp$modell)

# Hauptmodelle
fe_logit  <- schaetze_fe_logit(ana, spez)
hyb_logit <- schaetze_hyb_logit(ana, spez)

# Robustheit: lineare Wahrscheinlichkeitsmodelle
fe_lpm  <- schaetze_fe_lpm(ana, spez)
hyb_lpm <- schaetze_hyb_lpm(ana, spez)

# Robustheit: alternative AfD-Variable
ana_alt <- daten$sensitivitaet$afd_alt
fe_logit_alt  <- schaetze_fe_logit(ana_alt, spez)
hyb_logit_alt <- schaetze_hyb_logit(ana_alt, spez)

stopifnot(all(map_dbl(c(hyb_logit, fe_lpm, hyb_lpm), nobs) == nrow(ana)),
          all(map_dbl(hyb_logit_alt, nobs) == nrow(ana_alt)),
          all(map_lgl(c(hyb_logit, hyb_logit_alt), \(m) isTRUE(m$convStatus))))


# Regressionstabellen (Tabellen 2, 12 und 13) -----------------------------------

labels <- c(
  "zuw_w" = "Sorge über Zuwanderung (within)",
  "zuw_b" = "Sorge über Zuwanderung (between)",
  "eink_w" = "Log. Äquivalenzeinkommen (within)",
  "eink_b" = "Log. Äquivalenzeinkommen (between)",
  "subj_w" = "Subjektive ökonomische Deprivation (within)",
  "subj_b" = "Subjektive ökonomische Deprivation (between)",
  # Interaktionen mit der Zeit
  "zuw_w:t_w" = "Sorge über Zuwanderung (within) × Jahr",
  "zuw_b:jahr_z" = "Sorge über Zuwanderung (between) × Jahr",
  "eink_w:t_w" = "Log. Äquivalenzeinkommen (within) × Jahr",
  "eink_b:jahr_z" = "Log. Äquivalenzeinkommen (between) × Jahr",
  "subj_w:t_w" = "Subjektive ökonomische Deprivation (within) × Jahr",
  "subj_b:jahr_z" = "Subjektive ökonomische Deprivation (between) × Jahr",
  # Interaktionen mit Region und Kontext
  "ost_p:zuw_w" = "Ost × Sorge über Zuwanderung (within)",
  "ost_p:zuw_b" = "Ost × Sorge über Zuwanderung (between)",
  "ost_p:zuw_w:t_w" = "Ost × Sorge über Zuwanderung (within) × Jahr",
  "ost_p:zuw_b:jahr_z" = "Ost × Sorge über Zuwanderung (between) × Jahr",
  "zuw_w:k_w" = "Sorge über Zuwanderung (within) × Kontext",
  "zuw_b:k" = "Sorge über Zuwanderung (between) × Kontext",
  # Kontrollvariablen
  "alter_b" = "Alter (in Dekaden; between)",
  "alter_q_w" = "Alter² (within)",
  "alter_q_b" = "Alter² (between)",
  "frau" = "Frau",
  "migrindirekt" = "Migrationshintergrund: indirekt (Ref. kein)",
  "migrdirekt" = "Migrationshintergrund: direkt (Ref. kein)",
  "ost_p" = "Ostdeutschland",
  "bildung_w" = "Formeller Bildungsabschluss (within)",
  "bildung_b" = "Formeller Bildungsabschluss (between)",
  "pol_int_w" = "Politisches Interesse (within)",
  "pol_int_b" = "Politisches Interesse (between)",
  "zuf_leben_w" = "Lebenszufriedenheit (within)",
  "zuf_leben_b" = "Lebenszufriedenheit (between)",
  "sorge_krim_w" = "Sorge um Kriminalität (within)",
  "sorge_krim_b" = "Sorge um Kriminalität (between)",
  "erw_teil_w" = "Teilzeit (within; Ref. Vollzeit)",
  "erw_teil_b" = "Teilzeit (between; Ref. Vollzeit)",
  "erw_sonst_w" = "Sonstige Erwerbstätigkeit (within; Ref. Vollzeit)",
  "erw_sonst_b" = "Sonstige Erwerbstätigkeit (between; Ref. Vollzeit)",
  "erw_nicht_w" = "Nicht erwerbstätig (within; Ref. Vollzeit)",
  "erw_nicht_b" = "Nicht erwerbstätig (between; Ref. Vollzeit)",
  "(Intercept)" = "Konstante"
)
reihenfolge <- norm_term(names(labels))
names(labels) <- reihenfolge
stopifnot(!anyDuplicated(reihenfolge))
ordne <- function(x) { names(x) <- norm_term(names(x)); x[intersect(reihenfolge, names(x))] }

# Koeffizienten, Standardfehler und p-Werte je Modell einsammeln
erg_fixest <- function(m, d = ana) {
  list(coef = ordne(coef(m)), se = ordne(fixest::se(m)), p = ordne(fixest::pvalue(m)),
       n = nobs(m), pers = n_distinct(d$pid), aic = AIC(m))
}
erg_clogit <- function(x) {
  b <- coef(x$modell); b <- b[!is.na(b)]; se <- sqrt(diag(x$V))
  list(coef = ordne(b), se = ordne(se), p = ordne(2 * pnorm(-abs(b / se))),
       n = x$modell$n, pers = x$pers, aic = AIC(x$modell))
}

regressionstabelle <- function(erg_fe, erg_hy, datei, titel, kopf, hinweise, ziffern = 3) {
  erg  <- c(unname(erg_fe), unname(erg_hy))
  alle <- reihenfolge[reihenfolge %in% unlist(map(erg, \(e) names(e$coef)))]
  code <- \(x) sprintf("v%03d", match(x, alle))
  # stargazer kennt fixest und clogit nicht richtig: Platzhalter-Modelle übergeben und
  # Koeffizienten, Standardfehler und p-Werte darin ersetzen
  dummy <- map(erg, function(e) {
    k <- length(e$coef)
    d <- as.data.frame(matrix(rnorm((k + 20) * (k + 1)), ncol = k + 1))
    names(d) <- c("y", code(names(e$coef)))
    lm(y ~ . - 1, d)
  })
  ja     <- \(x) if_else(x, "Ja", "Nein")
  zusatz <- list(
    c("Personen-FE", rep("Ja", 5), rep("Nein", 5)),
    c("Jahres-FE", rep(ja(spez$jahr_fe), 2)),
    c("Region × Jahres-FE", rep(ja(spez$region), 2)),
    c("Kontrollvariablen", rep(ja(spez$ktrl), 2)),
    c("Personenmittel der Zeitterme", rep("–", 5), ja(spez$jahr_fe)))
  zusatz <- c(zusatz, list(
    c("Beobachtungen", map_chr(erg, \(e) tsd(e$n))),
    c("Personen", map_chr(erg, \(e) tsd(e$pers))),
    c("AIC", map_chr(erg, \(e) fmt(e$aic, 1)))))
  html <- capture.output(invisible(stargazer(
    dummy, type = "html", title = titel,
    coef = map(erg, \(e) unname(e$coef)), se = map(erg, \(e) unname(e$se)), p = map(erg, \(e) unname(e$p)),
    t.auto = FALSE, p.auto = FALSE, order = paste0("^", code(alle), "$"),
    covariate.labels = unname(labels[alle]),
    dep.var.labels.include = FALSE, dep.var.caption = "",
    column.labels = rep(spez$modell, 2), model.numbers = FALSE,
    omit.stat = "all", add.lines = zusatz,
    digits = ziffern, digits.extra = 0, decimal.mark = ",", digit.separator = ".",
    star.cutoffs = c(0.05, 0.01, 0.001), notes.append = FALSE, notes.align = "l",
    notes.label = "Anmerkungen:", notes = hinweise
  )))
  # Kopfzeile mit Fixed Effects und Hybrid ergänzen, dicke Linien um den Tabellenkopf und am Ende
  linie <- \(px) paste0("<tr><td colspan=\"11\" style=\"border-bottom: ", px, "px solid black\"></td></tr>")
  z <- which(str_detect(html, fixed("<td>M1</td>")))
  stopifnot(length(z) == 1)
  kopfzeile <- paste0("<tr><td></td>", paste0(
    "<td colspan=\"5\" style=\"border-bottom: 1px solid black\"><strong>", kopf, "</strong></td>", collapse = ""), "</tr>")
  html[z] <- html[z] |>
    str_replace(fixed(linie(1)), paste0(linie(2), kopfzeile)) |>
    str_replace(fixed("<td style=\"text-align:left\"></td>"), "<td style=\"text-align:left\">Variable</td>") |>
    paste0(linie(2))
  ende <- max(which(str_detect(html, fixed(linie(1)))))
  html[ende] <- str_replace(html[ende], fixed(linie(1)), linie(2))
  html <- str_replace_all(html, fixed("<em>Anmerkungen:</em>"), "Anmerkungen:") |>
    str_replace_all("<td>-(?=\\d)", "<td>−")
  con <- file(datei, open = "wb")
  on.exit(close(con))
  writeLines(enc2utf8(c(
    "<!DOCTYPE html>", "<html lang=\"de\"><head><meta charset=\"utf-8\">", paste0("<title>", titel, "</title>"),
    "<style>body{font-family:Arial,sans-serif} table{border-collapse:collapse;font-size:10pt}",
    "td{padding:1px 6px;white-space:nowrap} caption{text-align:left;padding-bottom:6px}</style></head><body>",
    html, "</body></html>")), con, useBytes = TRUE)
  invisible(erg)
}

h_logit   <- "Logit-Koeffizienten (Log-Odds)."
h_sterne  <- "* p < 0,05; ** p < 0,01; *** p < 0,001."
h_jahr    <- "Jahr: linearer Zeittrend, zentriert (0 = 2019)."
h_within  <- "Within = Abweichung vom Personenmittel; Between = Personenmittel"
h_nur_hyb <- paste(h_within, "(wie zeitkonstante Merkmale nur im Hybridmodell schätzbar).")
h_kontext <- c("Kontext: mittlere Sorge über Zuwanderung je Region und Jahr (zentriert; 1 Einheit = 0,1 Skalenpunkte).",
               "Personenmittel der Zeitterme nicht berichtet. AIC nur zwischen Modellen desselben Schätzers vergleichbar.")
kopf_logit <- c("Fixed-Effects-Logit", "Hybrid-Logit")

# Tabelle 2
regressionstabelle(
  map(fe_logit, erg_clogit), map(hyb_logit, erg_fixest),
  datei = "Tabellen/Regression_Hauptmodelle_Logit.html",
  titel = "Tabelle 2: Logistische Regressionsmodelle der AfD-Neigung", kopf = kopf_logit,
  hinweise = c(quelle, h_logit, h_sterne,
               "Hybrid-Logits gewichtet. Cluster-robuste Standardfehler (Cluster: PSU) in Klammern.",
               h_jahr, h_nur_hyb, h_kontext))

# Tabelle 12
regressionstabelle(
  map(fe_lpm, erg_fixest), map(hyb_lpm, erg_fixest),
  datei = "Tabellen/Robustheit_1_LPM.html",
  titel = "Tabelle 12: Robustheitsprüfung: Lineare Wahrscheinlichkeitsmodelle",
  kopf = c("Fixed-Effects-LPM", "Hybrid-LPM"), ziffern = 2,
  hinweise = c(quelle, "Koeffizienten in Prozentpunkten.", h_sterne,
               "Alle Modelle gewichtet. Cluster-robuste Standardfehler in Klammern.",
               h_jahr, paste0(h_within, "."), h_kontext))

# Tabelle 13
regressionstabelle(
  map(fe_logit_alt, erg_clogit), map(hyb_logit_alt, erg_fixest, d = ana_alt),
  datei = "Tabellen/Robustheit_2_AfD_alternativ.html",
  titel = "Tabelle 13: Robustheitsprüfung: Alternative AfD-Operationalisierung", kopf = kopf_logit,
  hinweise = c(quelle, h_logit, h_sterne,
               "Alternative Operationalisierung: 1 = jede Nennung der AfD (auch in Kombination mit CDU/CSU oder SPD); 0 = jede andere Parteineigung.",
               "Cluster-robuste Standardfehler in Klammern. Hybrid-Logits gewichtet.",
               h_jahr, h_nur_hyb, h_kontext))


# Modellübersicht (Tabelle 1) und Fallzahlen -------------------------------------

haken <- \(...) c("✗", "✓")[c(...) + 1]
tibble(Bestandteil = c("Prädiktoren", "Prädiktoren × Zeit", "Kontrollvariablen",
               "Ostdeutschland × Sorge über Zuwanderung × Zeit",
               "Sorge über Zuwanderung × Migrationssorgen-Kontext"),
       M1 = haken(1, 0, 0, 0, 0), M2 = haken(1, 1, 0, 0, 0), M3 = haken(1, 1, 1, 0, 0),
       M4 = haken(1, 1, 1, 1, 0), M5 = haken(1, 1, 1, 0, 1)) |>
  excel_tabelle("Tabellen/Modelluebersicht.xlsx", titel = "Tabelle 1: Übersicht der spezifizierten Regressionsmodelle M1–M5",
                breiten = c(54, rep(10, 5)),
                notiz = paste(
    "Eigene Darstellung. ✓ = enthalten; ✗ = nicht enthalten. Jedes Modell wurde sowohl als Fixed-Effects- als auch als Hybridmodell geschätzt.",
    "Prädiktoren: Sorge über Zuwanderung, logarithmiertes Äquivalenzeinkommen, subjektive ökonomische Deprivation.",
    "Kontrollvariablen: Alter, Alter², Geschlecht, formeller Bildungsabschluss, Migrationshintergrund, Ostdeutschland, Erwerbsstatus,",
    "politisches Interesse, Lebenszufriedenheit, Sorge um Kriminalität (in den Fixed-Effects-Modellen nur zeitveränderliche",
    "Merkmale, d. h. ohne Geschlecht, Migrationshintergrund, Ostdeutschland und lineares Alter)."))

# Fallzahlen je Schätzer (nicht in der Arbeit, nur zur Kontrolle)
zaehle <- function(d) {
  d |> group_by(Jahr = as.character(syear)) |> summarise(n = n(), afd = sum(AfD == 1)) |>
    bind_rows(tibble(Jahr = "Beobachtungen gesamt", n = nrow(d), afd = sum(d$AfD == 1)),
              tibble(Jahr = "Personen gesamt", n = n_distinct(d$pid), afd = n_distinct(d$pid[d$AfD == 1])))
}
wechsler     <- nur_wechsler(ana)
wechsler_alt <- nur_wechsler(ana_alt)
stopifnot(all(map_dbl(fe_logit, \(x) x$modell$n) == nrow(wechsler)),
          all(map_dbl(fe_logit_alt, \(x) x$modell$n) == nrow(wechsler_alt)))
fallzahlen <- list(zaehle(ana), zaehle(wechsler), zaehle(ana_alt), zaehle(wechsler_alt)) |>
  imap(\(x, i) set_names(x, c("Jahr", paste0(c("n", "afd"), i)))) |>
  reduce(left_join, by = "Jahr")
fallzahlen |>
  mutate(across(-Jahr, tsd)) |>
  set_names(c("Jahr", paste0(rep(c("N", "davon AfD"), 4), strrep(" ", rep(0:3, each = 2))))) |>
  excel_tabelle("Tabellen/Fallzahlen_Regressionsmodelle.xlsx",
                titel = "Tabelle X: Fallzahlen der Regressionsmodelle (M1–M5) pro Jahr",
                gruppen = c("Hybrid-Logit; LPM (FE und Hybrid)" = 2, "Fixed-Effects-Logit" = 2,
                            "Hybrid-Logit (AfD alternativ)" = 2, "Fixed-Effects-Logit (AfD alternativ)" = 2),
                breiten = c(26, rep(18, 8)), linien = 11,
                notiz = paste(
    "Ungewichtete Fallzahlen (Personen-Jahre). Innerhalb jeder Spalte beruhen M1 bis M5 auf identischen Fällen",
    "(vollständige Angaben in allen Modellvariablen).",
    "Fixed-Effects-Logit: nur Personen, deren AfD-Neigung im Beobachtungszeitraum wechselt.",
    "Personen gesamt, davon AfD: Personen mit AfD-Neigung in mindestens einem Jahr.",
    "AfD alternativ: 1 = jede Nennung der AfD (auch in Kombination mit CDU/CSU oder SPD); 0 = jede andere Parteineigung.",
    quelle))


# Annahmen prüfen (am Hybrid-Logit M3) -------------------------------------------

m3 <- hyb_logit$M3

# Link-Funktion: Linktest (ŷ² sollte nichts mehr erklären)
d_link <- ana |> mutate(eta = predict(m3, type = "link"), eta2 = eta^2)
m_link <- feglm(AfD ~ eta + eta2, data = d_link, weights = ~w, vcov = ~psu, family = binomial())
link_b <- unname(coef(m_link)["eta2"])
link_p <- unname(fixest::pvalue(m_link)["eta2"])

# Multikollinearität (Tabelle 10): VIF ohne Interaktionen und ohne Alter², weil die
# zwangsläufig mit ihren Haupttermen zusammenhängen
lm_vif <- lm(as.formula(paste("afd ~", pred_w, "+", pred_b, "+", sub("alter_q_w + ", "", ktrl_w, fixed = TRUE), "+",
                              sub("alter_q_b + ", "", ktrl_b, fixed = TRUE), "+ jahr")),
             data = ana, weights = w)
vif_raw <- car::vif(lm_vif)
vif_tab <- tibble(term = rownames(vif_raw),
                  VIF = round(vif_raw[, "GVIF^(1/(2*Df))"]^2, 2)) |>
  mutate(Variable = coalesce(unname(labels[norm_term(term)]),
                             dplyr::recode(term, migr = "Migrationshintergrund", jahr = "Jahres-Dummies"))) |>
  select(Variable, VIF)

vif_anhang <- vif_tab |>
  mutate(Komponente = if_else(str_detect(Variable, "within"), "Within", "Between"),
         Variable = Variable |>
           str_remove(" [(](within|between)(; Ref. Vollzeit)?[)]$") |>
           str_remove("; between") |>
           str_replace("^Teilzeit$", "Teilzeit (Ref. Vollzeit)"),
         VIF = fmt(VIF, 2)) |>
  pivot_wider(names_from = Komponente, values_from = VIF, values_fill = "–") |>
  select(Variable, Within, Between)
excel_tabelle(vif_anhang, "Tabellen/VIF.xlsx",
              titel = "Tabelle 10: Übersicht über die Varianzinflationsfaktoren",
              breiten = c(44, 16, 16),
              notiz = c(quelle, "Varianzinflationsfaktoren wurden auf Basis des Hybrid-Modells M3 berechnet."))

# Ausreißer (Tabelle 11): als normales glm() geschätzt, weil es dafür die Diagnostik gibt
einfluss <- pmap(spez, function(modell, hy_rhs, region, jahr_fe, ...) {
  g <- suppressWarnings(glm(as.formula(paste("AfD ~", hy_rhs, dummies(jahr_fe, region))), data = ana,
                            weights = w, family = binomial()))
  tibble(cook = cooks.distance(g), resid = rstandard(g, type = "pearson"))
}) |> set_names(spez$modell)
cook <- einfluss$M3$cook
n_pz <- \(x) paste0(tsd(sum(x)), " (", fmt(100 * mean(x), 2), " %)")
grenze_cook <- 4 / nrow(ana)

ausreisser_tab <- map_dfc(einfluss, \(e) c(
  fmt(max(e$cook), 3), n_pz(e$cook > 1), n_pz(e$cook > grenze_cook), n_pz(abs(e$resid) > 3))) |>
  mutate(Kennwert = c("Maximale Cook's Distance", "Cook's Distance > 1", "Cook's Distance > 4/N",
                      "|Standardisiertes Residuum| > 3"), .before = 1)

# Wie ändert sich M3 ohne die einflussreichsten Beobachtungen?
sterne  <- \(p) case_when(p < 0.001 ~ "***", p < 0.01 ~ "**", p < 0.05 ~ "*", TRUE ~ "")
f_m3    <- as.formula(paste("AfD ~", spez$hy_rhs[3], "+ jahr"))
rang    <- rank(-cook, ties.method = "first")
haupt_t <- c("zuw_w", "zuw_b", "eink_w", "eink_b", "subj_w", "subj_b")
ohne_tab <- map_dfc(c("Alle Beobachtungen" = 0, "Ohne oberste 0,1 %" = 0.001, "Ohne oberste 1 %" = 0.01), function(q) {
  m <- if (q == 0) m3 else feglm(f_m3, data = ana[rang > round(q * nrow(ana)), ], weights = ~w, vcov = ~psu, family = binomial())
  c(paste0(fmt(coef(m)[haupt_t], 3), sterne(fixest::pvalue(m)[haupt_t]), " (", fmt(fixest::se(m)[haupt_t], 3), ")"), tsd(nobs(m)))
}) |>
  mutate(Variable = c(unname(labels[haupt_t]), "Beobachtungen"), .before = 1)

# Extremwerte der stetigen Variablen
extrem_tab <- map2_dfr(
  c("aeq_eink", "eink_log2", "eink", "subj", "age"),
  c("Äquivalenzeinkommen (€ pro Monat)", "Log. Äquivalenzeinkommen, vor Winsorisierung",
    "Log. Äquivalenzeinkommen, nach Winsorisierung", "Subjektive ökonomische Deprivation", "Alter"),
  function(v, lab) {
    x <- ana[[v]]; z <- (x - weighted.mean(x, ana$w)) / wsd(x, ana$w)
    k <- \(y) formatC(y, format = "f", digits = 2, big.mark = ".", decimal.mark = ",")
    q <- quantile(x, c(0.01, 0.5, 0.99))
    tibble(Variable = lab, Min = k(min(x)), P1 = k(q[1]), Median = k(q[2]), P99 = k(q[3]), Max = k(max(x)),
           `|z| > 3` = n_pz(abs(z) > 3))
  })
n_wins <- sum(abs(ana$eink - ana$eink_log2) > 1e-9)

wb <- neue_mappe()
tabellenblatt(wb, "Einflussdiagnostik", ausreisser_tab,
              titel = "Tabelle 11: Ausreißerdiagnostik der Hybrid-Logit-Modelle",
              breiten = c(32, rep(17, 5)),
              notiz = c(quelle, "Anzahl der Beobachtungen, in Klammern Anteil in %.",
                        paste0("N = ", tsd(nrow(ana)), " Beobachtungen je Modell.")))
tabellenblatt(wb, "Ohne_Einflussreiche", ohne_tab,
              titel = "Tabelle X: Hybrid-Logit M3 ohne die einflussreichsten Beobachtungen",
              breiten = c(46, 24, 24, 24), linien = 7,
              notiz = c("* p < 0,05; ** p < 0,01; *** p < 0,001. Logit-Koeffizienten, cluster-robuste Standardfehler (PSU) in Klammern.",
                        "Ausgeschlossen: Beobachtungen mit der höchsten Cook's Distance. Da darunter überwiegend AfD-Anhänger sind, dient der Vergleich nur der Sensitivitätsprüfung.", quelle))
tabellenblatt(wb, "Extremwerte", extrem_tab,
              titel = "Tabelle X: Extremwerte der stetigen Variablen",
              breiten = c(46, 13, 13, 13, 13, 15, 16),
              notiz = c("Ungewichtete Perzentile (P1, P99); |z| > 3: Beobachtungen mit mehr als drei gewichteten Standardabweichungen Abstand vom Mittelwert, in Klammern Anteil in %.",
                        paste0("Das logarithmierte Äquivalenzeinkommen wurde am 1. und 99. Perzentil aller Wahlberechtigten winsorisiert (", tsd(n_wins), " Beobachtungen im Analysesample)."), quelle))
speichere(wb, "Tabellen/Ausreisser.xlsx")

# Quasi-Separation: sichtbar an extremen Wahrscheinlichkeiten, Koeffizienten oder Standardfehlern
p_hat <- fitted(m3)
inhalt <- norm_term(names(coef(m3))) %in% setdiff(reihenfolge, "(Intercept)")
max_b  <- max(abs(coef(m3)[inhalt]), na.rm = TRUE)
max_se <- max(fixest::se(m3)[inhalt], na.rm = TRUE)

# Autokorrelation: Wooldridge-Test im linearen FE-Modell
m_fe3_plm <- plm(as.formula(paste("afd ~ zuw + eink + subj + zuw_w:t_w + eink_w:t_w + subj_w:t_w +",
                                  "alter_q + bildung + pol_int + zuf_leben + sorge_krim + erw_teil +",
                                  "erw_sonst + erw_nicht + jahr")),
                 data = hd_p, model = "within")
wool <- pwartest(m_fe3_plm)

# LPM: Heteroskedastizität und vorhergesagte Werte außerhalb von 0 bis 100
lm_h3 <- lm(as.formula(paste("afd ~", spez$hy_rhs[3], "+ jahr")), data = ana, weights = w)
e_w   <- sqrt(ana$w) * resid(lm_h3)
X     <- model.matrix(lm_h3)[, -1]
bp_stat <- nrow(ana) * summary(lm(e_w^2 ~ X))$r.squared
bp_df   <- ncol(X)
ausserhalb <- \(m) mean(fitted(m) < 0 | fitted(m) > 100) * 100

annahmen <- tribble(
  ~Annahme, ~Test, ~Statistik, ~p, ~`Bewertung und Konsequenz`,
  "Korrekte Link-Funktion (Logit)", "Linktest (ŷ² im Hybrid-Logit M3)",
  paste0("b(ŷ²) = ", fmt(link_b, 3)), p_txt(link_p),
  if_else(link_p < 0.05, "Hinweis auf Fehlspezifikation der Link-Funktion; LPM als Robustheitsprüfung.",
          "Keine Hinweise auf Fehlspezifikation der Link-Funktion."),
  "Keine (perfekte) Multikollinearität", "Varianzinflationsfaktoren (Haupteffekte)",
  paste0("max. VIF = ", fmt(max(vif_tab$VIF), 2)), "–",
  if_else(max(vif_tab$VIF) < 5, "Unproblematisch (alle VIF < 5).", "Einzelne VIF ≥ 5, siehe VIF.xlsx."),
  "Keine einflussreichen Ausreißer", "Cook's Distance (Hybrid-Logit M3)",
  paste0("max. D = ", fmt(max(cook), 3), "; Anteil D > 4/N: ", fmt(100 * mean(cook > grenze_cook), 2), " %"), "–",
  if_else(max(cook) < 1, "Keine einzelne Beobachtung mit D > 1; keine Bereinigung nötig.", "Einzelne Beobachtungen mit D > 1 prüfen."),
  "Keine (Quasi-)Separation", "Konvergenz; max. |b| und max. SE (inhaltliche Terme); Anteil ŷ < 0,001 oder > 0,999",
  paste0(if_else(isTRUE(m3$convStatus), "konvergiert", "nicht konvergiert"), "; ",
         "max. |b| = ", fmt(max_b, 2), "; max. SE = ", fmt(max_se, 2), "; ",
         fmt(100 * mean(p_hat < 0.001 | p_hat > 0.999), 2), " %"), "–",
  if_else(isTRUE(m3$convStatus) & max_b < 10 & max_se < 10,
          "Keine Hinweise auf (Quasi-)Separation; viele sehr kleine ŷ spiegeln die seltene AV (≈ 6 % AfD) wider.",
          "Hinweise auf (Quasi-)Separation prüfen (große Koeffizienten bzw. Standardfehler)."),
  "Unabhängigkeit der Beobachtungen", paste0("Wooldridge-Test für FE-Panels, F(", wool$parameter[1], "; ", tsd(wool$parameter[2]), ")"),
  fmt(unname(wool$statistic), 1), p_txt(wool$p.value),
  if_else(wool$p.value < 0.05, "Serielle Korrelation → cluster-robuste Standardfehler (PSU).",
          "Keine signifikante serielle Korrelation; Clustering dennoch wegen wiederholter Messungen und Stichprobendesign (PSU)."),
  "Exogenität der Personeneffekte (RE)", "Hausman-Test / Mundlak-Test",
  paste0(fmt(hausman_tab$h_chi[3], 1), " / ", fmt(hausman_tab$m_chi[3], 1)),
  paste0(p_txt(hausman_tab$h_p[3]), " / ", p_txt(hausman_tab$m_p[3])),
  "Random Effects inkonsistent → FE- und Hybridmodelle.",
  "Homoskedastizität (nur LPM-Robustheit)", paste0("Breusch-Pagan-Test (Koenker), χ²(", bp_df, ")"),
  fmt(bp_stat, 1), p_txt(pchisq(bp_stat, bp_df, lower.tail = FALSE)),
  "Heteroskedastizität (im LPM zwingend) → cluster-robuste Standardfehler.",
  "Wertebereich (nur LPM-Robustheit)", "Anteil vorhergesagter Werte außerhalb [0; 100] (FE / Hybrid M3)",
  paste0(fmt(ausserhalb(fe_lpm$M3), 2), " % / ", fmt(ausserhalb(hyb_lpm$M3), 2), " %"), "–",
  "Typische LPM-Schwäche bei seltener AV (≈ 6 % AfD) → Logit als Hauptanalyse."
)

# Standardfehler von M3 im Vergleich: konventionell, robust, geclustert
se_terme <- norm_term(c("zuw_w", "zuw_b", "eink_w", "eink_b", "subj_w", "subj_b",
                        "zuw_w:t_w", "zuw_b:jahr_z", "eink_w:t_w", "eink_b:jahr_z", "subj_w:t_w", "subj_b:jahr_z"))
se_vgl <- map_dfc(list(`SE konventionell` = "iid", `SE heteroskedastie-robust` = "hetero",
                       `SE Cluster Person` = ~pid, `SE Cluster PSU (verwendet)` = ~psu),
                  \(v) { s <- fixest::se(summary(m3, vcov = v)); names(s) <- norm_term(names(s)); round(s[se_terme], 3) }) |>
  mutate(Variable = unname(labels[se_terme]),
         Koeffizient = round(unname(coef(m3)[match(se_terme, norm_term(names(coef(m3))))]), 3),
         .before = 1)

# Bleiben die Ergebnisse von M3 bei anderen Entscheidungen stabil?
sens_modelle <- list(
  "Hauptmodell" = m3,
  "Einkommen ohne Winsorisierung" = feglm(f_m3, data = daten$sensitivitaet$ohne_winsor, weights = ~w,
                                          vcov = ~psu, family = binomial()),
  "Alternative AfD-Operationalisierung" = hyb_logit_alt$M3,
  "Ungewichtet" = feglm(f_m3, data = ana, vcov = ~psu, family = binomial()),
  "Nur Personen mit ≥ 2 Wellen" = feglm(f_m3, data = filter(ana, n_wellen >= 2), weights = ~w,
                                        vcov = ~psu, family = binomial())
)
sens_tab <- imap_dfr(sens_modelle, function(m, nm) {
  b <- coef(m); s_e <- fixest::se(m); p <- fixest::pvalue(m)
  i <- match(se_terme, norm_term(names(b)))
  tibble(Variable = unname(labels[se_terme]),
         wert = paste0(fmt(b[i], 3), sterne(p[i]), " (", fmt(s_e[i], 3), ")"),
         Modell = nm) |>
    bind_rows(tibble(Variable = "Beobachtungen", wert = tsd(nobs(m)), Modell = nm))
}) |>
  pivot_wider(names_from = Modell, values_from = wert)

wb <- neue_mappe()
tabellenblatt(wb, "Tests", annahmen,
              titel = "Tabelle X: Prüfung der Modellannahmen",
              breiten = c(30, 42, 38, 18, 52), links = c(1, 2, 5),
              notiz = c("Diagnostik für das Hybrid-Logit M3 (gewichtet); LPM-spezifische Tests für die Robustheitsmodelle.",
                        "Alle Modelle werden mit cluster-robusten Standardfehlern (CR1, Cluster: PSU) geschätzt.", quelle))
tabellenblatt(wb, "Standardfehler", se_vgl |> mutate(across(where(is.numeric), \(x) fmt(x, 3))),
              titel = "Tabelle X: Vergleich der Standardfehler (Hybrid-Logit M3)",
              breiten = c(50, 14, 17, 22, 17, 19),
              notiz = c("Logit-Koeffizienten (Log-Odds) mit Standardfehlern nach unterschiedlichen Annahmen.", quelle))
tabellenblatt(wb, "Sensitivitaet", sens_tab,
              titel = "Tabelle X: Sensitivitätsanalysen (Hybrid-Logit M3)",
              breiten = c(50, rep(21, 5)), linien = nrow(sens_tab),
              notiz = c("* p < 0,05; ** p < 0,01; *** p < 0,001. Logit-Koeffizienten, cluster-robuste Standardfehler (PSU) in Klammern.",
                        "Alternative AfD-Operationalisierung: 1 = jede Nennung der AfD (auch in Kombination mit CDU/CSU oder SPD); 0 = jede andere Parteineigung.", quelle))
speichere(wb, "Tabellen/Annahmenpruefung.xlsx")


# Average Marginal Effects und lineare Kombinationen --------------------------------
# AMEs in Prozentpunkten, nur aus dem Hybrid-Logit: Im FE-Logit fallen die Personeneffekte
# raus, vorhergesagte Wahrscheinlichkeiten gibt es dort also nicht

praed <- c(zuw = "Sorge über Zuwanderung", eink = "Log. Äquivalenzeinkommen",
           subj = "Subjektive ökonomische Deprivation")
vars  <- c(paste0(names(praed), "_w"), paste0(names(praed), "_b"))
sds   <- map_dbl(set_names(vars), \(v) wsd(ana[[v]], ana$w))
komp_lab <- \(term) if_else(str_ends(term, "_w"), "Within", "Between")
r3 <- \(x) round(x, 3)

ame <- function(m, variables, by = TRUE, newdata = ana, faktor = 100) {
  s <- avg_slopes(m, variables = variables, newdata = newdata, wts = "w", by = by)
  as_tibble(s) |> mutate(across(c(estimate, std.error, conf.low, conf.high), \(x) x * faktor))
}

# Summe von Koeffizienten mit Standardfehler (Delta-Methode)
lincom <- function(m, gew) {
  b <- coef(m)
  nm <- names(b)[match(norm_term(names(gew)), norm_term(names(b)))]
  stopifnot(!anyNA(nm))
  g <- unname(gew)
  c(est = sum(g * b[nm]), se = sqrt(as.numeric(t(g) %*% vcov(m)[nm, nm, drop = FALSE] %*% g)))
}


# Design der Abbildungen --------------------------------------------------------

stile  <- c("Between" = "#009EE0", "Within" = "#C8102E")
formen <- c("Between" = 18, "Within" = 17)
reg_farben <- c("Westdeutschland" = "#7F7F7F", "Ostdeutschland" = "#C8102E")
reg_formen <- c("Westdeutschland" = 16, "Ostdeutschland" = 17)
# Achsenwerte mit Dezimalkomma, glatte Zahlen ohne ",0"
achse_lab <- function(x) {
  y <- x[!is.na(x)]
  d <- detect(0:3, \(k) all(abs(y - round(y, k)) < 1e-9), .default = 3)
  if_else(is.na(x), NA_character_, formatC(round(x, d) + 0, format = "f", digits = d, big.mark = ".", decimal.mark = ","))
}

theme_soep <- function(base_size = 11.5) {
  theme_bw(base_size = base_size, base_family = "Arial") +
    theme(
      plot.title.position = "plot",
      plot.margin   = margin(t = 10, r = 18, b = 10, l = 10),
      plot.title    = element_text(face = "bold", size = 13, colour = "grey10",
                                   hjust = 0, margin = margin(b = 12)),
      plot.subtitle = element_text(size = 10, colour = "grey35", hjust = 0, margin = margin(b = 10)),
      panel.grid.minor   = element_blank(),
      panel.grid.major   = element_line(colour = "grey92", linewidth = 0.35),
      panel.border  = element_rect(colour = "grey30", linewidth = 0.5),
      panel.spacing = unit(1.1, "lines"),
      strip.background = element_rect(fill = "grey92", colour = "grey30", linewidth = 0.5),
      strip.text    = element_text(face = "bold", size = rel(0.95), colour = "grey10",
                                   margin = margin(4, 4, 4, 4)),
      axis.title    = element_text(size = rel(0.9), colour = "grey20"),
      axis.title.y  = element_text(margin = margin(r = 10)),
      axis.title.x  = element_text(margin = margin(t = 8)),
      axis.text     = element_text(size = rel(0.8), colour = "grey25"),
      legend.position  = "bottom",
      legend.title     = element_blank(),
      legend.text      = element_text(size = rel(0.9)),
      legend.background = element_rect(fill = "white", colour = "grey30", linewidth = 0.4),
      legend.margin    = margin(4, 10, 4, 6)
    )
}

# Eingekreiste Buchstaben für die Panels (wie in Abbildung 1)
element_circle_tag <- function(size = 13.5, face = "bold", colour = "black", fill = "white",
                               border_colour = "black", linewidth = 0.75,
                               diameter = unit(0.74, "cm"),
                               margin = ggplot2::margin(t = 1, r = 10, b = 0, l = 0)) {
  structure(list(size = size, face = face, colour = colour, fill = fill,
                 border_colour = border_colour, linewidth = linewidth,
                 diameter = diameter, margin = margin),
            class = c("element_circle_tag", "element_text", "element"))
}
element_grob.element_circle_tag <- function(element, label = "", ...) {
  if (is.null(label) || is.na(label) || identical(label, "")) return(grid::nullGrob())
  badge <- grid::grobTree(
    grid::circleGrob(x = 0.5, y = 0.5, r = 0.5,
                     gp = grid::gpar(col = element$border_colour, fill = element$fill,
                                     lwd = element$linewidth * ggplot2::.pt)),
    grid::textGrob(label = label, x = 0.5, y = 0.5, just = c("center", "center"),
                   gp = grid::gpar(fontsize = element$size, fontface = element$face, col = element$colour))
  )
  gt <- gtable::gtable(
    widths  = grid::unit.c(element$margin[4], element$diameter, element$margin[2]),
    heights = grid::unit.c(element$margin[1], element$diameter, element$margin[3])
  )
  gtable::gtable_add_grob(gt, badge, t = 2, l = 2, clip = "off")
}
merge_element.element_circle_tag <- function(new, old) new

# Titel und Untertitel (wie in Abbildung 1)
annotation_abb1 <- function(title, subtitle, tag_levels = "A") {
  plot_annotation(
    title = title, subtitle = subtitle, tag_levels = tag_levels,
    theme = theme(
      plot.title    = element_text(face = "bold", size = 18, colour = "black", hjust = 0.5,
                                   margin = margin(t = 6, b = 6)),
      plot.subtitle = element_text(size = 13, colour = "grey25", hjust = 0.5, margin = margin(b = 6)),
      plot.margin   = margin(14, 14, 12, 14)
    )
  )
}
tags_abb1 <- theme(plot.tag = element_circle_tag())


# Abbildung 5: Zusammenhänge nach Jahr ---------------------------------------------
# M3 noch einmal mit Jahr als Faktor (Referenz 2014), damit jedes Jahr seinen eigenen
# Koeffizienten bekommt und Sprünge wie 2015/16 sichtbar werden.
# 83%-Konfidenzintervalle: Überlappen sich zwei nicht, ist der Unterschied etwa auf dem
# 5%-Niveau signifikant

z83 <- qnorm(1 - (1 - 0.83) / 2)

for (j in jahre_f) ana[[paste0("D", j)]] <- as.numeric(ana$syear == j)
for (v in c("zuw_w", "eink_w", "subj_w")) for (j in jahre_f) {
  ana[[paste0("m_", v, "_", j)]] <- ave(ana[[v]] * ana[[paste0("D", j)]] * ana$w, ana$pid) / ave(ana$w, ana$pid)
}
ia  <- \(x, d = paste0("D", jahre_f)) paste0(x, ":", d, collapse = " + ")
m_w <- \(v) paste0("m_", v, "_", jahre_f, collapse = " + ")
fak_rhs <- plus(pred_w, pred_b, ia("zuw_w"), ia("eink_w"), ia("subj_w"), ia("zuw_b"), ia("eink_b"), ia("subj_b"),
                ktrl_w, ktrl_b, paste(jb, collapse = " + "), m_w("zuw_w"), m_w("eink_w"), m_w("subj_w"),
                ia("zuw_b", jb), ia("eink_b", jb), ia("subj_b", jb))
m_fak <- feglm(as.formula(paste("AfD ~", fak_rhs, "+ jahr")), data = ana,
               weights = ~w, vcov = ~psu, family = binomial())
stopifnot(isTRUE(m_fak$convStatus))

mjb <- map_dbl(set_names(jb), \(v) weighted.mean(ana[[v]], ana$w))

# Log-Odds je Jahr und Standardabweichung
koef_jahr <- map_dfr(vars, function(v) map_dfr(2014:2023, function(j) {
  gew <- c(setNames(1, v), if (j > 2014) setNames(1, paste0(v, ":D", j)))
  if (str_ends(v, "_b")) gew <- c(gew, setNames(mjb, paste0(v, ":", jb)))
  lc <- lincom(m_fak, gew)
  tibble(term = v, syear = j, est = lc[["est"]], se = lc[["se"]])
})) |>
  mutate(Praediktor = praed[str_remove(term, "_[wb]$")], Komponente = komp_lab(term), sd = sds[term],
         b_std = est * sd, ki_u = (est - z83 * se) * sd, ki_o = (est + z83 * se) * sd)

# AMEs je Jahr und Standardabweichung
ame_fak <- ame(m_fak, vars, by = "syear") |>
  mutate(Praediktor = praed[str_remove(term, "_[wb]$")], Komponente = komp_lab(term),
         sd = sds[term], ame_std = estimate * sd,
         ki_u = (estimate - z83 * std.error) * sd, ki_o = (estimate + z83 * std.error) * sd)

# Wald-Tests: Ist der Zusammenhang in allen Jahren gleich?
wald_fak <- map_dfr(vars, function(v) {
  w_t <- wald(m_fak, keep = paste0("^", v, ":D20"), print = FALSE)
  tibble(Prädiktor = praed[str_remove(v, "_[wb]$")], Komponente = komp_lab(v),
         Statistik = paste0("F = ", fmt(w_t$stat, 2)), df = w_t$df1, p = round(w_t$p, 4))
})

df5 <- bind_rows(
  koef_jahr |> transmute(Panel = "A", Praediktor, Komponente, syear, y = b_std, ki_u, ki_o),
  ame_fak   |> transmute(Panel = "B", Praediktor, Komponente, syear, y = ame_std, ki_u, ki_o)
) |>
  mutate(Praediktor = factor(Praediktor, levels = praed),
         Komponente = factor(Komponente, levels = c("Within", "Between")))

plot5 <- function(panel, titel, y_lab, y_labels = achse_lab) {
  ggplot(filter(df5, Panel == panel),
         aes(x = syear, y = y, colour = Komponente, fill = Komponente, shape = Komponente, linetype = Komponente)) +
    geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.4) +
    geom_ribbon(aes(ymin = ki_u, ymax = ki_o), alpha = 0.16, colour = NA) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 2.3) +
    facet_wrap(~Praediktor, nrow = 1) +
    scale_colour_manual(values = stile) + scale_fill_manual(values = stile) +
    scale_shape_manual(values = formen) +
    scale_linetype_manual(values = c("Within" = "dashed", "Between" = "solid")) +
    scale_x_continuous(breaks = 2014:2023) +
    scale_y_continuous(labels = y_labels) +
    labs(title = titel, x = NULL, y = y_lab) +
    theme_soep() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
}
abb5 <- (plot5("A", "Standardisierte Logit-Koeffizienten je Jahr", "Log-Odds je SD", achse_lab) +
           theme(legend.position = "none")) /
  plot5("B", "Standardisierte Average Marginal Effects je Jahr", "AME (Prozentpunkte je SD)") +
  annotation_abb1(
    title = "Jahresspezifische Zusammenhänge zwischen den Prädiktoren und der AfD-Neigung",
    subtitle = "Hybrid-Logit mit Prädiktor × Jahr (Faktor; Referenz 2014) mit 83%-Konfidenzintervallen"
  ) & tags_abb1
ggsave("Abbildungen/abb5_jahresspezifische_effekte.png", abb5, width = 12, height = 10.5, dpi = 300, bg = "white")


# Abbildung 6: Sorge über Zuwanderung nach Kontext und Region -------------------------
# Eigener Koeffizient der Sorge (between) für jede Region in jedem Jahr (Referenz: West 2014)

for (o in 0:1) for (j in 2014:2023) ana[[paste0("R", o, "_", j)]] <- as.numeric(ana$ost_p == o & ana$syear == j)
ry <- setdiff(paste0("R", rep(0:1, each = 10), "_", rep(2014:2023, 2)), "R0_2014")

ry_rhs <- paste(
  pred_w, pred_b, zeit_w, "eink_b:jahr_z + subj_b:jahr_z",
  ia("zuw_b", ry),
  ktrl_w, ktrl_b,
  "zwt_b + ewt_b + swt_b", paste(jb, collapse = " + "), paste0("ost_p:", jb, collapse = " + "),
  "eink_b:jz_b + subj_b:jz_b", ia("zuw_b", jb), ia("ost_p:zuw_b", jb),
  sep = " + ")
m_ry <- feglm(as.formula(paste("AfD ~", ry_rhs, "+ jahr + jahr:ost_p")), data = ana,
              weights = ~w, vcov = ~psu, family = binomial())

regionen <- \(o) factor(if_else(o == 1, "Ostdeutschland", "Westdeutschland"), levels = names(reg_farben))

# Log-Odds je Region und Jahr
koef_ry <- map_dfr(0:1, function(o) {
  m_o <- map_dbl(set_names(jb), \(v) weighted.mean(ana[[v]][ana$ost_p == o], ana$w[ana$ost_p == o]))
  map_dfr(2014:2023, function(j) {
    gew <- c(zuw_b = 1, if (!(o == 0 && j == 2014)) setNames(1, paste0("zuw_b:R", o, "_", j)),
             setNames(m_o, paste0("zuw_b:", jb)),
             if (o == 1) setNames(m_o, paste0("ost_p:zuw_b:", jb)))
    lc <- lincom(m_ry, gew)
    tibble(syear = j, ost_p = o, estimate = lc[["est"]], std.error = lc[["se"]])
  })
}) |>
  mutate(conf.low = estimate - z83 * std.error, conf.high = estimate + z83 * std.error,
         p.value = 2 * pnorm(-abs(estimate / std.error)))

# AMEs je Region und Jahr
ame_ry <- ame(m_ry, "zuw_b", by = c("syear", "ost_p")) |>
  select(syear, ost_p, estimate, std.error, p.value) |>
  mutate(conf.low = estimate - z83 * std.error, conf.high = estimate + z83 * std.error)

ry_eff <- bind_rows(`Log-Odds` = koef_ry, AME = ame_ry, .id = "Skala") |>
  mutate(Region = regionen(ost_p)) |>
  left_join(kontext |> rename(ost_p = ost), by = c("syear", "ost_p"))

# H1b: Hängen die 20 Schätzwerte mit dem Kontext zusammen? (gewichtet mit 1/SE²)
meta <- ry_eff |>
  nest(.by = Skala) |>
  mutate(m1 = map(data, \(d) lm(estimate ~ kontext, data = d, weights = 1 / std.error^2)),
         m2 = map(data, \(d) lm(estimate ~ kontext + I(syear - 2019) + ost_p, data = d, weights = 1 / std.error^2)))
meta_tab <- meta |>
  select(Skala, `ohne Kontrollen` = m1, `mit Trend und Region` = m2) |>
  pivot_longer(-Skala, names_to = "Meta-Regression", values_to = "m") |>
  mutate(ct = map(m, \(m) summary(m)$coefficients["kontext", ]),
         `Steigung je Skalenpunkt Kontext` = map_dbl(ct, \(x) round(x[1], 3)),
         SE = map_dbl(ct, \(x) round(x[2], 3)), p = map_dbl(ct, \(x) round(x[4], 4))) |>
  select(-m, -ct)

# H1c: Ist der Ost-West-Unterschied in allen Jahren gleich?
b_ry <- coef(m_ry); V_ry <- vcov(m_ry)
nm_ry <- \(o, j) names(b_ry)[norm_term(names(b_ry)) == norm_term(paste0("zuw_b:R", o, "_", j))]
L_ow <- t(sapply(jahre_f, function(j) {
  g <- setNames(numeric(length(b_ry)), names(b_ry))
  g[nm_ry(1, j)] <- 1; g[nm_ry(1, 2014)] <- -1; g[nm_ry(0, j)] <- -1
  g
}))
d_ow <- L_ow %*% b_ry
chi_ow <- as.numeric(t(d_ow) %*% solve(L_ow %*% V_ry %*% t(L_ow)) %*% d_ow)
wald_ow <- tibble(Test = "H1c: Ost-West-Differenz des Sorge-Effekts (Log-Odds) über 2014–2023 konstant",
                  Statistik = paste0("χ² = ", fmt(chi_ow, 2)), df = length(jahre_f),
                  p = round(pchisq(chi_ow, length(jahre_f), lower.tail = FALSE), 4))

k_seq <- seq(min(kontext$kontext), max(kontext$kontext), length.out = 50)
meta_linie <- meta |>
  transmute(Skala, fit = map(m1, \(m) as_tibble(predict(m, newdata = data.frame(kontext = k_seq),
                                                       interval = "confidence", level = 0.83)) |> mutate(kontext = k_seq))) |>
  unnest(fit)

plot6_kontext <- function(skala, titel, y_lab, y_labels) {
  d <- filter(ry_eff, Skala == skala)
  ggplot(d, aes(x = kontext, y = estimate)) +
    geom_ribbon(data = filter(meta_linie, Skala == skala), aes(x = kontext, ymin = lwr, ymax = upr),
                inherit.aes = FALSE, fill = "#009EE0", alpha = 0.14) +
    geom_line(data = filter(meta_linie, Skala == skala), aes(x = kontext, y = fit),
              colour = "#009EE0", linewidth = 0.9) +
    geom_errorbar(aes(ymin = conf.low, ymax = conf.high, colour = Region), width = 0, linewidth = 0.5, alpha = 0.6) +
    geom_point(aes(colour = Region, shape = Region), size = 2.4) +
    geom_text_repel(aes(label = syear, colour = Region), size = 2.6, seed = 1, show.legend = FALSE,
                    box.padding = 0.3, min.segment.length = 0.2, max.overlaps = 30) +
    scale_colour_manual(values = reg_farben) + scale_shape_manual(values = reg_formen) +
    scale_x_continuous(labels = achse_lab) +
    scale_y_continuous(labels = y_labels) +
    guides(colour = "none", shape = "none") +
    labs(title = titel, x = "Migrationssorgen-Kontext: mittlere Sorge über Zuwanderung in Region und Jahr (1–3)",
         y = y_lab) +
    theme_soep()
}
plot6_jahr <- function(skala, titel, y_lab, y_labels) {
  ggplot(filter(ry_eff, Skala == skala),
         aes(x = syear, y = estimate, colour = Region, fill = Region, shape = Region, linetype = Region)) +
    geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.16, colour = NA) +
    geom_line(linewidth = 0.85) +
    geom_point(size = 2.4) +
    scale_colour_manual(values = reg_farben) + scale_fill_manual(values = reg_farben) +
    scale_shape_manual(values = reg_formen) +
    scale_linetype_manual(values = c("Westdeutschland" = "dashed", "Ostdeutschland" = "solid")) +
    scale_x_continuous(breaks = 2014:2023) +
    scale_y_continuous(labels = y_labels) +
    labs(title = titel, x = NULL, y = y_lab) +
    theme_soep() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
}
y_lo  <- "Log-Odds je Skalenpunkt"
y_ame <- "AME (Prozentpunkte je Skalenpunkt)"
abb6 <- (plot6_kontext("Log-Odds", "Logit-Koeffizienten nach Migrationssorgen-Kontext", y_lo, achse_lab) |
           plot6_jahr("Log-Odds", "Logit-Koeffizienten nach Jahr und Region", y_lo, achse_lab)) /
  (plot6_kontext("AME", "Average Marginal Effects nach Migrationssorgen-Kontext", y_ame, achse_lab) |
     plot6_jahr("AME", "Average Marginal Effects nach Jahr und Region", y_ame, achse_lab)) +
  plot_layout(guides = "collect") +
  annotation_abb1(
    title = "Zusammenhang zwischen Sorge über Zuwanderung und AfD-Neigung nach Migrationssorgen-Kontext und Region",
    subtitle = "Between-Komponente je Region und Jahr (Hybrid-Logit) mit 83%-Konfidenzintervallen",
    tag_levels = list(c("A", "", "B", ""))
  ) & tags_abb1 & theme(legend.position = "bottom")
ggsave("Abbildungen/abb6_jahresspezifische_interaktionen.png", abb6, width = 14, height = 12, dpi = 300, bg = "white")

erste <- \(x) if_else(x == dplyr::lag(x, default = ""), "", x)     # Wiederholungen ausblenden
block <- \(x) which(x != dplyr::lag(x, default = ""))[-1]
# Werte hinter den Abbildungen 5 und 6 (nicht in der Arbeit)
jahres_tab <- left_join(
  koef_jahr |> transmute(Praediktor = unname(Praediktor), Komponente, syear, a = fmt(est, 3), b = fmt(se, 3), c = fmt(b_std, 3)),
  ame_fak |> transmute(Praediktor = unname(Praediktor), Komponente, syear, d = fmt(estimate, 2), e = fmt(std.error, 2), f = fmt(ame_std, 2)),
  by = c("Praediktor", "Komponente", "syear"))
h_fak <- "Hybrid-Logit M3 mit Jahr als Faktor; cluster-robuste Standardfehler (PSU)."
wb <- neue_mappe()
tabellenblatt(wb, "Je_Jahr", jahres_tab |>
                mutate(Praediktor = erste(paste(Praediktor, Komponente, sep = "|")) |> str_remove("[|].*"),
                       Komponente = if_else(Praediktor == "", "", Komponente)) |>
                set_names(c("Prädiktor", "Komponente", "Jahr", "Koeffizient", "SE", "je SD", "AME", "SE ", "je SD ")),
              titel = "Tabelle X: Jahresspezifische Zusammenhänge zwischen den Prädiktoren und der AfD-Neigung",
              breiten = c(36, 14, 9, 13, 10, 10, 10, 10, 10), gruppen = c("Log-Odds" = 3, "Average Marginal Effects" = 3),
              linien = block(paste(jahres_tab$Praediktor, jahres_tab$Komponente)), links = 1:2,
              notiz = c(h_fak, "AME in Prozentpunkten; je SD: Veränderung je gewichteter Standardabweichung der Komponente.", quelle))
tabellenblatt(wb, "Wald_Tests", bind_rows(
                wald_fak |> transmute(Test = paste0(Prädiktor, " (", tolower(Komponente), ") × Jahr"), Statistik, df = as.character(df), p = p_txt(p)),
                wald_ow |> transmute(Test = "Ost-West-Differenz der Sorge über Zuwanderung (between) × Jahr", Statistik, df = as.character(df), p = p_txt(p))),
              titel = "Tabelle X: Wald-Tests auf Konstanz der Zusammenhänge über die Jahre",
              breiten = c(64, 16, 8, 12), notiz = c("H0: Der Zusammenhang ist in allen Jahren gleich. Hybrid-Logit-Modelle mit jahresspezifischen Koeffizienten.", quelle))
ry_tab <- ry_eff |>
  arrange(Skala != "Log-Odds", Region, syear) |>
  transmute(Skala = if_else(Skala == "AME", "AME (Prozentpunkte)", "Log-Odds"), Region = as.character(Region), Jahr = syear,
            Kontext = fmt(kontext, 2), Koeffizient = fmt(estimate, 2), SE = fmt(std.error, 2), p = p_txt(p.value))
tabellenblatt(wb, "Region_und_Jahr", ry_tab |> mutate(Region = erste(Region), Skala = erste(Skala)),
              titel = "Tabelle X: Zusammenhang zwischen Sorge über Zuwanderung und AfD-Neigung nach Region und Jahr",
              breiten = c(24, 20, 9, 12, 14, 10, 12), links = 1:2, linien = block(paste(ry_tab$Skala, ry_tab$Region)),
              notiz = c("Between-Komponente der Sorge über Zuwanderung; Hybrid-Logit, cluster-robuste Standardfehler (PSU).",
                        "Kontext: mittlere Sorge über Zuwanderung je Region und Jahr (1–3).", quelle))
tabellenblatt(wb, "Meta_Regression", meta_tab |>
                mutate(Skala = if_else(Skala == "AME", "AME (Prozentpunkte)", Skala), p = p_txt(p), across(where(is.numeric), \(x) fmt(x, 2))),
              titel = "Tabelle X: Meta-Regression der Region-Jahr-Koeffizienten auf den Migrationssorgen-Kontext",
              breiten = c(24, 26, 24, 10, 12), links = 1:2,
              notiz = c("20 Region-Jahr-Zellen, invers varianzgewichtet.", quelle))
speichere(wb, "Tabellen/Jahresspezifische_Effekte.xlsx")


# Wichtigste Ergebnisse in der Konsole ----------------------------------------------

print(hausman_tab)
print(annahmen |> select(Annahme, Statistik, p))
print(sens_tab, width = Inf)
cat("FE-Logit: Wechsler", n_distinct(wechsler$pid), "Personen,", nrow(wechsler), "Beobachtungen\n")
print(fallzahlen)
print(wald_fak); print(wald_ow); print(meta_tab, width = Inf)
print(ry_eff |> select(Skala, syear, Region, estimate, std.error), n = 40)
