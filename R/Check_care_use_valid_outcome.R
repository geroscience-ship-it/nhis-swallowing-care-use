# ---------------------------------------------------------------------------
# Zusatzpruefung: Inanspruchnahme unter allen Befragten mit gueltiger Antwort
# auf die Versorgungsfrage
#
# Hintergrund: die Analysestichprobe umfasst die 1.294 Befragten mit
# vollstaendigen Angaben zu allen Modellvariablen. 1.340 Befragte haben die
# Versorgungsfrage beantwortet (Fig. 1). Die Pruefung zeigt, ob der Ausschluss
# der 46 Befragten mit fehlenden Angaben zu Modellvariablen den Gesamtanteil
# veraendert (Anmerkung Maryam Pourhassan, 29.11.2026).
#
# Vorgehen: gewichteter Anteil mit Versorgung und logit-basiertes 95%-KI
# (wie im Hauptskript, prop_ci) fuer
#   1) alle mit gueltiger Antwort auf die Versorgungsfrage,
#   2) die Analysestichprobe,
#   3) die wegen fehlender Modellvariablen Ausgeschlossenen.
# Alle drei Gruppen werden als Teilgesamtheiten des vollen Designs geschaetzt.
#
# Aufruf: dieses Skript allein starten genuegt. Wenn die Objekte aus
# NHIS_care_use_tables_v3.R fehlen, wird es automatisch vorher ausgefuehrt.
# Ausgabe: Results/Check_care_use_valid_outcome.csv
# ---------------------------------------------------------------------------

if (!exists("D") || !exists("prop_ci") || !exists("write_table")) {
  .dir  <- Sys.getenv("NHIS_DIR", "~/Desktop/NHAT")
  .main <- file.path(.dir, "Draft final", "NHIS_care_use_tables_v3.R")
  if (!file.exists(.main))
    stop("Hauptskript nicht gefunden unter ", .main)
  message("Hauptskript wird zuerst ausgefuehrt: ", .main)
  source(.main)
}

stopifnot(exists("D"), exists("prop_ci"), exists("write_table"),
          all(c("domain", "care", "cc", "w", "strat", "psu") %in% names(D)))

groups <- list(
  "Valid response on care use"              = D$domain & !is.na(D$care),
  "Analytic sample (complete data)"         = D$cc,
  "Excluded for missing model variables"    = D$domain & !is.na(D$care) & !D$cc)

valid <- do.call(rbind, lapply(names(groups), function(g) {
  D$sel <- groups[[g]] %in% TRUE
  q <- prop_ci(subset(svydesign(ids = ~psu, strata = ~strat, weights = ~w,
                                nest = TRUE, data = D), sel))
  data.frame(population = g, n = sum(D$sel), n_care = sum(D$care[D$sel]),
             care_pct = q[1], care_CI_lower = q[2], care_CI_upper = q[3])
}))

write_table(valid, "Check_care_use_valid_outcome", 1)

cat("\n== Inanspruchnahme: alle mit gueltiger Antwort gegenueber Analysestichprobe ==\n")
for (i in seq_len(nrow(valid)))
  cat(sprintf("  %-38s n = %4d (%3d mit Versorgung)   %.1f%% (%.1f-%.1f)\n",
              valid$population[i], valid$n[i], valid$n_care[i],
              valid$care_pct[i], valid$care_CI_lower[i], valid$care_CI_upper[i]))

cat("\n  Kontrolle: erwartet werden n = 1340 (226 mit Versorgung) und n = 1294\n")
cat("  (219 mit Versorgung, 17,4 % (15,1-20,1) wie im Manuskript). Die dritte\n")
cat("  Gruppe ist klein (46 Befragte, 7 mit Versorgung); ihr Intervall ist\n")
cat("  entsprechend weit und nicht fuer den Text gedacht.\n")
cat("\n  Fuer das Manuskript wird die erste Zeile gebraucht (Anteil und KI).\n")
