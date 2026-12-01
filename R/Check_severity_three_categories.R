# ---------------------------------------------------------------------------
# Zusatzanalyse: Schweregrad in drei Kategorien statt dichotom
#
# Hintergrund: das Primaermodell fasst "a little" und "somewhere in between"
# zusammen und vergleicht sie mit "a lot". Damit bleibt offen, ob die
# Inanspruchnahme mit dem Schweregrad ansteigt oder erst am oberen Ende
# zunimmt. Die Dreiteilung zeigt den Verlauf.
#
# Vorgehen: unadjustierte Anteile je Kategorie, und das Primaermodell mit
# sev3 statt severe_alot im fuenften Block. Referenz ist "a little".
#
# Aufruf: dieses Skript allein starten genuegt. Wenn die Objekte aus
# NHIS_care_use_tables_v3.R fehlen, wird es automatisch vorher ausgefuehrt.
# Voraussetzung ist die Fassung des Hauptskripts, die sev3 anlegt.
# ---------------------------------------------------------------------------

if (!exists("des") || !exists("sequential")) {
  .dir  <- Sys.getenv("NHIS_DIR", "~/Desktop/NHAT")
  .main <- file.path(.dir, "Draft final", "NHIS_care_use_tables_v3.R")
  if (!file.exists(.main))
    stop("Hauptskript nicht gefunden unter ", .main)
  message("Hauptskript wird zuerst ausgefuehrt: ", .main)
  source(.main)
}

stopifnot(exists("des"), exists("blocks"), exists("sequential"),
          exists("add_label"), exists("write_table"), exists("prop_ci"))
if (!"sev3" %in% names(des$variables))
  stop("sev3 fehlt. Bitte die aktuelle Fassung von NHIS_care_use_tables_v3.R verwenden.")

## 1) Unadjustierte Anteile je Kategorie -------------------------------------

lv <- levels(des$variables$sev3)
unadj <- do.call(rbind, lapply(lv, function(l) {
  dd <- subset(des, sev3 == l)
  p  <- prop_ci(dd)
  data.frame(category = l,
             n = sum(dd$prob < Inf),
             n_care = sum(dd$variables$care[dd$prob < Inf]),
             care_pct = p[1], CI_lower = p[2], CI_upper = p[3])
}))

## 2) Primaermodell mit dreigeteiltem Schweregrad ----------------------------

blocks_sev3      <- blocks
blocks_sev3[[5]] <- c("sev3", "duration7d")
sev <- sequential(blocks_sev3, des, "Severity in three categories")
entry_sev <- add_label(sev$entry)

write_table(unadj, "Check_severity_three_categories_proportions", 1)
write_table(entry_sev, "Check_severity_three_categories")
write_table(sev$diag, "Check_severity_three_categories_diagnostics", 3)

## 3) Ausgabe ----------------------------------------------------------------

cat("\n== Unadjustierte Inanspruchnahme nach Schweregrad ==\n")
for (i in seq_len(nrow(unadj)))
  cat(sprintf("  %-10s n = %4d (%3d mit Versorgung)   %.1f%% (%.1f-%.1f)\n",
              unadj$category[i], unadj$n[i], unadj$n_care[i],
              unadj$care_pct[i], unadj$CI_lower[i], unadj$CI_upper[i]))

cat("\n== Primaermodell M5 mit drei Kategorien (Referenz 'a little') ==\n")
for (t in c("sev3InBetween", "sev3ALot")) {
  r <- entry_sev[entry_sev$term == t, ]
  if (nrow(r))
    cat(sprintf("  %-14s PR %.2f (%.2f-%.2f)\n", t, r$PR[1], r$CI_lower[1], r$CI_upper[1]))
}

cat("\n  Kontrolle: die externe Nachrechnung nennt 13,1 / 19,6 / 26,4 Prozent und\n")
cat("  PR 1,36 (0,98-1,88) sowie 1,80 (1,30-2,47). Stimmen diese Werte ueberein,\n")
cat("  ist die Spezifikation dieselbe.\n")
cat("\n  Zum Vergleich dichotom (Manuskript): PR 1,56 (1,17-2,08) fuer 'a lot'\n")
cat("  gegenueber 'a little' oder 'somewhere in between'.\n")
