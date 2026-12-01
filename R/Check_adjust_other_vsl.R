# ---------------------------------------------------------------------------
# Zusatzanalyse: traegt die Schlaganfall-Assoziation, wenn man die zusaetzlich
# berichteten Stimm-, Sprech- und Sprachprobleme beruecksichtigt?
#
# Hintergrund: der Endpunkt VSLPA_A fragt nach Versorgung fuer alle zuvor
# berichteten Probleme. Nach Schlaganfall sind Aphasie und Dysarthrie haeufig,
# Logopaedie deswegen macht den Endpunkt positiv, ohne dass das Schlucken
# beteiligt sein muss.
#
# Vorgehen: dieselben sequentiellen Bloecke wie in der Hauptanalyse, Block 1
# zusaetzlich um other_vsl erweitert. Jeder Faktor wird wie im Manuskript beim
# Eintritt seines Blocks berichtet, der Schlaganfall also aus M2.
#
# Wichtig bei der Interpretation: other_vsl ist nach Schlaganfall zum Teil
# Folge des Schlaganfalls, die Adjustierung ist also eine Mediator-
# Adjustierung. Ein Rueckgang der PR bedeutet nicht, dass der Zusammenhang
# unecht ist, sondern dass ein Teil davon ueber die Sprachversorgung laeuft.
# Der saubere Gegentest ist die Gruppe mit ausschliesslich Schluckproblemen,
# die per Definition keine Sprach- oder Sprechprobleme berichtet hat.
#
# Aufruf: dieses Skript allein starten genuegt. Wenn die Objekte aus
# NHIS_care_use_tables_v3.R fehlen, wird es automatisch vorher ausgefuehrt.
# ---------------------------------------------------------------------------

## Hauptskript nachladen, falls die Objekte fehlen -------------------------
## (gleiche Pfadlogik wie dort: Sys.getenv("NHIS_DIR"), sonst ~/Desktop/NHAT)

if (!exists("des") || !exists("sequential")) {
  .dir  <- Sys.getenv("NHIS_DIR", "~/Desktop/NHAT")
  .main <- file.path(.dir, "Draft final", "NHIS_care_use_tables_v3.R")
  if (!file.exists(.main))
    stop("Hauptskript nicht gefunden unter ", .main,
         " . Entweder NHIS_DIR setzen oder NHIS_care_use_tables_v3.R zuerst ausfuehren.")
  message("Hauptskript wird zuerst ausgefuehrt: ", .main)
  source(.main)
}

stopifnot(exists("des"), exists("des_all"), exists("blocks"),
          exists("sequential"), exists("add_label"), exists("write_table"),
          exists("term_labels"))

## 1) Hauptstichprobe, zusaetzlich adjustiert fuer other_vsl -----------------

blocks_vsl      <- blocks
blocks_vsl[[1]] <- c(blocks[[1]], "other_vsl")

vsl <- sequential(blocks_vsl, des,
                  "Adjusted for co-reported problems")

term_labels["other_vsl"] <- "Additional voice, speech or language problems"

entry_vsl <- add_label(vsl$entry)
write_table(entry_vsl, "Check_adjust_other_vsl")
write_table(vsl$diag,  "Check_adjust_other_vsl_diagnostics")

## 2) Gruppe mit ausschliesslich Schluckproblemen, volle Bloecke -------------
## (das reduzierte Modell steht schon in Table 2; hier zur Einordnung die
##  getrennten Konstrukte, wie sie die Nachrechnung gerechnet hat)

swal_full <- sequential(blocks, subset(des_all, cc_swal),
                        "Swallowing difficulties only, primary blocks")
entry_swal <- add_label(swal_full$entry)
write_table(entry_swal, "Check_swallowing_only_full_blocks")
write_table(swal_full$diag, "Check_swallowing_only_full_blocks_diagnostics")

## 3) Ausgabe ----------------------------------------------------------------

show <- function(tab, t, titel) {
  r <- tab[tab$term == t, ]
  if (!nrow(r)) { cat(sprintf("  %-18s nicht im Modell\n", t)); return(invisible(NULL)) }
  cat(sprintf("  %-18s %-3s  PR %.2f (%.2f-%.2f)   %s\n",
              t, r$model[1], r$PR[1], r$CI_lower[1], r$CI_upper[1], titel))
}

cat("\n== 1) Hauptstichprobe, zusaetzlich adjustiert fuer other_vsl ==\n")
for (t in c("stroke", "memory3Some", "seeing", "communication")) show(entry_vsl, t, "")

cat("\n  Kontrolle der Spezifikation: die Nachrechnung nennt memory3Some 0.71,\n")
cat("  seeing 0.68 und communication 0.63. Stimmen diese drei ueberein, ist die\n")
cat("  Spezifikation dieselbe und der Schlaganfallwert direkt vergleichbar.\n")

cat("\n== 2) Nur Schluckprobleme, volle Bloecke ==\n")
for (t in c("stroke", "memory3Some", "seeing", "communication")) show(entry_swal, t, "")

cat("\n  Kontrolle: die Nachrechnung nennt hier memory3Some 0.71 (0.48-1.05),\n")
cat("  communication 0.51 (0.20-1.26) und seeing 0.45 (0.30-0.69). Die spaeteren\n")
cat("  Bloecke sind in dieser kleinen Gruppe ueberparametrisiert, der Schlaganfall\n")
cat("  kommt aber aus M2 mit acht Parametern.\n")

cat("\n== Vergleichswerte aus dem Manuskript ==\n")
cat("  stroke, Hauptanalyse M2 (Figure 2)            PR 1.65 (1.18-2.30)\n")
cat("  stroke, nach Adjustierung Schwere/Dauer M5    PR 1.76 (1.27-2.45)\n")
cat("  stroke, nur Schluckprobleme, red. Modell      PR 1.50 (0.85-2.64)\n")
cat("\nBeurteilung: bleibt 1) in der Groessenordnung von 1.6, laeuft die Assoziation\n")
cat("nicht ueber die Sprachversorgung. Faellt sie deutlich ab, waehrend 2) oben\n")
cat("bleibt, spricht das fuer einen Mediatoreffekt und nicht gegen die Linie.\n")

## 4) Tabellen fuer das Manuskript ------------------------------------------
## Table S7: Primaermodell, zusaetzlich adjustiert, nur Schluckprobleme
## Table S9: Diagnostik aller Modelle einschliesslich der beiden neuen

pe <- add_label(primary$entry)

g <- function(tab) {
  m <- match(entry_vsl$term, tab$term)
  ifelse(is.na(m), "-",
         sprintf("%.2f (%.2f-%.2f)", tab$PR[m], tab$CI_lower[m], tab$CI_upper[m]))
}

s7 <- data.frame(model           = entry_vsl$model,
                 term            = entry_vsl$term,
                 label           = entry_vsl$label,
                 primary_model   = g(pe),
                 adjusted_vsl    = g(entry_vsl),
                 swallowing_only = g(entry_swal),
                 stringsAsFactors = FALSE)
write_table(s7, "Table_S7")

write_table(rbind(primary$diag, swal$diag, ref$diag, selfrep$diag, cog3$diag,
                  vsl$diag, swal_full$diag), "Table_S9", 3)

cat("\nTable_S7.csv und Table_S9.csv geschrieben.\n")
