library(tidyverse)
library(broom)

# 1a. Der Datensatz
daten <- read_csv("daten/betriebsdaten.csv", show_col_types = FALSE) |>
  mutate(iok = if_else(is.na(masse_mm), NA,
              if_else(round(abs(masse_mm - 10), 10) > 0.15,
                      "ausserhalb", "in_Toleranz")))

tab <- table(daten$maschine, daten$iok)
tab
addmargins(tab)

# 1c. Erwartete Häufigkeiten und Beiträge
erwartet <- outer(rowSums(tab), colSums(tab)) / sum(tab)
round((tab - erwartet)^2 / erwartet, 4)

# 1d. Unabhängigkeitstest
res <- chisq.test(tab)
res
fisher.test(tab)

# 1e. Anpassungstest (Sollquote 10 % Ausschuss)
quoten <- daten |> filter(!is.na(masse_mm)) |>
  group_by(maschine) |>
  summarise(n = n(), aus = sum(iok == "ausserhalb"), .groups = "drop") |>
  mutate(in_toleranz = n - aus)

lapply(split(quoten, quoten$maschine), function(q) {
  chisq.test(c(q$in_toleranz, q$aus), p = c(0.9, 0.1))
})

# 1h. Ergebnis sichern
urxn <- as.data.frame.matrix(tab) |>
  rownames_to_column("maschine")

dir.create("ergebnisse", showWarnings = FALSE)
write_csv(urxn, "ergebnisse/kreuztabelle.csv")

# Zurücklesen und erneut testen
tab_neu <- read_csv("ergebnisse/kreuztabelle.csv", show_col_types = FALSE) |>
  column_to_rownames("maschine") |>
  as.matrix()
chisq.test(tab_neu)

# Zusatz: Testergebnis und erwartete Häufigkeiten
write_csv(tidy(res), "ergebnisse/testergebnis.csv")
erwartet_df <- as.data.frame.matrix(erwartet) |>
  rownames_to_column("maschine")
write_csv(erwartet_df, "ergebnisse/erwartet.csv")
