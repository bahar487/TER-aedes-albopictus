# TER Aedes albopictus - Téléchargement du vent (Météo-France) et calcul de la photopériode
# Auteur de toutes les fonctions et étapes de ce script : Ali Bahar Ali
# À lancer dans RStudio (l'API Météo-France bloque Google Colab).
# Entrée : meteo_villes_api_2022_2026.csv
# Sortie : vent_villes_2022_2026.csv et meteo_villes_2022_2026_complet.csv

library(httr)
library(dplyr)
library(readr)
library(suncalc)

# La clé API (portail-api.meteofrance.fr, API "Données Climatologiques")
# est demandée au lancement : elle n'est jamais écrite dans le script.
cle_token <- readline("Colle ta clé API puis Entrée : ")
base <- "https://public-api.meteofrance.fr/public/DPClim/v1"

stations <- c("MURET" = "31299001", "SAINT-MEDARD-EN-JALLES" = "33281001",
              "MURVIEL-LES-MONTPELLIER" = "34163001", "PEROLS" = "34154001",
              "RENNES" = "35238003", "BAYONNE" = "64024001")

periodes <- data.frame(
  deb = c("2022-09-01", "2023-01-01", "2024-01-01", "2025-01-01", "2026-01-01"),
  fin = c("2022-12-31", "2023-12-31", "2024-12-31", "2025-12-31", "2026-11-04"))

# Implémenté par : Ali Bahar Ali
# Commande les données journalières d'une station puis télécharge le fichier
telecharger <- function(station, deb, fin) {
  r1 <- GET(paste0(base, "/commande-station/quotidienne"),
            query = list(`id-station` = station,
                         `date-deb-periode` = paste0(deb, "T00:00:00Z"),
                         `date-fin-periode` = paste0(fin, "T00:00:00Z")),
            add_headers(apikey = cle_token))
  if (status_code(r1) != 202) stop("commande refusée : ", status_code(r1))
  id <- content(r1)$elaboreProduitAvecDemandeResponse$return
  repeat {
    r2 <- GET(paste0(base, "/commande/fichier"), query = list(`id-cmde` = id),
              add_headers(apikey = cle_token))
    if (status_code(r2) == 201) break
    Sys.sleep(5)
  }
  read.csv2(text = content(r2, "text", encoding = "UTF-8"))
}

# ---- Vent moyen journalier (FFM, m/s) ----
vent <- list()
for (v in names(stations)) {
  for (i in seq_len(nrow(periodes))) {
    message(v, " ", periodes$deb[i])
    d <- tryCatch(telecharger(stations[[v]], periodes$deb[i], periodes$fin[i]),
                  error = function(e) {message("  erreur : ", e$message); NULL})
    if (!is.null(d)) {
      vent[[paste(v, i)]] <- data.frame(nom_commune = v,
                                        date = as.Date(as.character(d$DATE), "%Y%m%d"),
                                        FFM = d$FFM)
    }
    Sys.sleep(2)
  }
}
vent <- bind_rows(vent)
write_csv(vent, "vent_villes_2022_2026.csv")

# ---- Photopériode (durée du jour, en heures) ----
meteo <- read_csv("meteo_villes_api_2022_2026.csv", show_col_types = FALSE) %>%
  mutate(date = as.Date(date))

coords <- tibble(
  nom_commune = c("MURET", "SAINT-MEDARD-EN-JALLES", "MURVIEL-LES-MONTPELLIER",
                  "PEROLS", "RENNES", "BAYONNE"),
  lat = c(43.46, 44.90, 43.61, 43.58, 48.11, 43.49),
  lon = c(1.33, -0.72, 3.74, 3.96, -1.68, -1.47))

photo <- meteo %>% select(nom_commune, date) %>%
  inner_join(coords, by = "nom_commune")
soleil <- getSunlightTimes(data = data.frame(date = photo$date, lat = photo$lat, lon = photo$lon),
                           keep = c("sunrise", "sunset"))
photo$PH <- as.numeric(difftime(soleil$sunset, soleil$sunrise, units = "hours"))

# ---- Fichier météo complet ----
meteo_complet <- meteo %>%
  left_join(vent, by = c("nom_commune", "date")) %>%
  left_join(select(photo, nom_commune, date, PH), by = c("nom_commune", "date"))
write_csv(meteo_complet, "meteo_villes_2022_2026_complet.csv")
