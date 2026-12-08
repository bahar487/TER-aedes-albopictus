# TER Aedes albopictus - Météo, cartes CCM et modèles présence / abondance
# Auteur de toutes les fonctions et étapes de ce script : Ali Bahar Ali
# Fichiers nécessaires : meteo_villes_2022_2026_complet.csv (TM, TN, TX, RR, UM, FFM, PH)
#                        et pp_altopictus_qualite.csv

# ---- 0. Installation (Colab, une fois par session) ----
os <- system("lsb_release -cs", intern = TRUE)
options(
  repos = c(CRAN = paste0("https://packagemanager.posit.co/cran/__linux__/", os, "/latest")),
  HTTPUserAgent = sprintf("R/%s R (%s)", getRversion(),
                          paste(getRversion(), R.version$platform, R.version$arch, R.version$os))
)
install.packages(c("doBy", "pbkrtest", "glmmTMB", "performance", "remotes"))
remotes::install_github("Nmoiroux/ecoXCorr", upgrade = "never", dependencies = FALSE)

# ---- 1. Chargement et préparation ----
library(dplyr)
library(readr)
library(tidyr)
library(ggplot2)
library(ecoXCorr)
library(glmmTMB)
library(performance)

meteo <- read_csv("meteo_villes_2022_2026_complet.csv", show_col_types = FALSE) %>%
  mutate(date = as.Date(date))

pp <- read_csv("pp_altopictus_qualite.csv", show_col_types = FALSE) %>%
  filter(as.character(releve_valide) == "TRUE") %>%
  mutate(ID = id,
         date = as.Date(date_releve),
         nb_oeufs = as.integer(nb_oeufs),
         presence = as.integer(nb_oeufs > 0)) %>%
  filter(!is.na(date), !is.na(nb_oeufs))

villes <- setdiff(intersect(unique(meteo$nom_commune), unique(pp$nom_commune)),
                  c("DOMAGNE", "HEM"))
vars_meteo <- c("TM", "TN", "TX", "RR", "UM", "FFM", "PH")
preds <- c("TM_mean", "TN_mean", "TX_mean", "RR_sum", "UM_mean", "FFM_mean", "PH_mean")

# ---- 2. CCM : une variable à la fois, deux modèles séparés ----
# Présence : binomial sur tous les relevés valides
# Abondance : truncated_nbinom2 sur les relevés avec au moins un œuf
# Implémenté par : Ali Bahar Ali
ccm_ville <- function(ville) {
  met <- meteo %>% filter(nom_commune == ville) %>% select(date, all_of(vars_meteo))
  d <- pp %>% filter(nom_commune == ville,
                     date >= min(met$date) + 84, date <= max(met$date))
  agg <- aggregate_lagged_intervals(data = met, date_col = "date",
                                    value_cols = vars_meteo,
                                    ref_date = unique(d$date),
                                    interval = 7, max_lag = 12)
  d <- merge(d, agg, by = "date")

  pres <- list(); ab <- list()
  for (p in preds) {
    dp <- d %>% filter(is.finite(.data[[p]]))
    da <- dp %>% filter(nb_oeufs > 0)
    if (nrow(dp) < 30 || nrow(da) < 30) {
      message(ville, " : ", p, " ignorée (données météo manquantes)")
      next
    }
    pres[[p]] <- fit_models_by_lag(data = dp, response = "presence", predictors = p,
                                   random = "(1|num_piege)", family = "binomial") %>%
      mutate(predicteur = p)
    ab[[p]] <- fit_models_by_lag(data = da, response = "nb_oeufs", predictors = p,
                                 random = "(1|num_piege)", family = "truncated_nbinom2") %>%
      mutate(predicteur = p)
  }
  list(presence = bind_rows(pres) %>% mutate(commune = ville),
       abondance = bind_rows(ab) %>% mutate(commune = ville))
}

res <- list()
for (v in villes) {
  message("Ville : ", v)
  invisible(capture.output(suppressWarnings(suppressMessages(
    res[[v]] <- tryCatch(ccm_ville(v), error = function(e) {print(paste(v, e$message)); NULL})
  ))))
}

ccm_presence  <- bind_rows(lapply(res, `[[`, "presence"))
ccm_abondance <- bind_rows(lapply(res, `[[`, "abondance"))
table(ccm_presence$commune, ccm_presence$predicteur)

# ---- 3. Meilleure fenêtre par variable et par ville ----
noms_var <- c(TM_mean = "Température moyenne", TN_mean = "Température min",
              TX_mean = "Température max", RR_sum = "Pluie cumulée", UM_mean = "Humidité",
              FFM_mean = "Vent", PH_mean = "Photopériode")

# Implémenté par : Ali Bahar Ali
prep <- function(df) {
  df %>% mutate(variable = noms_var[predicteur],
                debut = pmax(lag_start, lag_end), fin = pmin(lag_start, lag_end),
                R2_signe = ifelse(p_adj <= 0.05, R2 * sign(betas), NA))
}
pres <- prep(ccm_presence)
abon <- prep(ccm_abondance)

# Implémenté par : Ali Bahar Ali
meilleures <- function(df, modele) {
  df %>% filter(!is.na(R2_signe)) %>%
    group_by(commune, variable) %>% slice_max(R2, n = 1, with_ties = FALSE) %>% ungroup() %>%
    transmute(modele, commune, variable,
              fenetre = paste0(debut, " à ", fin, " sem."),
              R2 = round(R2, 3), sens = ifelse(betas > 0, "+", "-"), p_adj = signif(p_adj, 2))
}

best <- bind_rows(meilleures(pres, "presence"), meilleures(abon, "abondance"))
write_csv(best, "meilleures_fenetres_presence_abondance.csv")
print(best, n = 60)

# ---- 4. Cartes CCM ----
noms_courts_var <- c("Température moyenne" = "T moy", "Température min" = "T min",
                     "Température max" = "T max", "Pluie cumulée" = "Pluie",
                     "Humidité" = "Humidité", "Vent" = "Vent", "Photopériode" = "Photopér.")
noms_courts_ville <- c("MURVIEL-LES-MONTPELLIER" = "Murviel", "SAINT-MEDARD-EN-JALLES" = "St-Médard",
                       "BAYONNE" = "Bayonne", "MURET" = "Muret", "PEROLS" = "Pérols", "RENNES" = "Rennes")

# Implémenté par : Ali Bahar Ali
raccourcir <- function(df) {
  df %>% mutate(variable = factor(noms_courts_var[variable],
                                  levels = c("T moy", "T min", "T max", "Pluie", "Humidité", "Vent", "Photopér.")),
                commune = noms_courts_ville[commune])
}

# Implémenté par : Ali Bahar Ali
carte <- function(df, titre, fichier) {
  top <- df %>% filter(!is.na(R2_signe)) %>%
    group_by(commune, variable) %>% slice_max(R2, n = 1, with_ties = FALSE)
  g <- ggplot(df, aes(debut, fin, fill = R2_signe)) +
    geom_tile(colour = "white", linewidth = 0.3) +
    geom_tile(data = top, fill = NA, colour = "#d6006f", linewidth = 0.9) +
    facet_grid(variable ~ commune, switch = "y") +
    coord_equal() + scale_x_reverse(breaks = c(0, 4, 8, 12)) +
    scale_y_continuous(breaks = c(0, 4, 8, 12)) +
    scale_fill_gradient2(low = "#2166ac", mid = "#f7f7f7", high = "#b2182b",
                         midpoint = 0, limits = c(-1, 1), na.value = "grey92",
                         name = "R² signé") +
    labs(title = titre,
         subtitle = "Gris = non significatif · cadre rose = meilleure fenêtre",
         x = "Début de la fenêtre (semaines avant le relevé)",
         y = "Fin de la fenêtre (semaines avant le relevé)") +
    theme_minimal(base_size = 11) +
    theme(panel.grid = element_blank(), legend.position = "bottom",
          strip.text = element_text(face = "bold"), strip.placement = "outside",
          plot.title = element_text(face = "bold"))
  ggsave(fichier, g, width = 14, height = 16, dpi = 200, bg = "white")
  g
}

carte(raccourcir(pres), "Présence d'œufs : modèle binomial", "CCM_presence.png")
carte(raccourcir(abon), "Nombre d'œufs (relevés positifs) : modèle truncated_nbinom2", "CCM_abondance.png")

# ---- 5. Modèles finaux ----
# Variables : TM, RR, UM, vent, photopériode (comme l'article), chacune sur sa meilleure fenêtre,
# différente pour la présence et l'abondance.
# Règle de l'article : si deux variables sont corrélées à plus de 0,7,
# on garde celle qui a le meilleur R² CCM.
pres_f <- prep(ccm_presence)
abon_f <- prep(ccm_abondance)
vars_finales <- c("TM_mean", "RR_sum", "UM_mean", "FFM_mean", "PH_mean")

# Implémenté par : Ali Bahar Ali
fenetres <- function(df, ville) {
  df %>% filter(commune == ville, predicteur %in% vars_finales, !is.na(R2_signe)) %>%
    group_by(predicteur) %>% slice_max(R2, n = 1, with_ties = FALSE) %>% ungroup() %>%
    select(predicteur, lag_start, lag_end, R2) %>% arrange(desc(R2))
}

# Implémenté par : Ali Bahar Ali
ajouter_meteo <- function(d, fen, agg) {
  for (i in seq_len(nrow(fen))) {
    p <- fen$predicteur[i]
    x <- agg %>% filter(lag_start == fen$lag_start[i], lag_end == fen$lag_end[i]) %>%
      select(date, all_of(p))
    d <- left_join(d, x, by = "date")
  }
  d
}

# Implémenté par : Ali Bahar Ali
retirer_correlees <- function(fen, donnees, seuil = 0.7) {
  garde <- character(0)
  for (p in fen$predicteur) {
    if (length(garde) == 0 ||
        all(abs(cor(donnees[[p]], donnees[garde], use = "complete.obs")) <= seuil)) {
      garde <- c(garde, p)
    }
  }
  fen %>% filter(predicteur %in% garde)
}

# Implémenté par : Ali Bahar Ali
modeles_finaux <- function(ville) {
  met <- meteo %>% filter(nom_commune == ville) %>% select(date, all_of(vars_meteo))
  d <- pp %>% filter(nom_commune == ville,
                     date >= min(met$date) + 84, date <= max(met$date))
  agg <- aggregate_lagged_intervals(data = met, date_col = "date", value_cols = vars_meteo,
                                    ref_date = unique(d$date), interval = 7, max_lag = 12)

  fp <- fenetres(pres_f, ville)
  fa <- fenetres(abon_f, ville)
  dp <- ajouter_meteo(d, fp, agg) %>% filter(if_all(all_of(fp$predicteur), is.finite))
  da <- ajouter_meteo(filter(d, nb_oeufs > 0), fa, agg) %>% filter(if_all(all_of(fa$predicteur), is.finite))

  fp2 <- retirer_correlees(fp, dp)
  fa2 <- retirer_correlees(fa, da)

  f_pres <- as.formula(paste("presence ~", paste(fp2$predicteur, collapse = " + "), "+ (1|num_piege)"))
  f_ab   <- as.formula(paste("nb_oeufs ~", paste(fa2$predicteur, collapse = " + "), "+ (1|num_piege)"))

  m_p <- glmmTMB(f_pres, data = dp, family = binomial)
  m_a <- glmmTMB(f_ab, data = da, family = truncated_nbinom2)

  coefs <- function(m, modele) {
    s <- as.data.frame(summary(m)$coefficients$cond)
    s$terme <- rownames(s)
    s %>% transmute(commune = ville, modele, terme,
                    estimation = round(Estimate, 4), p_value = signif(`Pr(>|z|)`, 3))
  }
  list(coefs = bind_rows(coefs(m_p, "presence"), coefs(m_a, "abondance")),
       r2 = tibble(commune = ville,
                   modele = c("presence", "abondance"),
                   formule = c(deparse(f_pres), deparse(f_ab)),
                   retirees = c(paste(setdiff(fp$predicteur, fp2$predicteur), collapse = ", "),
                                paste(setdiff(fa$predicteur, fa2$predicteur), collapse = ", ")),
                   n = c(nrow(dp), nrow(da)),
                   R2_marginal = round(c(r2(m_p)$R2_marginal, r2(m_a)$R2_marginal), 3)))
}

finaux <- list()
for (v in unique(ccm_presence$commune)) {
  message("Modèle final : ", v)
  invisible(capture.output(suppressWarnings(suppressMessages(
    finaux[[v]] <- tryCatch(modeles_finaux(v), error = function(e) {print(paste(v, e$message)); NULL})
  ))))
}

coefs_finaux <- as_tibble(bind_rows(lapply(finaux, `[[`, "coefs")))
r2_finaux    <- as_tibble(bind_rows(lapply(finaux, `[[`, "r2")))
write_csv(coefs_finaux, "modeles_finaux_coefficients_v2.csv")
write_csv(r2_finaux, "modeles_finaux_r2_v2.csv")

print(r2_finaux, width = Inf)
print(coefs_finaux, n = 60)
