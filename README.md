# Météo et dynamique du moustique tigre (*Aedes albopictus*)

Projet TER – Master 1 MIASHS, Université Paul-Valéry Montpellier (2026-2027)
En partenariat avec l'IRD (Paul Taconet) et Altopictus (Antoine Mignotte, Guillaume Lacour), encadré par Sophie Lèbre.

Ce dépôt présente **ma contribution** à un projet de groupe (Camille Seveyrat, Lona Adell, Raphaël Capristo, Ali Bahar Ali) basé sur l'étude de Taconet, Radici et al. (2026) sur la ponte du moustique tigre en France.

## Objectif

Comprendre **quelles conditions météo, et sur quelle période avant le relevé**, expliquent :
- la **présence** d'œufs dans les pièges pondoirs (ovitraps) ;
- l'**abondance** d'œufs (nombre d'œufs quand le piège est positif).

## Ma partie

### 1. Constitution d'une base météo (R, API Météo-France)
- Téléchargement des données journalières de 8 stations Météo-France (2022-2026) via l'API *Données climatologiques* (package `mfclim`, puis requêtes `httr`).
- Variables : température moyenne, minimale et maximale, pluie, humidité, vent moyen.
- Calcul de la **photopériode** (durée du jour) avec `suncalc`.
- Contrôle qualité : détection des stations sans humidité ni vent, des jours manquants.

### 2. Cartes de corrélation croisée (*cross-correlation maps*)
- Pour chaque relevé, 78 fenêtres temporelles de 0 à 12 semaines avant la collecte (package `ecoXCorr`).
- Un modèle mixte par fenêtre, avec effet aléatoire du piège (`glmmTMB`) :
  - présence : modèle **binomial** ;
  - abondance : modèle **binomial négatif tronqué en zéro** (`truncated_nbinom2`), sur les relevés positifs uniquement.
- Carte du **R² marginal signé**, p-values corrigées pour les tests multiples, sélection de la meilleure fenêtre par ville et par variable.

### 3. Modèles finaux
- Un modèle présence et un modèle abondance par ville, avec chaque variable sur sa meilleure fenêtre.
- Retrait des variables corrélées à plus de 0,7 (règle de l'article), en gardant la plus explicative.

## Principaux résultats

- La **saison chaude** (température ou photopériode, selon la ville) est le facteur dominant, avec un effet toujours positif.
- La température agit surtout sur les **1 à 8 semaines** précédant le relevé ; la photopériode, plus tôt (**8 à 12 semaines**).
- La pluie et le vent ont un effet plutôt négatif.
- La météo explique bien la **présence** (R² de 0,52 à 0,92) et beaucoup moins l'**abondance** (R² de 0,21 à 0,58).

## Contenu du dépôt

| Fichier | Rôle |
|---|---|
| `R/01_telechargement_meteo_vent_photoperiode.R` | Téléchargement Météo-France (vent) et calcul de la photopériode |
| `R/02_ccm_modeles_presence_abondance.R` | Cartes CCM, meilleures fenêtres et modèles finaux |

Les données de pièges appartiennent à Altopictus et ne sont pas publiées ici.
La clé API Météo-France est demandée au lancement et n'est jamais écrite dans le code.

## Outils

R · dplyr · ggplot2 · glmmTMB · ecoXCorr · performance · httr · suncalc · API Météo-France · Google Colab · RStudio

## Référence

Taconet P., Radici A. et al. (2026). Préprint bioRxiv, doi:10.1101/2025.10.10.681559.

## Auteur

**Ali Bahar Ali** – Master 1 MIASHS, Université Paul-Valéry Montpellier
[LinkedIn](https://linkedin.com/in/bahar-ali-ali)
