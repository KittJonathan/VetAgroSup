# Exploration des données

# 3. Explorer les données ----


## 3.6 Explorer les distributions et les relations ----

# Explorer = décrire chaque variable, puis les relier entre elles. Les
# graphiques sont ici plus informatifs que les chiffres seuls.

### 3.6.1 Une variable à la fois ----

# Variable qualitative : effectifs par modalité
penguins |> count(Species)
penguins |> count(Island)
penguins |> count(Sex)             # les NA sont comptés comme une modalité

# Plan "croisé" : le jeu de données est-il équilibré ?
penguins |> count(Species, Island, Sex)

# Variable quantitative : histogramme
# (R signale les lignes retirées du graphique à cause des NA)
penguins |>
  ggplot(aes(x = body_mass_g)) +
  geom_histogram(bins = 30)

# Quelle forme a la distribution ? Un seul "pic" ou plusieurs ?
# (indice : une distribution à plusieurs bosses suggère souvent un mélange de
# groupes, par exemple plusieurs espèces)

# Variable quantitative : statistiques de position et de dispersion
penguins |>
  summarise(
    n = sum(!is.na(body_mass_g)),
    moyenne = mean(body_mass_g, na.rm = TRUE),
    mediane = median(body_mass_g, na.rm = TRUE),
    ecart_type = sd(body_mass_g, na.rm = TRUE),
    q1 = quantile(body_mass_g, 0.25, na.rm = TRUE),
    q3 = quantile(body_mass_g, 0.75, na.rm = TRUE)
  )
# ⚠️ `na.rm = TRUE` est indispensable : sans lui, un seul NA donne NA.

### 3.6.2 Par groupe ----

# Statistiques par espèce
penguins |>
  group_by(species) |>
  summarise(
    n = n(),
    moyenne = mean(body_mass_g, na.rm = TRUE),
    mediane = median(body_mass_g, na.rm = TRUE),
    ecart_type = sd(body_mass_g, na.rm = TRUE)
  )

# Boîtes à moustaches par espèce
penguins |>
  ggplot(aes(x = species, y = body_mass_g)) +
  geom_boxplot()

# ✏️ À vous de jouer :
#   Refaites ce graphique en distinguant les sexes (indice : `fill = sex`).
#   Que remarquez-vous ?

### 3.6.3 Deux variables ----

# Relation entre deux variables quantitatives
penguins |>
  ggplot(aes(x = bill_length_mm, y = bill_depth_mm)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE)

# Même graphique, en distinguant les espèces
penguins |>
  ggplot(aes(x = bill_length_mm, y = bill_depth_mm, colour = species)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE)

# 🔎 Comparez les deux graphiques : la tendance globale (négative) est
# inversée à l'intérieur de chaque espèce (positive). C'est le "paradoxe de
# Simpson" : une relation observée sur l'ensemble des données peut disparaître
# ou s'inverser quand on tient compte d'une variable de groupe.
# C'est l'une des raisons pour lesquelles on explore avant d'analyser.

## 3.7 Repérer les valeurs suspectes ----

# Valeurs minimale et maximale de chaque variable quantitative :
# sont-elles plausibles biologiquement ? (unités, erreurs de saisie, ...)
penguins |>
  select(where(is.numeric)) |>
  map(range, na.rm = TRUE)

# Les boîtes à moustaches (section 3.6.2) signalent aussi les points éloignés
# de la distribution. Un point isolé n'est pas forcément une erreur : il faut
# le vérifier (saisie, mesure, individu réellement atypique) avant de décider.

# Doublons (lignes strictement identiques)
sum(duplicated(penguins))
# ⚠️ Ici, aucun identifiant d'individu : deux lignes identiques pourraient être
# légitimes. Avec un identifiant, on chercherait les identifiants dupliqués.

# Cohérence des modalités : y a-t-il des variantes d'écriture d'une même
# modalité (ex : "Adelie", "adelie", "Adélie ") ?
levels(penguins$species)
levels(penguins$island)
levels(penguins$sex)

# 💡 Pour s'entraîner sur des données moins "propres" : `penguins_raw`
# (même package) contient des noms de colonnes avec espaces, des modalités
# longues et des colonnes de commentaires.
# glimpse(palmerpenguins::penguins_raw)
# Le package {janitor} (`clean_names()`) aide à harmoniser les noms.

# 4. Nettoyer les données ----

# Règle d'or : on ne modifie JAMAIS le fichier de données brutes. Toutes les
# transformations sont écrites dans ce script, qui garde la trace (et la
# justification) de chaque décision.

# Suite à l'exploration des données, nous décidons de :
#
# 1. Transformer la variable `year` en facteur.
#    Justification : `year` ne prend que 3 valeurs (2007, 2008, 2009) qui
#    désignent des campagnes de terrain, pas une grandeur continue. Les
#    statistiques descriptives sur `year` (moyenne...) n'ont pas de sens.
#    ⚠️ Ce choix dépend de l'analyse : pour étudier une tendance temporelle
#    sur de nombreuses années, on garderait une variable numérique.
#
# 2. Supprimer uniquement les 2 observations pour lesquelles TOUTES les
#    mesures (becs, nageoires, masse) et le sexe sont manquants : elles ne
#    contiennent aucune information utile.
#    Justification : les 9 autres observations avec NA ne manquent que pour
#    `sex`. Elles sont complètes pour les mensurations. Les supprimer ferait
#    perdre des données pour toutes les analyses qui n'utilisent pas `sex`.
#    Les analyses utilisant `sex` filtreront les NA de `sex` au moment
#    voulu, avec `drop_na(sex)`.

penguins_clean <- penguins |>
  # transformer la variable `year` en facteur
  mutate(year = factor(year)) |>
  # supprimer les observations sans aucune mesure
  drop_na(bill_length_mm, bill_depth_mm, flipper_length_mm, body_mass_g)

# Combien d'observations avons-nous perdues ?
nrow(penguins)           # avant
nrow(penguins_clean)     # après
nrow(penguins) - nrow(penguins_clean)

# Vérification : la variable `year` est bien un facteur
glimpse(penguins_clean)
levels(penguins_clean$year)

# Variante plus radicale (celle de la version précédente du TD) : supprimer
# toutes les observations ayant au moins un NA. On obtient 333 observations.
# Plus simple, mais on perd 9 observations pourtant utilisables.
#
# penguins_clean <- penguins |>
#   mutate(year = factor(year)) |>
#   drop_na()

# ✏️ À vous de jouer :
#   Rédigez en 3 lignes les décisions de nettoyage prises et leur
#   justification, comme vous le feriez dans la section "Matériel et méthodes"
#   d'un rapport. Mentionnez le nombre d'observations supprimées.

# 5. Exporter les données nettoyées ----

# Nous souhaitons exporter ce tableau de données nettoyées pour la suite
# des analyses.
# En exportant dans un format "classique" (.csv, .txt, ...), l'information
# des types de variables est perdue (ex : `year` redeviendrait un nombre), et
# les variables concernées devraient être à nouveau modifiées.

# Il existe plusieurs solutions pour exporter le tableau tout en conservant
# les métadonnées (types, niveaux des facteurs) :

# Créer le dossier d'export s'il n'existe pas
dir.create("data", showWarnings = FALSE)

# Exporter au format RDS (recommandé : simple, natif R, un objet par fichier)
saveRDS(penguins_clean, "data/penguins_clean.rds")

# ⚠️ `readRDS()` seule affiche les données mais ne les stocke pas.
# Il faut assigner le résultat à un objet (on choisit son nom) :
penguins_rds <- readRDS("data/penguins_clean.rds")

# Vérifier que l'objet relu est identique à l'objet exporté
identical(penguins_clean, penguins_rds)

# Exporter au format `parquet` (utile pour les données volumineuses, et
# lisible par d'autres langages comme Python)
# Nécessite le package {arrow}.
arrow::write_parquet(penguins_clean, "data/penguins_clean.parquet")
penguins_parquet <- arrow::read_parquet("data/penguins_clean.parquet")
glimpse(penguins_parquet)          # `year` est-elle toujours un facteur ?

# Exporter au format `feather` (même package {arrow})
# arrow::write_feather(penguins_clean, "data/penguins_clean.feather")
# penguins_feather <- arrow::read_feather("data/penguins_clean.feather")

# Exporter au format RData (moins recommandé)
# save(penguins_clean, file = "data/penguins_clean.RData")
# load("data/penguins_clean.RData")
# ⚠️ `load()` recrée l'objet sous son nom d'origine, sans assignation visible,
# et peut écraser un objet existant du même nom. Pour cette raison, on préfère
# RDS.

# Exporter au format CSV (lisible par tous les logiciels, mais sans les
# métadonnées) : il faut alors préciser les types à la relecture.
# write_csv(penguins_clean, "data/penguins_clean.csv")
# read_csv("data/penguins_clean.csv",
#          col_types = cols(species = col_factor(), island = col_factor(),
#                           sex = col_factor(), year = col_factor()))

# 💡 Le plus important n'est pas le fichier exporté, mais ce script : avec les
# données brutes et ce script, n'importe qui peut reconstruire le tableau
# nettoyé à l'identique.

# 6. Pour finir : exploratoire vs confirmatoire ----

# Ce script relève de l'analyse EXPLORATOIRE : on cherche des structures, des
# anomalies, des pistes. Elle génère des hypothèses, mais ne les confirme pas.
#
# Bonnes pratiques de démarche scientifique :
#   - Formuler la question de recherche et les hypothèses AVANT d'analyser
#     (ou, à défaut, annoncer clairement qu'elles ont été formulées après
#     exploration).
#   - Ne pas multiplier les tests au hasard jusqu'à trouver un résultat
#     "significatif" (p-hacking), ni présenter comme une hypothèse de départ
#     ce qu'on a découvert dans les données (HARKing).
#   - Documenter chaque décision (nettoyage, traitement des NA) et le
#     nombre d'observations conservées.
#   - Garder les données brutes intactes et le code reproductible.

# Pour la reproductibilité : noter les versions de R et des packages utilisés
sessionInfo()
