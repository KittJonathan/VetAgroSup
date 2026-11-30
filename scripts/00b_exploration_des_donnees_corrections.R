# Exploration des données ----
#
# Module  : Démarche scientifique (3e année)
# Objectif: apprendre à explorer un jeu de données AVANT de l'analyser :
#           comprendre sa structure, repérer les données manquantes et les
#           valeurs suspectes, décrire les variables, décider (et justifier)
#           comment nettoyer.
# Données : `penguins` du package {palmerpenguins}
#           (manchots de l'archipel Palmer, Antarctique, 2007-2009)

# Table des matières ----

# 0. Comment utiliser ce script
# 1. Installer et charger les packages
# 2. Importer les données
# 3. Explorer les données
#     3.1 Afficher les données
#     3.2 Type et classe
#     3.3 Structure des données
#     3.4 Synthèse des données
#     3.5 Explorer les données manquantes
#         3.5.1 Données manquantes par variable
#         3.5.2 Données manquantes par observation
#         3.5.3 Répartition des données manquantes
#         3.5.4 Pourquoi les données sont-elles manquantes ?
#     3.6 Explorer les distributions et les relations
#         3.6.1 Une variable à la fois
#         3.6.2 Par groupe
#         3.6.3 Deux variables
#     3.7 Repérer les valeurs suspectes
# 4. Nettoyer les données
# 5. Exporter les données nettoyées
# 6. Pour finir : exploratoire vs confirmatoire

# 0. Comment utiliser ce script ----

# Pour exécuter une commande : se placer sur la ligne de la commande et utiliser
# la combinaison `Ctrl` + `Entrée`, ou cliquer sur `Run`

# Pour exécuter plusieurs lignes : sélectionner les lignes à exécuter et utiliser
# la combinaison `Ctrl` + `Entrée`, ou cliquer sur `Run`

# Pour exécuter l'ensemble du script en voyant les résultats dans la console :
# `Ctrl` + `Alt` + `R` (Run All) ou `Ctrl` + `Shift` + `Entrée`
# (Source with Echo)
# ⚠️ Le bouton `Source` (`Ctrl` + `Shift` + `S`) exécute tout le script mais
# n'affiche PAS les résultats dans la console : `head(penguins)` n'afficherait
# rien. Pour ce TD, on exécute donc le script pas à pas.

# Sur Mac : remplacer `Ctrl` par `Cmd` et `Alt` par `Option`.

# Pour afficher les différentes sections : cliquer sur l'icône 📄 à droite du
# script (à côté de `Source`)

# Pour replier les sections : `Alt` + `O`

# Pour développer les sections : `Alt` + `Shift` + `O`

# Pour obtenir de l'aide sur une fonction : `?nom_de_la_fonction`
# (ex : `?slice_sample`). Pour un jeu de données : `?penguins`

# 1. Installer et charger les packages ----

# Installer les packages (à faire UNE SEULE FOIS par ordinateur).
# Décommenter la ligne ci-dessous et l'exécuter si besoin :

# install.packages(c("tidyverse", "skimr", "naniar", "UpSetR", "arrow",
#                    "palmerpenguins"))

# ⌨️ Raccourci clavier pour insérer ou retirer un commentaire :
#     `Ctrl` + `Shift` + `C`

# Charger les packages (à faire à CHAQUE nouvelle session R) :

library(tidyverse)          # manipulation et visualisation des données
library(skimr)              # exploration des données
library(naniar)             # exploration des données manquantes
library(palmerpenguins)     # jeu de données

# ℹ️ Au chargement de {tidyverse}, R affiche des "conflits" (ex : `filter()`
# masks `stats::filter()`). Ce n'est pas une erreur : deux packages possèdent
# une fonction du même nom, et c'est celle du dernier package chargé qui est
# utilisée par défaut. On peut préciser la fonction voulue avec `package::fonction()`.

# Le package {arrow} (export en parquet) n'est pas chargé : on l'appelle
# directement avec `arrow::` dans la section 5.
# Le package {UpSetR} est nécessaire à `gg_miss_upset()` (section 3.5.3).

# 2. Importer les données ----

# Nous allons utiliser le jeu de données `penguins`, disponible dans le
# package {palmerpenguins}.

# ⚠️ Depuis la version 4.5.0 de R, un jeu de données `penguins` est disponible
# sans faire appel à un package externe. Cependant, les noms de certaines
# variables diffèrent de ceux du package {palmerpenguins} (ex : `bill_len` au
# lieu de `bill_length_mm`). Nous privilégions donc le jeu de données de ce
# package plutôt que celui proposé par défaut dans R.

penguins <- palmerpenguins::penguins

# ⌨️ Raccourci clavier pour insérer une flèche d'assignation : `Alt` + `-`

# Documentation du jeu de données (dictionnaire des variables, unités, source) :
?penguins

# 💡 Dans vos propres projets, vous importerez un fichier. Par exemple :
#
# donnees <- read_csv("data/mon_fichier.csv")
#
# - Les colonnes de texte sont importées en `chr` (caractères), pas en facteurs.
# - Si les données manquantes sont codées autrement que par des cellules vides
#   ou "NA" (ex : -999, "ND", "-"), le préciser à l'import :
#     read_csv("data/mon_fichier.csv", na = c("", "NA", "-999", "ND"))
# - Pour un fichier Excel : package {readxl}, fonction `read_excel()`.
# - Utiliser un projet RStudio (.Rproj) pour que les chemins relatifs
#   ("data/...") fonctionnent sur tous les ordinateurs.

# 3. Explorer les données ----

## 3.1 Afficher les données ----

# Afficher les données dans un onglet :
View(penguins)

# Ou cliquer sur l'icône à droite de `penguins` dans l'onglet "Environment".

# Dans cet onglet, il est possible de trier et filtrer les données, d'effectuer
# une recherche.

# Afficher le tableau dans la console
# (un tibble n'affiche que les 10 premières lignes, et indique le type de
# chaque variable sous son nom : <fct>, <dbl>, <int>, ...)
penguins

# Afficher les six premières lignes du tableau
head(penguins)

# Afficher les quatre dernières lignes du tableau
tail(penguins, n = 4)

# Afficher une sélection aléatoire de lignes du tableau

# Dans R, les tirages aléatoires sont en réalité "pseudo-aléatoires" : ils sont
# produits par un algorithme déterministe qui, à partir d'un état de départ
# (la "graine"), génère une suite de nombres d'apparence aléatoire.
# Fixer la graine avec `set.seed()` (ex : 123, 42, 2026, ...) impose cet état
# de départ : on obtient alors exactement le même tirage à chaque exécution.
# C'est ce qui rend les analyses reproductibles (par un collègue, un relecteur,
# ou vous dans six mois).

set.seed(42)                    # pour la reproductibilité
slice_sample(penguins, n = 5)

# ℹ️ Utilisation du pipe `|>`
# Le pipe permet d'enchaîner les commandes : le résultat d'une commande est
# passé comme premier argument à la commande suivante.
# Cela rend le code plus lisible quand les commandes s'enchaînent, et permet
# de construire un workflow logique (sélection de colonnes, filtre sur une
# variable, calcul d'une nouvelle variable, ...). Se lit "puis".

set.seed(42)

penguins |>
  slice_sample(n = 5)

# Les deux commandes ci-dessus sont strictement équivalentes : mêmes graine,
# mêmes lignes tirées.

# On peut trouver dans les ouvrages et articles le pipe sous la forme `%>%`.
# Il s'agit d'un pipe proposé dans le package {magrittr}.
# Depuis la version 4.1, R propose le pipe dit "natif" `|>`.
# Différence à retenir : avec le pipe natif, les parenthèses de la fonction
# sont obligatoires (`x |> sort()`, et non `x |> sort`).

# ⌨️ Raccourci clavier pour insérer un pipe : `Ctrl` + `Shift` + `M`
# Pour définir le pipe à utiliser (`%>%` ou `|>`) :
#     Tools > Global Options > Code > Editing > Use native pipe operator

## 3.2 Type et classe ----

typeof(penguins)
# "list" : un data.frame est une liste particulière (liste de colonnes
# de même longueur)

class(penguins)
# Renvoie plusieurs classes, de la plus spécifique à la plus générale :
# "tbl_df" "tbl" "data.frame"
#   - tbl_df     = tibble : le data.frame "amélioré" du tidyverse
#                  (affichage plus lisible, comportement plus strict)
#   - tbl        = classe commune aux tableaux du tidyverse
#   - data.frame = tableau classique de R
# Un tibble EST un data.frame : il hérite de toutes ses propriétés.

is.data.frame(penguins)

## 3.3 Structure des données ----

# Dimensions du tableau
dim(penguins)                # nb de lignes (observations) et nb de colonnes (variables)
nrow(penguins)
ncol(penguins)

# Noms des variables
names(penguins)

# Afficher la structure des données :
str(penguins)

# Cette commande retourne dans la console :
#     - les dimensions du tableau : nb de lignes (observations) x nb de colonnes (variables)
#     - les noms des variables précédés du symbole `$` (permet d'accéder à une variable)
#     - les types des variables (Factor, num, int, chr, ...)
#         - pour une variable qualitative (facteur) : les niveaux (classes)
#         - pour une variable quantitative : le type (num, int) et la longueur
#     - les premiers éléments des variables

# ℹ️ Dans R, les variables qualitatives peuvent être recodées en facteurs.
# La commande str() retourne dans le cas d'une variable de type facteur les
# niveaux (qui sont par défaut ordonnés alphabétiquement) et affiche les
# éléments sous forme de valeur numérique correspondant à l'index du niveau.

# Accéder à une variable avec `$` :
head(penguins$species)               # affiche les 6 premiers éléments de la variable et les 3 niveaux
typeof(penguins$species)             # integer : les éléments sont stockés sous forme de nombre
class(penguins$species)              # factor
as.integer(head(penguins$species))   # affiche les valeurs numériques correspondantes
levels(penguins$species)             # les niveaux, dans l'ordre
nlevels(penguins$species)            # le nombre de niveaux

# ℹ️ Types de variables : ne pas confondre le type R et la nature statistique
#   - Quantitative continue : `num` / `dbl`      (ex : bill_length_mm)
#   - Quantitative discrète : `int`              (ex : un nombre de poussins)
#   - Qualitative nominale  : `factor` ou `chr`  (ex : species, island, sex)
#   - Qualitative ordinale  : facteur ordonné    (ex : faible < moyen < élevé)
# ⚠️ Un nombre n'est pas toujours une variable quantitative : `year` est
# stockée en `int`, mais elle sert ici de "label" (2007, 2008, 2009).
# Nous y reviendrons.

# Equivalent de la fonction str(), mais spécifique au tidyverse
glimpse(penguins)

## 3.4 Synthèse des données ----

# Afficher une synthèse détaillée des données
skim(penguins)

# Cette commande affiche :
#   - les dimensions du tableau
#   - le nombre de variables par type (factor, numeric, ...)
#   - une synthèse des variables qualitatives (facteurs) : données manquantes,
#     nombre de classes, fréquences
#   - une synthèse des variables quantitatives : données manquantes,
#     statistiques descriptives, histogramme

# La fonction summary() affiche une synthèse du tableau :
summary(penguins)

# 🔎 À observer :
#   - `year` est traitée comme une variable quantitative (moyenne ≈ 2008,
#     médiane, quartiles...) : ces statistiques n'ont aucun sens ici.
#   - Les NA sont signalés (colonne `n_missing` pour skim(), mention `NA's`
#     pour summary()).

# ✏️ À vous de jouer :
#   Quelle est la masse corporelle moyenne de l'ensemble des manchots ?
#   Quel est l'effectif de chaque espèce ?  (indice : `count()`)

## 3.5 Explorer les données manquantes ----

# Compter le nombre de données manquantes par variable
colSums(is.na(penguins))

# Autres commandes utiles :
sum(is.na(penguins))              # nb total de NA dans le tableau
anyNA(penguins)                   # y a-t-il au moins un NA ? (TRUE/FALSE)
sum(complete.cases(penguins))     # nb de lignes sans aucun NA

### 3.5.1 Données manquantes par variable ----

# Afficher le nombre et la proportion de NA par variable
miss_var_summary(penguins) |>
  # conserver les variables ayant au moins une donnée manquante
  filter(n_miss != 0)

# pct_miss :
# 11 NA / 344 observations = 3.20%
# 2 NA / 344 observations = 0.581%

# Table de contingence
miss_var_table(penguins)
# 3 variables n'ont aucune donnée manquante (3/8 = 37.5%)
# 4 variables ont 2 données manquantes (4/8 = 50%)
# 1 variable a 11 données manquantes (1/8 = 12.5%)

# Visualiser le nombre de NA par variable
gg_miss_var(penguins)

# Visualiser le pourcentage de NA par variable
gg_miss_var(penguins, show_pct = TRUE)

### 3.5.2 Données manquantes par observation ----

# Afficher le nombre et la proportion de NA par observation
miss_case_summary(penguins) |>
  # conserver les observations ayant au moins une donnée manquante
  filter(n_miss != 0)
# pct_miss :
# 5 NA / 8 variables = 62.5%
# 1 NA / 8 variables = 12.5%

# Afficher les lignes concernées avec leur numéro de ligne
penguins |>
  # ajouter une colonne "rowid" (numéro de ligne)
  rowid_to_column() |>
  # conserver les observations (lignes) ayant au moins 1 NA
  # `if_any()` : TRUE si la condition est vraie pour AU MOINS une colonne
  filter(if_any(everything(), is.na))

# Table de contingence
miss_case_table(penguins)
# 333 observations n'ont aucune donnée manquante (333/344 = 96.8%)
# 9 observations ont 1 donnée manquante (9/344 = 2.62%)
# 2 observations ont 5 données manquantes (2/344 = 0.581%)

# Visualiser le nombre de données manquantes par observation
gg_miss_case(penguins)

### 3.5.3 Répartition des données manquantes ----

# Visualiser la répartition des données manquantes à l'aide
# d'un "upset plot" (nécessite le package {UpSetR}) :

gg_miss_upset(penguins)

# Lecture :
#   - Barplot horizontal à gauche du plot (nb de NA par variable) :
#       - chacune des variables `bill_length_mm`, `bill_depth_mm`,
#         `flipper_length_mm` et `body_mass_g` compte 2 NA
#       - la variable `sex` compte 11 NA
#   - Barplot vertical et liens entre variables au centre du plot
#     (combinaisons de NA observées, en nombre d'observations) :
#       - 9 observations ont un NA uniquement dans la variable `sex`
#       - 2 observations ont un NA dans les 5 variables à la fois :
#         `bill_length_mm`, `bill_depth_mm`, `flipper_length_mm`,
#         `body_mass_g` et `sex`
#   - Cohérence : 9 + 2 = 11 NA pour `sex`.

### 3.5.4 Pourquoi les données sont-elles manquantes ? ----

# Avant de supprimer ou de remplacer des NA, il faut se demander POURQUOI
# ils sont là. On distingue (classification de Rubin) :
#   - MCAR (Missing Completely At Random) : l'absence est due au hasard pur
#     (ex : tube cassé au laboratoire). Les données restantes restent
#     représentatives.
#   - MAR (Missing At Random) : l'absence dépend d'une autre variable
#     observée (ex : le sexe est plus souvent non déterminé sur une espèce
#     ou sur une île donnée).
#   - MNAR (Missing Not At Random) : l'absence dépend de la valeur manquante
#     elle-même (ex : animaux trop petits pour être mesurés).
# Supprimer les NA sans réfléchir peut introduire un biais si les données ne
# sont pas MCAR.

# Les NA sont-ils répartis de façon homogène entre les espèces ?
gg_miss_var(penguins, facet = species)

# Proportion de NA par espèce et par île pour la variable `sex`
penguins |>
  group_by(species, island) |>
  summarise(
    n = n(),
    n_na_sex = sum(is.na(sex)),
    pct_na_sex = round(100 * n_na_sex / n, 1),
    .groups = "drop"
  )

# ⚠️ Attention aux NA "cachés" : `is.na()` ne détecte pas les valeurs codées
# "-999", "ND", "N/A", " " ou "?". Il faut les repérer (`count()`, `unique()`,
# `range()`) puis les convertir. Exemple :
tibble(x = c(12, -999, 15, 13)) |>
  mutate(x = na_if(x, -999))

# ✏️ À vous de jouer :
#   Les 11 observations avec `sex` manquant se répartissent-elles de façon
#   homogène entre les années ? Entre les espèces ? Qu'en concluez-vous ?

## 3.6 Explorer les distributions et les relations ----

# Explorer = décrire chaque variable, puis les relier entre elles. Les
# graphiques sont ici plus informatifs que les chiffres seuls.

### 3.6.1 Une variable à la fois ----

# Variable qualitative : effectifs par modalité
penguins |> count(species)
penguins |> count(island)
penguins |> count(sex)             # les NA sont comptés comme une modalité

# Plan "croisé" : le jeu de données est-il équilibré ?
penguins |> count(species, island, sex)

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
