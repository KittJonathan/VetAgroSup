# Exploration des données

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
#     4.1 Données manquantes par variable
#     4.2 Données manquantes par observation
#     4.3 Répartition des données manquantes
# 5. Nettoyer les données

# 0. Comment utiliser ce script ----

# Pour exécuter une commande : se placer sur la ligne de la commande et utiliser 
# la combinaison `Ctrl` + `Entrée`, ou cliquer sur `Run`

# Pour exécuter plusieurs lignes : sélectionner les lignes à exécuter et utiliser
# la combinaison `Ctrl` + `Entrée`, ou cliquer sur `Run`

# Pour exécuter l'ensemble du script en affichant les résultats dans la
# console : utiliser la combinaison `Ctrl` + `Alt` + `R` (ou `Ctrl` + `Shift` + `Entrée`)

# Dans un script, les lignes commençant par un `#` ne sont pas exécutées (on parle
# de commentaires).
# Un commentaire suivi d'au moins 4 tirets (`----`) permet d'insérer un titre
# de section. Différents niveaux de titres peuvent être ajoutés en ajoutant des
# `#` en début de ligne : 
# `# Titre ----`  : titre de niveau 1
# `## Sous-titre` : titre de niveau 2

# Ces commentaires permettent de : 
#   - structurer un script en définissant des sections, sous-sections, ...
#   - inactiver des lignes de code (utile pour la résolution de bugs)

# Raccourci clavier pour insérer ou retirer un commentaire :
#     `Ctrl` + `Shift` + `C`

# Raccourci clavier pour insérer un titre de niveau 1:
#     `Ctrl` + `Shift` + `R`

# Pour afficher les différentes sections : cliquer sur l'icône avec des lignes 
# à droite du panneau script

# Pour replier les sections : `Alt` + `O`

# Pour développer les sections : `Alt` + `Shift` + `O`

# Pour obtenir de l'aide :
#   - sur une fonction ...... `?select`
#   - sur un dataset ........ `?penguins_raw`

# Note sur le Namespace :
# Des foncionnalités supplémentaires sont accessibles à travers les "packages", 
# qu'on installe à l'aide de la fonction `install.packages("dplyr")`.
# Pour utiliser les fonctions proposées dans un package, il faut charger celui-ci
# dans la session en cours à l'aide de la fonction `library(dplyr)`.
# Le Namespace permet d'associer chaque fonction au package dont elle est issue.
# Cela permet de différencier des fonctions qui porteraient le même nom dans
# différents packages.

# Dans certains scripts, toutes les fonctions sont associées à leur package en 
# utilisant ce namespace, pour plusieurs raisons : 
#   - si le package est installé sur l'ordinateur, cela évite d'utiliser `library()`
#   - cela précise exactement quelle fonction est utilisée
#   - il s'agit d'une bonne pratique dans le développement de packages appelés 
#     à être partagés et diffusés

# Exemple de la fonction `select` du package {dplyr} : 
# dplyr::select()

# 1. Installer et charger les packages ----

# L'installation des packages sur l'ordinateur ne se fait
# qu'une seule fois. Les packages nécessaires à l'exécution d'un script 
# doivent être chargés dans la session.

# Liste des packages à installer
pkgs <- c(
  "tidyverse",         # manipulation et visualisation des données
  "palmerpenguins",    # jeu de données
  "skimr",             # synthèse détaillée des données
  "naniar",            # exploration des données manquantes
  "scales",            # modification des axes d'une figure
  "rstatix",           # statistiques descriptives
  "janitor",           # nettoyage des données + tables de contingence
  "arrow"              # exporter des données avec leurs métadonnées
)


# install.packages("naniar")
# install.packages("arrow")

# Vérifier si les packages sont déjà présents, et les installer si nécessaire

missing_pkgs <- setdiff(pkgs, rownames(installed.packages()))

if (length(missing_pkgs) > 0) {
  install.packages(missing_pkgs)
}

# Charger les packages nécessaires à l'exécution du script (à faire au début
# de chaque session de travail)

library(tidyverse)
library(palmerpenguins)
library(skimr)
library(naniar)
library(scales)
library(rstatix)
library(janitor)
library(arrow)

# Au chargement de {tidyverse}, R affiche des "conflits" 
# (ex : `filter()` masks `stats::filter()`). 
# Ce n'est pas une erreur : deux packages possèdent une fonction du même nom,
# et c'est celle du dernier package chargé qui est utilisée par défaut. 
# On peut préciser la fonction voulue avec `package::fonction()` (cf. explication
# du Namespace plus haut).


# Charger les packages (à faire à CHAQUE nouvelle session R) :

# library(arrow)              # exporter des données en conservant les métadonnées

# Le package {arrow} (export en parquet) n'est pas chargé : on l'appelle
# directement avec `arrow::` dans la section 5.
# Le package {UpSetR} est nécessaire à `gg_miss_upset()` (section 3.5.3).

# 2. Importer les données ----

# Nous allons utiliser le jeu de données `penguins_raw`, disponible dans le
# package {palmerpenguins}.
# Ce jeu de données existe également sous une forme déjà nettoyée, `penguins`.
# Nous préférons partir des données brutes pour montrer le processus de 
# nettoyage de données.

# Depuis la version 4.5.0 de R, un jeu de données `penguins` est disponible
# sans faire appel à un package externe. 
# Cependant, les noms de certaines variables diffèrent de ceux du 
# package {palmerpenguins} (ex : `bill_len` au lieu de `bill_length_mm`). 
# Nous privilégions donc le jeu de données de ce package plutôt que celui proposé
# par défaut dans R.

penguins <- palmerpenguins::penguins_raw

# Ce code se lit de la façon suivante : 
#   - déclarer un nouvel objet `penguins`
#   - assigner dans cet objet le contenu de `palmerpenguins::penguins_raw`

# Raccourci clavier pour insérer une flèche d'assignation : `Alt` + `-`

# Documentation du jeu de données (dictionnaire des variables, unités, source) :

?palmerpenguins::penguins_raw

# Il arrive souvent que nos données soient dans un fichier (au format .csv
# par exemple).
# Le jeu de données est disponible sur le dépôt Github du package.
# Plusieurs possibilités pour télécharger ces données : 

#   - Télécharger le fichier depuis le lien 
#     https://github.com/allisonhorst/palmerpenguins/blob/main/inst/extdata/penguins_raw.csv
#     ou https://raw.githubusercontent.com/allisonhorst/palmerpenguins/refs/heads/main/inst/extdata/penguins_raw.csv
#     Sauvegarder le fichier dans un dossier "data" dans le répertoire de travail

#   - Importer directement les données depuis le lien et le stocker dans un objet

# Nous utilisons la fonction read_csv() du package {readr} : 

#   - Charger le fichier téléchargé
penguins <- read_csv("data/penguins_raw.csv")

#   - Importer le fichier directement depuis le dépôt
penguins <- read_csv("https://raw.githubusercontent.com/allisonhorst/palmerpenguins/refs/heads/main/inst/extdata/penguins_raw.csv")

# - Les colonnes de texte sont importées en `chr` (character), pas en facteurs 
#   (un facteur est une variable qualitative avec un nombre limité de modalités,
#   encore appelés niveaux).
# - Si les données manquantes sont codées autrement que par des cellules vides
#   ou "NA" (Not Available), par exemple "-999", "ND", "-", ... il faudra le 
#   préciser lors de l'import : 
#   read_csv(data, na = "", "NA"n "-999", "ND"))
# - Il est possible d'importer un fichier Excel à l'aide du package {readxl},
#   avec la fonction read_excel().
# - Pour éviter les problèmes de chemins vers les fichiers 
#   (ex : "C:/prenom_nom/projet1/data/fichier1.csv") qui ne fonctionnent
#   que sur votre ordinateur, il est recommandé de travailler dans un projet
#   RStudio (File > New Project) qui regroupe l'ensemble des données, des
#   scripts, des figures, ... et qui utilise des chemins relatifs ("data/fichier1.csv")

# 3. Explorer les données ----

## 3.1 Afficher les données ----

# Afficher les données dans un onglet : 
View(penguins)

# Ou cliquer sur l'icône à droite de `penguins` dans l'onglet "Environment".

# Dans cet onglet, il est possible de trier et filtrer les données, d'effectuer
# une recherche.

# Dans les versions récentes de RStudio, une synthèse des variables s'affiche : 
# histogramme pour les variables quantitatives, bar plot pour les variables
# qualitatives.

# Afficher le tableau dans la console 
penguins

# Le `tibble` est un format de data.frame spécifique au {tidyverse}. Ce format
# n'affiche que les 10 premières lignes du tableau, indique le type de chaque
# variable sous son nom (<chr>, <dbl>, ...), et indique les variables n'ayant 
# pas pu être affichées.

# Le {tidyverse} repose sur le principe de données `tidy` : 
#   - une variable par colonne
#   - une observation par ligne
#   - une valeur par cellule

# Afficher les six premières lignes du tableau
head(penguins)

# Afficher les quatre dernières lignes du tableau
tail(penguins, n = 4)

# Afficher une sélection aléatoire de lignes du tableau

# Dans R, les tirages aléatoires sont en réalité "pseudo-aléatoires" : ils sont
# produits par un algorithme déterministe qui, à partir d'un état de départ
# (la "graine" ou "seed") génère une suite de nombres d'apparence aléatoire.
# Fixer la graine avec `set.seed(seed = ...)` (ex : 123, 42, 2026, ...) impose cet 
# état de départ : on obtient alors exactement le même tirage à chaque exécution.
# C'est ce qui rend les analyses reproductibles (par un collègue, un relecteur,
# ou vous dans six mois).

set.seed(42)                    # pour la reproductibilité
slice_sample(penguins, n = 5)

# Utilisation du pipe `|>`
# Le pipe permet d'enchaîner les commandes : le résultat d'une commmande est
# passé comme premier argument à la commande suivante. 
# Cela rend le code plus lisible quand les commandes s'enchaînent, 
# et permmet de construire un workflow logique (sélection de colonnes,
# filtre sur une variable, calcul d'une nouvelle variable, ...).
# Un pipe peut se lire "puis".

set.seed(42)

penguins |>
  slice_sample(n = 5)

# On peut trouver dans les ouvrages et articles le pipe sous la forme `%>%`.
# Il s'agit d'un pipe proposé dans le package {magrittr}.
# Depuis la version 4.1, R propose le pipe dir "natif" `|>`.

# Raccourci clavier pour insérer un pipe : `Ctrl` + `Shift` + `M`

# Pour définir le pipe à utiliser (`%>%` ou `|>`) : 
# Tools > Global Options > Code > Editing > Use native pipe operator

## 3.2 Type et classe ----

typeof(penguins)            
# "list" : un data.frame est une liste particulière (liste de colonnes
# de même longueur)

class(penguins)
# Renvoie plusieurs classes, de la plus spécifique à la plus générale :
# "spec_tbl_df" (si import d'un .csv) 
# "tbl_df"     : tibble
# "tbl"        : classe commune aux tableaux du tidyverse
# "data.frame" : tableau classique dans R

# Un tibble est un data.frame : il hérite de toutes ses propriétés.
is.data.frame(penguins)

## 3.3 Structure des données ----

# Dimensions du tableau
dim(penguins)   # nb lignes (observations) x nb colonnes (variables)
nrow(penguins)  # nb lignes
ncol(penguins)  # nb colonnes

# Noms des variables
names(penguins)
colnames(penguins)

# Afficher la structure des données
str(penguins)

# Cette commande retourne dans la console : 
#     - les dimensions du tableau : nb de lignes (observations) x nb de colonnes (variables) 
#     - les noms des variables précédés du symbole `$` (permet d'accéder à une variable)
#     - les types des variables (chr, num, int, ...)
#     - les premiers éléments des variables

# Dans R, les variables qualitatives peuvent être recodées en facteurs.
# La commande str() retourne dans le cas d'une variable de type facteur les
# niveaux (qui sont par défaut ordonnés alphabétiquement) et affiche les éléments
# d'un facteur sous forme de valeur numérique correspondant à l'index du niveau.

# Exemple : variable `island` recodée en facteur
island_fct <- penguins |> 
  # sélectionner la variable d'intérêt
  select(Island) |> 
  # transformer cette variable en facteur
  mutate(Island = factor(Island))

str(island_fct)

# Rappel : le symbole `$` permet d'accéder à une variable dans un tibble 
head(island_fct$Island)             # affiche les premiers éléments et les modalités
typeof(island_fct$Island)           # integer : les éléments sont stockés sous forme de nombre
class(island_fct$Island)            # facteur
as.integer(head(island_fct$Island)) # affiche les valeurs numériques correspondantes
levels(island_fct$Island)           # modalités du facteur (par défaut : ordre alphabétique)
nlevels(island_fct$Island)          # nb de modalités

# Equivalent de la fonction str(), mais spécifique au tidyverse
glimpse(penguins)

## 3.4 Synthèse des données ----

# Afficher une synthèse détaillée des données
skim(penguins)

# Cette commande affiche :
#   - les dimensions du tableau
#   - le nombre de variables par type (factor, numeric, ...)
#   - une synthèse des variables qualitatives (`character` ou `factor`) :
#     données manquantes, nombre de modalités, fréquences
#   - une synthèse des variables quantitatives : données manquantes,
#     statistiques descriptives, histogramme


# La fonction summary() affiche une synthèse du tableau : 
summary(penguins)

# On peut noter que certaines variables sont traitées comme étant quantitatives, et les
# statistiques descriptives (moyenne, médiane, ...) sont calculées alors
# qu'elles n'ont aucun sens (ex : `Sample Number`, `Date Egg`)

## 3.5 Explorer les données manquantes ----

# Compter le nombre de données manquantes par variable
colSums(is.na(penguins))

# Autres commandes utiles :
sum(is.na(penguins))              # nb total de NA dans le tableau
anyNA(penguins)                   # y a-t-il au moins un NA ? (TRUE/FALSE)
sum(complete.cases(penguins))     # nb de lignes sans aucun NA

### 3.5.1 Données manquantes par variable ----

# Le package {naniar} propose des fonctions d'exploration des données 
# manquantes.

# Afficher le nombre et la proportion de NA par variable
miss_var_summary(penguins) |> 
  # conserver les variable ayant au moins une donnée manquante
  filter(n_miss != 0)

# pct_miss : 
# 290 NA / 344 observations = 84.3 %
# 14 NA / 344 observations  = 4.07 %
# 13 NA / 344 observations  = 3.78 %
# ...

# Table de contingence
miss_var_table(penguins)

# 9 variables n'ont aucune donnée manquante (9/17 = 52.9 %)
# 4 variables ont 2 données manquantes      (4/17 = 23.5 %)
# 1 variable a 11 données manquantes        (1/17 = 5.88 %)
# ...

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
# 7 NA / 17 variables = 62.5 %
# 3 NA / 17 variables = 17.6 %
# 2 NA / 17 variables = 11.8 %
# ...


# Table de contingence
miss_case_table(penguins)

# 34 observations n'ont aucune donnée manquante (34/344 = 9.88 %)
# 297 observations ont 1 donnée manquante       (297/344 = 86.3 %)
# 8 observations ont 2 données manquantes       (8/344 = 2.33 %)
# ...

# Visualiser le nombre de données manquantes par observation
gg_miss_case(penguins)

### 3.5.3 Répartition des données manquantes ----

# Visualiser la répartition des données manquantes à l'aide
# d'un "upset plot" (nécessite le package {UpSetR}).

# Pour simplifier la lecture, on ignore les données manquantes de la variable
# `Comments` et des variables `Delta ...` (variables qu'on ne conservera 
# pas lors du nettoyage des données).

penguins |> 
  select(-Comments, -starts_with("Delta")) |> 
  gg_miss_upset()

# Lecture : 
#   - Barplot horizontal à gauche du plot :
#       - 2 observations ont 1 NA dans les variables `Culmen Length (mm)`, 
#         `Culmen Depth (mm)`, `Flipper Length (mm)` et `Body Mass (g)`
#       - 11 observations ont 1 NA dans la variable `Sex`
#   - Barplot vertical et liens entre variables au centre du plot :
#       - 9 observations ont 1 NA dans la variable `Sex`
#       - 2 observations ont 1 NA dans les variables `Culmen Length (mm)`, 
#         `Culmen Depth (mm)`,  `Flipper Length (mm)`, `Body Mass (g)` et `Sex` 

### 3.5.4 Pourquoi les données sont-elles manquantes ? ----

# Avant de supprimer ou de remplacer des NA, il faut se poser la question de
# leur présence.

# La classification de Rubin distingue :
#   - MCAR (Missing Completely At Random) : l'absence est due au hasard pur
#     (ex : problème d'instrument de mesure). Les données restantes restent
#     représentatives.
#   - MAR (Missing At Random) : l'absence dépend d'une autre variable
#     observée (ex : le sexe est plus souvent non déterminé sur une espèce
#     ou sur une île donnée).
#   - MNAR (Missing Not At Random) : l'absence dépend de la valeur manquante
#     elle-même (ex : individus trop petits pour être mesurés).
# 
# Supprimer les NA sans réfléchir peut introduire un biais si les données ne
# sont pas MCAR.

# Les données manquantes sont-elles réparties de façon homogène
# entre les espèces ?
gg_miss_var(penguins, facet = Species)

# 4. Nettoyer les données ----

# Après avoir exploré les données, nous allons les nettoyer.

# Attention !! On ne modifie JAMAIS le fichier de données brutes. 
# Toutes les transformations sont écrites dans le script, qui garde la trace 
# de chaque décision (et la justifie).

# Liste des modifications :

#   1) Renommer les variables (présence de minuscules, majuscules, especes,
#      caractères spéciaux). Il existe différentes conventions de nommage,
#      nous utilisons le "snake_case" : tout en minuscules, mots séparés par
#      des "underscores" (`_`)

#   2) Modifier le nom des variables `Culmen Length` et `Culmen Depth`
#      en `bill_length_mm` et `bill_depth_mm` (pour respecter les noms 
#      utilisés dans le jeu de données nettoyé du package)

#   3) Créer une nouvelle variable `year` contenant l'année de ponte,
#      extraite à partir de la variable `Date Egg`

#   4) Modifier les noms d'espèces en Adelie, Chinstrap, Gentoo

#   5) Supprimer des variables 
#      - `studyName`, `Sample Number`, `Individual ID`, `Clutch Completion`,
#        `Delta 15 N (o/oo)`, `Delta 13 C (o/oo)` et `Comments`
#         -> ces variables sont absentes des données nettoyées du package
#      - `Region`, `Stage`
#         -> ces variables qualitatives n'ont qu'une seule modalité
#      Plutôt que de supprimer ces variables, nous allons préciser les
#      variables à conserver

#   6) Modifier les chaînes de caractères de la variable `sex` en minuscules

#   7) Transformer les variables qualitatives en facteurs
#      - `species`, `island`, `sex`, `year`

#   8) Supprimer les observations n'ayant aucune mesure pour les variables
#      quantitatives

# Toutes ces modifications sont stockées dans un nouvel objet `penguins_clean`

# Il existe souvent différentes façons de faire la même chose : 
#   - supprimer ou conserver des variables
#   - renommer des variables avec rename() ou avec select()
#   - déplacer des variables avec relocate() ou avec select()
#   - créer une nouvelle variable avec mutate(), la déplacer avec select() et 
#     supprimer la variable d'origine ou ou combiner les trois opérations dans
#     mutate(new_var = old_var, .after = ..., .keep = "unused")

penguins_clean <- penguins |> 
  # Convention de nommage des variables -> snake case
  clean_names(case = "snake") |> 
  # Renommer les variables "culmen" en "bill"
  rename(
    bill_length_mm = culmen_length_mm,
    bill_depth_mm = culmen_depth_mm
  ) |> 
  # Extraire l'année de ponte
  mutate(
    year = year(date_egg),
    .after = date_egg,
    .keep = "unused"
  ) |> 
  # Modifier les noms d'espèces
  mutate(
    species = word(string = species, start = 1, end = 1)
  ) |> 
  # Conserver les variables qui serviront pour la suite des analyses
  select(species, island, ends_with("mm"), body_mass_g, sex, year) |> 
  # Modifier les chaînes de caractères de la variable `sex` en minuscules
  mutate(sex = str_to_lower(sex)) |> 
  # Transformer les variables qualitatives en facteurs
  mutate(
    across(.cols = c(where(is.character), year),
           .fns = as.factor)
    ) |> 
  # Supprimer les observations n'ayant aucune mesure quantitative
  drop_na(where(is.numeric))

# Le package {janitor} propose la fonction remove_constant() permettant de supprimer 
# les variables qualitatives n'ayant qu'une seule modalité. On parle dans ce
# cas de code "dynamique" : ces variables seront supprimées sans que l'on ait
# à préciser leurs noms, ce qui rendra ce code valable pour n'importe quel
# jeu de données.
# L'argument `quiet = FALSE` permet d'afficher les variables supprimées

penguins_clean |> 
  filter(species == "Adelie", island == "Torgersen", year == 2007) |> 
  remove_constant(quiet = FALSE)

# 5. Exporter les données ----

# Nous souhaitons exporter ce tableau de données nettoyées pour la suite
# des analyses.
# En exportant dans un format "classique" (.csv, .txt, ...), l'information
# des types de variables est perdue, et les variables concernées devront
# à nouveau être modifiées

# Nous créons un dossier "data" (s'il n'existe pas déjà)
dir.create("data", showWarnings = TRUE)

# Il existe plusieurs solutions pour exporter le tableau tout en conservant
# les métadonnées : 

# 1) Exporter au format RDS (recommandé : simple, natif R, un objet par fichier)
saveRDS(penguins_clean, "data/penguins_clean.rds")

# `readRDS()` seule affiche les données mais ne les stocke pas.
readRDS("data/penguins_clean.rds")

# Il faut assigner le résultat dans un objet :
penguins_rds <- readRDS("data/penguins_clean.rds")

# Vérifier que l'objet importé est identique à l'objet exporté
identical(penguins_clean, penguins_rds)

# 2) Exporter au format `parquet` (utile pour les données volumineuses, et
# lisible par d'autres langages comme Python)

write_parquet(penguins_clean, "data/penguins_clean.parquet")
penguins_parquet <- arrow::read_parquet("data/penguins_clean.parquet")
head(penguins_parquet)

# Si on exporte les données nettoyées dans un format `.csv`, les
# métadonnées sont perdues
write_csv(penguins_clean, "data/penguins_clean.csv")
penguins_csv <- read_csv("data/penguins_clean.csv")
glimpse(penguins_csv)

# On peut définir à nouveau quelles variables sont des facteurs :
penguins_csv |> 
  mutate(across(where(is.character), as.factor))

# Si le jeu de données est déjà connu, on peut également définir les 
# types des variables dans la fonction read_csv() :
read_csv("data/penguins_clean.csv",
         col_types = "ffddddff")
