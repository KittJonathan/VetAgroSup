# Analyses univariées

# Table des matières ----

# 0. Comment utiliser ce script
# 1. Installer et charger les packages
# 2. Importer les données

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
  "tidyverse",           # manipulation et visualisation des données
  "palmerpenguins",      # jeu de données
  "arrow",               # exporter des données avec leurs métadonnées
  "skimr",               # synthèse détaillée des données
  "datawizard",          # description des variables
  "scales",              # modification des axes d'une figure
  "rstatix",             # statistiques descriptives
  "bayestestR"           # nécessaire pour la fonction describe_distribution() 
  # "naniar",            # exploration des données manquantes
  # "janitor",           # nettoyage des données + tables de contingence
)

# Vérifier si les packages sont déjà présents, et les installer si nécessaire

missing_pkgs <- setdiff(pkgs, rownames(installed.packages()))

if (length(missing_pkgs) > 0) {
  install.packages(missing_pkgs)
}

# Charger les packages nécessaires à l'exécution du script (à faire au début
# de chaque session de travail)

library(tidyverse)
library(palmerpenguins)
library(arrow)
library(skimr)
library(datawizard)
library(scales)
library(rstatix)
# library(naniar)
# library(janitor)


# Au chargement de {tidyverse}, R affiche des "conflits" 
# (ex : `filter()` masks `stats::filter()`). 
# Ce n'est pas une erreur : deux packages possèdent une fonction du même nom,
# et c'est celle du dernier package chargé qui est utilisée par défaut. 
# On peut préciser la fonction voulue avec `package::fonction()` (cf. explication
# du Namespace plus haut).

# Définir le thème pour les figures ggplot2

theme_set(theme_bw())

# 2. Importer les données ----

# Nous importons les données nettoyées du script `00_exploration_des_donnees.R`.
# Les données nettoyées ont été exportées au format `.parquet`, ce qui permet de
# conserver les métadonnées (variables de type facteur en particulier)

penguins <- read_parquet("data/penguins_clean.parquet")

# ⌨️ Raccourci clavier pour insérer une flèche d'assignation : # `Alt` + `-`

# Nous avions également exporté les données au format .rds

# penguins <- read_rds("data/penguins_clean.rds")

# Si besoin, exécuter le code ci-dessous pour nettoyer les données

penguins <- palmerpenguins::penguins |> 
  # transformer la variable `year` en facteur
  mutate(year = factor(year)) |> 
  # supprimer les données manquantes pour les variables numériques
  drop_na(where(is.numeric))

# Vérifier les données importées
glimpse(penguins)

# Les 342 manchots constituent un échantillon. 
# Les statistiques calculées (moyenne, écart-type, ...) sont des estimations
# de paramètres inconnus de la population (tous les manchots de ces îles). 

# L'analyse univariée comprend :
#   - la statistique descriptive : résumer l'échantillon
#   - la statistique inférentielle : quantifier l'incertitude de l'estimation 

# 3. Exploration des variables ----

# La nature de la variable détermine les outils à utiliser : 

#   - qualitative nominale ......... modalités (espèce, île)
#   - qualitative ordinale ......... modalités ordonnées (aucune dans notre cas)

#   - quantitative discrète ........ valeurs entières (ex. : masse)
#   - quantitative continue ........ toute valeur d'un intervalle (ex : longueur du bec)


# La fonction skim() du package {skimr} affiche le détail des variables : 

skim(penguins)

## 3.1 Variables qualitatives ----

### 3.1.1 Synthèse ----

# Le package {datawizard} (de la suite {easystats}) propose des fonctions permettant
# la description des variables.

data_codebook(penguins |> 
                select(where(is.factor)))

### 3.1.2 Fréquence des observations ----

# La fonction count() du package {dplyr} permet de compter les observations :
penguins |> 
  count(species)

# L'argument `sort = TRUE` permet de trier les données par fréquence décroissante 
penguins |> 
  count(species, sort = TRUE)

# Cette fonction est similaire à la fonction table()
table(penguins$species)

# Proportions (fréquences relatives) à partir d'un tableau d'effectifs :
prop.table(table(penguins$species))

# Il est possible de calculer les fréquences pour des combinaisons de variables 
penguins |> 
  count(species, island)

# Par défaut, les combinaisons de variables n'ayant aucune observation sont 
# retirées de la table de contingence. L'argument `.drop = FALSE` permet 
# d'afficher toutes les combinaisons possibles (pour des variables de type
# facteur)
penguins |> 
  count(species, island, .drop = FALSE)

# Une autre façon de faire consiste à ajouter les combinaisons possibles
# mais non présentes dans les données à l'aide de la fonction complete()
penguins |> 
  count(species, island) |> 
  complete(species, island,
           fill = list(n = 0))

# Les modalités sont triées selon l'ordre des niveaux du facteur (alphabétique 
# par défaut) :
levels(penguins$species)
levels(penguins$island)

# Calculer manuellement les proportions par groupe
penguins |> 
  count(species, island, .drop = FALSE) |> 
  mutate(prop = n / sum(n),
         .by = species)

# Note : l'argument `.by` permet de grouper les données pour la fonction mutate()
#        Il est également possible d'utiliser la fonction group_by(), mais il 
#        faudra dans ce cas ajouter la fonction ungroup() à la suite pour éviter
#        de conserver une structure interne qui pourrait fausser les calculs suivants

penguins |> 
  count(species, island, .drop = FALSE) |> 
  group_by(species) |> 
  mutate(prop = n / sum(n)) |> 
  ungroup()

# Attention à la lecture : ces proportions sont calculées "par espèce" (chaque
# espèce somme à 1 : « parmi les manchots de l'espèce Adelie, 
# quelle part vit sur chaque île ? »). 

# Calculées "par île", elles répondent à une autre question (« parmi les manchots
# d'une île, quelle part appartiennent à l'espèce Adelie ? »). 

penguins |> 
  count(species, island, .drop = FALSE) |> 
  mutate(prop = n / sum(n),
         .by = island)

### 3.1.3 Visualisation des fréquences ----

# Le graphique de référence pour visualiser les fréquences des observations de
# variables qualitatives est le bar plot.
# (éviter le pie chart, la lecture des différences reposant sur des angles, 
# ce qui est plus compliqué que la comparaison de hauteurs de barres).

penguins |> 
  ggplot(aes(x = species)) +
  geom_bar()

# Par défaut, les classes sont triées par ordre alphabétique. Une bonne pratique
# de visualisation graphique consiste à ordonner les classes par ordre croissant
# (ou décroissant) de fréquence.

# Le package {forcats} (de la suite {tidyverse}) propose des fonctions permettant
# la manipulation des facteurs. Les noms de ces fonctions commencent par 'fct_' : 

penguins |> 
  ggplot(aes(x = fct_infreq(species))) +
  geom_bar() +
  labs(x = "species")

penguins |> 
  ggplot(aes(x = fct_rev(fct_infreq(species)))) +
  geom_bar() +
  labs(x = "species")

# Afficher les effectifs sur les barres (et réduire leur largeur) : 
penguins |> 
  ggplot(aes(x = fct_infreq(species))) +
  geom_bar(width = 0.7) +
  geom_text(aes(label = after_stat(count)), 
            stat = "count", 
            vjust = -0.5  # ajuster l'alignement vertical
            ) +
  labs(x = "species")


# Visualiser les fréquences de combinaisons de variables : 

# 1) Fréquences absolues
penguins |> 
  ggplot(aes(x = fct_infreq(species), fill = island)) +
  geom_bar()

# 2) Fréquences relatives
penguins |> 
  ggplot(aes(x = fct_infreq(species), fill = island)) +
  geom_bar(position = "fill") +
  labs(y = "proportion")

# Le package {scales} permet d'afficher les proportions en %,
# à l'aide de la fonction percent_format() utilisée dans la fonction {ggplot2}
# scale_y_continuous() - qui permet de définir les limites, intervalles et 
# étiquettes de l'axe
penguins |> 
  ggplot(aes(x = fct_infreq(species), fill = island)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = percent_format()) +
  labs(y = "proportion")


## 3.2 Variables quantitatives ----

### 3.2.1 Synthèse ----

# La fonction data_codebook() appliquée sur des variables quantitatives
# affiche pour chacune des variables : le nombre et la proportion de
# données manquantes, l'étendue des valeus et le nombre d'observations

data_codebook(select(penguins, where(is.numeric)))

# La fonction get_summary_stats() du package {rstatix} permet de calculer
# les statistiques descriptives de variables quantitatives :

get_summary_stats(penguins)

# L'argument `type` permet de sélectionner les statistiques descriptives
# à afficher :

get_summary_stats(penguins, type = "common")
get_summary_stats(penguins, type = "robust")
get_summary_stats(penguins, type = "mean_sd") 
get_summary_stats(penguins, type = "five_number")

# Comme pour des variables qualitatives, les variables quantitatives 
# peuvent être agrégées par groupe(s) : 

penguins |> 
  group_by(species) |> 
  get_summary_stats(type = "mean_sd")

# Calcul des statistiques descriptives : 

get_summary_stats(data = select(penguins, body_mass_g))

x <- penguins$body_mass_g

length(x)                # n
min(x)                   # min
max(x)                   # max
range(x)                 # min + max
median(x)                # median
quantile(x)              # quartiles
quantile(x)[2]           # q1
quantile(x)[4]           # q3
IQR(x)                   # iqr (inter-quartile range)
mad(x)                   # mad (mean absolute deviation)
mean(x)                  # mean
sd(x)                    # sd (standard deviation)
sd(x) / sqrt(length(x))  # se (standard error)
sd(x) / mean(x)          # cv (coefficient of variation)
qt(p = 0.975, df = length(x) - 1) * 

# Marge d'erreur de l'intervalle de confiance de la moyenne à 95% (ci)
se <- sd(x) / sqrt(length(x))
t_crit <- qt(p = 0.975, df = length(x) - 1)
se * t_crit

### 3.2.2 Description des variables ----

# La fonction describe_distribution() du package {datawizard} permet d'étudier
# la distribution des variables quantitatives :

describe_distribution(penguins)

# Cette fonction calcule les statistiques descriptives déjà calculées ci-dessus,
# et ajouter deux éléments : 

# - Skewness : décrit la symétrie de la distribution
# - Kurtosis: décrit l'épaisseur des queues de la distribution

# Il s'agit respectivement des moments d'ordre 3 et d'ordre 4 de la distribution.
# Le moment d'ordre k est la moyenne des écarts à la moyenne élevés à la puissance k.
#   - Ordre 1 : moyenne (position de la distribution)
#   - Ordre 2 : variance (dispersion de la distribution)
#   - Ordre 3 : asymétrie ou skewness (déséquilibre entre les deux côtés de la distribution)
#   - Ordre 4 : applatissement ou kurtosis (poids des queues de la distribution)

#### 3.2.2.1 Symétrie de la distribution ----

# skewness ~ 0 ...... distribution symétrique
# skewness < 0 ...... distribution biaisée négativement (queue étalée à gauche)
# skewness > 0 ...... distribution biaisée positivement (queue étalée à droite)

# Une variable avec un fort biais négatif aura une moyenne inférieure à la médiane
# Une variable avec un fort biais positif aura une moyenne supérieure à la médiane

# Il existe différentes méthodes de calcul de la skewness :

x <- penguins$body_mass_g
n <- length(x)

# Type 1 (méthode classique)
sk1 <- (sum((x - mean(x))^3) / n) / (sum((x - mean(x))^2) / n)^1.5

# Type 2 (méthode utilisée dans SAS, SPSS)
sk2 <- sk1 * sqrt(n * (n - 1)) / (n - 2)

# Type 3 (méthode utilisée dans Minitab)
sk3 <- sk1 * ((1 - 1 / n))^1.5

# La fonction skewness() du package {datawiard} utilise par défaut le type 2
sk2 == skewness(penguins$body_mass_g)$Skewness

# Pour préciser le type de calcul :
skewness(penguins$body_mass_g, type = "1")
skewness(penguins$body_mass_g, type = "2")
skewness(penguins$body_mass_g, type = "3")

# Visualisation : 
penguins |> 
  ggplot(aes(x = body_mass_g)) +
  geom_density() +
  geom_vline(xintercept = mean(penguins$body_mass_g),
             color = "red") +
  annotate(geom = "text", x = mean(penguins$body_mass_g), y = 0, 
           label = "Moyenne", color = "red", hjust = -0.1) +
  geom_vline(xintercept = median(penguins$body_mass_g),
             color = "blue") +
  annotate(geom = "text", x = median(penguins$body_mass_g), y = 0, 
           label = "Médiane", color = "blue", hjust = 1.1) +
  labs(title = "Distribution de la masse",
       subtitle = paste0("Skew = ", round(skewness(penguins$body_mass_g), 2)))


#### 3.2.2.2 Forme de la distribution ----

# La kurtosis décrit l'épaisseur des queues la distribution (et non forme plus ou moins applatie du pic).

# Une distribution normale a une valeur de kurtosis ~ 3. 
# On compare généralement une distribution a cette valeur : on parlera alors d'excès de 
# kurtosis (~ 0 dans le cas d'une distribution normale)

# - excès de kurtosis ~ 0 ...... distribution mésokurtique (similaire à une distribution suivant la loi normale)
# - excès de kurtosis > 0 ....... distribution leptokurtique (queues plus épaisses qu'une distribution normale)
# - excès de kurtosis < 0 ....... distribution platykurtique (queues moins épaisses qu'une distribution normale)

# Il existe différentes méthodes de calcul de la kurtosis :

x <- penguins$body_mass_g
n <- length(x)

# Type 1 (méthode classique)
ku1 <- n * sum((x - mean(x))^4) / (sum((x - mean(x))^2)^2) - 3

# Type 2 (méthode utilisée dans SAS, SPSS)
ku2 <- ((n + 1) * ku1 + 6) * (n - 1)/((n - 2) * (n - 3))

# Type 3 (méthode utilisée dans Minitab)
ku3 <- (ku1 + 3) * (1 - 1 / n)^2 - 3

# La fonction kurtosis() du package {datawiard} utilise par défaut le type 2
ku2 == kurtosis(penguins$body_mass_g)$Kurtosis

# Pour préciser le type de calcul :
kurtosis(penguins$body_mass_g, type = "1")
kurtosis(penguins$body_mass_g, type = "2")
kurtosis(penguins$body_mass_g, type = "3")

### 3.2.3 Visualisation de la distribution ----

#### 3.2.3.1 Histogramme ----

# Un histogramme découpe l'étendue des valeurs en classes (bins) et compte les
# observations par classe. 

penguins |> 
  ggplot(aes(x = body_mass_g)) +
  geom_histogram(color = "white", fill = "black")

# Deux arguments permettent de modifier la largeur des classes : 
#   - bins : nombre de classes
#   - binwidth : largueur de chaque classe (exprimée par rapport à l'unité de la variable)

penguins |> 
  ggplot(aes(x = body_mass_g)) +
  geom_histogram(color = "white", fill = "black",
                 bins = 5)

penguins |> 
  ggplot(aes(x = body_mass_g)) +
  geom_histogram(color = "white", fill = "black",
                 binwidth = 100)

# Un nombre de classes trop élevé apportera du bruit, alors qu'un nombre de 
# classes trop faible masquera la forme.

# Visualiser la distribution par espèce :
penguins |> 
  ggplot(aes(x = body_mass_g,
             fill = species)) +
  geom_histogram(position = "dodge")


# A ajouter ----

# Histogrammes ----
# Boxplots ----
# Violin plots ----
# ggdist ----

# Half-Eye Plot (Density + Summary Intervals)

ggplot(penguins, aes(x = body_mass_g)) +
  stat_halfeye(
    fill = "steelblue",
    alpha = 0.7,
    .width = c(0.50, 0.95), # 50% (thick) and 95% (thin) quantile intervals
    point_interval = "median_qi" # Median + quantile interval
  ) +
  labs(title = "UDistribution de la masse", x = "Body mass (g)", y = NULL) +
  theme_minimal()


# Raincloud Plot (Density + Intervals + Raw Data)

ggplot(penguins, aes(x = body_mass_g)) +
  # Top half: smooth density + summary interval
  stat_halfeye(
    adjust = 0.7,       # Bandwidth smoothness
    width = 0.6,
    .width = c(0.66, 0.95),
    justification = -0.2,
    fill = "darkorange",
    alpha = 0.7
  ) +
  # Bottom half: individual observations as dots
  stat_dots(
    side = "left",      # Places dots below the baseline on a horizontal plot
    justification = 1.1,
    binwidth = 0.8,
    color = "gray30"
  ) +
  labs(title = "Raincloud Plot of MPG", x = "Miles per Gallon", y = NULL) +
  theme_minimal()

# Quantile Dotplot (Discretized Distribution)

ggplot(penguins, aes(x = body_mass_g)) +
  stat_dotsinterval(
    quantiles = 20,     # Divides distribution into 20 equal-probability dots
    fill = "seagreen",
    color = "seagreen"
  ) +
  labs(title = "Quantile Dotplot (20 Quantiles)", x = "Miles per Gallon", y = NULL) +
  theme_minimal()

# Calcul de la skewness + kurtosis ----
# qq-plot + interprétation ----
  
ggplot()

# 3. Tests ----

datawizard::describe_distribution(penguins)

ggplot(data = tibble(x = c(200.97 - 4 * 14.02, 200.97 + 4 * 14.02)), aes(x)) +
  stat_function(fun = dnorm, args = list(mean = 200.97, sd = 14.02),
                linewidth = 1, color = "steelblue") +
  geom_density(data = penguins, aes(x = flipper_length_mm))


penguins |> 
  filter(species == "Gentoo") |> 
  datawizard::describe_distribution()

ggplot(data = tibble(x = c(47.57 - 4 * 3.11 , 47.57 + 4 * 3.11)), aes(x)) +
  stat_function(fun = dnorm, args = list(mean = 47.57, sd = 3.11),
                linewidth = 1, color = "steelblue") +
  geom_density(data = filter(penguins, species == "Gentoo"), aes(x = bill_length_mm))


# A replacer dans le script ----

## 3.6 Explorer les distributions et les relations ----

# Nous allons décrire chaque variable, puis voir s'il existe des relations
# entre variables.
# La visualisation des données à l'aide de figures est une étape primordiale
# dans l'exploration des données (ne pas se contenter de statistiques
# descriptives)

### 3.6.1 Variables qualitatives ----

# La fonction count() du package {dplyr} permet de compter les effectifs
# par modalité

penguins |> 
  count(Species)

# Les modalités sont triées par ordre alphabétique.
# L'argument `sort = TRUE` permet de trier par ordre décroissant de fréquence

penguins |> 
  count(Species, sort = TRUE)

# S'il existe des données manquantes dans une variable, elles sont prises en
# compte

penguins |> 
  count(Sex)

# La fonction count() permet de générer une table de contingence sur plusieurs
# variables qualitatives

penguins |> 
  count(Species, Island)

# Seules les combinaisons existantes sont affichées. Pour retourner toutes
# les combinaisons possibles entre les deux variables, on peut utiliser
# la fonction complete() en précisant les variables utilisées.
# Par défaut, une combinaison sans observation affiche un `NA`.

penguins |> 
  count(Species, Island) |> 
  complete(Species, Island)

# Pour remplacer les `NA` par des `0` : 

penguins |> 
  count(Species, Island) |> 
  complete(Species, Island, fill = list(n = 0))

# La visualisation de choix pour des variables qualitatives est un bar plot.
# Nous utilisons le package {ggplot2} et la fonction geom_bar().
# Le principe d'un ggplot consiste à "mapper" des variables sur des éléments
# graphiques, à l'aide de la fonction aes() ("aesthetics").

# Un ggplot se construit par couches successives, à l'aide de l'opérateur `+`,
# placé à la fin d'une ligne.

penguins |> 
  ggplot(aes(x = Species)) +
  geom_bar()

# Par défaut, les modalités sont triées par ordre alphabétique.
# Le package {forcats} (dans la suite {tidyverse}) propose des fonctions de
# manipulation des facteurs, ces fonctions portent des noms commençant par `fct_`

penguins |> 
  ggplot(aes(x = fct_infreq(Species))) +
  geom_bar()

# Nous allons raccourcir les noms des modalités pour simplifier la lecture
# de la figure. Le package {stringr} (suite {tidyverse}) propose des fonctions
# de manipulation des chaînes de caractères. Nous allons simplement conserver
# les noms des espèces (Adelie, Gentoo et Chinstrap).
# Nous créons une nouvelle variable `Species_short` que nous plaçons à la suite
# de la variable d'origine `Species` (par défaut, une nouvelle colonne créée à
# l'aide de la fonction mutate() sera placée à la fin du tableau).

penguins |> 
  mutate(Species_short = word(Species, start = 1, end = 1),
         .after = Species)

# Nous pouvons enchaîner cette étape de manipulation avec un ggplot

penguins |> 
  mutate(Species_short = word(Species, start = 1, end = 1),
         .after = Species) |> 
  ggplot(aes(x = fct_infreq(Species_short))) +
  geom_bar()

# Nous réduisons la largeur des barres

penguins |> 
  mutate(Species_short = word(Species, start = 1, end = 1),
         .after = Species) |> 
  ggplot(aes(x = fct_infreq(Species_short))) +
  geom_bar(width = 0.6)

# Un ggplot peut être stocké dans un objet, ce qui permet de l'exporter (par 
# exemple au format .png) et de le modifier en ajoutant de nouvelles couches.

species_freq <- penguins |> 
  mutate(Species_short = word(Species, start = 1, end = 1),
         .after = Species) |> 
  ggplot(aes(x = fct_infreq(Species_short))) +
  geom_bar(width = 0.6)

species_freq

# Nous ajoutons un titre et modifions les étiquettes des axes

species_freq +
  labs(
    title = "Nombre d'individus par espèce",
    x = "Espèce",
    y = "Nombre d'individus",
    caption = "Données : {palmerpenguins}")

# Nous écrasons l'objet `species_freq` avec cet ajout

species_freq <- species_freq +
  labs(
    title = "Nombre d'individus par espèce",
    x = "Espèce",
    y = "Nombre d'individus",
    caption = "Données : {palmerpenguins}")

species_freq

# Le package {ggplot2} propose plusieurs thèmes :

species_freq +
  theme_classic()

species_freq +
  theme_light()

species_freq +
  theme_minimal()

# Nous utilisons le thème `bw` 

species_freq <- species_freq +
  theme_bw()

species_freq

# Le thème peut être défini pour l'ensemble des figures d'une session :

theme_set(theme_bw())

# Pour exporter une figure, il existe deux façons de faire : 
#   - dans le panneau "Plots", cliquer sur "Export"
#   - en ligne de commande (option à privilégier)

ggsave(
  # Emplacement et nom du fichier (créer un dossier "figs/" dans le répertoire de travail)
  filename = "figs/species_freq.png", 
  # Nom de l'objet à exporter (par défaut, la dernière figure)
  plot = species_freq,
  # Résolution de la figure en pixels
  dpi = 320,
  # Largeur de la figure (320 * 12 = 3840 pixels)
  width = 12,
  # Hauteur de la figure (320 * 6 = 1920 pixels)
  height = 6
)

# Il est recommandé d'exporter les figures de cette façon et de les modifier en 
# fonction du résultat visuel obtenu, plutôt que de se fier à l'aperçu du panneau "Plots".
# Cela évite les mauvaises surprises lors de l'export de plots complexes (taille de la police,
# marges, ...)

# Un bar plot permet de représenter les fréquences d'observations pour des combinaisons de 
# variables qualitatives, en mappant l'une des variables à la couleur de remplissage 
# des barres. Le titre de la légende peut être modifié en conséquence.

penguins |> 
  mutate(Species_short = word(Species, start = 1, end = 1),
         .after = Species) |> 
  ggplot(aes(x = fct_infreq(Species_short),
             fill = Island)) +
  geom_bar(width = 0.6) +
  labs(
    title = "Nombre d'individus par espèce et par île",
    x = "Espèce",
    y = "Nombre d'individus",
    fill = "Île",
    caption = "Données : {palmerpenguins}")

# Par défaut, les fréquences absolues sont représentées.
# Pour représenter les fréquences relatives, on utilise l'argument
# `position` (par défaut, position = "stack")

penguins |> 
  mutate(Species_short = word(Species, start = 1, end = 1),
         .after = Species) |> 
  ggplot(aes(x = fct_infreq(Species_short),
             fill = Island)) +
  geom_bar(width = 0.6,
           position = "fill") +
  labs(
    title = "Proportion d'individus par espèce et par île",
    x = "Espèce",
    y = "Proportion d'individus",
    fill = "Île",
    caption = "Données : {palmerpenguins}")

# Par défaut, l'axe des ordonnées s'étend de 0 à 1.
# Le package {scales} permet d'afficher des pourcentages

penguins |> 
  mutate(Species_short = word(Species, start = 1, end = 1),
         .after = Species) |> 
  ggplot(aes(x = fct_infreq(Species_short),
             fill = Island)) +
  geom_bar(width = 0.6,
           position = "fill") +
  scale_y_continuous(labels = label_percent()) +
  labs(
    title = "Proportion d'individus par espèce et par île",
    x = "Espèce",
    y = "Proportion d'individus",
    fill = "Île",
    caption = "Données : {palmerpenguins}")

### 3.6.2 Variables quantitatives ----

# La fonction summary() permet de calculer les statistiques descriptives
# d'une variable quantitative 

summary(penguins$`Flipper Length (mm)`)

# Le package {rstatix} propose des fonctions permettant de calculer ces
# statistiques descriptives. La fonction get_summary_stats() calcule ces 
# statistiques pour les variables de type numérique.

get_summary_stats(penguins)

# L'argument "type" permet de choisir les statistiques à afficher

get_summary_stats(penguins, type = "mean_sd")
get_summary_stats(penguins, type = "five_number")
get_summary_stats(penguins, type = "robust")

# Plusieurs types de figures existent pour représenter la distribution
# d'une variable quantitative : 

# Histogramme