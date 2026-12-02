# Analyses univariées

# Table des matières ----

# 0. Comment utiliser ce script
# 1. Installer et charger les packages
# 2. Importer les données
# 3. Exploration des variables
#     3.1 Variables qualitatives
#         3.1.1 Synthèse
#         3.1.2 Fréquence des observations
#         3.1.3 Visualisation des fréquences
#     3.2 Variables quantitatives
#         3.2.1 Synthèse : statistiques descriptives
#         3.2.2 Description de la distribution
#         3.2.3 Visualisation de la distribution
# 4. Tests et intervalles de confiance
#     4.1 Normalité d'une distribution
#     4.2 Moyenne d'une variable quantitative
#     4.3 Proportions d'une variable qualitative

# 0. Comment utiliser ce script ----

# Pour exécuter une commande : se placer sur la ligne de la commande et utiliser 
# la combinaison `Ctrl` + `Entrée`, ou cliquer sur `Run`

# Pour exécuter plusieurs lignes : sélectionner les lignes à exécuter et utiliser
# la combinaison `Ctrl` + `Entrée`, ou cliquer sur `Run`

# Pour exécuter l'ensemble du script : utiliser la combinaison 
# `Ctrl` + `Shift` + `Entrée`, ou cliquer sur `Source`

# Pour afficher les différentes sections : cliquer sur l'icône 📄 à droite du script
# (à côté de `Source`)

# Pour replier les sections : `Alt` + `O`

# Pour développer les sections : `Alt` + `Shift` + `O`

# 1. Installer et charger les packages ----

# Décommenter les lignes ci-dessous si besoin et les exécuter pour 
# télécharger les packages nécessaires

# install.packages("tidyverse")
# install.packages("skimr")
# install.packages("datawizard")
# install.packages("rstatix")
# install.packages("palmerpenguins")
# install.packages("ggdist")
# install.packages("patchwork")

# ⌨️ Raccourci clavier pour insérer ou retirer un commentaire : 
#     `Ctrl` + `Shift` + `C`

# Charger les packages :

library(tidyverse)          # manipulation et visualisation des données
library(skimr)              # exploration des données
library(datawizard)         # description des variables
library(rstatix)            # calculs et tests statistiques
library(ggdist)             # visualisation de distributions
library(patchwork)          # assemblage de figures
# library(naniar)             # exploration des données manquantes
# library(arrow)              # exporter des données en conservant les métadonnées
# library(feather)            # exporter des données en conservant les métadonnées

theme_set(theme_bw())       # thème ggplot2

# Palette de couleurs {palmerpenguins}
my_cols <- c("Adelie" = "darkorange",
             "Chinstrap" = "purple",
             "Gentoo" = "cyan4")

# 2. Importer les données ----

# Nous importons les données nettoyées du script `00_exploration_des_donnees.R`
# si le fichier existe ; sinon, nous les nettoyons directement (mêmes opérations).

if (file.exists("data/penguins_clean.rds")) {
  penguins <- readRDS("data/penguins_clean.rds")
} else {
  penguins <- palmerpenguins::penguins |> 
    # transformer la variable `year` en facteur
    mutate(year = factor(year)) |> 
    # supprimer les données manquantes
    drop_na()
}

# ⌨️ Raccourci clavier pour insérer une flèche d'assignation : `Alt` + `-`

# Vérifier les données importées
glimpse(penguins)

# Les 333 manchots constituent un ÉCHANTILLON. Les statistiques calculées 
# (moyenne, écart-type, ...) sont des ESTIMATIONS de paramètres inconnus de la 
# POPULATION (tous les manchots de ces îles). L'analyse univariée comprend :
#   - la statistique descriptive : résumer l'échantillon (section 3)
#   - la statistique inférentielle : quantifier l'incertitude de l'estimation 
#     (intervalles de confiance, tests ; section 4)

# 3. Exploration des variables ----

# La nature de la variable détermine les outils à utiliser : 
#   - qualitative nominale ......... pas d'ordre (espèce, île)
#   - qualitative ordinale ......... modalités ordonnées (ex. : stade de maturité)
#   - quantitative discrète ........ valeurs entières (ex. : nombre d'oeufs)
#   - quantitative continue ........ toute valeur d'un intervalle (masse, longueur)
# Attention : `year` est ici codée en facteur (qualitative), alors qu'il s'agit 
# d'un nombre. Ce choix dépend de l'usage de la variable dans l'analyse.

# La fonction skim() du package {skimr} affiche le détail des variables : 

skim(penguins)

## 3.1 Variables qualitatives ----

### 3.1.1 Synthèse ----

# Le package {datawizard} (de la suite {easystats}) propose des fonctions permettant
# la description des variables.

data_codebook(penguins |> select(where(is.factor)))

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
# d'afficher toutes les combinaisons possibles (pour des variables de type facteur)
penguins |> 
  count(species, island, .drop = FALSE)

# Les modalités sont triées selon l'ordre des niveaux du facteur (alphabétique 
# par défaut) :
levels(penguins$species)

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
# espèce somme à 1 : « parmi les Adelie, quelle part vit sur chaque île ? »). 
# Calculées "par île", elles répondent à une autre question (« parmi les manchots
# d'une île, quelle part est Adelie ? »). Toujours préciser le dénominateur.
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
# (Un véritable diagramme de Pareto ajoute à ce diagramme en barres trié la courbe
# des fréquences cumulées.)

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

# Afficher les effectifs sur les barres : 
penguins |> 
  ggplot(aes(x = fct_infreq(species))) +
  geom_bar() +
  geom_text(aes(label = after_stat(count)), stat = "count", vjust = -0.5) +
  labs(x = "species")

# Visualiser les fréquences de combinaisons de variables : 

# 1) Fréquences absolues
penguins |> 
  ggplot(aes(x = species, fill = island)) +
  geom_bar()

# Barres côte à côte plutôt qu'empilées : facilite la comparaison entre îles
penguins |> 
  ggplot(aes(x = species, fill = island)) +
  geom_bar(position = "dodge")

# 2) Fréquences relatives
penguins |> 
  ggplot(aes(x = species, fill = island)) +
  geom_bar(position = "fill") +
  labs(y = "proportion")

## 3.2 Variables quantitatives ----

### 3.2.1 Synthèse : statistiques descriptives ----

# La fonction get_summary_stats() du package {rstatix} permet de calculer
# les statistiques descriptives de variables quantitatives :

get_summary_stats(penguins)

# L'argument `type` permet de sélectionner les statistiques descriptives
# à afficher :

get_summary_stats(penguins, type = "common")
get_summary_stats(penguins, type = "robust")
get_summary_stats(penguins, type = "mean_sd") 
get_summary_stats(penguins, type = "five_number")

# Statistiques par groupe :
penguins |> 
  group_by(species) |> 
  get_summary_stats(body_mass_g, type = "common")

# Calcul manuel des principales statistiques pour la masse :

x <- penguins$body_mass_g
n <- length(x)

# Mesures de position (tendance centrale)
moyenne <- sum(x) / n
mediane <- median(x)

# Mesures de dispersion
variance <- sum((x - moyenne)^2) / (n - 1)
ecart_type <- sqrt(variance)

all.equal(c(moyenne, variance, ecart_type), c(mean(x), var(x), sd(x)))

# Note : var() et sd() divisent par (n - 1) et non par n (estimateur sans biais de
# la variance de la POPULATION). Pour obtenir l'écart-type "descriptif" de 
# l'échantillon (diviseur n) :
sd(x) * sqrt((n - 1) / n)

# Mesures robustes : peu sensibles aux valeurs extrêmes
quantile(x)                     # quartiles (type 7 par défaut dans R)
IQR(x)                          # écart interquartile = Q3 - Q1
mad(x)                          # écart absolu médian, multiplié par 1.4826 pour être
                                # comparable à l'écart-type d'une loi normale
mad(x, constant = 1)            # écart absolu médian "brut" : median(|x - median(x)|)

# Erreur-type de la moyenne : précision de l'ESTIMATION de la moyenne (elle diminue
# quand n augmente), à ne pas confondre avec l'écart-type (dispersion des individus,
# qui ne dépend pas de n)
ecart_type / sqrt(n)

# Coefficient de variation : dispersion relative (sans unité, pour comparer des
# variables d'échelles différentes, par exemple une masse en g et une longueur en mm)
penguins |> 
  summarise(across(where(is.numeric), \(v) sd(v) / mean(v)))

### 3.2.2 Description de la distribution ----

# La fonction describe_distribution() du package {datawizard} permet d'étudier
# la distribution des variables quantitatives :
describe_distribution(penguins)

# Note : par défaut, skewness() et kurtosis() de {datawizard} utilisent le type "2"
# (définition de SAS et SPSS), d'où de légères différences avec les formules
# "classiques" (type "1") ci-dessous.

#### 3.2.2.1 Symétrie de la distribution ----

# La skewness décrit la symétrie de la distribution :
# - skewness ~ 0 ...... distribution symétrique
# - skewness < 0 ....... distribution biaisée négativement (queue étalée à gauche)
# - skewness > 0 ....... distribution biaisée positivement (queue étalée à droite)

# Une variable avec un fort biais négatif aura généralement une moyenne inférieure
# à la médiane
# Une variable avec un fort biais positif aura généralement une moyenne supérieure
# à la médiane
# (règle empirique, non systématique)

# g1 = (sum((x - mean(x))^3) / n) / (sum((x - mean(x))^2) / n)^1.5
# g2 = g1 * sqrt(n * (n - 1)) / (n - 2)
# g3 = g1 * ((1 - 1 / n))^1.5

x <- penguins$body_mass_g
n <- length(x)

sk1 <- (sum((x - mean(x))^3) / n) / (sum((x - mean(x))^2) / n)^1.5
sk2 <- sk1 * sqrt(n * (n - 1)) / (n - 2)
sk3 <- sk1 * ((1 - 1 / n))^1.5

all.equal(sk1, skewness(penguins$body_mass_g, type = "1")$Skewness)  # méthode classique
all.equal(sk2, skewness(penguins$body_mass_g, type = "2")$Skewness)  # SAS, SPSS
all.equal(sk3, skewness(penguins$body_mass_g, type = "3")$Skewness)  # Minitab

# Exemple : distribution de la variable `body_mass_g`

# Le package {datawizard} propose des fonctions permettant de calculer la skewness
# et la kurtosis (avec leur erreur-type)
datawizard::skewness(penguins$body_mass_g)

# Règle empirique : une skewness est "significativement" différente de 0 si
# |skewness / SE| > 2 environ. Ici, 0.47 / 0.13 ≈ 3.5 : légère asymétrie positive.
sk <- datawizard::skewness(penguins$body_mass_g)
sk$Skewness / sk$SE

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
       subtitle = paste0("Skewness = ", round(skewness(penguins$body_mass_g)$Skewness, 2)),
       x = "Masse (g)", y = "Densité")

#### 3.2.2.2 Forme de la distribution ----

# La kurtosis décrit l'épaisseur des queues de la distribution (et non la forme plus
# ou moins aplatie du pic, contrairement à une interprétation courante).

# Une distribution normale a une valeur de kurtosis = 3. 
# On compare généralement une distribution à cette valeur : on parlera alors d'excès
# de kurtosis (= 0 dans le cas d'une distribution normale)

# - excès de kurtosis ~ 0 ...... distribution mésokurtique (similaire à une distribution suivant la loi normale)
# - excès de kurtosis > 0 ...... distribution leptokurtique (queues plus épaisses qu'une distribution normale)
# - excès de kurtosis < 0 ...... distribution platykurtique (queues moins épaisses qu'une distribution normale)

x <- penguins$body_mass_g
n <- length(x)

ku1 <- n * sum((x - mean(x))^4) / (sum((x - mean(x))^2)^2) - 3
ku2 <- ((n + 1) * ku1 + 6) * (n - 1)/((n - 2) * (n - 3))
ku3 <- (ku1 + 3) * (1 - 1 / n)^2 - 3

all.equal(ku1, kurtosis(penguins$body_mass_g, type = "1")$Kurtosis)  # méthode classique
all.equal(ku2, kurtosis(penguins$body_mass_g, type = "2")$Kurtosis)  # SAS, SPSS
all.equal(ku3, kurtosis(penguins$body_mass_g, type = "3")$Kurtosis)  # Minitab

# Illustration avec trois distributions simulées (centrées-réduites) : 
#   - normale ................. excès de kurtosis = 0
#   - Student (6 ddl) ......... excès de kurtosis > 0 (queues épaisses)
#   - uniforme ................ excès de kurtosis < 0 (pas de queues)

set.seed(42)
simul <- tibble(
  `Normale (excès ~ 0)` = rnorm(5000),
  `Student, 6 ddl (excès > 0)` = rt(5000, df = 6),
  `Uniforme (excès < 0)` = runif(5000)
) |> 
  pivot_longer(everything(), names_to = "distribution", values_to = "valeur") |> 
  mutate(valeur = as.numeric(scale(valeur)),
         .by = distribution,
         distribution = fct_inorder(distribution))

simul |> 
  summarise(skewness = skewness(valeur)$Skewness,
            exces_kurtosis = kurtosis(valeur)$Kurtosis,
            .by = distribution)

# Courbe observée (noir) et loi normale de même moyenne et écart-type (bleu)
simul |> 
  ggplot(aes(valeur)) +
  geom_density(linewidth = 0.8) +
  stat_function(fun = dnorm, color = "steelblue", linewidth = 0.8) +
  facet_wrap(~ distribution) +
  coord_cartesian(xlim = c(-4, 4)) +
  labs(title = "Excès de kurtosis : épaisseur des queues",
       x = "Valeur centrée-réduite", y = "Densité")

# Excès de kurtosis des variables de `penguins` : 
penguins |> 
  summarise(across(where(is.numeric), \(v) kurtosis(v)$Kurtosis)) 

# Toutes les variables ont un excès de kurtosis < 0 (platykurtiques). Comparons la
# distribution observée à la loi normale de même moyenne et écart-type : 

densite_vs_normale <- function(data, variable) {
  v <- data[[variable]]
  ggplot(data, aes(x = .data[[variable]])) +
    geom_density(aes(color = "Observée"), linewidth = 1) +
    stat_function(aes(color = "Loi normale"), fun = dnorm,
                  args = list(mean = mean(v), sd = sd(v)), linewidth = 1) +
    scale_color_manual(values = c("Observée" = "black", "Loi normale" = "steelblue")) +
    labs(subtitle = paste0("Skewness = ", round(skewness(v)$Skewness, 2),
                           " ; excès de kurtosis = ", round(kurtosis(v)$Kurtosis, 2)),
         color = NULL, y = "Densité")
}

densite_vs_normale(penguins, "flipper_length_mm") +
  labs(title = "Longueur des nageoires : distribution observée vs loi normale")

# L'excès de kurtosis négatif ne traduit pas ici des "queues légères" au sens propre,
# mais un mélange de sous-populations : la distribution globale résulte de la
# superposition de trois espèces de tailles différentes.

penguins |> 
  ggplot(aes(x = flipper_length_mm)) +
  geom_density(aes(fill = species), alpha = 0.5) +
  geom_density(linewidth = 1) +
  scale_fill_manual(values = my_cols) +
  labs(title = "Longueur des nageoires : globale (noir) et par espèce",
       x = "Longueur des nageoires (mm)", y = "Densité")

# Au sein de chaque espèce, la distribution est plus proche d'une loi normale :
penguins |> 
  filter(species == "Gentoo") |> 
  describe_distribution(select = "bill_length_mm")

penguins |> 
  filter(species == "Gentoo") |> 
  densite_vs_normale("bill_length_mm") +
  labs(title = "Longueur du bec des Gentoo : distribution observée vs loi normale")

### 3.2.3 Visualisation de la distribution ----

#### 3.2.3.1 Histogramme ----

# L'histogramme découpe l'étendue des valeurs en classes (bins) et compte les
# observations par classe. Son aspect dépend fortement de la largeur des classes :

histo <- function(largeur) {
  penguins |> 
    ggplot(aes(x = body_mass_g)) +
    geom_histogram(binwidth = largeur, boundary = 0, color = "white") +
    labs(title = paste0("Largeur des classes : ", largeur, " g"),
         x = "Masse (g)", y = "Effectif")
}

histo(50) / histo(250) / histo(1000)

# Trop de classes : on voit du bruit ; trop peu : on masque la forme. Toujours tester
# plusieurs largeurs (l'argument `bins` fixe plutôt le nombre de classes).

#### 3.2.3.2 Courbe de densité ----

# La densité (estimée par noyau) lisse l'histogramme. Le paramètre `adjust` règle le
# lissage (valeur élevée = lissage plus fort) :

penguins |> 
  ggplot(aes(x = body_mass_g)) +
  geom_density(adjust = 0.4, color = "firebrick") +
  geom_density(adjust = 1, color = "black") +
  geom_density(adjust = 2, color = "steelblue") +
  labs(title = "Densité : influence du lissage",
       subtitle = "adjust = 0.4 (rouge), 1 (noir, défaut), 2 (bleu)",
       x = "Masse (g)", y = "Densité")

#### 3.2.3.3 Boxplot et valeurs extrêmes ----

# Le boxplot résume cinq statistiques : minimum, Q1, médiane, Q3, maximum, avec
# une règle de détection des valeurs extrêmes : sont représentés individuellement
# les points situés au-delà de 1.5 * IQR des quartiles.

penguins |> 
  ggplot(aes(x = body_mass_g)) +
  geom_boxplot() +
  labs(x = "Masse (g)")

boxplot.stats(penguins$body_mass_g)$stats   # bornes des moustaches, Q1, médiane, Q3 
                                            # (les charnières sont des "hinges" de
                                            # Tukey, proches des quartiles)

# Valeurs extrêmes selon la règle de l'IQR (aucune pour la masse) :
penguins |> 
  identify_outliers(body_mass_g)

# Une valeur "extrême" selon cette règle n'est pas forcément une erreur : il faut
# la vérifier (erreur de saisie ? individu atypique ?) avant de la retirer.

# Les boxplots par groupe permettent de comparer des distributions :
penguins |> 
  ggplot(aes(x = species, y = body_mass_g, fill = species)) +
  geom_boxplot(show.legend = FALSE) +
  scale_fill_manual(values = my_cols) +
  labs(x = "Espèce", y = "Masse (g)")

# Limite : le boxplot ne montre pas la forme de la distribution (bimodalité) ni 
# le nombre d'observations. On peut superposer les observations :
penguins |> 
  ggplot(aes(x = species, y = body_mass_g, fill = species)) +
  geom_boxplot(show.legend = FALSE, outlier.shape = NA, alpha = 0.5) +
  geom_jitter(width = 0.15, alpha = 0.4, show.legend = FALSE) +
  scale_fill_manual(values = my_cols) +
  labs(x = "Espèce", y = "Masse (g)")

#### 3.2.3.4 Violin plot ----

# Le violin plot affiche la densité (symétrique) de part et d'autre d'un axe :
penguins |> 
  ggplot(aes(x = species, y = body_mass_g, fill = species)) +
  geom_violin(show.legend = FALSE) +
  geom_boxplot(width = 0.1, fill = "white", outlier.shape = NA) +
  scale_fill_manual(values = my_cols) +
  labs(x = "Espèce", y = "Masse (g)")

#### 3.2.3.5 QQ-plot ----

# Le QQ-plot (quantile-quantile) compare les quantiles observés aux quantiles
# théoriques d'une loi normale. Si les données suivent une loi normale, les points
# sont alignés sur la droite.

penguins |> 
  ggplot(aes(sample = body_mass_g)) +
  stat_qq() +
  stat_qq_line(color = "steelblue") +
  labs(title = "QQ-plot de la masse",
       x = "Quantiles théoriques (loi normale)", y = "Quantiles observés (g)")

# Interprétation des écarts à la droite (illustrés avec les distributions simulées) : 
#   - courbe en "S" : queues plus épaisses (excès de kurtosis > 0) ou plus légères
#     (excès de kurtosis < 0), selon le sens du "S"
#   - courbe convexe ou concave : asymétrie
#   - points décalés isolés aux extrémités : valeurs extrêmes

simul |> 
  ggplot(aes(sample = valeur)) +
  stat_qq(size = 0.5) +
  stat_qq_line(color = "steelblue") +
  facet_wrap(~ distribution) +
  labs(title = "QQ-plots de distributions simulées",
       x = "Quantiles théoriques", y = "Quantiles observés")

#### 3.2.3.6 Visualisations avec {ggdist} ----

# Le package {ggdist} propose des visualisations combinant distribution et 
# résumés numériques.

# Half-Eye Plot (densité + intervalles de résumé)

ggplot(penguins, aes(x = body_mass_g)) +
  stat_halfeye(
    fill = "steelblue",
    alpha = 0.7,
    .width = c(0.50, 0.95),       # intervalles de 50 % (épais) et 95 % (fin)
    point_interval = "median_qi"  # médiane + intervalle interquantile
  ) +
  labs(title = "Distribution de la masse", x = "Masse (g)", y = NULL) +
  theme_minimal()

# Raincloud Plot (densité + boxplot + observations)

ggplot(penguins, aes(x = body_mass_g)) +
  # Moitié supérieure : densité
  stat_halfeye(
    adjust = 0.7,             # lissage
    width = 0.6,
    .width = 0,               # pas d'intervalle (le boxplot s'en charge)
    justification = -0.2,
    point_colour = NA,
    fill = "darkorange",
    alpha = 0.7
  ) +
  geom_boxplot(width = 0.12, outlier.shape = NA, alpha = 0.5) +
  # Moitié inférieure : observations individuelles sous forme de points
  stat_dots(
    side = "left",            # en dessous de l'axe pour un graphique horizontal
    justification = 1.1,
    binwidth = 100,           # largeur d'un point, en unités de x (ici, en g)
    color = "gray30"
  ) +
  labs(title = "Raincloud plot de la masse", x = "Masse (g)", y = NULL) +
  theme_minimal()

# Raincloud plot par espèce : révèle les sous-populations
ggplot(penguins, aes(x = body_mass_g, y = species, fill = species)) +
  stat_halfeye(adjust = 0.7, width = 0.6, .width = 0, justification = -0.2,
               point_colour = NA, alpha = 0.7, show.legend = FALSE) +
  geom_boxplot(width = 0.12, outlier.shape = NA, alpha = 0.5, show.legend = FALSE) +
  scale_fill_manual(values = my_cols) +
  labs(title = "Raincloud plot de la masse par espèce", x = "Masse (g)", y = NULL) +
  theme_minimal()

# Quantile Dotplot (distribution discrétisée) : chaque point représente la même
# proportion de la distribution (ici, 1/20 = 5 %) ; plus facile à lire que des
# aires pour estimer des probabilités.

ggplot(penguins, aes(x = body_mass_g)) +
  stat_dotsinterval(
    quantiles = 20,           # 20 points d'égale probabilité
    fill = "seagreen",
    color = "seagreen"
  ) +
  labs(title = "Quantile dotplot (20 quantiles)", x = "Masse (g)", y = NULL) +
  theme_minimal()

# 4. Tests et intervalles de confiance ----

## 4.1 Normalité d'une distribution ----

# Pourquoi tester la normalité ? Certaines méthodes (test t, intervalle de confiance
# de Student, régression linéaire) reposent sur une hypothèse de normalité, de la
# variable (test t à un échantillon) ou des résidus (régression, ANOVA).

# Test de Shapiro-Wilk :
#   H0 : la distribution est normale
#   H1 : la distribution n'est pas normale
shapiro.test(penguins$body_mass_g)

# p-value très petite : on rejette H0. Mais la masse est mesurée sur un mélange de
# trois espèces. Par espèce (H0 rejetée de justesse pour les Adelie, pas pour les
# deux autres) : 
penguins |> 
  group_by(species) |> 
  shapiro_test(body_mass_g)

# Limites des tests de normalité : 
#   - grand échantillon : un écart minime (sans conséquence pratique) suffit à rejeter H0
#   - petit échantillon : faible puissance, H0 est rarement rejetée
#   - ne pas conclure "normale" parce que p > 0.05 (absence de preuve ≠ preuve 
#     d'absence)
# => Toujours compléter par une vérification graphique (QQ-plot, densité), et par la
#    taille de l'écart (skewness, kurtosis).

## 4.2 Moyenne d'une variable quantitative ----

# La moyenne de l'échantillon est une estimation de la moyenne de la population (μ).
# Quelle est la précision de cette estimation ?

x <- penguins$body_mass_g
n <- length(x)

# Erreur-type de la moyenne
se <- sd(x) / sqrt(n)

# Intervalle de confiance à 95 % (loi de Student à n - 1 degrés de liberté)
ic_moyenne <- mean(x) + c(-1, 1) * qt(0.975, df = n - 1) * se
ic_moyenne

# Résultat identique avec t.test()
t_test <- t.test(x)
t_test
all.equal(ic_moyenne, as.numeric(t_test$conf.int))

# Interprétation : si l'on répétait l'échantillonnage un grand nombre de fois, 95 %
# des intervalles ainsi construits contiendraient la vraie moyenne μ.
# (on ne dit pas : "il y a 95 % de probabilité que μ soit dans cet intervalle")

# À ne pas confondre avec l'intervalle contenant 95 % des INDIVIDUS : 
quantile(x, c(0.025, 0.975))

### 4.2.1 Test t à un échantillon ----

# Comparaison de la moyenne à une valeur de référence μ0 (par exemple 4000 g) :
#   H0 : μ = μ0
#   H1 : μ != μ0 (test bilatéral)
mu0 <- 4000

t_manuel <- (mean(x) - mu0) / se
p_manuel <- 2 * pt(-abs(t_manuel), df = n - 1)

t.test(x, mu = mu0)

all.equal(unname(t.test(x, mu = mu0)$statistic), t_manuel)
all.equal(t.test(x, mu = mu0)$p.value, p_manuel)

# Taille d'effet (d de Cohen à un échantillon) : écart à la référence en unités
# d'écart-type
(mean(x) - mu0) / sd(x)

# Hypothèses : observations indépendantes, et moyenne de distribution
# approximativement normale (acquise pour n grand grâce au théorème central limite,
# même si la variable n'est pas normale).

# Alternative non paramétrique : test de Wilcoxon (compare la médiane à une valeur)
wilcox.test(x, mu = mu0)

# (un avertissement peut apparaître à cause des ex-aequo : la masse est mesurée
# avec une précision limitée, donc de nombreuses valeurs sont identiques)

### 4.2.2 Intervalle de confiance par bootstrap ----

# Sans hypothèse de normalité : rééchantillonner les données (avec remise) pour 
# simuler la variabilité de la moyenne d'un échantillon à l'autre.

set.seed(123)
moyennes_boot <- replicate(5000, mean(sample(x, size = n, replace = TRUE)))

# Intervalle bootstrap (méthode des percentiles)
quantile(moyennes_boot, c(0.025, 0.975))
ic_moyenne   # à comparer avec l'intervalle de Student

tibble(moyenne = moyennes_boot) |> 
  ggplot(aes(moyenne)) +
  geom_histogram(bins = 40, color = "white") +
  geom_vline(xintercept = quantile(moyennes_boot, c(0.025, 0.975)),
             color = "red", linetype = "dashed") +
  labs(title = "Distribution bootstrap de la moyenne (5000 rééchantillons)",
       subtitle = "Pointillés : intervalle de confiance à 95 % (percentiles)",
       x = "Moyenne de la masse (g)", y = "Effectif")

# L'écart-type de la distribution bootstrap approche l'erreur-type de la moyenne :
sd(moyennes_boot)
se

## 4.3 Proportions d'une variable qualitative ----

# Exemple : proportion de femelles dans la population 
n_femelles <- sum(penguins$sex == "female")
p_chapeau <- n_femelles / n
p_chapeau

# Intervalle de confiance "de Wald" (approximation normale) : 
se_p <- sqrt(p_chapeau * (1 - p_chapeau) / n)
p_chapeau + c(-1, 1) * qnorm(0.975) * se_p

# Cette approximation est peu fiable pour de petits échantillons ou une proportion
# proche de 0 ou 1 (l'intervalle peut sortir de [0, 1]). On préfère : 
#   - l'intervalle exact de Clopper-Pearson (binom.test)
#   - l'intervalle de Wilson (prop.test)

# Test binomial exact (H0 : p = 0.5) et intervalle exact
binom.test(n_femelles, n, p = 0.5)

# Test approché et intervalle de Wilson (sans correction de continuité)
prop.test(n_femelles, n, p = 0.5, correct = FALSE)

# Test du khi-deux d'adéquation : les proportions observées (ici, les 3 espèces)
# diffèrent-elles d'une répartition de référence ?
#   H0 : proportions égales à celles de référence (ici, 1/3 pour chaque espèce)
table(penguins$species)
chisq.test(table(penguins$species), p = rep(1/3, 3))

# Calcul manuel : 
observes <- as.numeric(table(penguins$species))
attendus <- rep(n / 3, 3)
khi2 <- sum((observes - attendus)^2 / attendus)
p_khi2 <- pchisq(khi2, df = 3 - 1, lower.tail = FALSE)
c(khi2 = khi2, p = p_khi2)

# Conditions d'application : effectifs attendus >= 5 dans chaque classe.
# Attention : la répartition de référence doit avoir un sens (ici, 1/3 par espèce est
# arbitraire : l'échantillon n'a pas été constitué pour être équilibré).
# Comme toujours, p < 0.05 indique seulement qu'un écart existe ; il faut regarder
# sa taille (proportions observées).
prop.table(table(penguins$species))
