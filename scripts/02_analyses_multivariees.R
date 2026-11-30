# Analyses multivariées

# Table des matières ----

# 0. Comment utiliser ce script
# 1. Installer et charger les packages
# 2. Importer les données

# Plan :
#   0. Packages et données
#   1. Exploration : structure, valeurs manquantes, corrélations
#   2. Valeurs atypiques multivariées (distance de Mahalanobis)
#   3. ACP (Analyse en Composantes Principales)
#   4. Distances mixtes et PCoA (Gower)
#   5. Classification non supervisée (CAH et k-means)
#   6. Tests multivariés : MANOVA et PERMANOVA
#   7. Analyse discriminante linéaire (LDA)
#   8. AFDM : variables quantitatives ET qualitatives
#   9. Pièges classiques et check-list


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
# install.packages("palmerpenguins")
# install.packages("naniar")
# install.packages("broom")
# install.packages("GGally")
# install.packages("FactoMineR")
# install.packages("factoextra")
# install.packages("cluster")
# install.packages("vegan")
# install.packages("naniar")
# install.packages("rstatix")

# ⌨️ Raccourci clavier pour insérer ou retirer un commentaire : 
#     `Ctrl` + `Shift` + `C`

# Charger les packages :

library(tidyverse)          # manipulation et visualisation des données
library(naniar)             # exploration des données manquantes
library(rstatix)            # calculs et tests statistiques
library(GGally)             # ggpairs : matrice de nuages de points
library(correlation)        # calcul et visualisation des corrélations
library(see)                # visualisation de résultats de tests statistiques
library(FactoMineR)         # ACP
library(factoextra)         # visualisation des résultats d'une ACP
library(recipes)            # définition d'un modèle à l'aide de {tidymodels}

# library(skimr)              # exploration des données
# library(palmerpenguins)     # jeu de données
# library(broom)              # mise en forme "tidy" des sorties de modèles
# library(FactoMineR)         # PCA, FAMD avec variables supplémentaires
# library(factoextra)         # visualisations ggplot2 pour les analyses factorielles
# library(cluster)            # daisy (Gower), silhouette
# library(vegan)              # adonis2 (PERMANOVA), betadisper
# MASS est appelé avec MASS:: car MASS::select masque dplyr::select !

# Définir le thème ggplot
theme_set(theme_bw())

# 2. Importer les données ----

# Nous importons les données nettoyées du script `00_exploration_des_donnees.R`
penguins <- readRDS("data/penguins_clean.rds")

# Si besoin, exécuter le code ci-dessous pour nettoyer les données
penguins <- palmerpenguins::penguins |> 
  # transformer la variable `year` en facteur
  mutate(year = factor(year)) |> 
  # supprimer les données manquantes
  drop_na()

# Vérifier les données importées
glimpse(penguins)

# ⌨️ Raccourci clavier pour insérer une flèche d'assignation : # `Alt` + `-`

# 3. Exploration des données ----

# Les méthodes multivariées classiques ne gèrent pas les données 
# manquantes : il faut soit supprimer celles-ci, soit effectuer leur imputation.
# Nous avons déjà supprimé les données manquantes :

miss_var_summary(penguins)

# Nous calculons la moyenne et l'écart-type pour chaque variable quantitative,
# en fonction de l'espèce : 

penguins |> 
  summarise(
    # nombre d'observations
    n = n(),
    # appliquer des calculs à une sélection de colonnes
    across(
      bill_length_mm:body_mass_g,
      # liste des statistiques à calculer
      list(mean = mean, sd = sd),
      # appliquer le format "variable_fonction" aux noms des nouvelles colonnes
      .names = "{.col}_{.fn}"),
    # grouper les calculs par la variable `species`
    .by = species)

# Le package {rstatix} propose des fonctions utiles pour des calculs et 
# tests statistiques, ces fonctions pouvant être utilisées dans des pipes :

penguins |> 
  group_by(species) |> 
  rstatix::get_summary_stats(type = "mean_sd")

# La fonction get_summary_stats() s'applique par défaut aux variables
# quantitatives d'un tableau.

# Les écarts-types et les unités (g vs. mm) diffèrent entre les variables : il faudra
# standardiser les variables (centrer-réduire) pour l'ACP.

# 4. Covariance et variance ----

## 4.1 Calcul de la covariance ----

# La covariance mesure comment deux variables varient l'une par rapport à l'autre.

# cov(X, Y) = Σ (xi - x̄)(yi - ȳ) / (n - 1)
#   > 0 : quand X est au-dessus de sa moyenne, Y l'est en général aussi
#   < 0 : relation inverse
#   ≈ 0 : pas de relation LINÉAIRE

# Exemple : covariance de `flipper_length_mm` et `body_mass_g`
x <- penguins$flipper_length_mm
y <- penguins$body_mass_g  
n <- length(x)

cov_manuel <- sum((x - mean(x)) * (y - mean(y))) / (n - 1)
cov_manuel

# Calcul de la covariance à l'aide de la fonction cov()
cov(x, y)

# Les deux valeurs sont-elles strictement égales ?
all.equal(cov_manuel, cov(x, y))

# La variance est un cas particulier : var(X) = cov(X, X)
var(x)
cov(x, x)

## 4.2 Visualisation ----

# A partir d'un scatter plot, imaginer quatre quadrants, les axes étant 
# définis par les moyennes des deux variables.

# Chaque point du scatter plot contribue par le signe du produit
# (xi - x̄)(yi - ȳ) :

#   - covariance positive quand x et y varient dans la même direction
#   - covariance négative quand x et y varient dans des directions opposées

ggplot() +
  geom_segment(aes(x = -2, xend = 2, y = 0, yend = 0)) +
  geom_segment(aes(x = 0, xend = 0, y = -2, yend = 2)) +
  annotate(geom = "text", x = 1.5, y = 1.5, label = "I") +
  annotate(geom = "text", x = 1, y = 1, label = "(+, +)") +
  annotate(geom = "text", x = -1.5, y = 1.5, label = "II") +
  annotate(geom = "text", x = -1, y = 1, label = "(-, +)") +
  annotate(geom = "text", x = -1.5, y = -1.5, label = "III") +
  annotate(geom = "text", x = -1, y = -1, label = "(-, -)") +
  annotate(geom = "text", x = 1.5, y = -1.5, label = "IV") +
  annotate(geom = "text", x = 1, y = -1, label = "(+, -)") +
  labs(x = "x", y = "y")

# Visualisation de la covariance de `flipper_length_mm` et `body_mass_g`

penguins |> 
  mutate(flipper_length_mm_diff = flipper_length_mm - mean(flipper_length_mm),
         body_mass_g_diff = body_mass_g - mean(body_mass_g),
         sign = case_when(flipper_length_mm_diff * body_mass_g_diff > 0 ~ "positive",
                          .default = "negative")
  ) |> 
  ggplot(aes(x = flipper_length_mm, y = body_mass_g,
             color = sign)) +
  geom_point(show.legend = FALSE) +
  geom_hline(yintercept = mean(penguins$body_mass_g), linewidth = 0.5, linetype = "dotted") +
  geom_vline(xintercept = mean(penguins$flipper_length_mm), linewidth = 0.5, linetype = "dotted") +
  labs(title = "Covariance entre la longueur des nageoires et la masse",
       subtitle = "Contribution de chaque observation à la covariance",
       caption = "Les moyennes sont indiquées par les traits pointillés")

## 4.3 Matrice de variance-covariance ----

# Appliquée à un data.frame, la fonction cov() génère une matrice de
# variance-covariance : 

#   - variance d'une variable sur la diagonale
#   - covariance entre deux variables dans les autres cellules

penguins |> 
  # Sélectionner les variables numériques
  select(where(is.numeric)) |> 
  # Matrice de variance-covariance
  cov()

# La valeur de la covariance dépend des unités des variables : 

cov(x, y)       # longueur des nageoires en mm ; masse en g
cov(x/10, y)    # longueur des nageoires en cm ; masse en g  
cov(x, y/1000)  # longueur des nageoires en mm ; masse en kg

# La corrélation permet de s'affranchir des unités des variables.

# 5. Corrélation ----

## 5.1 Calcul de la corrélation ----

# Coefficient de corrélation de Pearson : 
#   - se situe entre -1 et 1
#   - le signe indique la direction de la corrélation
#   - une valeur absolue proche de 1 indique une très forte corrélation
#   - une valeur proche de 0 indique l'absence de corrélation

# r = cov(X, Y) / (sd(X) * sd(Y))

r_manuel <- cov(x, y) / (sd(x) * sd(y))

# Calcul de la corrélation à l'aide de la fonction cor()
cor(x, y, method = "pearson")  # Pearson par défaut

# Les deux valeurs sont-elles strictement égales ?
all.equal(r_manuel, cor(x, y))

# La corrélation est la covariance des variables centrées-réduites : 
cov(scale(x), scale(y))

## 5.2 Visualisation ----

penguins |> 
  ggplot() +
  geom_point(aes(x = scale(flipper_length_mm),
                 y = scale(body_mass_g)),
             color = "grey90") +
  geom_abline(slope = r_manuel) +
  annotate(geom = "segment", x = 0, xend = 1, y = 0, yend = 0,
           color = "red") +
  annotate(geom = "text", x = 0.5, y = -0.2, label = "1",
           color = "red", size = 6) +
  annotate(geom = "segment", x = 1, xend = 1, y = 0, yend = r_manuel,
           color = "red") +
  annotate(geom = "text", x = 1, y = 0.5, label = paste0("r = ", round(r_manuel, 2)),
           color = "red", size = 6, hjust = -0.1) +
  labs(title = "Corrélation (variables centrées-réduites)",
       x = "Flipper length (mm)",
       y = "Body mass (g)")

## 5.3 Test d'hypothèse du coefficient de corrélation ----

### 5.3.1 Formulation du test ----

# On teste le coefficient de corrélation de la population, noté rho.
# On estime rho par le coefficient observé r sur l'échantillon

# H0 : rho = 0 (pas de relation linéaire entre les deux variables)
# H1 : rho != 0 (test bilatéral), rho < 0 ou rho > 0 (test unilatéral)

# Sous l'hypothèse nulle H0, t suit une loi de Student à n-2 degrés de liberté

### 5.3.2 Calcul de la statistique de test ----

# La statistique de test est définie par :
# t = r * sqrt(n - 2) / sqrt(1 - r^2)

t_manuel <- r_manuel * sqrt(n - 2) / sqrt(1 - r_manuel^2)

### 5.3.3 Calcul de la p-value ----

# Calcul de la p-value associée (probabilité sous H0 d'observer une valeur
# au moins aussi extrême) : 

# q = -abs(t_manuel) ..... calcul de l'aire sous la courbe à gauche
# df = n - 2 ............. degrés de libertés de la distribution t
# on multiplie la valeur obtenue par 2 pour compter les deux queues (test bilatéral)

p_manuel <- 2 * pt(-abs(t_manuel), df = n - 2)

### 5.3.4 Calcul de l'intervalle de confiance de r ----

# La distribution de r n'est pas symétrique (elle est bornée entre -1 et 1).
# On ne peut donc pas utiliser la formule r +/- t * erreur type.

# On doit passer par la transformation de Fisher, qui rend la distribution 
# approximativement normale :

# 1) Transformation de Fisher
# z = 0.5 * log((1 + r) / (1 - r)) = arctanh(r)

z <- 0.5 * log((1 + r_manuel) / (1 - r_manuel))

all.equal(z, atanh(r_manuel))

# 2) Erreur-type de z (indépendante de rho)
se <- 1 / sqrt(n - 3)

# 3) Intervalle de confiance sur z
z_inf <- z - qnorm(p = 1 - (0.05 / 2)) * se
z_sup <- z + qnorm(p = 1 - (0.05 / 2)) * se

# 4) Retour à l'échelle de r avec la transformation inverse
r_lower <- tanh(z_inf)
r_upper <- tanh(z_sup)

### 5.3.5 Visualisation du résultat ----

ggplot(data = tibble(x = c(-35, 35)), aes(x)) +
  stat_function(fun = dt, args = list(df = n - 2)) +
  geom_rect(aes(xmin = -Inf, xmax = -t_manuel, ymin = 0, ymax = Inf),
            fill = "red", alpha = 0.2)  +
  geom_rect(aes(xmin = t_manuel, xmax = Inf, ymin = 0, ymax = Inf),
            fill = "red", alpha = 0.2)  +
  geom_vline(xintercept = c(-t_manuel, t_manuel),
             color = "red", linewidth = 0.6, linetype = "dashed") +
  labs(title = "Test d'hypothèse du coefficient de corrélation",
       subtitle = paste0("t = ", round(t_manuel, 2), " - pval = ", signif(p_manuel, 2)))

### 5.3.6 cor.test() ----

# Le test d'hypothèse du coefficient de corrélation peut se faire à l'aide
# de la fonction cor.test()

cor_test <- cor.test(x, y)
cor_test

# Les valeurs affichées sont-elles les mêmes que celles que nous avons calculées ?
# Nous utilisons dans certains cas la fonction unname() - quand il s'agit d'un vecteur nommé

all.equal(unname(cor_test$estimate), r_manuel)
all.equal(unname(cor_test$statistic), t_manuel)
all.equal(cor_test$p.value, p_manuel)
all.equal(cor_test$conf.int[1], r_lower)
all.equal(cor_test$conf.int[2], r_upper)

### 5.2.7 Visualisation des corrélations deux à deux ----

# Proposée dans le package {GGally}, la fonction ggpairs() permet 
# de visualiser :
#     - un density plot pour chaque variable quantitative
#     - pour chaque paire de variables quantitatives : 
#         - un scatter plot
#         - la corrélation

penguins |> 
  select(where(is.numeric)) |> 
  ggpairs()

# L'ajout d'une variable qualitative permet d'afficher :
#     - un bar plot pour chaque variable qualitative (facteur)
#     - un histogramme représentant la distribution de chaque variable quantitative
#       avec une séparation par classe présente dans la variable qualitative
#     - un boxplot, un histogramme et un density plot pour chaque variable qualitative
#     - pour chaque combinaison de deux variables : 
#         - un density plot
#         - la corrélation globale
#         - la corrélation par classe (en mappant la couleur à une variable)

penguins |> 
  # sélectionner les variables : `species` + variables quantitatives
  select(species, ends_with("mm"), body_mass_g) |> 
  # colorer la figure par la variable `species`
  ggpairs(aes(color = species)) +
  # appliquer une palette spécifique au contour (y compris les points)
  scale_color_manual(values = c("darkorange", "purple", "cyan4")) +
  # appliquer une palette spécifique à l'intérieur
  scale_fill_manual(values = c("darkorange", "purple", "cyan4"))


# Nous pouvons noter :
#     - une forte corrélation entre `body_mass_g` et `flipper_length_mm`
#     - des cas de figures où la corrélation globale est de signe différent
#       de la corrélation par espèce (on parle de "paradoxe de Simpson") : 
#         - `bill_length_mm` vs. `bill_depth_mm`
#         - `bill_depth_mm` vs. `flipper_length_mm`
#         - `bill_depth_mm` vs. `body_mass_g`



### 5.2.8 Matrice de corrélations ----

# {easystats} propose des packages pour les analyses statistiques : 
#     - {correlation} : analyses de corrélation
#     - {datawizard}  : exploration et préparation des données
#     - {effectsize}  : calcul de taille d'effet
#     - {performance} : évaluation d'un modèle
#     - {report}      : générer un rapport d'analyse
#     - ....

cor_table <- correlation::correlation(penguins)
cor_table

# Comparons avec les valeurs obtenues plus haut : 

cor_verif <- cor_table |> 
  filter(Parameter1 == "flipper_length_mm",
         Parameter2 == "body_mass_g")

cor_verif$r == r_manuel
cor_verif$t == t_manuel
cor_verif$p == p_manuel       # correlation() applique une correction au calcul de la p-value
cor_verif$CI_low == r_lower
cor_verif$CI_high == r_upper

# Par défaut, correlation() applique la correction de Holm au calcul de la p-value, et propose
# également les corrections suivantes : 
#   - "hochberg" ... Hochberg
#   - "hommel" ..... Hommel
#   - "bonferroni" .. Bonferroni
#   - "BH" .......... Benjamini-Hochberg
#   - "BY" .......... Benjamini-Yekutieli
#   - "fdr" ......... False Discovery Rate
#   - "somers" ...... Somers

# Pour retrouver les mêmes valeurs que celles calculées manuellement, nous
# utilisons l'argument `p_adjust = "none"` : 

correlation(penguins, p_adjust = "none")$p[6] == p_manuel

# L'ajustement selon Holm s'effectue de la manière suivante : 
# 1) Trier les p-values par ordre croissant de p_i à p_m
# 2) Multiplier la i-ième p-value par (m-i+1) : la plus petite par m, la suivante par m-1, ...
# 3) Imposer la monotonie : chaque p-value ajustée doit être supérieure ou égale à la précédente (maximum cumulé)
# 4) On plafonne à 1

iter <- tibble(var1 = penguins |> 
                 select(where(is.numeric)) |> 
                 names()
) |>
  mutate(var2 = var1) |> 
  complete(var1, var2) |> 
  filter_out(var1 == var2) |> 
  mutate(key1 = pmin(var1, var2),
         key2 = pmax(var1, var2)) |> 
  distinct(key1, key2, .keep_all = TRUE) |> 
  select(var1, var2)

p_values <- numeric(length = nrow(iter))

for (i in 1:nrow(iter)) {
  p_values[i] <- cor.test(penguins[[iter$var1[i]]], penguins[[iter$var2[i]]])$p.value
}

p_res <- iter |> 
  mutate(p = p_values) |> 
  arrange(p) |> 
  mutate(factor = seq(n(), 1),
         product = factor * p,
         p_holm = cummax(product))

all.equal(sort(cor_table$p), p_res$p_holm)

### 5.2.9 Heatmap des coefficients de corrélation ----

# Le package {see}, de la suite {easystats}, propose des fonctions 
# de visualisation :

cor_table |> 
  summary(redundant = FALSE) |> 
  plot() +
  theme_blackboard()


## 5.4 Les pièges de la corrélation ----

### 5.4.1 Le quartet d'Anscombe ----

# Ce jeu de données contient 4 paires de variables x,y ayant
# des statistiques descriptives et des coefficients de corrélation
# quasi identiques :

anscombe_long <- datasets::anscombe |> 
  pivot_longer(everything(), 
               names_to = c(".value", "jeu"),
               names_pattern = "(.)(.)") 

anscombe_long |> 
  summarise(moy_x = mean(x), 
            moy_y = mean(y), 
            r = cor(x, y),
            .by = jeu)

# La visualisation de ces paires de variables montrent des 
# données bien différentes ! 

anscombe_long |> 
  ggplot(aes(x, y)) +
  geom_point() +
  # geom_smooth(method = "lm", se = FALSE) +
  facet_wrap(~jeu)

# Ceci illustre l'importance fondamentale de ne pas se contenter de
# statistiques descriptives, et de visualiser les données.

### 5.4.2 Relation parfaite mais non linéaire ----

set.seed(42)
non_lineaire <- tibble(x = runif(200, -3, 3), y = x^2)

non_lineaire |> 
  ggplot(aes(x, y)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE)

correlation(non_lineaire)  # r ~ 0 alors que y est fonction de x

### 5.4.3 Paradoxe de Simpson ----

# La corrélation entre `bill_length_mm` et `bill_depth_mm` est globalement
# négative ...

penguins |> 
  select(starts_with("bill")) |> 
  correlation()

# Mais devient positive si on la calcule pour chaque espèce !

penguins |> 
  group_by(species) |> 
  correlation(select = "bill_length_mm", select2 = "bill_depth_mm")

# Visualisation de ce paradoxe :

# Palette de couleurs {palmerpenguins}
my_cols <- c("Adelie" = "darkorange",
             "Chinstrap" = "purple",
             "Gentoo" = "cyan4")

penguins |> 
  ggplot(aes(x = bill_length_mm, y = bill_depth_mm)) +
  geom_point(aes(color = species)) +
  scale_color_manual(values = my_cols) +
  # corrélation globale négative
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  # corrélation positive par espèce
  geom_smooth(aes(color = species), method = "lm", se = FALSE,
              show.legend = FALSE) +
  labs(title = "Paradoxe de Simpson",
       subtitle = "Négatif globalement, positif au sein de chaque espèce")

# Une corrélation peut être due à une variable de confusion.
# La régression multiple est l'outil pour "contrôler" ce genre d'effet.

# 6. Analyse en Composantes Principales (ACP) ----

# L'objectif d'une ACP est de résumer p variables corrélées par q (< p) axes
# non corrélés (on parle de composantes principales) qui maximisent la variance
# projetée.

## 6.1 ACP à l'aide du package {FactoMineR} ----

### 6.1.1 Réalisation de l'ACP ----

pca_res <- PCA(select(peng, where(is.numeric)))

# par défaut, PCA() centre et réduit les variables numériques
# l'argument `scale.unit = FALSE` permet de conserver les variables telles quelles

# Afficher les résultats de l'ACP
summary(pca_res)

### 6.1.2 Valeurs propres et choix du nombre d'axes ----

# Afficher les valeurs propres
pca_res$eig

# Pour chacune des compososantes calculées : 
#   - valeur propre (eigenvalue) : variance (inertie) portée par la composante (l'axe)
#   - pourcentage de variance portée par la composante (percentage of variance)
#   - pourcentage cumulé de variance

# La somme des valeurs propres, ici 4, équivaut au nombre de composantes
sum(pca_res$eig[,1])

# Visualisation des valeurs propres à l'aide du package {factoextra}
# L'argument `addlabels = TRUE` permet d'afficher les valeurs
fviz_eig(pca_res, addlabels = TRUE)

# Critère de Kaiser : on retient les axes ayant des valeurs propres > 1 (ici,
# seulement l'axe 1).
# En pratique on conserve les axes 1 et 2, qui expliquent environ 88% de 
# l'information.

factoextra::fviz_screeplot(pca_res, addlabels = TRUE)

### 6.1.3 Résultats pour les variables ----

pca_res$var$coord    # coordonnées des variables sur les composantes
pca_res$var$cor      # corrélations-axes (identiques aux coordonnées pour des variables réduites)
pca_res$var$cos2     # qualité de représentation
pca_res$var$contrib  # contribution de la variable dans la composante (en %)

# Interprétation : 
# Axe 1 : flipper_length_mm (~ 0.95), body_mass_g (~ 0.91) et bill_length_mm (~ 0.75)
#         sont positifs (vers la droite), bill_depth_mm (~ -0.66) est négatif (vers la gauche)
#         -> axe "taille"

# Axe 2 : dominé largement par bill_depth_mm (~ 0.70) et bill_length_mm (~ 0.52)
#         -> axe "bec"

# cos² = carré de la coordonnée (et de la corrélation pour des variables réduites),
# représente la part de la variance de la variable expliquée par l'axe.
# La somme des cos² sur tous les axes vaut 1

sum(pca_res$var$cos2[1,])
sum(pca_res$var$cos2[2,])
sum(pca_res$var$cos2[3,])
sum(pca_res$var$cos2[4,])

# contrib = 100 * cos² / eigenvalue
all.equal(100 * pca_res$var$cos2[1, ] / pca_res$eig[, 1], pca_res$var$contrib[1,])

# part de l'axe construite par la variable (en %), indique quelles variables 
# contribuent à chaque axe
# La somme des contributions de chaque variable sur tous les axes vaut 100

sum(pca_res$var$contrib[1,])
sum(pca_res$var$contrib[2,])
sum(pca_res$var$contrib[3,])
sum(pca_res$var$contrib[4,])

# Le cercle des corrélations montre chaque variable comme une flèche.
# Plus la flèche est longue (proche du cercle de rayon 1), mieux la variable
# est représentée.
# Deux flèches proches indiquent des variables corrélées positivement,
# des flèches opposées une corrélation négative, et des flèches à angle droit
# une absence de corrélation.
# Ici, nageoire et masse sont très proche, ce qui correspond à leur corrélation
# d'environ 0.87.
# La profondeur du bec est opposée à la nageoire.

fviz_pca_var(pca_res, col.var = "cos2",
             gradient.cols = c("blue", "orange", "red"), repel = TRUE)
fviz_contrib(pca_res, choice = "var", axes = 1)
fviz_contrib(pca_res, choice = "var", axes = 2)
fviz_cos2(pca_res, choice = "var", axes = 1:2)

### 6.1.4 Résultats pour les individus ----

head(pca_res$ind$coord)    # coordonnées (scores)
head(pca_res$ind$cos2)     # qualité de représentation
head(pca_res$ind$contrib)  # contributions (%)
head(pca_res$ind$dist)     # distance à l'origine

# coord : position de chaque individu sur les axes
# cos2 : proximité de l'individu à l'axe, c'est-à-dire quelle part de son 
#        écart au centre est bien capturée. S'il est faible, ne pas 
#        interpréter la position de l'individu.
# contrib : part de l'individu dans la construction de l'axe. Un individu
#           très éloigné du centre pèse beaucoup.

fviz_pca_ind(pca_res, col.ind = "cos2", repel = TRUE,
             gradient.cols = c("blue", "orange", "red"))
fviz_pca_ind(pca_res, geom.ind = "point", col.ind = peng$species,
             addEllipses = TRUE, legend.title = "Espèce")
fviz_pca_biplot(pca_res, geom.ind = "point", col.ind = peng$species,
                col.var = "black", repel = TRUE)

# Le nuage colorié par espèce montre trois groupes. Les Gentoo sont à droite
# sur l'axe 1, car ils sont plus gros avec de longues nageoires. Les Adelie et 
# Chinstrap sont à gauche et se séparent surtout sur l'axe 2 : le bec des 
# Chinstrap est plus long, celui des Adelie plus profond.

### 6.1.5 Description automatique des axes ----

dimdesc(pca_res, axes = 1:2)

## 6.2 ACP "manuelle" ----

### 6.2.1 Centrer et réduire les variables ----

X <- as.matrix(penguins[, 3:6])
n <- nrow(X)
p <- ncol(X)

moy <- colMeans(X)
sd_n <- sqrt(colMeans((sweep(X, 2, moy))^2))   # écart-type diviseur n
Z <- sweep(sweep(X, 2, moy), 2, sd_n, "/")

### 6.2.2 Matrice de corrélation ----

# Matrice p x p symétrique, avec des 1 en diagonale
R <- t(Z) %*% Z / n
round(R, 3)  # identique à cor(X)

### 6.2.3 Diagonalisation ----

# On cherche les valeurs propres lambda_k et les vecteur propres u_k (de norme 1) tels que
# R u_k = lambda_k u_k

# Le polynôme caractéristique det(R - lambda I) = 0 donne les lambda.
# Ensuite on résout (R - lambda_k I)u_k = 0 et on normalise.
e <- eigen(R)
lambda <- e$values      # valeurs propres
U <- e$vectors          # vecteurs propres
sum(lambda)             # = 4 (trace de R)
lambda / p * 100        # % de variance
cumsum(lambda / p * 100)

# Contrôle : la trace de R vaut p, et les vecteurs propres sont orthonormés
# (t(U) %*% U donne l'identité).
# Les signes des axes sont arbitraires, donc FactoMineR peut afficher un vecteur
# à l'opposé du nôtre.

### 6.2.4 Coordonnées des variables ----

coord_var <- sweep(U, 2, sqrt(lambda), "*")
cor_var <- cor(Z, Z %*% U)    # vérification : mêmes valeurs

# Démonstration : la coordonnée de l'individu sur l'axe k est F_k = 2 u_k, de
# variance lambda_k. La corrélation entre z_j et F_k vaut u_jk sqrt(lambda_k)

### 6.2.5 cos² et contributions des variables ----

cos2_var <- coord_var^2
contrib_var <- sweep(cos2_var, 2, lambda, "/") * 100
colSums(contrib_var)  # = 100 pour chaque axe
rowSums(cos2_var)     # = 1 pour chaque variable

### 6.2.6 Coordonnées des individus ----

F <- Z %*% U
colMeans(F)   # ~ 0
colMeans(F^2) # = lambda

### 6.2.7 cos² et contributions des individus ----

d2 <- rowSums(Z^2)
cos2_ind <- F^2 / d2
contrib_ind <- sweep(F^2 / n, 2, lambda, "/") * 100
colSums(contrib_ind)    # = 100

### 6.2.8 Vérification par rapport à FactoMineR ----

all.equal(abs(unname(coord_var)), abs(unname(pca_res$var$coord)), check.attributes = FALSE)
all.equal(abs(unname(F)), abs(unname(pca_res$ind$coord)), check.attributes = FALSE)
all.equal(unname(lambda), unname(pca_res$eig[, 1]))