# Analyses multivariées

# Table des matières ----

# 0. Comment utiliser ce script
# 1. Installer et charger les packages
# 2. Importer les données
# 3. Exploration des données
# 4. Covariance et variance
# 5. Corrélation
#     5.1 Calcul de la corrélation
#     5.2 Visualisation
#     5.3 Test d'hypothèse du coefficient de corrélation
#     5.4 Visualisation des corrélations deux à deux
#     5.5 Matrice de corrélations
#     5.6 Heatmap des coefficients de corrélation
#     5.7 Les pièges de la corrélation
# 6. Valeurs atypiques multivariées (distance de Mahalanobis)
# 7. Analyse en Composantes Principales (ACP)
# 8. Distances mixtes et PCoA (Gower)
# 9. Classification non supervisée (CAH et k-means)
# 10. Tests multivariés : MANOVA et PERMANOVA
# 11. Analyse discriminante linéaire (LDA)
# 12. AFDM : variables quantitatives ET qualitatives
# 13. Pièges classiques et check-list

# Fil conducteur : quelles méthodes pour quelle question ?
#   - Explorer / résumer des variables quantitatives corrélées ........ ACP (7)
#   - Idem, avec des variables quantitatives ET qualitatives .......... AFDM (12), PCoA (8)
#   - Regrouper des individus sans connaître les groupes .............. classification (9)
#   - Tester si des groupes connus diffèrent ......................... MANOVA, PERMANOVA (10)
#   - Séparer / prédire des groupes connus ........................... LDA (11)
#   - Repérer des individus atypiques ................................ Mahalanobis (6)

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
# install.packages("easystats")   # installe notamment {correlation} et {see}
# install.packages("FactoMineR")
# install.packages("factoextra")
# install.packages("cluster")
# install.packages("vegan")
# install.packages("MASS")        # déjà installé avec R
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
library(FactoMineR)         # ACP, AFDM
library(factoextra)         # visualisation des résultats d'une ACP
library(cluster)            # daisy (distance de Gower), silhouette
library(vegan)              # adonis2 (PERMANOVA), betadisper

# library(skimr)              # exploration des données
# library(palmerpenguins)     # jeu de données
# library(broom)              # mise en forme "tidy" des sorties de modèles
# MASS est appelé avec MASS:: (sans library()) car MASS::select masque dplyr::select !

# Définir le thème ggplot
theme_set(theme_bw())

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

# Vérifier les données importées
glimpse(penguins)

# ⌨️ Raccourci clavier pour insérer une flèche d'assignation : `Alt` + `-`

# 3. Exploration des données ----

# Les méthodes multivariées classiques ne gèrent pas les données 
# manquantes : il faut soit supprimer celles-ci, soit effectuer leur imputation.
# (Supprimer les lignes incomplètes n'est pas anodin : si les données manquantes ne
# le sont pas "au hasard", cela peut biaiser les résultats.)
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

# Remarque : les sections 4 et 5 (covariance, corrélation) sont développées plus en
# détail dans le script `03b_regression_lineaire_simple.R`. Elles sont rappelées ici
# car la matrice de corrélation est le point de départ de l'ACP.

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

# Les deux valeurs sont-elles égales (à la précision machine près) ?
# (all.equal() teste l'égalité à une tolérance près ; `==` compare bit à bit et peut
# échouer à cause des arrondis : essayer 0.1 + 0.2 == 0.3)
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
#   - une valeur proche de 0 indique l'absence de relation LINÉAIRE

# r = cov(X, Y) / (sd(X) * sd(Y))

r_manuel <- cov(x, y) / (sd(x) * sd(y))

# Calcul de la corrélation à l'aide de la fonction cor()
cor(x, y, method = "pearson")  # Pearson par défaut

# Les deux valeurs sont-elles égales (à la précision machine près) ?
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
  coord_fixed() +
  labs(title = "Corrélation (variables centrées-réduites)",
       subtitle = "Pente de la droite = r (les deux axes ont la même échelle)",
       x = "Longueur des nageoires (centrée-réduite)",
       y = "Masse (centrée-réduite)")

## 5.3 Test d'hypothèse du coefficient de corrélation ----

### 5.3.1 Formulation du test ----

# On teste le coefficient de corrélation de la population, noté rho.
# On estime rho par le coefficient observé r sur l'échantillon

# H0 : rho = 0 (pas de relation linéaire entre les deux variables)
# H1 : rho != 0 (test bilatéral), rho < 0 ou rho > 0 (test unilatéral)

# Sous l'hypothèse nulle H0, t suit une loi de Student à n-2 degrés de liberté
# (exactement si (X, Y) suit une loi normale bivariée ; approximativement pour de
# grands échantillons)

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

# Zones de rejet de H0 au seuil de 5 % (bilatéral) : |t| > t_crit
t_crit <- qt(0.975, df = n - 2)

ggplot(data = tibble(x = c(-5, 5)), aes(x)) +
  stat_function(fun = dt, args = list(df = n - 2)) +
  stat_function(fun = dt, args = list(df = n - 2), geom = "area",
                xlim = c(-5, -t_crit), fill = "red", alpha = 0.3) +
  stat_function(fun = dt, args = list(df = n - 2), geom = "area",
                xlim = c(t_crit, 5), fill = "red", alpha = 0.3) +
  geom_vline(xintercept = c(-t_crit, t_crit), color = "red", linetype = "dashed") +
  # La statistique observée sort du graphique
  annotate("segment", x = 3.5, xend = 5, y = 0.2, yend = 0.2,
           arrow = arrow(length = unit(0.2, "cm")), color = "blue") +
  annotate("text", x = 5, y = 0.22, hjust = 1, color = "blue",
           label = paste0("t observé = ", round(t_manuel, 1))) +
  labs(title = "Test d'hypothèse du coefficient de corrélation",
       subtitle = paste0("t = ", round(t_manuel, 2), " - pval = ", signif(p_manuel, 2)),
       caption = "En rouge : zones de rejet de H0 (α = 5 %)",
       x = "t", y = "Densité")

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

## 5.4 Visualisation des corrélations deux à deux ----

# Proposée dans le package {GGally}, la fonction ggpairs() permet 
# de visualiser :
#     - un density plot pour chaque variable quantitative
#     - pour chaque paire de variables quantitatives : 
#         - un scatter plot
#         - la corrélation

penguins |> 
  select(where(is.numeric)) |> 
  ggpairs()

# Appliquée à des variables de types différents, la fonction ggpairs() adapte le
# graphique au type de chaque paire de variables :
#     - quantitative vs quantitative : scatter plot, corrélation
#     - quantitative vs qualitative : boxplot, histogramme
#     - qualitative vs qualitative : bar plot
#     - diagonale : density plot (quantitative) ou bar plot (qualitative)
# En mappant la couleur à une variable qualitative, la corrélation est affichée
# globalement et par classe.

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



## 5.5 Matrice de corrélations ----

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

all.equal(cor_verif$r, r_manuel)
all.equal(cor_verif$t, t_manuel)
all.equal(cor_verif$p, p_manuel)   # FALSE : correlation() applique une correction de la p-value
all.equal(cor_verif$CI_low, r_lower)
all.equal(cor_verif$CI_high, r_upper)

# Pourquoi corriger ? Avec m tests réalisés au seuil de 5 %, la probabilité d'obtenir
# au moins un faux positif atteint 1 - 0.95^m si tous les H0 sont vraies (≈ 26 % pour
# m = 6, 64 % pour m = 20).

# Par défaut, correlation() applique la correction de Holm au calcul de la p-value, et propose
# également les corrections suivantes (cf. ?p.adjust) : 
#   - "none" ........ aucune correction
#   - "bonferroni" .. Bonferroni (la plus conservatrice)
#   - "hochberg" .... Hochberg
#   - "hommel" ...... Hommel
#   - "BH" .......... Benjamini-Hochberg (contrôle du taux de faux positifs parmi les
#                     résultats déclarés significatifs : FDR)
#   - "BY" .......... Benjamini-Yekutieli
#   - "fdr" ......... synonyme de "BH"

# Pour retrouver les mêmes valeurs que celles calculées manuellement, nous
# utilisons l'argument `p_adjust = "none"` : 

correlation(penguins, p_adjust = "none") |> 
  filter(Parameter1 == "flipper_length_mm", Parameter2 == "body_mass_g") |> 
  pull(p) |> 
  all.equal(p_manuel)

# L'ajustement selon Holm s'effectue de la manière suivante : 
# 1) Trier les p-values par ordre croissant de p_i à p_m
# 2) Multiplier la i-ième p-value par (m-i+1) : la plus petite par m, la suivante par m-1, ...
# 3) Imposer la monotonie : chaque p-value ajustée doit être supérieure ou égale à la précédente (maximum cumulé)
# 4) On plafonne à 1

# Calcul manuel : p-values non ajustées pour chacune des paires de variables
noms <- penguins |> 
  select(where(is.numeric)) |> 
  names()

p_res <- combn(noms, 2) |>                  # toutes les paires de variables
  t() |> 
  as.data.frame() |> 
  setNames(c("var1", "var2")) |> 
  as_tibble() |> 
  mutate(p = map2_dbl(var1, var2,
                      \(a, b) cor.test(penguins[[a]], penguins[[b]])$p.value)) |> 
  arrange(p) |> 
  mutate(m = n(),
         rang = row_number(),
         facteur = m - rang + 1,
         produit = facteur * p,
         p_holm = pmin(cummax(produit), 1))

p_res

all.equal(sort(cor_table$p), p_res$p_holm)
all.equal(p.adjust(p_res$p, method = "holm"), p_res$p_holm)

## 5.6 Heatmap des coefficients de corrélation ----

# Le package {see}, de la suite {easystats}, propose des fonctions 
# de visualisation :

cor_table |> 
  summary(redundant = FALSE) |> 
  plot() +
  theme_blackboard()


## 5.7 Les pièges de la corrélation ----

### 5.7.1 Le quartet d'Anscombe ----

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
  geom_smooth(method = "lm", se = FALSE) +
  facet_wrap(~jeu)

# Ceci illustre l'importance fondamentale de ne pas se contenter de
# statistiques descriptives, et de visualiser les données.

### 5.7.2 Relation parfaite mais non linéaire ----

set.seed(42)
non_lineaire <- tibble(x = runif(200, -3, 3), y = x^2)

non_lineaire |> 
  ggplot(aes(x, y)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE)

cor(non_lineaire$x, non_lineaire$y)   # r ~ 0 alors que y est une fonction exacte de x !

# La relation n'est pas monotone : Spearman passe aussi à côté.
cor(non_lineaire$x, non_lineaire$y, method = "spearman")

### 5.7.3 Paradoxe de Simpson ----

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

# Une corrélation peut être due à une variable de confusion (ici `species`) : 
#   - entre espèces : les Gentoo ont des becs longs mais peu profonds, les Adelie des
#     becs courts mais profonds => relation "entre groupes" négative
#   - au sein de chaque espèce : relation positive
# La régression multiple est l'outil pour "contrôler" ce genre d'effet.
# En analyse multivariée, ce phénomène se traduit par une structure en groupes dans
# le nuage de points : c'est ce que nous allons explorer (ACP, classification...).

# 6. Valeurs atypiques multivariées (distance de Mahalanobis) ----

# Une observation peut être banale sur chaque variable prise séparément, mais atypique
# par la COMBINAISON de ses valeurs (par exemple : nageoire courte mais bec très long).
# Les boxplots univariés ne la détectent pas.

# La distance de Mahalanobis mesure la distance d'une observation au centre du nuage
# de points, en tenant compte des variances et des corrélations des variables :
#   D² = (x - μ)' Σ^-1 (x - μ)
# (avec des variables non corrélées et réduites, on retrouve la distance euclidienne).

X <- penguins |> 
  select(where(is.numeric)) |> 
  as.matrix()

centre <- colMeans(X)
covariance <- cov(X)
p <- ncol(X)

d2 <- mahalanobis(X, center = centre, cov = covariance)

# Calcul manuel
Xc <- sweep(X, 2, centre)
d2_manuel <- rowSums((Xc %*% solve(covariance)) * Xc)
all.equal(unname(d2), unname(d2_manuel))

# Si les données suivent une loi normale multivariée, D² suit une loi du khi-deux à p
# degrés de liberté (p = nombre de variables). On peut en déduire un seuil :
seuil <- qchisq(0.975, df = p)
seuil
sum(d2 > seuil)       # nombre d'observations au-delà du seuil (≈ 2.5 % attendu si normal)

# QQ-plot du khi-deux : les points doivent être alignés sur la droite y = x
tibble(theorique = qchisq(ppoints(length(d2)), df = p),
       observe = sort(d2)) |> 
  ggplot(aes(theorique, observe)) +
  geom_point() +
  geom_abline(color = "steelblue") +
  geom_hline(yintercept = seuil, linetype = "dashed", color = "red") +
  labs(title = "QQ-plot des distances de Mahalanobis (loi du khi-deux)",
       subtitle = "Pointillés rouges : seuil à 97.5 %",
       x = "Quantiles théoriques du khi-deux", y = "D² observé")

# Observations les plus atypiques :
penguins |> 
  mutate(d2 = d2) |> 
  slice_max(d2, n = 5) |> 
  select(species, sex, where(is.numeric), d2)

# Le manchot Chinstrap femelle (bec de 58 mm pour 181 mm de nageoire) est atypique
# par la combinaison de ses mesures, alors qu'aucune valeur n'est extrême
# individuellement. Il faut vérifier s'il s'agit d'une erreur de saisie ou d'un
# individu réellement atypique avant de décider de le retirer.

# Attention : ici le centre et la covariance sont calculés sur l'ensemble des manchots,
# donc sur un mélange de trois espèces. Il est plus pertinent de calculer les distances
# au sein de chaque espèce :
penguins |> 
  mutate(d2 = mahalanobis(pick(where(is.numeric)),
                          center = colMeans(pick(where(is.numeric))),
                          cov = cov(pick(where(is.numeric)))),
         .by = species) |> 
  summarise(n = n(),
            n_au_dela_du_seuil = sum(d2 > seuil),
            d2_max = max(d2),
            .by = species)

# Limite : les valeurs atypiques influencent elles-mêmes le calcul de la moyenne et
# de la covariance ("effet de masquage"). Une version robuste utilise des estimateurs
# robustes (ici, MCD : Minimum Covariance Determinant) :
robuste <- MASS::cov.rob(X, method = "mcd")
d2_robuste <- mahalanobis(X, center = robuste$center, cov = robuste$cov)
sum(d2_robuste > seuil)

# Ici, le MCD s'ajuste au sous-groupe le plus dense (une espèce) et déclare atypiques
# plus d'un tiers des observations : c'est la conséquence du mélange de trois espèces.
# Une valeur "atypique" l'est toujours par rapport à un modèle de référence : le
# résultat dépend de la population de référence choisie (global ou par espèce).

# Les observations atypiques peuvent déformer fortement une ACP : elles peuvent être
# repérées par leur contribution (contrib) aux axes (cf. section 7).

# 7. Analyse en Composantes Principales (ACP) ----

# L'objectif d'une ACP est de résumer p variables corrélées par q (< p) axes
# non corrélés (on parle de composantes principales) qui maximisent la variance
# projetée.

# Conditions : variables quantitatives, relations approximativement linéaires.
# L'ACP n'a d'intérêt que si les variables sont corrélées (sinon, il n'y a rien à
# résumer) : cf. la matrice de corrélations de la section 5.5.

## 7.1 ACP à l'aide du package {FactoMineR} ----

### 7.1.1 Réalisation de l'ACP ----

pca_res <- PCA(select(penguins, where(is.numeric)), graph = FALSE)

# par défaut, PCA() centre et réduit les variables numériques
# l'argument `scale.unit = FALSE` permet de conserver les variables telles quelles
# l'argument `graph = FALSE` évite l'affichage automatique des graphiques

# Pourquoi réduire les variables ? Sans réduction, les variables de grande variance
# dominent l'analyse, simplement à cause de leurs unités (g vs mm) : 
pca_non_reduite <- PCA(select(penguins, where(is.numeric)), scale.unit = FALSE, graph = FALSE)
pca_non_reduite$eig
# Le premier axe porte ~100 % de l'inertie : il est quasiment confondu avec la masse
# (en g, de variance bien supérieure aux autres variables) et ne résume rien d'autre.
pca_non_reduite$var$cor

# Afficher les résultats de l'ACP
summary(pca_res)

### 7.1.2 Valeurs propres et choix du nombre d'axes ----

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

# Plusieurs critères pour choisir le nombre d'axes à retenir : 
#   - Kaiser : on retient les axes ayant des valeurs propres > 1 (ici, seulement
#     l'axe 1) ; critère pour des variables réduites : un axe doit "valoir" au moins
#     une variable
#   - éboulis (scree plot) : on cherche le "coude" dans la décroissance des valeurs
#     propres
#   - pourcentage cumulé de variance (par exemple > 70-80 %)
#   - bâton brisé (broken stick) : on compare la part de variance de chaque axe à ce
#     qu'on obtiendrait en partageant au hasard la variance entre les p axes
#   - interprétabilité des axes
# En pratique on conserve ici les axes 1 et 2, qui expliquent environ 88% de 
# l'information.

# Critère du bâton brisé : part attendue pour l'axe k = (1/p) * sum(1/k + ... + 1/p)
p <- ncol(select(penguins, where(is.numeric)))
baton_brise <- sapply(1:p, \(k) sum(1 / (k:p)) / p)
tibble(axe = 1:p,
       part_observee = pca_res$eig[, 2] / 100,
       baton_brise = baton_brise,
       retenu = part_observee > baton_brise)

factoextra::fviz_screeplot(pca_res, addlabels = TRUE)

### 7.1.3 Résultats pour les variables ----

pca_res$var$coord    # coordonnées des variables sur les composantes
pca_res$var$cor      # corrélations-axes (identiques aux coordonnées pour des variables réduites)
pca_res$var$cos2     # qualité de représentation
pca_res$var$contrib  # contribution de la variable dans la composante (en %)

# Interprétation : 
# Axe 1 : flipper_length_mm (~ 0.96), body_mass_g (~ 0.91) et bill_length_mm (~ 0.75)
#         sont positifs (vers la droite), bill_depth_mm (~ -0.66) est négatif (vers la gauche)
#         -> axe "taille" (grands manchots à longues nageoires, bec long mais peu profond)

# Axe 2 : dominé largement par bill_depth_mm (~ 0.70) et bill_length_mm (~ 0.53),
#         les nageoires et la masse n'y contribuent pas
#         -> axe "bec" (indépendant de la taille du corps)

# cos² = carré de la coordonnée (et de la corrélation pour des variables réduites),
# représente la part de la variance de la variable expliquée par l'axe.
# La somme des cos² sur tous les axes vaut 1

# (une ligne = une variable, une colonne = un axe)
rowSums(pca_res$var$cos2)     # = 1 pour chaque variable

# contrib = 100 * cos² / eigenvalue
all.equal(100 * pca_res$var$cos2[1, ] / pca_res$eig[, 1], pca_res$var$contrib[1,])

# part de l'axe construite par la variable (en %), indique quelles variables 
# contribuent à chaque axe
# La somme des contributions de toutes les variables sur un axe vaut 100 
# (attention : c'est la somme par COLONNE, et non par ligne)

colSums(pca_res$var$contrib)    # = 100 pour chaque axe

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

### 7.1.4 Résultats pour les individus ----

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
fviz_pca_ind(pca_res, geom.ind = "point", col.ind = penguins$species,
             palette = unname(my_cols), addEllipses = TRUE, legend.title = "Espèce")
fviz_pca_biplot(pca_res, geom.ind = "point", col.ind = penguins$species,
                palette = unname(my_cols), col.var = "black", repel = TRUE)

# Le nuage colorié par espèce montre trois groupes. Les Gentoo sont à droite
# sur l'axe 1, car ils sont plus gros avec de longues nageoires. Les Adelie et 
# Chinstrap sont à gauche et se séparent surtout sur l'axe 2 : les Chinstrap ont un
# bec plus long (et, relativement à leur taille, plus profond) que les Adelie.

# Barycentres des espèces sur les deux premiers axes : 
as_tibble(pca_res$ind$coord) |> 
  mutate(species = penguins$species) |> 
  summarise(across(Dim.1:Dim.2, mean), .by = species)

# Attention : l'espèce n'a PAS été utilisée pour construire les axes : c'est la
# structure des mesures qui fait apparaître les groupes. Pour représenter une
# variable qualitative sans qu'elle participe au calcul des axes, on la déclare
# "supplémentaire" :
pca_sup <- PCA(select(penguins, species, where(is.numeric)),
               quali.sup = 1, graph = FALSE)
pca_sup$quali.sup$coord      # coordonnées des modalités (barycentres)
fviz_pca_ind(pca_sup, geom.ind = "point", habillage = "species",
             palette = unname(my_cols), addEllipses = TRUE)

# Les axes d'une ACP maximisent la variance, pas la séparation entre groupes (cf. la
# LDA, section 11). 

### 7.1.5 Description automatique des axes ----

dimdesc(pca_res, axes = 1:2)

## 7.2 ACP "manuelle" ----

### 7.2.1 Centrer et réduire les variables ----

X <- penguins |> 
  select(where(is.numeric)) |> 
  as.matrix()
n <- nrow(X)
p <- ncol(X)

moy <- colMeans(X)
sd_n <- sqrt(colMeans((sweep(X, 2, moy))^2))   # écart-type diviseur n
Z <- sweep(sweep(X, 2, moy), 2, sd_n, "/")

### 7.2.2 Matrice de corrélation ----

# Matrice p x p symétrique, avec des 1 en diagonale
R <- t(Z) %*% Z / n
round(R, 3)  # identique à cor(X)

### 7.2.3 Diagonalisation ----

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

### 7.2.4 Coordonnées des variables ----

coord_var <- sweep(U, 2, sqrt(lambda), "*")
cor_var <- cor(Z, Z %*% U)    # vérification : mêmes valeurs

# Démonstration : le vecteur des coordonnées des individus sur l'axe k est 
# F_k = Z u_k, de variance lambda_k. La corrélation entre la variable z_j et F_k
# vaut u_jk * sqrt(lambda_k).
all.equal(unname(cor_var), unname(coord_var))

### 7.2.5 cos² et contributions des variables ----

cos2_var <- coord_var^2
contrib_var <- sweep(cos2_var, 2, lambda, "/") * 100
colSums(contrib_var)  # = 100 pour chaque axe
rowSums(cos2_var)     # = 1 pour chaque variable

### 7.2.6 Coordonnées des individus ----

# Projection des individus sur les axes (nous évitons de nommer l'objet `F`, qui est
# aussi un raccourci de FALSE en R)
coord_ind <- Z %*% U
colMeans(coord_ind)     # ~ 0
colMeans(coord_ind^2)   # = lambda (la variance de l'axe k est la valeur propre k)

### 7.2.7 cos² et contributions des individus ----

d2 <- rowSums(Z^2)                       # carré de la distance au centre
cos2_ind <- coord_ind^2 / d2
contrib_ind <- sweep(coord_ind^2 / n, 2, lambda, "/") * 100
colSums(contrib_ind)    # = 100
rowSums(cos2_ind)       # = 1

# Les distances à l'origine sont les distances euclidiennes des variables
# centrées-réduites : elles sont proches de la distance de Mahalanobis (section 6),
# qui "décorrèle" en plus les variables.

### 7.2.8 Vérification par rapport à FactoMineR ----

all.equal(abs(unname(coord_var)), abs(unname(pca_res$var$coord)), check.attributes = FALSE)
all.equal(abs(unname(coord_ind)), abs(unname(pca_res$ind$coord)), check.attributes = FALSE)

# (valeur absolue : le signe d'un axe est arbitraire)

## 7.3 ACP avec prcomp() (R de base) ----

# La fonction prcomp() du package {stats} calcule aussi une ACP, par décomposition en
# valeurs singulières. `scale. = TRUE` centre et réduit les variables.
pca_base <- prcomp(select(penguins, where(is.numeric)), scale. = TRUE)
summary(pca_base)

# Les valeurs propres sont les carrés des écarts-types des axes :
all.equal(pca_base$sdev^2, unname(lambda))
all.equal(pca_base$sdev^2, pca_res$eig[, 1], check.attributes = FALSE)

# Les vecteurs propres (loadings) sont dans `rotation` (au signe près) : 
all.equal(abs(unname(pca_base$rotation)), abs(unname(U)))

# Les scores diffèrent de ceux de FactoMineR d'un facteur sqrt(n / (n - 1)) : 
# prcomp() réduit avec l'écart-type en (n - 1), FactoMineR et notre calcul avec n
# (les variables réduites sont donc un peu plus grandes avec n).
all.equal(abs(unname(pca_base$x)) * sqrt(n / (n - 1)),
          abs(unname(pca_res$ind$coord)), check.attributes = FALSE)

# Attention : prcomp() donne les "loadings" (vecteurs propres u_k), alors que
# FactoMineR donne les corrélations variable-axe (u_k * sqrt(lambda_k)).

## 7.4 Reconstruction et information perdue ----

# Avec q axes retenus, on reconstruit une approximation des données centrées-réduites :
#   Z ≈ F_q U_q'
# L'erreur de reconstruction est d'autant plus faible que les axes retenus portent
# beaucoup de variance : la part d'inertie perdue est 1 - (somme des q premières
# valeurs propres) / p.
q <- 2
Z_approx <- coord_ind[, 1:q] %*% t(U[, 1:q])
1 - sum(Z_approx^2) / sum(Z^2)         # part d'inertie perdue avec q axes
1 - sum(lambda[1:q]) / p               # idem, via les valeurs propres

# 8. Distances mixtes et PCoA (Gower) ----

# L'ACP ne traite que des variables quantitatives. Pour des données MIXTES 
# (quantitatives et qualitatives), on peut passer par une matrice de distances
# entre individus, puis la représenter en dimension réduite (PCoA).

## 8.1 Distance de Gower ----

# La distance de Gower entre deux individus est la moyenne des dissimilarités calculées
# variable par variable : 
#   - variable quantitative : |xi - xj| / étendue de la variable (valeur entre 0 et 1)
#   - variable qualitative : 0 si les modalités sont identiques, 1 sinon

# Nous mettons de côté l'espèce, que nous utiliserons ensuite pour interpréter 
donnees_mixtes <- penguins |> 
  select(island, sex, bill_length_mm, bill_depth_mm, flipper_length_mm, body_mass_g)

d_gower <- daisy(donnees_mixtes, metric = "gower")
summary(d_gower)

# Calcul manuel de la distance entre les individus 1 et 2 : 
etendues <- sapply(select(donnees_mixtes, where(is.numeric)), \(v) diff(range(v)))
i <- 1
j <- 2

d_quali <- c(island = as.numeric(donnees_mixtes$island[i] != donnees_mixtes$island[j]),
             sex = as.numeric(donnees_mixtes$sex[i] != donnees_mixtes$sex[j]))
d_quanti <- abs(unlist(select(donnees_mixtes, where(is.numeric))[i, ]) -
                  unlist(select(donnees_mixtes, where(is.numeric))[j, ])) / etendues

d_ij <- mean(c(d_quali, d_quanti))
all.equal(d_ij, as.matrix(d_gower)[i, j])

# Les variables ont ici le même poids (6 variables, chacune 1/6). Les variables
# corrélées (nageoire, masse) comptent pour beaucoup : le choix des variables et de
# leur pondération influence la distance.

## 8.2 PCoA (analyse en coordonnées principales) ----

# La PCoA (ou MDS classique) cherche une représentation des individus en dimension réduite
# qui conserve au mieux les distances.
pcoa <- cmdscale(d_gower, k = 2, eig = TRUE)

# Représentation des individus, colorés par espèce (non utilisée dans le calcul)
tibble(axe1 = pcoa$points[, 1],
       axe2 = pcoa$points[, 2],
       species = penguins$species,
       sex = penguins$sex) |> 
  ggplot(aes(axe1, axe2, color = species, shape = sex)) +
  geom_point(alpha = 0.7) +
  scale_color_manual(values = my_cols) +
  labs(title = "PCoA sur la distance de Gower",
       x = "Axe 1", y = "Axe 2")

# Part de variance des axes : une distance de Gower n'est pas toujours euclidienne
# => la PCoA peut produire des valeurs propres négatives, qui n'ont pas de sens
# géométrique. On rapporte alors la part de la somme des valeurs propres positives :
sum(pcoa$eig < 0)    # nombre de valeurs propres négatives
pcoa$eig[1:2] / sum(pcoa$eig[pcoa$eig > 0]) * 100

# L'axe 1 est lié à la taille (masse, nageoires) et à l'île de Biscoe (où vivent les
# Gentoo) ; l'axe 2 oppose surtout les sexes. Le sexe apparaît ici car il fait partie
# des variables de la distance (contrairement à l'ACP de la section 7 qui ne
# contenait que les 4 mesures).
# Vérification : corrélations des axes avec quelques variables
cor(pcoa$points, cbind(select(penguins, where(is.numeric)),
                       male = as.numeric(penguins$sex == "male"),
                       biscoe = as.numeric(penguins$island == "Biscoe")))

## 8.3 Lien avec l'ACP ----

# La PCoA calculée sur la distance euclidienne des variables centrées-réduites est
# équivalente à l'ACP : mêmes coordonnées des individus (au signe près)
pcoa_euclid <- cmdscale(dist(Z), k = 4)
all.equal(abs(unname(pcoa_euclid)), abs(unname(pca_res$ind$coord)), check.attributes = FALSE)

# L'intérêt de la PCoA est de pouvoir utiliser n'importe quelle distance (Gower pour
# des données mixtes, Bray-Curtis pour des données d'abondance en écologie, ...).

# 9. Classification non supervisée (CAH et k-means) ----

# Objectif : regrouper des individus semblables, sans connaître de groupes a priori.
# Nous comparerons ensuite les groupes trouvés aux espèces (que l'algorithme ignore).

## 9.1 Préparation : réduire les variables ----

# Les méthodes de classification reposent sur des distances : les variables doivent
# être centrées-réduites, sinon la masse (en g) écrase les autres variables.
Z_class <- scale(select(penguins, where(is.numeric)))
d_eucl <- dist(Z_class)

# Fonction pour comparer deux partitions : indice de Rand ajusté (ARI)
# 1 = partitions identiques ; ~ 0 = accord équivalent au hasard
rand_ajuste <- function(a, b) {
  tab <- table(a, b)
  somme_paires <- function(x) sum(choose(x, 2))
  total <- choose(sum(tab), 2)
  attendu <- somme_paires(rowSums(tab)) * somme_paires(colSums(tab)) / total
  maximum <- 0.5 * (somme_paires(rowSums(tab)) + somme_paires(colSums(tab)))
  (somme_paires(tab) - attendu) / (maximum - attendu)
}

## 9.2 Classification ascendante hiérarchique (CAH) ----

# Principe : chaque individu est d'abord un groupe ; on fusionne à chaque étape les deux
# groupes les plus proches, jusqu'à n'en avoir plus qu'un seul.
# La méthode de Ward minimise l'augmentation de l'inertie intra-groupe à chaque fusion
# ("ward.D2" sur des distances euclidiennes).
cah <- hclust(d_eucl, method = "ward.D2")

# Dendrogramme : la hauteur d'une fusion indique la dissimilarité entre les groupes fusionnés
plot(cah, labels = FALSE, hang = -1, main = "CAH (méthode de Ward)", xlab = "", sub = "")
rect.hclust(cah, k = 3, border = "red")

# Les sauts importants de hauteur suggèrent le nombre de groupes : 
tibble(nb_groupes = 1:10, hauteur = rev(tail(cah$height, 10))) |> 
  ggplot(aes(nb_groupes, hauteur)) +
  geom_line() +
  geom_point() +
  scale_x_continuous(breaks = 1:10) +
  labs(title = "Hauteur des dernières fusions",
       x = "Nombre de groupes", y = "Hauteur")

# Découpage en 3 groupes et comparaison avec les espèces
groupes_cah <- cutree(cah, k = 3)
table(groupes = groupes_cah, espece = penguins$species)
rand_ajuste(groupes_cah, penguins$species)

## 9.3 k-means ----

# Principe : choisir k centres, affecter chaque individu au centre le plus proche,
# recalculer les centres, et répéter jusqu'à stabilisation.
# L'algorithme dépend de l'initialisation aléatoire et peut converger vers un optimum
# local : on fixe la graine (set.seed) et on répète l'initialisation (`nstart`).
set.seed(123)
km <- kmeans(Z_class, centers = 3, nstart = 25)
km$size
km$tot.withinss      # inertie intra-groupe totale

table(groupes = km$cluster, espece = penguins$species)
rand_ajuste(km$cluster, penguins$species)

# Visualisation dans le plan de l'ACP
fviz_cluster(km, data = Z_class, geom = "point", ellipse.type = "convex") +
  labs(title = "k-means (k = 3) dans le plan de l'ACP")

# Les groupes de k-means ne coïncident pas parfaitement avec les espèces : l'algorithme
# cherche des groupes sphériques de taille similaire, ce qui n'est pas la forme des 
# espèces (Adelie et Chinstrap se chevauchent). 

# Sans centrage-réduction, les groupes sont dominés par la masse (indice de Rand ajusté
# nettement plus faible) :
set.seed(123)
km_brut <- kmeans(select(penguins, where(is.numeric)), centers = 3, nstart = 25)
rand_ajuste(km_brut$cluster, penguins$species)

## 9.4 Choix du nombre de groupes ----

# Inertie intra-groupe en fonction de k ("méthode du coude") : 
fviz_nbclust(Z_class, kmeans, method = "wss", nstart = 25)

# Coefficient de silhouette : pour chaque individu, compare sa distance moyenne aux
# individus de son groupe à celle au groupe le plus proche. Entre -1 et 1 ; proche de 1 :
# individu bien classé ; proche de 0 : à la frontière de deux groupes ; négatif :
# probablement mal classé.
fviz_nbclust(Z_class, kmeans, method = "silhouette", nstart = 25)

sil <- silhouette(km$cluster, d_eucl)
summary(sil)$avg.width
fviz_silhouette(sil)

# Le critère de silhouette est maximal pour k = 2 (Gentoo vs reste), pas pour k = 3 :
# il n'y a pas de "bon" nombre de groupes objectif. Le choix repose sur l'ensemble des
# critères ET sur la connaissance du domaine. Un algorithme de classification renvoie
# toujours le nombre de groupes demandé, même s'il n'y a pas de structure en groupes.

# 10. Tests multivariés : MANOVA et PERMANOVA ----

# Question : les espèces diffèrent-elles sur l'ENSEMBLE des quatre mesures
# (vecteur des moyennes) ? Plutôt que de réaliser 4 ANOVA séparées (qui ignorent les
# corrélations entre variables et multiplient les tests), on teste globalement.

## 10.1 MANOVA ----

# H0 : les vecteurs de moyennes des quatre variables sont identiques dans les 3 espèces
manova_res <- manova(cbind(bill_length_mm, bill_depth_mm, flipper_length_mm, body_mass_g) ~ species,
                     data = penguins)

# Plusieurs statistiques de test existent (Pillai, Wilks, Hotelling-Lawley, Roy) ;
# Pillai (par défaut) est la plus robuste aux écarts aux hypothèses.
summary(manova_res)
summary(manova_res, test = "Wilks")

# Lambda de Wilks : part de la variabilité totale NON expliquée par l'espèce
# (0 = groupes parfaitement séparés ; 1 = aucun effet)

# En cas de MANOVA significative, on examine variable par variable (ANOVA univariées,
# à interpréter avec une correction pour tests multiples) :
summary.aov(manova_res)

# Hypothèses de la MANOVA : 
#   - observations indépendantes
#   - normalité multivariée au sein de chaque groupe
#   - homogénéité des matrices de covariance entre groupes
# Test de Box (H0 : matrices de covariance égales) : très sensible à la taille de 
# l'échantillon et à la non-normalité.
box_m(select(penguins, where(is.numeric)), penguins$species)

# Ici, H0 est rejetée : les covariances diffèrent entre espèces. Avec des effectifs
# déséquilibrés (146, 68, 119) la MANOVA est moins fiable : d'où l'intérêt d'une
# approche par permutations.

## 10.2 PERMANOVA ----

# La PERMANOVA (analyse de variance multivariée par permutations) travaille sur une
# matrice de distances (n'importe laquelle) et ne suppose pas la normalité : on obtient
# la p-value en permutant au hasard les étiquettes d'espèces. 
# Statistique : pseudo-F = (variabilité entre groupes / ddl) / (variabilité intra / ddl)
set.seed(123)
permanova <- adonis2(d_eucl ~ species, data = penguins, permutations = 999)
permanova

# R² : part de la variabilité (somme des carrés des distances) expliquée par l'espèce
# (≈ 71 %). Avec 999 permutations, la plus petite p-value possible est 1/1000 = 0.001.

# Hypothèse supplémentaire : homogénéité des dispersions entre groupes (la PERMANOVA
# est sensible à des différences de dispersion, surtout si les effectifs sont
# déséquilibrés). Test avec betadisper() : distance de chaque observation au centroïde
# de son groupe, puis comparaison des groupes.
dispersion <- betadisper(d_eucl, penguins$species)
set.seed(123)
permutest(dispersion, permutations = 999)
boxplot(dispersion, main = "Distance au centroïde par espèce")

# Les dispersions sont homogènes : la différence détectée par la PERMANOVA traduit bien
# une différence de position des groupes.

# La PERMANOVA s'applique aussi à des variables mixtes, via la distance de Gower :
set.seed(123)
adonis2(d_gower ~ species, data = penguins, permutations = 999)

# 11. Analyse discriminante linéaire (LDA) ----

# L'ACP cherche les axes de variance maximale, sans tenir compte des groupes (méthode
# non supervisée). La LDA cherche les axes qui séparent au mieux des groupes CONNUS
# (maximisent la variance entre groupes par rapport à la variance intra-groupe) :
# méthode supervisée, utilisable pour décrire ET pour prédire le groupe d'un individu.

# Hypothèses : normalité multivariée dans chaque groupe, matrices de covariance 
# identiques (cf. test de Box de la section 10). La LDA est assez robuste, et
# l'analyse discriminante quadratique (MASS::qda) lève l'hypothèse de covariances égales.

## 11.1 Ajustement ----

# MASS est appelé avec MASS:: pour ne pas masquer dplyr::select()
lda_res <- MASS::lda(species ~ bill_length_mm + bill_depth_mm + flipper_length_mm + body_mass_g,
                     data = penguins)
lda_res

# Avec 3 groupes, il y a au plus 2 axes discriminants (nombre de groupes - 1). 
# Proportion de la variance inter-groupes portée par chaque axe :
lda_res$svd^2 / sum(lda_res$svd^2)

# Les coefficients (`scaling`) dépendent des unités des variables : pour comparer
# l'importance des variables, on utilise des variables centrées-réduites.
lda_z <- MASS::lda(species ~ ., 
                   data = bind_cols(species = penguins$species, as_tibble(Z_class)))
round(lda_z$scaling, 2)

## 11.2 Visualisation ----

scores_lda <- predict(lda_res)

tibble(LD1 = scores_lda$x[, 1],
       LD2 = scores_lda$x[, 2],
       species = penguins$species) |> 
  ggplot(aes(LD1, LD2, color = species)) +
  geom_point(alpha = 0.7) +
  stat_ellipse() +
  scale_color_manual(values = my_cols) +
  labs(title = "Analyse discriminante linéaire")

# Comparer avec le plan de l'ACP (section 7) : la séparation entre Adelie et
# Chinstrap est ici plus nette, puisque les axes sont construits pour séparer les groupes.

## 11.3 Qualité de la classification ----

# Matrice de confusion : espèce observée vs espèce prédite
confusion <- table(observe = penguins$species, predit = scores_lda$class)
confusion

# Taux de bonne classification
sum(diag(confusion)) / sum(confusion)

# Attention : ce taux est calculé sur les données qui ont servi à ajuster le modèle
# ("resubstitution") et est trop optimiste. Il faut évaluer sur des données
# NON utilisées pour l'ajustement.

# 1) Validation croisée "leave-one-out" : chaque individu est prédit par un modèle
#    ajusté sans lui
lda_cv <- MASS::lda(species ~ bill_length_mm + bill_depth_mm + flipper_length_mm + body_mass_g,
                    data = penguins, CV = TRUE)
table(observe = penguins$species, predit = lda_cv$class)
mean(lda_cv$class == penguins$species)

# 2) Découpage apprentissage / test
set.seed(123)
indices_train <- sample(nrow(penguins), size = round(0.7 * nrow(penguins)))
train <- penguins[indices_train, ]
test <- penguins[-indices_train, ]

lda_train <- MASS::lda(species ~ bill_length_mm + bill_depth_mm + flipper_length_mm + body_mass_g,
                       data = train)
pred_test <- predict(lda_train, newdata = test)$class
table(observe = test$species, predit = pred_test)
mean(pred_test == test$species)

# Les erreurs concernent surtout les Adelie et Chinstrap, qui se chevauchent.
# Le taux de bonne classification est à comparer au taux obtenu par un classement
# "au hasard" ou en choisissant toujours la classe majoritaire (ici, Adelie : 44 %).
mean(penguins$species == "Adelie")

# 12. AFDM : variables quantitatives ET qualitatives ----

# L'AFDM (analyse factorielle des données mixtes, FAMD en anglais) est une ACP
# généralisée : les variables quantitatives sont centrées-réduites, les variables
# qualitatives sont codées en indicatrices (pondérées) ; l'analyse porte sur l'ensemble.
# Contrairement à la PCoA de Gower, on obtient les contributions des variables.

# Nous gardons l'espèce comme variable supplémentaire (illustrative), c'est-à-dire
# qu'elle ne participe pas à la construction des axes.
donnees_famd <- penguins |> 
  select(species, island, sex, bill_length_mm, bill_depth_mm, flipper_length_mm, body_mass_g)

famd_res <- FAMD(donnees_famd, sup.var = 1, graph = FALSE)

# Valeurs propres
famd_res$eig
fviz_eig(famd_res, addlabels = TRUE)

# Variables : pour une variable quantitative, la coordonnée est le r² avec l'axe ; 
# pour une variable qualitative, c'est le rapport de corrélation η² (part de la variance 
# de l'axe expliquée par la variable)
famd_res$var$coord
fviz_famd_var(famd_res, repel = TRUE)

# Modalités des variables qualitatives
famd_res$quali.var$coord
fviz_famd_var(famd_res, "quali.var", repel = TRUE)

# Individus colorés par espèce (variable supplémentaire)
fviz_famd_ind(famd_res, geom = "point", habillage = "species",
              palette = unname(my_cols), addEllipses = TRUE, legend.title = "Espèce")

# L'île et le sexe participent à la structure : l'île est liée à l'espèce (les Gentoo
# vivent uniquement sur Biscoe, les Chinstrap uniquement sur Dream), le sexe oppose
# les mâles (plus gros) aux femelles. 
penguins |> 
  count(species, island)

# 13. Pièges classiques et check-list ----

# ACP
#   - Oublier de centrer-réduire des variables d'unités différentes
#   - Interpréter un axe sans regarder la qualité de représentation (cos²) : une 
#     variable ou un individu proche du centre du plan n'est pas bien représenté
#   - Lire une proximité entre deux flèches (ou deux points) mal représentés comme
#     une vraie proximité
#   - Confondre axes principaux (variance maximale) et axes qui séparent des groupes
#   - Supposer qu'un axe correspond à un facteur causal (il résume simplement des
#     variables corrélées)
#   - Laisser des observations atypiques déformer les axes (cf. contributions)
#   - Utiliser l'ACP sur des variables peu corrélées : il n'y a rien à résumer

# Classification
#   - Ne pas réduire les variables
#   - Croire qu'un algorithme "découvre" des groupes : il en renvoie toujours,
#     même sans structure ; vérifier la stabilité (autres graines, autres méthodes)
#   - Choisir k par un seul critère
#   - Interpréter des groupes sans les décrire (profil des variables par groupe)

# Tests multivariés
#   - Ne pas vérifier les hypothèses (normalité, homogénéité des covariances ou des dispersions)
#   - Conclure à une différence "importante" sur la seule p-value : regarder la taille
#     d'effet (R² de la PERMANOVA, lambda de Wilks)
#   - Répéter de nombreux tests sans correction

# Discrimination
#   - Évaluer le modèle sur les données d'apprentissage (taux trop optimiste)
#   - Utiliser des groupes très déséquilibrés sans comparer à la classe majoritaire
#   - Trop de variables par rapport au nombre d'observations (sur-ajustement)

# Dans tous les cas
#   - Visualiser les données avant et après l'analyse
#   - Corrélation ≠ causalité
#   - Documenter les choix (variables, distance, méthode, nombre d'axes ou de groupes)
#     et rendre l'analyse reproductible (set.seed pour les méthodes aléatoires)
