# Régression linéaire simple

# Table des matières ----

# 0. Comment utiliser ce script
# 1. Installer et charger les packages
# 2. Importer les données
# 3. Covariance et variance
#     3.1 Calcul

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
# install.packages("GGally")

# ⌨️ Raccourci clavier pour insérer ou retirer un commentaire : 
#     `Ctrl` + `Shift` + `C`

# Charger les packages :

library(tidyverse)          # manipulation et visualisation des données
library(skimr)              # exploration des données
library(palmerpenguins)     # jeu de données
library(GGally)             # matrice de comparaisons
library(correlation)        # analyses de corrélation
library(see)                # visualisation d'analyses statistiques
library(datasauRus)         # jeu de données datasaurus
library(broom)              # affichage `tidy` des résultats d'un modèle
library(parameters)         # afficher les paramètres d'un modèle
library(performance)        # performance d'un modèle
library(report)             # générer un texte expliquant le modèle et les résultats
library(rstatix)            # calcul de statistiques descriptives
library(effectsize)         # calcul et interprétation des tailles d'effet
library(modelbased)         # estimation des moyennes marginales 
library(emmeans)            # tests post-hoc

theme_set(theme_bw())       # thème ggplot2

# 2. Importer les données ----

# Nous importons les données nettoyées du script `00_exploration_des_donnees.R`
penguins <- readRDS("data/penguins_clean.rds")

# Si besoin, exécuter le code ci-dessous pour nettoyer les données
penguins <- palmerpenguins::penguins |> 
  # transformer la variable `year` en facteur
  mutate(year = factor(year)) |> 
  # supprimer les données manquantes
  drop_na()

# ⌨️ Raccourci clavier pour insérer une flèche d'assignation : # `Alt` + `-`

# Vérifier les données importées
glimpse(penguins)

# 3. Covariance et variance ----

## 3.1 Calcul de la covariance ----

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

## 3.2 Visualisation ----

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
  geom_point() +
  geom_hline(yintercept = mean(penguins$body_mass_g), linewidth = 0.5, linetype = "dotted") +
  geom_vline(xintercept = mean(penguins$flipper_length_mm), linewidth = 0.5, linetype = "dotted") +
  labs(title = "Covariance entre la longueur des nageoires et la masse",
       subtitle = "Contribution de chaque observation à la covariance",
       caption = "Les moyennes sont indiquées par les traits pointillés",
       color = "Covariance")

## 3.3 Matrice de variance-covariance ----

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

# 4. Corrélation ----

## 4.1 Calcul de la corrélation ----

# Coefficient de corrélation de Pearson : 
#   - se situe entre -1 et 1
#   - le signe indique la direction de la corrélation
#   - une valeur absolue proche de 1 indique une très forte corrélation
#   - une valeur proche de 0 indique l'absence de corrélation

# r = cov(X, Y) / (sd(X) * sd(Y))

r_manuel <- cov(x, y) / (sd(x) * sd(y))

# Calcul de la corrélation à l'aide de la fonction cor()
cor(x, y, method = "pearson")  # Pearson par défaut

# Pour calculer les coefficients de corrélation de Spearman ou de Kendall,
# modifier l'argument `method`.
cor(x, y, method = "spearman")
cor(x, y, method = "kendall")

# La méthode de Spearman consiste à calculer le coefficient de corrélation
# sur les rangs (détecte une relation monotone, robuste aux valeurs
# extrêmes)

r_spearman <- cov(rank(x), rank(y)) / (sd(rank(x) * sd(rank(y))))

cor(rank(x), rank(y), method = "pearson") == cor(x, y, method = "spearman")

# Méthode de Kendall (concordance des paires) : 
# 1) Calculer le nombre de paires concordantes (C) et discordantes (D)

# Formule sans ex-aequo (tau_a)
C <- 0
D <- 0

for (i in 1:(n-1)) {
  for (j in (i+1):n) {
    produit <- (x[i] - x[j]) * (y[i] - y[j])
    
    if (produit > 0) {
      C <- C + 1
    }
    
    if (produit < 0) {
      D <- D + 1
    }
  }
}

# Formule avec ex-aequo (tau_b)
C <- D <- Tx <- Ty <- 0
# Tx : nb de paires ex aequo uniquement sur la variable x
# Ty : nb de paires ex aequo uniquement sur la variable y
for (i in 1:(n-1)) {
  for (j in (i+1):n) {
    
    dx <- x[i] - x[j]
    dy <- y[i] - y[j]
    
    if (dx * dy > 0) C <- C + 1
    if (dx * dy < 0) D <- D + 1
    
    if (dx == 0 && dy != 0) Tx <- Tx + 1
    if (dy == 0 && dx != 0) Ty <- Ty + 1
  }
}

# 2) Calculer le coefficient de corrélation tau
tau_a <- (C - D) / (C + D)
tau_b <- (C-D) / sqrt((C+D+Tx)*(C+D+Ty))

# Dans notre cas, il y a des ex-aequo
any(duplicated(x))
r_kendall <- tau_b




# Les deux valeurs sont-elles strictement égales ?
all.equal(r_manuel, cor(x, y, method = "pearson"))
all.equal(r_spearman, cor(x, y, method = "spearman"))
all.equal(r_kendall, cor(x, y, method = "kendall"))

# La corrélation est la covariance des variables centrées-réduites : 
cov(scale(x), scale(y))

## 4.2 Visualisation ----

penguins |> 
  ggplot() +
  geom_point(aes(x = scale(flipper_length_mm),
                 y = scale(body_mass_g)),
             color = "grey90") +
  geom_abline(slope = r_manuel) +
  annotate(geom = "segment", x = 0, xend = 1, y = 0, yend = 0,
           color = "red") +
  annotate(geom = "text", x = 0.5, y = -0.2, label = "1",
           color = "red", size = 10) +
  annotate(geom = "segment", x = 1, xend = 1, y = 0, yend = r_manuel,
           color = "red") +
  annotate(geom = "text", x = 1, y = 0.5, label = paste0("r = ", round(r_manuel, 2)),
           color = "red", size = 10, hjust = -0.1) +
  labs(title = "Corrélation (variables centrées-réduites)",
       x = "Flipper length (mm)",
       y = "Body mass (g)")

## 4.3 Test d'hypothèse du coefficient de corrélation ----

### 4.3.1 Formulation du test ----

# On teste le coefficient de corrélation de la population, noté rho.
# On estime rho par le coefficient observé r sur l'échantillon

# H0 : rho = 0 (pas de relation linéaire entre les deux variables)
# H1 : rho != 0 (test bilatéral), rho < 0 ou rho > 0 (test unilatéral)

# Sous l'hypothèse nulle H0, t suit une loi de Student à n-2 degrés de liberté

### 4.3.2 Calcul de la statistique de test ----

# La statistique de test est définie par :
# t = r * sqrt(n - 2) / sqrt(1 - r^2)

t_manuel <- r_manuel * sqrt(n - 2) / sqrt(1 - r_manuel^2)

### 4.3.3 Calcul de la p-value ----

# Calcul de la p-value associée (probabilité sous H0 d'observer une valeur
# au moins aussi extrême) : 

# q = -abs(t_manuel) ..... calcul de l'aire sous la courbe à gauche
# df = n - 2 ............. degrés de libertés de la distribution t
# on multiplie la valeur obtenue par 2 pour compter les deux queues (test bilatéral)

p_manuel <- 2 * pt(-abs(t_manuel), df = n - 2)

### 4.3.4 Calcul de l'intervalle de confiance de r ----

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

### 4.3.5 Visualisation du résultat ----

ggplot(data = tibble(x = c(-35, 35)), aes(x)) +
  stat_function(fun = dt, args = list(df = n - 2)) +
  geom_rect(aes(xmin = -Inf, xmax = -t_manuel, ymin = 0, ymax = Inf),
            fill = "red", alpha = 0.2)  +
  geom_rect(aes(xmin = t_manuel, xmax = Inf, ymin = 0, ymax = Inf),
            fill = "red", alpha = 0.2)  +
  geom_vline(xintercept = c(-t_manuel, t_manuel),
             color = "red", linewidth = 0.6, linetype = "dashed") +
  labs(title = "Test d'hypothèse du coefficient de corrélation",
       subtitle = paste0("t = ", round(t_manuel, 2), " | pval = ", signif(p_manuel, 2)))

### 4.3.6 cor.test() ----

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

### 4.2.7 Visualisation des corrélations deux à deux ----

# Proposée dans le package {GGally}, la fonction ggpairs() permet 
# de visualiser :
#     - un density plot pour chaque variable quantitative
#     - pour chaque paire de variables quantitatives : 
#         - un scatter plot
#         - la corrélation

penguins |> 
  select(where(is.numeric)) |> 
  ggpairs()

# Proposée dans le package {GGally}, la fonction ggpairs() permet 
# de visualiser :
#     - un bar plot pour chaque variable qualitative (facteur)
#     - un histogramme représentant la distribution de chaque variable quantitative
#       avec une séparation par classe présente dans la variable qualitative
#     - un boxplot, un histogramme et un density plot pour chaque variable qualitative
#     - pour chaque combinaison de deux variables : 
#         - un density plot
#         - la corrélation globale
#         - la corrélation par classe (en mappant la couleur à une variable)


# L'ajout d'une variable qualitative permet d'afficher des figures et des
# coefficients de corrélation regroupés par classe pour cette variable :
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



### 4.2.8 Matrice de corrélations ----

# {easystats} propose des packages pour les analyses statistiques : 
#     - {correlation} : analyses de corrélation
#     - {datawizard}  : exploration et préparation des données
#     - {effectsize}  : calcul de taille d'effet
#     - {performance} : évaluation d'un modèle
#     - {report}      : générer un rapport d'analyse
#     - ....

cor_table <- correlation(penguins)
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

### 4.2.9 Heatmap des coefficients de corrélation ----

# Le package {see}, de la suite {easystats}, propose des fonctions 
# de visualisation :

cor_table |> 
  summary(redundant = FALSE) |> 
  plot() +
  theme_blackboard()


## 4.4 Les pièges de la corrélation ----

### 4.4.1 Le quartet d'Anscombe ----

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

# Cependant, la visualisation de ces paires de variables montrent des 
# données bien différentes ! 

anscombe_long |> 
  ggplot(aes(x, y)) +
  geom_point() +
  # geom_smooth(method = "lm", se = FALSE) +
  facet_wrap(~jeu)

# Ceci illustre l'importance fondamentale de ne pas se contenter de
# statistiques descriptives, et de visualiser les données.

### 4.4.2 datasauRus ----

# Le dataset `datasauRus` permet d'illustrer l'importance de la visualisation
# des données (dans la même idée que le quartet d'Anscombe).

# Les 13 paires (x,y) ont des statistiques descriptives et des coefficients
# de corrélation quasi-identiques ...

datasaurus_dozen |> 
  summarise(
    mean_x = mean(x),
    mean_y = mean(y),
    sd_x = sd(x),
    sd_y = sd(y),
    corr = cor(x, y),
    .by = dataset
  )

# ... mais leur visualisation révèle autre chose !

datasaurus_dozen |> 
  ggplot(aes(x, y)) +
  geom_point(size = 0.6) +
  facet_wrap(~ dataset)

### 4.4.3 Relation parfaite mais non linéaire ----

set.seed(42)
non_lineaire <- tibble(x = runif(200, -3, 3), y = x^2)

correlation(non_lineaire)  # r ~ 0 alors que y est fonction de x

non_lineaire |> 
  ggplot(aes(x, y)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE)

### 4.4.3 Paradoxe de Simpson ----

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

# Cela illustre le fait qu'une corrélation globale peut être due à une variable
# de confusion.
# La régression multiple est l'outil de choix pour "contrôler" ce genre d'effet.

# 5. Régression linéaire simple ----

## 5.1 Variable explicative quantitative ----

# Modèle :  y = β0 + β1 * x + ε ,  ε ~ N(0, σ²) indépendants

#   - y ..... variable à expliquer
#   - β0 .... intercept (valeur de y quand x = 0)
#   - β1 .... pente (changement dans y pour une augmentation d'une unité dans x)
#   - x ..... variable explicative
#   - ε ..... erreurs (résidus)

# Question : de combien la masse varie-t-elle, en moyenne, pour +1 mm de nageoire ?

### 5.1.1 Estimation par moindres carrés ordinaires ----

# Moindres carrés ordinaires (MCO) ou Ordinary Least Squares (OLS) : 
# On cherche β0 et β1 qui minimisent la somme des carrés des erreurs

# Solution analytique : 
# β1 = cov(x, y) / var(x) 
# β0 = mean(y) - β1 * mean(x)

x <- penguins$flipper_length_mm
y <- penguins$body_mass_g

b1_manuel <- cov(x, y) / var(x)
b0_manuel <- mean(y) - b1_manuel * mean(x)

# Lien avec la corrélation : b1 = r * sd(y) / sd(x)
all.equal(b1_manuel, r_manuel * sd(y) /sd(x))

# Calcul des valeurs théoriques
y_pred <- b0_manuel + b1_manuel * x

# Calcul des résidus
residus <- y - y_pred

# Somme des carrés totale : écart entre les valeurs observées et la moyenne
SCT <- sum((y - mean(y))^2)

# Somme des carrés expliquée par le modèle : écart entre les valeurs théoriques et la moyenne
SCR <- sum((y_pred - mean(y))^2)

# Somme des carrés des résidus (non expliqué par le modèle)
SCE <- sum(residus^2)

# Vérification que SCT = SCR + SCE
all.equal(SCT, SCR + SCE)


# Le coefficient r² est la part de la variabilité expliquée par le modèle.
r2 <- SCR / SCT

# Ce coefficient est égal au carré du coefficient de corrélation
all.equal(r2, r_manuel^2)

### 5.1.2 Visualisation des différentes sommes des carrés ----

# Pour simplifier la lecture de la figure, nous sélectionnons
# un sous-ensemble de points : 

penguins_sc <- penguins |> 
  mutate(y_pred = y_pred,
         res = residus) |> 
  arrange(desc(body_mass_g)) |> 
  mutate(point_sel = c("max", rep("min", nrow(penguins) - 1)))

ggplot() +
  geom_abline(
    intercept = b0_manuel, 
    slope = b1_manuel,
    color = "steelblue", 
    linetype = "dashed",
    linewidth = 1
    ) +
  annotate(geom = "text", x = 175, y = 2800, 
           label = "y = b0 + b1*x", hjust = 0,
           color = "steelblue") +
  annotate(geom = "text", x = 225, y = 4300, 
           label = "mean(y)", hjust = 0,
           color = "firebrick") +
  annotate(geom = "text", x = 172, y = 5500, 
           label = "SCT", hjust = 0,
           color = "red") +
  annotate(geom = "text", x = 225, y = 6000, 
           label = "SCE", hjust = 0,
           color = "blue") +
  annotate(geom = "text", x = 225, y = 4800, 
           label = "SCR", hjust = 0,
           color = "green") +
  geom_hline(
    yintercept = mean(penguins$body_mass_g),
    color = "firebrick",
    linetype = "dotted",
    linewidth = 1
    ) +
  geom_point(
    data = filter(penguins_sc, point_sel == "min"),
    aes(x = flipper_length_mm,
        y = body_mass_g),
    color = "lightgrey",
    alpha = 0.5
  ) +
  geom_rect(
    data = filter(penguins_sc, point_sel == "max"),
    aes(xmin = flipper_length_mm - (y_pred - mean(penguins$body_mass_g)) / b1_manuel,
        xmax = flipper_length_mm,
        ymin = mean(penguins$body_mass_g),
        ymax = y_pred),
    color = "green",
    fill = "green",
    alpha = 0.05
  ) +
  geom_rect(
    data = filter(penguins_sc, point_sel == "max"),
    aes(xmin = flipper_length_mm - (y_pred - mean(penguins$body_mass_g)) / b1_manuel,
        xmax = flipper_length_mm,
        ymin = y_pred,
        ymax = body_mass_g),
    color = "blue",
    fill = "blue",
    alpha = 0.1
  ) +
  geom_rect(
    data = filter(penguins_sc, point_sel == "max"),
    aes(xmin = flipper_length_mm - (body_mass_g - mean(penguins$body_mass_g)) / b1_manuel,
        xmax = flipper_length_mm,
        ymin = mean(penguins$body_mass_g),
        ymax = body_mass_g),
    color = "red",
    fill = "red",
    alpha = 0.1
  ) +
  geom_point(
    data = filter(penguins_sc, point_sel == "max"),
    aes(x = flipper_length_mm,
        y = body_mass_g),
    color = "red",
    size = 3
  ) +
  geom_point(
    data = filter(penguins_sc, point_sel == "max"),
    aes(x = flipper_length_mm,
        y = y_pred),
    color = "blue",
    size = 3
  )

### 5.1.3 Résolution matricielle ----

# La variable à expliquer est stockée dans un vecteur `y`
y <- penguins$body_mass_g

# La variable explicative est stockée dans une matrice `X`
# On place dans la première colonne des `1`, ce qui permet de prendre en compte
# l'intercept : 
# y = beta * X = b0 * 1 + b1 * x

X <- cbind(1, penguins$flipper_length_mm)
cbind(1, penguins$flipper_length_mm)
colnames(X) <- c("Intercept", "flipper_length_mm")
head(X)

# Utiliser les équations normales pour trouver beta
beta <- solve(t(X) %*% X) %*% t(X) %*% y
beta

# Rappel des paramètres calculés au-dessus
b0_manuel
b1_manuel

n <- nrow(X)  # nombre d'observations
p <- ncol(X)  # nombre de paramètres estimés

# Calcul des prédictions
y_hat <- X %*% beta

# Calcul des résidus
res2 <- y - y_hat

# Variance résiduelle
res_var <- sum(res2^2) / (n - p)

# Erreurs standard
vcov_beta <- sigma2 * solve(t(X) %*% X)
std_errors <- sqrt(diag(vcov_beta))

# t-values associées à la régression linéaire
t_val <- beta / std_errors

# p-values associées
p_val <- 2 * pt(abs(t_val), df = n - p, lower.tail = FALSE)

# Calcul du r²
r_squared <- 1 - sum(res2^2) / sum((y - mean(y))^2)


# Erreur-type de β1 : σ / sqrt(Σ(xi - x̄)²)

Sxx   <- sum((x - mean(x))^2)
se_b1 <- sqrt(sigma2 / Sxx)
t_b1  <- b1_manuel / se_b1
p_b1  <- 2 * pt(-abs(t_b1), df = n - 2)
ic_b1 <- b1_manuel + c(-1, 1) * qt(.975, n - 2) * se_b1
c(se = se_b1, t = t_b1, p = p_b1); ic_b1

# F global = (SCR/1) / (SCE/(n-2)) ; en simple, F = t²

F_stat <- (SCR / 1) / (SCE / (n - 2))
c(F = F_stat, t_carre = t_b1^2)

### 5.1.4 Résolution à l'aide de lm() ----

# La fonction lm() permet de d'appliquer un modèle linéaire
model1 <- lm(y ~ x)

# ou lm(body_mass_g ~ flipper_length_mm, data = penguins)

# Afficher les coefficients estimés
model1
model1$coefficients

# Résultats complets
summary(model1)

# Vérification des résultats
model1$coefficients
b0_manuel
b1_manuel

head(model1$residuals)
head(res)

head(model1$fitted.values)
head(y_pred)

summary(model1)$coeff[, "Std. Error"]
std_errors

summary(model1)$coeff[, "t value"]
t_val

summary(model1)$coeff[, "Pr(>|t|)"]
p_val

### 5.1.5 Evaluation du modèle ----

# Le package {broom} (de la suite {tidymodels}) propose des fonctions
# permettant d'afficher dans un format `tidy` les résultats d'un modèle

# Coefficients
tidy(model1)

# Coefficients + intervalles de confiance
tidy(model1, conf.int = TRUE, conf.level = 0.95)  # 0.95 par défaut

# Métriques d'évaluation de la performance du modèle
glance(model1)

# Afficher les données de départ + valeurs prédites, résidus, ...
augment(model1) |> head()

# Le package {parameters} (suite {easystats}) propose des fonctions permettant
# d'afficher les paramètres d'un modèle
parameters(model1)

# Le package {performance} (suite {easystats}) propose des fonctions permettant
# d'évaluer la performance d'un modèle
performance(model1)

# Le package {report} (suite {easystats}) propose une fonction report() particulièrement
# intéressante pour générer un texte expliquant le modèle et les résultats (bien
# le relire pour vérifier !)
report(model1)

### 5.1.6 Régression linéaire sur variables centrées réduites ----

# En standardisant x, l'intercept devient la masse moyenne (pente inchangée)
lm(y ~ scale(x))
mean(y)

# En standardisant les deux variables, la pente devient le coefficient de corrélation
lm(scale(y) ~ scale(x))$coefficients[2]
r_manuel

## 5.2 Variable explicative qualitative ----

# Dans le cas d'une régression linéaire avec une variable explicative
# qualitative, cette dernière est "recodée" en variable dite "dummy".

# Par défaut dans R : contraste "treatment" (la 1re modalité = référence)

# Objectif : modéliser la masse en fonction de l'espèce
# Quelles sont les modalités de la variable explicative ?
levels(penguins$species)

# Par défaut, les modalités sont triées par ordre alphabétique.

# Encodage de la variable explicative
contrasts(penguins$species)

# Le 1er niveau de la modalité (Adelie) sert de référence,
# et n'apparaît pas dans les colonnes

### 5.2.1 Résolution à l'aide de lm() ----

model2 <- lm(body_mass_g ~ species, data = penguins)

# Résultats
summary(model2)

# Lecture : 

# - (Intercept) : moyenne de la masse pour la modalité de référence
mean_adelie <- mean(penguins$body_mass_g[penguins$species == "Adelie"])
mean_chinstrap <- mean(penguins$body_mass_g[penguins$species == "Chinstrap"])
mean_gentoo <- mean(penguins$body_mass_g[penguins$species == "Gentoo"])

model2$coefficients[1]
mean_adelie

# - speciesChinstrap : écart de la masse pour Chinstrap avec la référence
model2$coefficients[2]
mean_chinstrap - mean_adelie

# - speciesGentoo : écart de la masse pour Gentoo avec la référence
model2$coefficients[3]
mean_gentoo - mean_adelie

# Ce modèle compare la moyenne de la variable à expliquer entre les modalités.
# Le modèle linéaire suppose :
#   - résidus normaux
#   - variance identique entre les groupes (homoscédasticité)

### 5.2.2 Modifier le codage des modalités ----

# Le package {forcats} (suite {tidyverse}) propose des fonctions permettant
# de manipuler des variables de type facteur. Ces fonctions portent des
# noms commençant par `fct_...` :

species_f <- fct_relevel(penguins$species, "Gentoo")
levels(species_f)

contrasts(species_f)  # Gentoo est bien la nouvelle modalité de référence

model3 <- lm(y ~ species_f)
summary(model3)

# Les moyennes de la variable à expliquer sont maintenant comparées à la
# moyenne de la modalité de référence, `Gentoo`.

### 5.2.3 Modèle sans intercept ----

# Un modèle linéaire sans intercept retourne les moyennes par modalité :
lm(y ~ 0 + species_f)

# Le package {rstatix} propose des fonctions permettant le calcul de 
# statistiques descriptives, utilisables à l'aide de pipes :
penguins |> 
  group_by(species) |> 
  get_summary_stats(body_mass_g, type = "mean")

### 5.2.4 Contrastes "somme" ----

# Dans ce type de modèle, l'intercept représente la moyenne des moyennes 
# (aussi appelé "grand mean"), et les coefficients représentent l'écart de
# chaque modalité à cette moyenne générale (moyenne intra-espèce versus
# moyenne inter-espèces)

lm(body_mass_g ~ species, data = penguins,
   contrasts = list(species = contr.sum))

penguins |> 
  summarise(moy_intra = mean(body_mass_g),
            .by = species) |> 
  mutate(moy_inter = mean(moy_intra),
         diff = moy_intra - moy_inter)

# species1 ....... Adelie
# species2 ....... Chinstrap

# Attention ! En présence d'interactions, le codage influence l'interprétation
# des effets "principaux" et les tests de type III (cf. ANOVA)

### 5.2.5 ANOVA à un facteur ----

# L'ANOVA (Analysis Of Variance) compare les moyennes entre modalités.
# L'ANOVA à un facteur (une seule variable explicative qualitative) est en 
# réalité une régression linéaire.

anova(model2)
# F-value de l'effet espèce (un seul test, 2 degrés de liberté `df`).

aov(body_mass_g ~ species, data = penguins) |> 
  summary()

# ANOVA à l'aide de {rstatix}
penguins |> 
  anova_test(body_mass_g ~ species)

# Calcul de la taille d'effet (part de variance expliquée par le modèle)
eta_squared(model2)

# Le package {effectsize} (suite {easystats}) propose des fonctions 
# permettant le calcul de la taille d'effet :
effectsize::eta_squared(model2)

# Les fonctions interpret_...() permettent d'interpréter une taille d'effet :
interpret_eta_squared(0.67)

# Pour afficher les seuils et les interprétations : 
eta_sq_rules <- interpret_eta_squared(es = 0.5, rules = "field2013")
attributes(eta_sq_rules)$rules

# L'ANOVA à un facteur avec un F significatif indique seulement
# qu'au moins une des modalités diffère des autres, sans préciser
# la modalité (ou les modalités) concernées.

# Il est nécessaire de réaliser des tests post-hoc de comparaison de
# moyennes deux à deux, et de corriger pour la multiplicité des
# tests (corrections de Tukey, de Holm, ...)

# Le package {modelbased} (suite {esaystats} propose des fonctions
# permettant d'effectuer ces comparaisons :

# Moyennes des modalités
estimate_means(model = model2, by = "species")  

# Comparaisons deux à deux 
estimate_contrasts(model2, contrast = "species", p_adjust = "tukey")
estimate_contrasts(model2, contrast = "species", p_adjust = "holm")

# Le package {emmeans} permet également d'effectuer ces tests post-hoc
emmeans(model2, pairwise ~ species)
                   # alternative classique

### 5.2.6 Comparaison de deux modalités ----

model3 <- lm(body_mass_g ~ sex, data = penguins)
summary(model3)

# La modalité de référence est "female" : ce modèle compare donc
# la moyenne de la masse chez les mâles à la moyenne de la masse chez
# les femelles.

# Pour deux modalités, on peut utiliser un test t de Student.
# La fonction proposée par R, t.test(), considère par défaut que les 
# variances des modalités sont différente (`var.equal = FALSE`)

t.test(body_mass_g ~ sex, data = penguins,
       var.equal = TRUE)


t.test(body_mass_g ~ sex, data = penguins)
summary(lm(body_mass_g ~ sex, data = penguins))

### 5.2.7 Résolution matricielle ----

# Rappel : 
# model2 <- lm(body_mass_g ~ species, data = penguins)

X <- model.matrix(~ species, data = penguins)

# colnames(X) <- c("Intercept", "species")
head(X)

# Utiliser les équations normales pour trouver beta
beta <- solve(t(X) %*% X) %*% t(X) %*% y
beta


# model3 <- lm(body_mass_g ~ sex, data = penguins)
X <- model.matrix(~ sex, data = penguins)

# Utiliser les équations normales pour trouver beta
beta <- solve(t(X) %*% X) %*% t(X) %*% y
beta

# Bonus : Résolution à l'aide d'une descente de gradient ----

# Approche utilisée pour l'optimisation de paramètres d'un réseau de neurones.

penguins |> 
  ggplot(aes(x = flipper_length_mm, y = body_mass_g)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE)

lm(body_mass_g ~ flipper_length_mm, data = penguins)

x <- scale(penguins$flipper_length_mm)
y <- scale(penguins$body_mass_g)

b1_manuel <- cov(x, y) / var(x)
b0_manuel <- mean(y) - b1_manuel * mean(x)

# y = b + w * x
# b ..... bias (intercept)
# w ..... weight (slope)

# Initialiser les paramètres aléatoirement
set.seed(42)
w0 <- rnorm(1)
b0 <- rnorm(1)

# Fonction de coût : Mean Squared Error
y_pred <- b0 + w0 * x
error <- y - y_pred
mse <- mean(error^2)

penguins |> 
  ggplot(aes(x = flipper_length_mm, y = body_mass_g)) +
  geom_point() +
  geom_abline(slope = w0, intercept = b0) +
  xlim(c(0, 250)) +
  ylim(c(0, 7000))

# Calcul des gradients : dérivées partielles
# loss = 1/n * sum(error^2)
# d_loss / d_w = 2/n * sum(error)*x
# d_loss / d_b = 2/n * sum(error)

# Mise à jour des paramètres
# w = w - alpha * d_loss / d_w
# b = b - alpha * d_loss / d_b

# Boucle : 
# 1. Calcul des prédictions
# 2. Calcul de la fonction de coût
# 3. Calcul des gradients
# 4. Mise à jour des paramètres

# Hyper-paramètres : 
#   - learning rate (taux d'apprentissage) : définit la vitesse de modification des paramètres
#   - epochs : nb de fois que l'ensemble des données passe dans la boucle

epochs <- 50
lr <- 0.01

weights <- c(w0, rep(NA, epochs))
biases <- c(b0, rep(NA, epochs))
loss <- vector("numeric", epochs)

for (epoch in 1:epochs) {
  
  # epoch <- 1
  
  # Calcul des prédictions (forward pass)
  y_pred <- biases[epoch] +  weights[epoch] * x
  
  # Calcul de la fonction de coût (loss)
  error <- y - y_pred
  loss[epoch] <- mean(error^2) 
  
  # Calcul des gradients
  w_grad <- -2 * mean(error * x)
  b_grad <- -2 * mean(error)
  
  # Mise à jour des paramètres
  weights[epoch + 1] <- weights[epoch] - lr * w_grad
  biases[epoch + 1] <- biases[epoch] - lr * b_grad

  
}

penguins |> 
  ggplot(aes(x = x, y = y)) +
  geom_point() +
  # geom_abline(slope = weights[50], intercept = biases[50])
  geom_abline(slope = weights, intercept = biases, linewidth = 0.1)

plot(1:50, loss)
