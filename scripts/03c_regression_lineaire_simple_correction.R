# Régression linéaire simple

# Table des matières ----

# 0. Comment utiliser ce script
# 1. Installer et charger les packages
# 2. Importer les données
# 3. Covariance et variance
#     3.1 Calcul de la covariance
#     3.2 Visualisation
#     3.3 Matrice de variance-covariance
# 4. Corrélation
#     4.1 Calcul de la corrélation (Pearson, Spearman, Kendall)
#     4.2 Visualisation
#     4.3 Test d'hypothèse du coefficient de corrélation
#     4.4 Visualisation des corrélations deux à deux
#     4.5 Matrice de corrélations
#     4.6 Heatmap des coefficients de corrélation
#     4.7 Les pièges de la corrélation
# 5. Régression linéaire simple
#     5.1 Variable explicative quantitative
#     5.2 Variable explicative qualitative
# 6. Pour aller plus loin
# Bonus : résolution par descente de gradient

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
# install.packages("datasauRus")
# install.packages("broom")
# install.packages("rstatix")
# install.packages("emmeans")
# install.packages("patchwork")   # nécessaire à performance::check_model()
# install.packages("easystats")   # installe correlation, see, parameters, performance,
                                  # report, effectsize, modelbased, ...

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
library(patchwork)          # assemblage de figures (utilisé par check_model())

theme_set(theme_bw())       # thème ggplot2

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

# 3. Covariance et variance ----

## 3.1 Calcul de la covariance ----

# La covariance mesure comment deux variables varient l'une par rapport à l'autre.

# cov(X, Y) = Σ (xi - x̄)(yi - ȳ) / (n - 1)
#   > 0 : quand X est au-dessus de sa moyenne, Y l'est en général aussi
#   < 0 : relation inverse
#   ≈ 0 : pas de relation linéaire

# Exemple : covariance de `flipper_length_mm` et `body_mass_g`
x <- penguins$flipper_length_mm
y <- penguins$body_mass_g  
n <- length(x)

cov_manuel <- sum((x - mean(x)) * (y - mean(y))) / (n - 1)
cov_manuel

# Calcul de la covariance à l'aide de la fonction cov()
cov(x, y)

# Les deux valeurs sont-elles égales ?
# Attention : `==` compare bit à bit, or les calculs en virgule flottante
# produisent de minuscules erreurs d'arrondi :
0.1 + 0.2 == 0.3
isTRUE(all.equal(0.1 + 0.2, 0.3))

# all.equal() teste l'égalité à une tolérance près (≈ 1.5e-8). Elle renvoie TRUE
# ou un message décrivant la différence : on l'encadre de isTRUE() dans un test.
all.equal(cov_manuel, cov(x, y))

# Note : cov() utilise le dénominateur (n - 1) (estimateur sans biais de la
# covariance de la population), et non n.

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
#   - une valeur proche de 0 indique l'absence de relation linéaire
#   - elle est symétrique : cor(x, y) = cor(y, x)
#   - elle est sans unité, et invariante par transformation affine de x ou de y
#     (à un changement de signe près si la pente de la transformation est négative)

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

r_spearman <- cov(rank(x), rank(y)) / (sd(rank(x)) * sd(rank(y)))

all.equal(cor(rank(x), rank(y), method = "pearson"),
          cor(x, y, method = "spearman"))

# `rank()` attribue par défaut le rang moyen aux ex-aequo (ties.method = "average"),
# ce qui correspond à la définition utilisée par cor(method = "spearman").

# Méthode de Kendall (concordance des paires) : 
# 1) Parcourir toutes les paires d'observations (i, j) et compter :
#    - les paires concordantes (C) : (xi - xj) et (yi - yj) de même signe
#    - les paires discordantes (D) : (xi - xj) et (yi - yj) de signes opposés
#    - les ex-aequo : Tx (égalité sur x uniquement), Ty (égalité sur y uniquement)
#      (les paires ex-aequo sur x ET sur y ne sont comptées dans aucune catégorie)

C <- D <- Tx <- Ty <- 0

for (i in 1:(n - 1)) {
  for (j in (i + 1):n) {
    
    dx <- x[i] - x[j]
    dy <- y[i] - y[j]
    
    if (dx * dy > 0) C <- C + 1
    if (dx * dy < 0) D <- D + 1
    
    if (dx == 0 && dy != 0) Tx <- Tx + 1
    if (dy == 0 && dx != 0) Ty <- Ty + 1
  }
}

# 2) Calculer le coefficient de corrélation tau
# - tau_a : ne corrige pas les ex-aequo ; dénominateur = nombre total de paires
# - tau_b : corrige les ex-aequo (c'est la version calculée par cor())
n_paires <- choose(n, 2)    # n * (n - 1) / 2

tau_a <- (C - D) / n_paires
tau_b <- (C - D) / sqrt((C + D + Tx) * (C + D + Ty))

# Sans ex-aequo, C + D = n_paires et tau_a = tau_b.

# Dans notre cas, il y a des ex-aequo (variables mesurées à l'unité près) :
any(duplicated(x))
any(duplicated(y))

# C'est donc tau_b que renvoie cor(method = "kendall") :
r_kendall <- tau_b
c(tau_a = tau_a, tau_b = tau_b, cor = cor(x, y, method = "kendall"))




# Les valeurs sont-elles égales (à la précision machine près) ?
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
  coord_fixed() +
  labs(title = "Corrélation (variables centrées-réduites)",
       subtitle = "Pente de la droite = r (les deux axes ont la même échelle)",
       x = "Longueur des nageoires (centrée-réduite)",
       y = "Masse (centrée-réduite)")

## 4.3 Test d'hypothèse du coefficient de corrélation ----

### 4.3.1 Formulation du test ----

# On teste le coefficient de corrélation de la population, noté rho.
# On estime rho par le coefficient observé r sur l'échantillon

# H0 : rho = 0 (pas de relation linéaire entre les deux variables)
# H1 : rho != 0 (test bilatéral), rho < 0 ou rho > 0 (test unilatéral)

# Sous l'hypothèse nulle H0, t suit une loi de Student à n-2 degrés de liberté
# (valable exactement si le couple (X, Y) suit une loi normale bivariée ;
# approximativement pour de grands échantillons)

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

# Zones de rejet de H0 au seuil de 5 % (bilatéral) : |t| > t_crit
t_crit <- qt(0.975, df = n - 2)

ggplot(data = tibble(x = c(-5, 5)), aes(x)) +
  stat_function(fun = dt, args = list(df = n - 2)) +
  # queue gauche
  stat_function(fun = dt, args = list(df = n - 2), geom = "area",
                xlim = c(-5, -t_crit), fill = "red", alpha = 0.3) +
  # queue droite
  stat_function(fun = dt, args = list(df = n - 2), geom = "area",
                xlim = c(t_crit, 5), fill = "red", alpha = 0.3) +
  geom_vline(xintercept = c(-t_crit, t_crit), color = "red", linetype = "dashed") +
  # La statistique observée est tellement extrême qu'elle sort du graphique
  annotate("segment", x = 3.5, xend = 5, y = 0.2, yend = 0.2,
           arrow = arrow(length = unit(0.2, "cm")), color = "blue") +
  annotate("text", x = 5, y = 0.22, hjust = 1, color = "blue",
           label = paste0("t observé = ", round(t_manuel, 1))) +
  labs(title = "Test d'hypothèse du coefficient de corrélation",
       subtitle = paste0("Loi de Student (df = ", n - 2, ") sous H0 | t = ",
                         round(t_manuel, 2), " | p-value = ", signif(p_manuel, 2)),
       caption = "En rouge : zones de rejet de H0 (α = 5 %)",
       x = "t", y = "Densité")

# Remarque : avec n = 333, la loi de Student est quasiment une loi normale.
# La p-value (≈ 3e-105) est minuscule : les sorties de tests de R l'affichent comme
# "< 2.2e-16". On rapporte "p < 0.001" plutôt qu'un nombre exact.

# Remarque : significatif ≠ fort. Avec un grand échantillon, une corrélation
# minuscule peut être "significative". Il faut interpréter la TAILLE de r
# (et son intervalle de confiance), pas seulement la p-value.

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

## 4.4 Visualisation des corrélations deux à deux ----

# Proposée dans le package {GGally}, la fonction ggpairs() permet 
# de visualiser :
#     - un density plot pour chaque variable quantitative
#     - pour chaque paire de variables quantitatives : 
#         - un scatter plot
#         - la corrélation

penguins |> 
  select(where(is.numeric)) |> 
  ggpairs()

# Appliquée à des variables de types différents, la fonction ggpairs() adapte
# le graphique au type de chaque paire de variables :
#     - quantitative vs quantitative : scatter plot, corrélation
#     - quantitative vs qualitative : boxplot, histogramme
#     - qualitative vs qualitative : bar plot
#     - diagonale : density plot (quantitative) ou bar plot (qualitative)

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



## 4.5 Matrice de corrélations ----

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

all.equal(cor_verif$r, r_manuel)
all.equal(cor_verif$t, t_manuel)
all.equal(cor_verif$p, p_manuel)   # FALSE : correlation() applique une correction de la p-value
all.equal(cor_verif$CI_low, r_lower)
all.equal(cor_verif$CI_high, r_upper)

# Pourquoi corriger ? Avec m tests réalisés au seuil de 5 %, la probabilité
# d'obtenir au moins un faux positif atteint 1 - 0.95^m si tous les H0 sont
# vraies (≈ 26 % pour m = 6, 64 % pour m = 20). On "ajuste" donc les p-values.

# Par défaut, correlation() applique la correction de Holm au calcul de la p-value, et propose
# également les corrections suivantes (cf. ?p.adjust) : 
#   - "none" ........ aucune correction
#   - "bonferroni" .. Bonferroni (contrôle du FWER, la plus conservatrice)
#   - "hochberg" .... Hochberg
#   - "hommel" ...... Hommel
#   - "BH" .......... Benjamini-Hochberg (contrôle du FDR : proportion de faux positifs
#                     parmi les résultats déclarés significatifs)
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

p_res <- combn(noms, 2) |>                  # toutes les paires de variables (une par colonne)
  t() |> 
  as.data.frame() |> 
  setNames(c("var1", "var2")) |> 
  as_tibble() |> 
  mutate(p = map2_dbl(var1, var2,
                      \(a, b) cor.test(penguins[[a]], penguins[[b]])$p.value)) |> 
  # 1) tri par ordre croissant
  arrange(p) |> 
  # 2) multiplication par (m - i + 1)
  mutate(m = n(),
         rang = row_number(),
         facteur = m - rang + 1,
         produit = facteur * p,
         # 3) monotonie (maximum cumulé) puis 4) plafonnement à 1
         p_holm = pmin(cummax(produit), 1))

p_res

# Comparaison avec les p-values renvoyées par correlation() et par p.adjust()
all.equal(sort(cor_table$p), p_res$p_holm)
all.equal(p.adjust(p_res$p, method = "holm"), p_res$p_holm)

## 4.6 Heatmap des coefficients de corrélation ----

# Le package {see}, de la suite {easystats}, propose des fonctions 
# de visualisation :

cor_table |> 
  summary(redundant = FALSE) |> 
  plot() +
  theme_blackboard()


## 4.7 Les pièges de la corrélation ----

### 4.7.1 Le quartet d'Anscombe ----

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
            sd_x = sd(x),
            sd_y = sd(y),
            r = cor(x, y),
            .by = jeu)

# ... et la même droite de régression (intercept ≈ 3, pente ≈ 0.5, R² ≈ 0.67)
anscombe_long |> 
  group_by(jeu) |> 
  group_modify(~ tidy(lm(y ~ x, data = .x)))

anscombe_long |> 
  summarise(r2 = summary(lm(y ~ x))$r.squared, .by = jeu)

# Cependant, la visualisation de ces paires de variables montrent des 
# données bien différentes ! 

anscombe_long |> 
  ggplot(aes(x, y)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  facet_wrap(~jeu)

# Ceci illustre l'importance fondamentale de ne pas se contenter de
# statistiques descriptives, et de visualiser les données.
#   - jeu 1 : relation linéaire "classique" (bruitée)
#   - jeu 2 : relation parabolique (le modèle linéaire est inadapté)
#   - jeu 3 : relation linéaire parfaite, perturbée par une valeur extrême
#   - jeu 4 : toute la corrélation est portée par un seul point (x constant sinon)

### 4.7.2 datasauRus ----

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

### 4.7.3 Relation parfaite mais non linéaire ----

set.seed(42)
non_lineaire <- tibble(x = runif(200, -3, 3), y = x^2)

cor(non_lineaire$x, non_lineaire$y)                       # Pearson : r ~ 0
cor(non_lineaire$x, non_lineaire$y, method = "spearman")  # Spearman : ~ 0 aussi
# alors que y est une fonction exacte de x !

non_lineaire |> 
  ggplot(aes(x, y)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  geom_smooth(method = "lm", formula = y ~ x + I(x^2), se = FALSE, color = "red")

# Pearson et Spearman mesurent des relations linéaire / monotone. Ici, la relation
# n'est pas monotone (décroissante puis croissante) : ces coefficients passent à côté.
# Un modèle avec un terme quadratique (en rouge) capture la relation.
# (Autres outils : corrélation de distance, information mutuelle.)

### 4.7.4 Paradoxe de Simpson ----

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
# de confusion (ici `species`, qui influence les deux variables) : 
#   - entre espèces : les Gentoo ont des becs longs mais fins, les Adelie des becs
#     courts mais épais => la relation "entre groupes" est négative
#   - au sein de chaque espèce : un bec plus long est aussi un bec plus épais
#     => la relation "intra-groupe" est positive
# Les observations ne sont pas indépendantes (elles sont regroupées par espèce) :
# l'hypothèse d'indépendance du test de corrélation n'est pas respectée.

penguins |> 
  summarise(r = cor(bill_length_mm, bill_depth_mm), .by = species)

# La régression multiple est l'outil de choix pour "contrôler" ce genre d'effet.

### 4.7.5 Sensibilité aux valeurs extrêmes ----

# Le coefficient de Pearson est sensible aux valeurs extrêmes, surtout sur de petits
# échantillons. Prenons 15 manchots Gentoo, puis ajoutons une erreur de saisie
# (masse de 7600 g pour 205 mm de nageoire) :

set.seed(2)
petit_echantillon <- penguins |> 
  filter(species == "Gentoo") |> 
  select(flipper_length_mm, body_mass_g) |> 
  slice_sample(n = 15) |> 
  mutate(point = "initial")

avec_erreur <- petit_echantillon |> 
  bind_rows(tibble(flipper_length_mm = 205, body_mass_g = 7600, point = "erreur"))

bind_rows(
  petit_echantillon |> mutate(jeu = "15 points"),
  avec_erreur |> mutate(jeu = "15 points + 1 erreur")
) |> 
  summarise(pearson = cor(flipper_length_mm, body_mass_g),
            spearman = cor(flipper_length_mm, body_mass_g, method = "spearman"),
            .by = jeu)

avec_erreur |> 
  ggplot(aes(flipper_length_mm, body_mass_g)) +
  geom_point(aes(color = point), size = 2) +
  geom_smooth(data = petit_echantillon, method = "lm", se = FALSE, color = "grey40") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  scale_color_manual(values = c(initial = "grey40", erreur = "red")) +
  labs(title = "Un seul point peut changer la corrélation",
       subtitle = "Droite grise : sans l'erreur ; droite rouge : avec l'erreur")

# Le coefficient de Spearman (calculé sur les rangs) est moins affecté.

### 4.7.6 Hétérogénéité de l'échantillon et étendue des valeurs ----

# La valeur de r dépend de l'étendue des valeurs observées dans l'échantillon.
# Pour l'ensemble des manchots, r(nageoire, masse) ≈ 0.87 ; mais au sein d'une
# seule espèce (variation plus restreinte) :

penguins |> 
  summarise(r = cor(flipper_length_mm, body_mass_g),
            n = n(),
            .by = species)

# Un même mécanisme biologique peut ainsi donner des corrélations très différentes
# selon la population échantillonnée.

### 4.7.7 Corrélation et causalité ----

# Une corrélation n'établit pas de relation de cause à effet. Une association peut
# provenir : 
#   - d'une relation causale dans un sens (X -> Y) ou dans l'autre (Y -> X)
#   - d'une cause commune (variable de confusion, cf. paradoxe de Simpson)
#   - du hasard (surtout si l'on teste de nombreuses paires de variables : cf. 
#     correction pour tests multiples)
# L'inférence causale repose sur le plan d'expérience (randomisation) et/ou sur
# des hypothèses supplémentaires, pas sur le coefficient de corrélation.

# 5. Régression linéaire simple ----

## 5.1 Variable explicative quantitative ----

# Modèle :  y = β0 + β1 * x + ε ,  ε ~ N(0, σ²) indépendants

#   - y ..... variable à expliquer
#   - β0 .... intercept (valeur de y quand x = 0)
#   - β1 .... pente (changement dans y pour une augmentation d'une unité dans x)
#   - x ..... variable explicative
#   - ε ..... erreurs (résidus)

# Question : de combien la masse varie-t-elle, en moyenne, pour +1 mm de nageoire ?

# Hypothèses du modèle (elles portent sur les ERREURS ε, pas sur la distribution
# de x ou de y) :
#   - Linéarité : E(y | x) = β0 + β1 * x
#   - Indépendance des erreurs
#   - Normalité des erreurs (importante pour les tests et intervalles de confiance
#     sur de petits échantillons ; l'estimation des coefficients n'en dépend pas)
#   - Homoscédasticité : variance des erreurs constante, quelle que soit la valeur de x
# On vérifiera ces hypothèses à la section 5.1.6.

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

# Interprétation : 
b1_manuel     # +1 mm de nageoire <=> +50 g de masse en moyenne
b0_manuel     # masse prédite pour une nageoire de 0 mm : une valeur négative,
              # sans signification biologique !

# L'intercept n'a de sens que si x = 0 est une valeur plausible (ce qui n'est pas le
# cas ici : les nageoires mesurent entre 172 et 231 mm). Prédire en dehors de
# l'étendue des données est une EXTRAPOLATION, risquée. Pour obtenir un intercept
# interprétable, on peut centrer x (cf. 5.1.8).

# Calcul des valeurs théoriques
y_pred <- b0_manuel + b1_manuel * x

# Calcul des résidus
residus <- y - y_pred

# Convention de nommage utilisée ici : 
#   SCT ... somme des carrés Totale
#   SCR ... somme des carrés de la Régression (expliquée par le modèle)
#   SCE ... somme des carrés des Erreurs (résiduelle)
# Attention : de nombreux ouvrages et cours francophones utilisent la convention
# inverse (SCE = expliquée, SCR = résiduelle) ; en anglais, SSR désigne tantôt
# "regression", tantôt "residual". Toujours préciser la convention utilisée !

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

# ... et on peut aussi le calculer à partir des résidus : 
all.equal(r2, 1 - SCE / SCT)

# Ici, r² ≈ 0.76 : 76 % de la variabilité de la masse est "expliquée" par la
# longueur des nageoires (au sens statistique, sans lien causal sous-entendu).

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

# Remarque : dans la figure ci-dessus, la position des étiquettes de texte est codée
# "en dur" (annotate) ; elle devra être adaptée si on change de jeu de données.

# Figure alternative : les sommes des carrés avec de VRAIS carrés.
# Nous travaillons avec les variables centrées-réduites et coord_fixed() (même
# échelle sur les deux axes) : un carré de côté d a bien une aire de d².
# Dans cette échelle, la droite de régression a pour intercept 0 et pour pente r.

set.seed(12)
carres <- penguins |> 
  mutate(zx = as.numeric(scale(flipper_length_mm)),
         zy = as.numeric(scale(body_mass_g)),
         zy_pred = r_manuel * zx) |> 
  slice_sample(n = 8)

bind_rows(
  carres |> transmute(panel = "SCT : (y - moyenne)²", zx, zy, y1 = 0, y2 = zy),
  carres |> transmute(panel = "SCR : (y prédit - moyenne)²", zx, zy, y1 = 0, y2 = zy_pred),
  carres |> transmute(panel = "SCE : (y - y prédit)²", zx, zy, y1 = zy_pred, y2 = zy)
) |> 
  mutate(cote = abs(y2 - y1),
         panel = fct_inorder(panel)) |> 
  ggplot() +
  geom_rect(aes(xmin = zx - cote, xmax = zx, ymin = pmin(y1, y2), ymax = pmax(y1, y2)),
            fill = "steelblue", color = "steelblue", alpha = 0.25) +
  geom_point(aes(zx, zy)) +
  geom_abline(intercept = 0, slope = r_manuel, color = "firebrick") +
  geom_hline(yintercept = 0, linetype = "dotted") +
  coord_fixed() +
  facet_wrap(~ panel) +
  labs(title = "Décomposition de la variabilité : SCT = SCR + SCE",
       subtitle = "8 observations tirées au hasard ; aire des carrés = écarts au carré",
       x = "Longueur des nageoires (centrée-réduite)",
       y = "Masse (centrée-réduite)")

# (L'égalité SCT = SCR + SCE porte sur l'ensemble des observations ; sur ce
# sous-ensemble de 8 points elle n'est pas exacte.)

### 5.1.3 Résolution matricielle ----

# La variable à expliquer est stockée dans un vecteur `y`
y <- penguins$body_mass_g

# La variable explicative est stockée dans une matrice `X`
# On place dans la première colonne des `1`, ce qui permet de prendre en compte
# l'intercept : 
# y = X β = b0 * 1 + b1 * x

X <- cbind(1, penguins$flipper_length_mm)
colnames(X) <- c("Intercept", "flipper_length_mm")
head(X)

# Utiliser les équations normales pour trouver beta : 
#   β = (X'X)^-1 X' y
beta <- solve(t(X) %*% X) %*% t(X) %*% y
beta

# En pratique, lm() n'inverse pas X'X : elle utilise une décomposition QR, plus
# stable numériquement. On peut déjà résoudre le système sans inverser la matrice :
solve(crossprod(X), crossprod(X, y))
qr.solve(X, y)

# Le conditionnement de X'X est très mauvais quand x est loin de 0 (nombre
# élevé = problème numériquement instable) ; centrer x l'améliore considérablement :
kappa(crossprod(X), exact = TRUE)
kappa(crossprod(cbind(1, x - mean(x))), exact = TRUE)

# Rappel des paramètres calculés au-dessus
b0_manuel
b1_manuel

n <- nrow(X)  # nombre d'observations
p <- ncol(X)  # nombre de paramètres estimés

# Calcul des prédictions
y_hat <- X %*% beta

# Matrice chapeau (hat matrix) H : "met un chapeau" sur y (y_hat = H y)
H <- X %*% solve(t(X) %*% X) %*% t(X)
all.equal(as.vector(H %*% y), as.vector(y_hat))
# Les termes diagonaux h_ii sont les "leviers" (leverage) des observations :
# plus h_ii est grand, plus l'observation i pèse sur sa propre prédiction.
# (cf. diagnostic de la section 5.1.6)

# Calcul des résidus
res2 <- y - y_hat

# Variance résiduelle (estimation de σ²) : on divise par (n - p) et non par n,
# car p paramètres ont été estimés
sigma2 <- sum(res2^2) / (n - p)
sqrt(sigma2)    # écart-type résiduel (en g) : erreur typique de prédiction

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

# Le test de la pente (H0 : β1 = 0) est équivalent au test du coefficient de
# corrélation (H0 : rho = 0) : même statistique t, même p-value.
all.equal(t_b1, t_manuel)

# F global = (SCR/1) / (SCE/(n-2)) ; en simple, F = t²

F_stat <- (SCR / 1) / (SCE / (n - 2))
c(F = F_stat, t_carre = t_b1^2)

### 5.1.4 Résolution à l'aide de lm() ----

# La fonction lm() permet de d'appliquer un modèle linéaire
model1 <- lm(body_mass_g ~ flipper_length_mm, data = penguins)

# (équivalent à lm(y ~ x) avec les vecteurs x et y créés plus haut, mais il est
# préférable de nommer les variables et de passer par `data` : les sorties sont
# plus lisibles et predict() est plus simple à utiliser)

# Afficher les coefficients estimés
model1
model1$coefficients

# Résultats complets
summary(model1)

# Lecture : 
#   - Estimate : pente = +50.2 g par mm (erreur-type : 1.5) ; la colonne `Pr(>|t|)`
#     teste H0 : coefficient = 0 (pour l'intercept, ce test a peu d'intérêt)
#   - Residual standard error : 393 g (écart-type résiduel, 331 = n - 2 ddl)
#   - Multiple R-squared : 0.76 ; Adjusted R-squared : pénalise le nombre de
#     variables explicatives (utile en régression multiple)
#   - F-statistic : test global du modèle (ici, F = t² de la pente)

# Intervalles de confiance à 95 % des coefficients : 
confint(model1)

# Vérification des résultats
model1$coefficients
b0_manuel
b1_manuel

head(model1$residuals)
head(residus)

head(model1$fitted.values)
head(y_pred)

summary(model1)$coefficients[, "Std. Error"]
std_errors

summary(model1)$coefficients[, "t value"]
t_val

summary(model1)$coefficients[, "Pr(>|t|)"]
p_val

# Les leviers calculés avec la matrice chapeau sont ceux de lm() :
all.equal(unname(hatvalues(model1)), unname(diag(H)))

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

### 5.1.6 Vérification des hypothèses (diagnostic des résidus) ----

# Un modèle n'a de valeur que si ses hypothèses sont raisonnablement vérifiées.
# On les examine à partir des résidus, avant d'interpréter les tests.

# Graphiques de diagnostic de base R :
#   1. Residuals vs Fitted ... linéarité (la courbe rouge doit être plate) 
#   2. Q-Q plot ............... normalité (points alignés sur la diagonale)
#   3. Scale-Location ......... homoscédasticité (dispersion constante)
#   4. Residuals vs Leverage .. observations influentes (distance de Cook)
par(mfrow = c(2, 2))
plot(model1)
par(mfrow = c(1, 1))

# Le package {performance} (suite {easystats}) propose un diagnostic complet
# (nécessite les packages {see} et {patchwork}) :
check_model(model1)

# Les mêmes graphiques avec ggplot2 : augment() ajoute aux données les valeurs
# ajustées (.fitted), les résidus (.resid, .std.resid), les leviers (.hat) 
# et les distances de Cook (.cooksd)
diag_data <- augment(model1, data = penguins)

# Linéarité et homoscédasticité : résidus vs valeurs ajustées
diag_data |> 
  ggplot(aes(.fitted, .resid)) +
  geom_point(alpha = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_smooth(se = FALSE) +
  labs(title = "Résidus vs valeurs ajustées",
       x = "Valeurs ajustées (g)", y = "Résidus (g)")

# Normalité des résidus : Q-Q plot
diag_data |> 
  ggplot(aes(sample = .std.resid)) +
  stat_qq() +
  stat_qq_line() +
  labs(title = "Q-Q plot des résidus standardisés",
       x = "Quantiles théoriques", y = "Quantiles observés")

# Observations influentes : levier (.hat) et distance de Cook (.cooksd)
diag_data |> 
  ggplot(aes(.hat, .std.resid, size = .cooksd)) +
  geom_point(alpha = 0.5) +
  labs(title = "Résidus standardisés vs levier",
       x = "Levier", y = "Résidus standardisés", size = "Distance de Cook")

diag_data |> 
  slice_max(.cooksd, n = 5) |> 
  select(species, flipper_length_mm, body_mass_g, .fitted, .resid, .hat, .cooksd)

# Un levier élevé = observation éloignée des autres sur x ; une distance de Cook
# élevée = observation qui modifie fortement les coefficients si on la retire.

# Tests statistiques (à manier avec prudence : sur de grands échantillons, ils
# détectent des écarts négligeables ; sur de petits, ils manquent de puissance.
# Les graphiques sont plus informatifs) :
check_normality(model1)
check_heteroscedasticity(model1)
check_outliers(model1)

# Indépendance : les observations ne sont-elles pas regroupées ? 
# Les résidus devraient être répartis au hasard entre les espèces :
diag_data |> 
  ggplot(aes(species, .resid, fill = species)) +
  geom_boxplot(show.legend = FALSE) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  scale_fill_manual(values = c("darkorange", "purple", "cyan4")) +
  labs(title = "Résidus du modèle par espèce",
       y = "Résidus (g)")

# Les Chinstrap ont des résidus en moyenne nettement négatifs : le modèle les 
# surestime. L'espèce est une information non prise en compte par le modèle (cf. le
# paradoxe de Simpson) : on s'oriente vers une régression multiple (cf. section 6).

### 5.1.7 Prédiction : intervalle de confiance vs intervalle de prédiction ----

# Prédire la masse de nouveaux manchots à partir de leur longueur de nageoire :
nouveaux_manchots <- tibble(flipper_length_mm = c(180, 200, 220))

predict(model1, newdata = nouveaux_manchots)

# Deux types d'incertitude : 
#   - intervalle de confiance : incertitude sur la masse MOYENNE des manchots ayant
#     cette longueur de nageoire (diminue quand n augmente)
#   - intervalle de prédiction : incertitude sur la masse d'UN manchot particulier
#     (inclut la variabilité résiduelle σ² : toujours plus large)
predict(model1, newdata = nouveaux_manchots, interval = "confidence")
predict(model1, newdata = nouveaux_manchots, interval = "prediction")

# Visualisation des deux intervalles
grille <- tibble(flipper_length_mm = seq(min(penguins$flipper_length_mm),
                                         max(penguins$flipper_length_mm),
                                         length.out = 100))

ic <- predict(model1, grille, interval = "confidence") |> as_tibble()
ip <- predict(model1, grille, interval = "prediction") |> as_tibble()

grille_pred <- grille |> 
  mutate(fit = ic$fit,
         ic_inf = ic$lwr, ic_sup = ic$upr,
         ip_inf = ip$lwr, ip_sup = ip$upr)

ggplot() +
  geom_point(data = penguins, aes(flipper_length_mm, body_mass_g),
             color = "grey60", alpha = 0.6) +
  geom_ribbon(data = grille_pred,
              aes(flipper_length_mm, ymin = ip_inf, ymax = ip_sup),
              fill = "steelblue", alpha = 0.15) +
  geom_ribbon(data = grille_pred,
              aes(flipper_length_mm, ymin = ic_inf, ymax = ic_sup),
              fill = "steelblue", alpha = 0.5) +
  geom_line(data = grille_pred, aes(flipper_length_mm, fit),
            color = "steelblue", linewidth = 1) +
  labs(title = "Régression linéaire : intervalles de confiance et de prédiction",
       subtitle = "Bande foncée : IC à 95 % de la moyenne ; bande claire : intervalle de prédiction à 95 %",
       x = "Longueur des nageoires (mm)", y = "Masse (g)")

# Remarque : geom_smooth(method = "lm") n'affiche que l'intervalle de confiance.
# Environ 95 % des points devraient se situer dans la bande de prédiction.
# Les bandes s'élargissent aux extrémités des valeurs de x (levier plus fort).

# Extrapolation : prédire hors de l'étendue des données est risqué
predict(model1, newdata = tibble(flipper_length_mm = c(0, 250)))

### 5.1.8 Régression linéaire sur variables centrées réduites ----

# En CENTRANT x (x - moyenne), l'intercept devient la masse moyenne (valeur prédite
# pour une nageoire de longueur moyenne) ; la pente est inchangée.
lm(body_mass_g ~ I(flipper_length_mm - mean(flipper_length_mm)), data = penguins)
mean(penguins$body_mass_g)

# En CENTRANT-RÉDUISANT x, l'intercept est toujours la masse moyenne, mais la pente
# est multipliée par sd(x) : c'est la variation de masse pour +1 écart-type de 
# longueur de nageoire.
lm(body_mass_g ~ scale(flipper_length_mm), data = penguins)
coef(model1)[2] * sd(penguins$flipper_length_mm)

# En standardisant les deux variables, la pente devient le coefficient de corrélation
lm(scale(body_mass_g) ~ scale(flipper_length_mm), data = penguins)$coefficients[2]
r_manuel

### 5.1.9 Asymétrie de la régression et régression vers la moyenne ----

# La régression de y sur x n'est pas la régression de x sur y : 
model_inverse <- lm(flipper_length_mm ~ body_mass_g, data = penguins)

# Le produit des deux pentes est égal à r² (et non à 1) :
coef(model1)[2] * coef(model_inverse)[2]
r_manuel^2

# Les deux droites ne coïncident que si |r| = 1. Plus |r| est faible, plus elles
# s'écartent (la pente de la droite de régression est "écrasée" vers l'horizontale).
penguins |> 
  ggplot(aes(flipper_length_mm, body_mass_g)) +
  geom_point(color = "grey60", alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue") +
  # droite de la régression de x sur y, tracée dans le même repère
  geom_abline(intercept = -coef(model_inverse)[1] / coef(model_inverse)[2],
              slope = 1 / coef(model_inverse)[2],
              color = "firebrick") +
  labs(title = "Régression de y sur x (bleu) et de x sur y (rouge)",
       x = "Longueur des nageoires (mm)", y = "Masse (g)")

# Conséquence : la "régression vers la moyenne" (Galton). Un manchot dont les
# nageoires sont à +2 écarts-types de la moyenne a une masse prédite à +2 * r ≈ 
# +1.7 écarts-types : moins extrême, car la corrélation n'est pas parfaite.

## 5.2 Variable explicative qualitative ----

# Dans le cas d'une régression linéaire avec une variable explicative
# qualitative, cette dernière est "recodée" en variable dite "dummy".

# Par défaut dans R : contraste "treatment" (la 1re modalité = référence)

# Modèle : y = β0 + β1 * 1(Chinstrap) + β2 * 1(Gentoo) + ε
# où 1(Chinstrap) vaut 1 pour un manchot Chinstrap et 0 sinon (idem pour Gentoo) :
#   - Adelie (référence) : masse moyenne = β0
#   - Chinstrap : masse moyenne = β0 + β1
#   - Gentoo : masse moyenne = β0 + β2

# Une variable qualitative à k modalités est codée par k - 1 variables indicatrices
# (dummy) : avec k colonnes + l'intercept, la matrice X serait de rang déficient
# (la somme des k indicatrices vaut 1, soit la colonne de l'intercept).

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

model2_gentoo <- lm(y ~ species_f)     # y = body_mass_g (défini plus haut)
summary(model2_gentoo)

# Les moyennes de la variable à expliquer sont maintenant comparées à la
# moyenne de la modalité de référence, `Gentoo`.

### 5.2.3 Modèle sans intercept ----

# Un modèle linéaire sans intercept retourne les moyennes par modalité :
lm(y ~ 0 + species_f)

# Attention : dans un modèle sans intercept, 
#   - les tests t sur les coefficients testent H0 : moyenne = 0 (sans intérêt ici)
#   - le R² est calculé autrement (sans centrage sur la moyenne) et est artificiellement
#     élevé : il ne doit pas être comparé à celui du modèle avec intercept
summary(lm(y ~ 0 + species_f))$r.squared
summary(model2)$r.squared

# Le package {rstatix} propose des fonctions permettant le calcul de 
# statistiques descriptives, utilisables à l'aide de pipes :
penguins |> 
  group_by(species) |> 
  get_summary_stats(body_mass_g, type = "mean")

### 5.2.4 Contrastes "somme" ----

# Dans ce type de modèle, l'intercept représente la moyenne des moyennes de chaque
# modalité (aussi appelé "grand mean"), et les coefficients représentent l'écart de
# chaque modalité à cette moyenne des moyennes.
# Attention : ce n'est pas la moyenne générale des observations, sauf si les
# effectifs sont équilibrés (ce qui n'est pas le cas ici).

lm(body_mass_g ~ species, data = penguins,
   contrasts = list(species = contr.sum))

penguins |> 
  summarise(moy_intra = mean(body_mass_g),
            .by = species) |> 
  mutate(moy_inter = mean(moy_intra),
         diff = moy_intra - moy_inter)

mean(penguins$body_mass_g)     # moyenne générale des observations (différente)

# species1 ....... Adelie
# species2 ....... Chinstrap
# Gentoo n'a pas de coefficient : son écart est l'opposé de la somme des autres
#   (la somme des écarts est nulle)
-sum(coef(lm(body_mass_g ~ species, data = penguins,
             contrasts = list(species = contr.sum)))[2:3])

# Attention ! En présence d'interactions, le codage influence l'interprétation
# des effets "principaux" et les tests de type III (cf. ANOVA)

### 5.2.5 ANOVA à un facteur ----

# L'ANOVA (Analysis Of Variance) compare les moyennes entre modalités.
# L'ANOVA à un facteur (une seule variable explicative qualitative) est en 
# réalité une régression linéaire.

anova(model2)
# F-value de l'effet espèce (un seul test, 2 degrés de liberté `df` au numérateur,
# n - 3 = 330 au dénominateur).
# F = (variabilité entre groupes / ddl) / (variabilité intra-groupe / ddl)

aov(body_mass_g ~ species, data = penguins) |> 
  summary()

# ANOVA à l'aide de {rstatix}
penguins |> 
  anova_test(body_mass_g ~ species)

# Calcul de la taille d'effet (part de variance expliquée par le modèle).
# Le package {effectsize} (suite {easystats}) propose des fonctions 
# permettant le calcul de la taille d'effet :
eta_sq <- effectsize::eta_squared(model2)
eta_sq

# Pour un modèle à un seul facteur, η² est égal au R² du modèle linéaire :
all.equal(eta_sq$Eta2, summary(model2)$r.squared)

# Les fonctions interpret_...() permettent d'interpréter une taille d'effet :
interpret_eta_squared(eta_sq$Eta2)

# Pour afficher les seuils et les interprétations : 
eta_sq_rules <- interpret_eta_squared(es = 0.5, rules = "field2013")
attributes(eta_sq_rules)$rules

# Visualisation : variabilité entre groupes (écart des moyennes de groupe à la
# moyenne générale) et variabilité intra-groupe (écart des observations à la
# moyenne de leur groupe)
penguins |> 
  ggplot(aes(x = species, y = body_mass_g, color = species)) +
  geom_jitter(width = 0.15, alpha = 0.5, show.legend = FALSE) +
  stat_summary(fun.data = mean_se, color = "black", size = 0.8) +
  geom_hline(yintercept = mean(penguins$body_mass_g), linetype = "dotted") +
  scale_color_manual(values = c("darkorange", "purple", "cyan4")) +
  labs(title = "Masse corporelle par espèce",
       subtitle = "Points noirs : moyennes ± erreur-type ; pointillés : moyenne générale",
       x = "Espèce", y = "Masse (g)")

# Hypothèses de l'ANOVA : mêmes que celles de la régression linéaire (résidus
# indépendants, normaux, de variance identique entre les groupes) : 
check_normality(model2)
check_homogeneity(model2)

# Alternatives si les hypothèses ne sont pas respectées : 
oneway.test(body_mass_g ~ species, data = penguins)   # ANOVA de Welch (variances inégales)
kruskal.test(body_mass_g ~ species, data = penguins)  # Kruskal-Wallis (non paramétrique)

# L'ANOVA à un facteur avec un F significatif indique seulement
# qu'au moins une des modalités diffère des autres, sans préciser
# la modalité (ou les modalités) concernées.

# Il est nécessaire de réaliser des tests post-hoc de comparaison de
# moyennes deux à deux, et de corriger pour la multiplicité des
# tests (corrections de Tukey, de Holm, ...)

# Le package {modelbased} (suite {easystats}) propose des fonctions
# permettant d'effectuer ces comparaisons :

# Moyennes des modalités
estimate_means(model = model2, by = "species")  

# Comparaisons deux à deux 
estimate_contrasts(model2, contrast = "species", p_adjust = "tukey")
estimate_contrasts(model2, contrast = "species", p_adjust = "holm")

# Le package {emmeans} permet également d'effectuer ces tests post-hoc
# (alternative classique ; ajustement de Tukey par défaut pour les comparaisons
# deux à deux)
emmeans(model2, pairwise ~ species)

### 5.2.6 Comparaison de deux modalités ----

levels(penguins$sex)     # "female" "male" : la modalité de référence est "female"

model_sex <- lm(body_mass_g ~ sex, data = penguins)
summary(model_sex)

# Ce modèle compare la moyenne de la masse chez les mâles à la moyenne de la masse
# chez les femelles : `sexmale` est l'écart (mâles - femelles).

# Pour deux modalités, on peut utiliser un test t de Student (variances égales) :
t_student <- t.test(body_mass_g ~ sex, data = penguins, var.equal = TRUE)
t_student

# Le test t de Student est équivalent à la régression linéaire : même |t|, même
# p-value (le signe de t diffère : t.test() calcule female - male, lm() calcule
# male - female).
all.equal(unname(abs(t_student$statistic)),
          abs(summary(model_sex)$coefficients["sexmale", "t value"]))
all.equal(t_student$p.value,
          summary(model_sex)$coefficients["sexmale", "Pr(>|t|)"])

# La fonction t.test() de R considère par défaut que les variances des modalités
# sont différentes (`var.equal = FALSE`) : c'est le test de Welch, qui corrige les
# degrés de liberté. Il est plus robuste, mais ne coïncide plus exactement avec lm().
t.test(body_mass_g ~ sex, data = penguins)

# Pour deux groupes, F = t² : 
anova(model_sex)

# Taille d'effet : d de Cohen (écart des moyennes en unités d'écart-type poolé)
cohens_d(body_mass_g ~ sex, data = penguins)

### 5.2.7 Résolution matricielle ----

# Rappel : 
# model2 <- lm(body_mass_g ~ species, data = penguins)

X <- model.matrix(~ species, data = penguins)

# Chaque ligne de X contient : 1 (intercept), puis les indicatrices de Chinstrap
# et de Gentoo (Adelie = ligne avec 0 et 0). Colonnes : "(Intercept)",
# "speciesChinstrap", "speciesGentoo".
head(X)
colnames(X)

# Utiliser les équations normales pour trouver beta
beta <- solve(t(X) %*% X) %*% t(X) %*% y
beta


# model_sex <- lm(body_mass_g ~ sex, data = penguins)
X <- model.matrix(~ sex, data = penguins)

# Utiliser les équations normales pour trouver beta
beta <- solve(t(X) %*% X) %*% t(X) %*% y
beta

# 6. Pour aller plus loin ----

## 6.1 Contrôler une variable de confusion : la régression multiple ----

# Le diagnostic (5.1.6) et le paradoxe de Simpson (4.7.4) montrent que l'espèce
# structure les données. Ajoutons-la au modèle :
model_multi <- lm(body_mass_g ~ flipper_length_mm + species, data = penguins)
summary(model_multi)

# La pente de `flipper_length_mm` (≈ 40.6 g/mm) est maintenant une pente "à espèce
# constante" (intra-espèce), différente de la pente "brute" de 50.2 g/mm qui
# mélangeait les différences entre espèces et entre individus.

# Comparaison des deux modèles :
anova(model1, model_multi)
compare_performance(model1, model_multi)

penguins |> 
  ggplot(aes(flipper_length_mm, body_mass_g)) +
  geom_point(aes(color = species), alpha = 0.6) +
  scale_color_manual(values = c("darkorange", "purple", "cyan4")) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  geom_smooth(aes(color = species), method = "lm", se = FALSE) +
  labs(title = "Pente globale (noir) vs pentes par espèce",
       x = "Longueur des nageoires (mm)", y = "Masse (g)")

## 6.2 Transformation logarithmique (relations allométriques) ----

# En biologie, les relations entre mesures sont souvent des lois de puissance :
# y = a * x^b  <=>  log(y) = log(a) + b * log(x)
model_log <- lm(log(body_mass_g) ~ log(flipper_length_mm), data = penguins)
summary(model_log)

# Interprétation : +1 % de longueur de nageoire <=> environ +2.3 % de masse
# (b ≈ 2.3 ; à comparer à l'exposant 3 attendu entre une masse et une longueur en
# cas de croissance isométrique).
# Attention : le R² d'un modèle sur log(y) n'est pas comparable à celui d'un
# modèle sur y (variables à expliquer différentes).

## 6.3 Concepts non abordés ici ----

#   - Indépendance des observations : données regroupées (par site, individu, année)
#     => modèles mixtes
#   - Variables à expliquer non gaussiennes (comptages, proportions, binaire)
#     => modèles linéaires généralisés (GLM)
#   - Régression robuste (aux valeurs extrêmes) ; tests de permutation et bootstrap
#     (intervalles de confiance sans hypothèse de normalité)
#   - Sur-ajustement et validation croisée : un modèle évalué sur les données qui
#     ont servi à l'ajuster est trop optimiste
#   - Puissance statistique et taille d'échantillon ; erreurs de type I et II ;
#     différence entre significativité statistique et importance pratique
#   - Rapporter les résultats : estimation + intervalle de confiance + taille d'effet,
#     pas seulement la p-value

# Bonus : Résolution à l'aide d'une descente de gradient ----

# Approche utilisée pour l'optimisation de paramètres d'un réseau de neurones.
# Principe : au lieu de la solution analytique, on part de paramètres aléatoires et on
# les améliore pas à pas en "descendant la pente" de la fonction de coût.

penguins |> 
  ggplot(aes(x = flipper_length_mm, y = body_mass_g)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE)

lm(body_mass_g ~ flipper_length_mm, data = penguins)

# Nous centrons-réduisons les variables : avec des variables d'ordre de grandeur 1,
# la descente de gradient converge facilement (avec les variables brutes, les deux
# paramètres ont des échelles très différentes et le taux d'apprentissage doit être
# choisi avec beaucoup de soin).
# as.numeric() transforme la matrice renvoyée par scale() en simple vecteur.

xs <- as.numeric(scale(penguins$flipper_length_mm))
ys <- as.numeric(scale(penguins$body_mass_g))

# Solution analytique dans l'échelle centrée-réduite (intercept = 0, pente = r)
b1_std <- cov(xs, ys) / var(xs)
b0_std <- mean(ys) - b1_std * mean(xs)
c(b0_std = b0_std, b1_std = b1_std)

# ŷ = b + w * x
#   b ..... bias (intercept)
#   w ..... weight (slope)

# Initialiser les paramètres aléatoirement
set.seed(42)
w0 <- rnorm(1)
b0 <- rnorm(1)

# Fonction de coût : Mean Squared Error
y_pred <- b0 + w0 * xs
error <- ys - y_pred
mse <- mean(error^2)
mse

# Droite initiale (rouge) et solution analytique (bleu)
tibble(xs, ys) |> 
  ggplot(aes(x = xs, y = ys)) +
  geom_point(alpha = 0.5, color = "grey60") +
  geom_abline(slope = w0, intercept = b0, color = "red") +
  geom_abline(slope = b1_std, intercept = b0_std, color = "steelblue", linetype = "dashed") +
  coord_fixed() +
  labs(title = "Point de départ aléatoire (rouge) et solution des MCO (bleu)",
       x = "Longueur des nageoires (centrée-réduite)",
       y = "Masse (centrée-réduite)")

# Calcul des gradients : dérivées partielles de la fonction de coût
#   loss = 1/n * sum(error^2),  avec error = y - (b + w * x)
#   d_loss / d_w = -2/n * sum(error * x)
#   d_loss / d_b = -2/n * sum(error)

# Mise à jour des paramètres (on se déplace dans la direction opposée au gradient)
#   w = w - alpha * d_loss / d_w
#   b = b - alpha * d_loss / d_b

# Boucle : 
# 1. Calcul des prédictions
# 2. Calcul de la fonction de coût
# 3. Calcul des gradients
# 4. Mise à jour des paramètres

# Hyper-paramètres : 
#   - learning rate (taux d'apprentissage) : définit la vitesse de modification des paramètres
#   - epochs : nb de fois que l'ensemble des données passe dans la boucle
#     (ici, tout le jeu de données est utilisé à chaque étape : on parle de descente
#     de gradient "batch" ; en pratique on utilise souvent des sous-ensembles
#     aléatoires (mini-batch / stochastique))

epochs <- 50
lr <- 0.1

w_hist <- c(w0, rep(NA, epochs))
b_hist <- c(b0, rep(NA, epochs))
loss <- vector("numeric", epochs)

for (epoch in 1:epochs) {
  
  # Calcul des prédictions (forward pass)
  y_pred <- b_hist[epoch] + w_hist[epoch] * xs
  
  # Calcul de la fonction de coût (loss)
  error <- ys - y_pred
  loss[epoch] <- mean(error^2) 
  
  # Calcul des gradients
  w_grad <- -2 * mean(error * xs)
  b_grad <- -2 * mean(error)
  
  # Mise à jour des paramètres
  w_hist[epoch + 1] <- w_hist[epoch] - lr * w_grad
  b_hist[epoch + 1] <- b_hist[epoch] - lr * b_grad
  
}

# Paramètres finaux vs solution analytique
c(w = w_hist[epochs + 1], b = b_hist[epochs + 1])
c(w = b1_std, b = b0_std)

# Évolution des droites au fil des itérations (de plus en plus foncées)
tibble(epoch = 0:epochs, w = w_hist, b = b_hist) |> 
  ggplot() +
  geom_point(data = tibble(xs, ys), aes(xs, ys), color = "grey80") +
  geom_abline(aes(slope = w, intercept = b, color = epoch), linewidth = 0.4) +
  scale_color_viridis_c(direction = -1) +
  coord_fixed() +
  labs(title = "Descente de gradient : évolution de la droite",
       x = "Longueur des nageoires (centrée-réduite)",
       y = "Masse (centrée-réduite)")

# Évolution de la fonction de coût
tibble(epoch = 1:epochs, loss = loss) |> 
  ggplot(aes(epoch, loss)) +
  geom_line() +
  geom_point() +
  labs(title = "Fonction de coût (MSE) au cours des itérations",
       x = "Itération", y = "MSE")

# Retour à l'échelle d'origine (mm et g) :
#   b1 = w * sd(y) / sd(x) ;  b0 = mean(y) - b1 * mean(x)
b1_gd <- w_hist[epochs + 1] * sd(penguins$body_mass_g) / sd(penguins$flipper_length_mm)
b0_gd <- mean(penguins$body_mass_g) - b1_gd * mean(penguins$flipper_length_mm)
c(b0 = b0_gd, b1 = b1_gd)
coef(model1)

# Paysage de la fonction de coût et trajectoire de la descente de gradient
paysage <- expand_grid(w = seq(-0.5, 2, length.out = 80),
                       b = seq(-1.5, 1.5, length.out = 80)) |> 
  mutate(loss = map2_dbl(w, b, \(w, b) mean((ys - (b + w * xs))^2)))

ggplot(paysage, aes(w, b, z = loss)) +
  geom_contour_filled(bins = 12) +
  geom_path(data = tibble(w = w_hist, b = b_hist), aes(w, b),
            inherit.aes = FALSE, color = "white", linewidth = 0.6) +
  geom_point(data = tibble(w = w_hist, b = b_hist), aes(w, b),
             inherit.aes = FALSE, color = "white", size = 1) +
  annotate("point", x = b1_std, y = b0_std, color = "red", size = 3) +
  labs(title = "Fonction de coût en fonction de (w, b)",
       subtitle = "Trajectoire de la descente de gradient (blanc) vers le minimum (rouge)",
       fill = "MSE")

# Influence du taux d'apprentissage : trop petit => convergence lente ;
# trop grand => oscillations, voire divergence (ici, divergence pour lr > 1)

descente_gradient <- function(lr, epochs, w_init, b_init, x = xs, y = ys) {
  w <- w_init
  b <- b_init
  res <- vector("list", epochs)
  for (e in 1:epochs) {
    error <- y - (b + w * x)
    res[[e]] <- tibble(epoch = e, loss = mean(error^2))
    w <- w - lr * (-2 * mean(error * x))
    b <- b - lr * (-2 * mean(error))
  }
  bind_rows(res)
}

map(c(0.01, 0.1, 0.9, 1.05), \(lr) descente_gradient(lr, 30, w0, b0) |> mutate(lr = lr)) |> 
  bind_rows() |> 
  ggplot(aes(epoch, loss, color = factor(lr))) +
  geom_line() +
  scale_y_log10() +
  labs(title = "Influence du taux d'apprentissage",
       x = "Itération", y = "MSE (échelle logarithmique)", color = "lr")
