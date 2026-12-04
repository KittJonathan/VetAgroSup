# Analyses univariées

# Table des matières ----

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



# 3. Exploration des variables ----


## 3.2 Variables quantitatives ----

### 3.2.3 Visualisation de la distribution ----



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
