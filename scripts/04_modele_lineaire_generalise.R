# Modèles Linéaires Généralisés (GLM)

# Packages ----

library(tidyverse)
library(ggdist)
library(DHARMa)
library(ISLR2)

theme_set(theme_bw())

# Data ----

data("iris")
head(iris)

# Models ----

mod1 <- glm(Sepal.Length ~ Species, data = iris)

summary(mod1)

summary(lm(Sepal.Length ~ Species, data = iris))

# Changer l'ordre des modalités
iris$sp <- relevel(iris$Species, "versicolor")

mod2 <- glm(Sepal.Length ~ sp, data = iris)
summary(mod2)

# t value = Estimate / Std. Error
summary(mod2)$coefficients[, "Estimate"] / summary(mod2)$coefficients[, "Std. Error"]

# Null deviance vs. Residual deviance (relation entre les 2 : chi-square)
# 149 df : 150 obs - 1 
# 147 df : 150 obs - 3 classes
null_model <- glm(Sepal.Length ~ 1, data = iris)
summary(null_model)

null_model$coefficients
mean(iris$Sepal.Length)

# QC du modèle ----

fivenum(mod1$residuals)

# on cherche : 
#   - médiane ~ 0
#   - Q1 et Q3 similaires en valeurs absolues
#   - min et max similaires en valeurs absolues et < 3

# Interprétation du modèle ----

simulationOutput <- simulateResiduals(fittedModel = mod1)
plot(simulationOutput)

# Diamonds ----

data("diamonds")
head(diamonds)

mod2 <- glm(price ~ carat, data = diamonds)

summary(mod2)
fivenum(mod2$residuals)

simulationOutput <- simulateResiduals(fittedModel = mod2)
plot(simulationOutput)


mod3 <- glm(price ~ carat + color + table, data = diamonds)
summary(mod3)
fivenum(mod3$residuals)

# Poisson regression ----

data("Bikeshare")
head(Bikeshare)
glimpse(Bikeshare)

Bikeshare |> 
  ggplot(aes(x = temp, y = bikers)) +
  geom_point(alpha = 0.1) +
  facet_wrap(~ weathersit)

Bikeshare |> 
  ggplot(aes(x = temp, y = bikers)) +
  geom_point(alpha = 0.1) +
  facet_wrap(~ workingday)

mod4 <- glm(bikers ~ temp + workingday + weathersit,
            data = Bikeshare,
            family = "poisson")

summary(mod4)

mod4 |> broom::tidy()

model.frame(mod4)
model.matrix(mod4)

# Quand toutes les variables explicatives sont nulles,
# le nombre attendu de cyclistes devient
exp(unname(mod4$coefficients[1]))

# Pour chaque unité supplémentaire de `temp`, le nombre
# de cyclistes attendu augmente de exp(2.13) ~ 8.4
exp(unname(mod4$coefficients[2]))

# Pour un jour travaillé, ce nombre diminue de :
exp(unname(mod4$coefficients[3]))  # baisse de 1 %

# Pour une météo nuageuse / brumeuse, le nb diminue de
exp(unname(mod4$coefficients[4]))  # baisse de 4 %

Bikeshare |> 
  ggplot(aes(x = temp, y = bikers)) +
  geom_point(alpha = 0.05) +
  geom_smooth(method = "glm", se = FALSE,
              method.args = list(family = "poisson")) +
  facet_wrap(~ workingday)

Bikeshare |> 
  ggplot(aes(x = temp, y = bikers, color = weathersit)) +
  geom_point(alpha = 0.05) +
  geom_smooth(method = "glm", se = FALSE,
              method.args = list(family = "poisson")) +
  facet_wrap(~ workingday) +
  scale_color_brewer(palette = "Dark2")
