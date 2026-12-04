# =============================================================================
# Analyse des données COV (aires de Fusarium à j+1)
# Stack : tidyverse + easystats (+ glmmTMB pour les modèles mixtes)
# =============================================================================
# Prérequis (à lancer une fois) :
# install.packages(c("tidyverse", "easystats", "glmmTMB"))

library(tidyverse)
library(easystats)   # insight, datawizard, performance, parameters, see, modelbased, report...
library(glmmTMB)

chemin <- "Données_-_COV.csv"   # <- adapter si besoin
dir.create("figures", showWarnings = FALSE)
theme_set(theme_modern())

# -----------------------------------------------------------------------------
# 1. IMPORT ET NETTOYAGE
# -----------------------------------------------------------------------------

# Tout est lu en texte : les décimales sont mélangées ("17,589" et 11.932).
# brut <- read_csv(chemin, col_types = cols(.default = col_character()))
brut <- read_csv("data/Données - COV.csv")

cov_large <- brut |>
  mutate(across(-nom_ech, \(x) as.numeric(str_replace(x, ",", "\\."))))

# Colonnes entièrement vides (nbr_colonies, concentration, vitesse, j+3...)
cols_vides <- names(cov_large)[map_lgl(cov_large, \(x) all(is.na(x)))]
message("Colonnes 100 % vides supprimées (", length(cols_vides), ") : ",
        str_c(cols_vides, collapse = ", "))

cov_large <- cov_large |>
  remove_empty_columns() |>
  rename_with(\(x) str_remove(x, "_fusa_j\\+1$"))   # c1_aire, c2_aire, ...

# Décodage de nom_ech : groupe + numéro de condition + réplicat
# (ex. "ACS3B" -> groupe ACS, num 3, réplicat B ; "TB1" -> TB, 1, pas de réplicat)
decode_nom <- function(x) {
  m <- str_match(x, "^(ACS|TA|TB|C|V)(\\d*)([ABC]?)$")
  tibble(
    groupe    = m[, 2],
    num       = na_if(m[, 3], ""),
    replicat  = na_if(m[, 4], "")
  )
}

cov_large <- bind_cols(decode_nom(brut$nom_ech), cov_large) |>
  relocate(nom_ech) |>
  mutate(
    condition = if_else(is.na(num), groupe, str_c(groupe, num)),
    groupe    = factor(groupe, levels = c("C", "ACS", "V", "TA", "TB"))
  )

stopifnot("Noms d'échantillons non décodés" = !anyNA(cov_large$groupe))

# Échantillons atypiques à vérifier avec l'expérimentateur
a_verifier <- cov_large |> filter(is.na(replicat))
print(a_verifier |> select(nom_ech, groupe, condition, ends_with("_aire")))

# --- Format "par échantillon" (une ligne = une boîte) ---
aires <- select(cov_large, matches("^c\\d_aire$"))

cov_ech <- cov_large |>
  mutate(
    n_obj    = rowSums(!is.na(aires)),
    aire_tot = rowSums(aires, na.rm = TRUE),
    aire_max = do.call(pmax, c(aires, na.rm = TRUE)),
    part_max = aire_max / aire_tot
  )

# --- Format long (une ligne = un objet détecté) ---
cov_long <- cov_large |>
  pivot_longer(
    matches("^c\\d_aire$"),
    names_to = "objet", names_pattern = "c(\\d)_aire",
    values_to = "aire", values_drop_na = TRUE
  ) |>
  mutate(objet = as.integer(objet))

write_csv(cov_ech,  "cov_par_echantillon.csv")
write_csv(cov_long, "cov_objets_long.csv")

# -----------------------------------------------------------------------------
# 2. EXPLORATION
# -----------------------------------------------------------------------------
data_codebook(cov_ech |> select(nom_ech, groupe, condition, replicat,
                                n_obj, aire_tot, aire_max, part_max))

resume_groupe <- cov_ech |>
  group_by(groupe) |>
  summarise(
    n_ech       = n(),
    n_cond      = n_distinct(condition),
    n_obj_moy   = mean(n_obj),
    aire_moy    = mean(aire_tot),
    aire_sd     = sd(aire_tot),
    aire_med    = median(aire_tot),
    aire_min    = min(aire_tot),
    aire_max    = max(aire_tot),
    .groups = "drop"
  )
print(resume_groupe, width = Inf)

# Valeurs extrêmes (aire totale)
check_outliers(cov_ech$aire_tot)

# Aire de chaque objet : distribution probablement bimodale
# (petits fragments vs grande colonie) -> à discuter avec l'expérimentateur
p_hist <- ggplot(cov_long, aes(aire)) +
  geom_histogram(bins = 25, fill = "steelblue", colour = "white") +
  labs(x = "Aire d'un objet", y = "Effectif",
       title = "Distribution des aires individuelles (j+1)")
p_hist

p_box <- ggplot(cov_ech, aes(groupe, aire_tot, colour = groupe)) +
  geom_boxplot(outlier.shape = NA, width = 0.5) +
  geom_jitter(width = 0.12, size = 2, alpha = 0.8) +
  guides(colour = "none") +
  labs(x = NULL, y = "Aire totale par boîte",
       title = "Aire totale par groupe",
       subtitle = "TA et TB : n = 2, descriptif uniquement")
p_box

p_cond <- ggplot(cov_ech, aes(condition, aire_tot, colour = replicat)) +
  geom_point(size = 2.5) +
  facet_grid(~groupe, scales = "free_x", space = "free_x") +
  labs(x = "Condition", y = "Aire totale", colour = "Réplicat",
       title = "Cohérence entre réplicats A/B/C") +
  theme(axis.text.x = element_text(angle = 60, hjust = 1))
p_cond

p_nobj <- ggplot(cov_ech, aes(factor(n_obj), fill = groupe)) +
  geom_bar(position = position_dodge2(preserve = "single")) +
  labs(x = "Nombre d'objets par boîte", y = "Effectif", fill = "Groupe")
p_nobj

ggsave("figures/hist_aires_objets.png",   p_hist, width = 7, height = 4, dpi = 200)
ggsave("figures/boxplot_aire_totale.png", p_box,  width = 7, height = 4.5, dpi = 200)
ggsave("figures/replicats_par_condition.png", p_cond, width = 9, height = 4.5, dpi = 200)
ggsave("figures/nb_objets.png",           p_nobj, width = 7, height = 4, dpi = 200)

# Part d'objets "petits" (SEUIL ARBITRAIRE, à valider avec le contexte biologique)
seuil_petit <- 5
cov_long |>
  mutate(petit = aire < seuil_petit) |>
  group_by(groupe) |>
  summarise(n_objets = n(), prop_petits = mean(petit), .groups = "drop") |>
  print()

# -----------------------------------------------------------------------------
# 3. MODÈLES
# -----------------------------------------------------------------------------
# Comparaison principale : C, ACS, V (TA/TB n = 2 : trop peu pour inférer)
d_mod <- cov_ech |>
  filter(groupe %in% c("C", "ACS", "V")) |>
  droplevels() |>
  mutate(n_sup = n_obj - 1)   # n_obj >= 1 toujours -> on modélise le nb d'objets "en plus"

# --- 3a. Aire totale : Gamma, lien log (variable positive, asymétrique) ---
m_gamma_glm <- glm(aire_tot ~ groupe, data = d_mod, family = Gamma(link = "log"))

# Version mixte : les réplicats A/B/C sont imbriqués dans la condition
# (Attention : si "num" n'est pas un simple identifiant de réplication
#  mais une dose / un temps, mieux vaut en faire un effet fixe.)
m_gamma_mix <- glmmTMB(aire_tot ~ groupe + (1 | condition),
                       data = d_mod, family = Gamma(link = "log"))

compare_performance(m_gamma_glm, m_gamma_mix)
check_model(m_gamma_glm)                 # diagnostics visuels
check_singularity(m_gamma_mix)           # TRUE = variance aléatoire ~ 0 -> le GLM suffit
icc(m_gamma_mix)                         # part de variance entre conditions

model_parameters(m_gamma_glm, exponentiate = TRUE)   # rapports de moyennes
model_parameters(m_gamma_mix, exponentiate = TRUE)
model_performance(m_gamma_glm)

# --- 3b. Nombre d'objets : Poisson sur n_obj - 1 ---
m_pois_glm <- glm(n_sup ~ groupe, data = d_mod, family = poisson())
m_nb_mix   <- glmmTMB(n_sup ~ groupe + (1 | condition),
                      data = d_mod, family = nbinom2())

check_overdispersion(m_pois_glm)
check_zeroinflation(m_pois_glm)
compare_performance(m_pois_glm, m_nb_mix)
model_parameters(m_pois_glm, exponentiate = TRUE)

# --- 3c. Moyennes estimées et contrastes post-hoc (Holm) ---
estimate_means(m_gamma_glm, by = "groupe")
estimate_contrasts(m_gamma_glm, contrast = "groupe", p_adjust = "holm")

estimate_means(m_pois_glm, by = "groupe")
estimate_contrasts(m_pois_glm, contrast = "groupe", p_adjust = "holm")

p_means <- plot(estimate_means(m_gamma_glm, by = "groupe")) +
  labs(y = "Aire totale estimée", x = NULL)
p_means
ggsave("figures/moyennes_estimees.png", p_means, width = 6, height = 4, dpi = 200)

# --- 3d. Texte de rapport automatique ---
report(m_gamma_glm)

# -----------------------------------------------------------------------------
# 4. À FAIRE QUAND LES AUTRES VARIABLES SERONT DISPONIBLES
# -----------------------------------------------------------------------------
# - inhibition (proportion) -> GLM binomial / beta (glmmTMB::beta_family)
# - vitesse, diamètre       -> Gamma ou gaussien selon distribution
# - nbr_colonies            -> Poisson / binomial négatif
# - j+1 vs j+3              -> mesures répétées : (1 | nom_ech) + jour

sessionInfo()
