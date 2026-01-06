library(tidyverse)
library(lubridate)
library(janitor)
library(scales)

# =========================
# Charger les datasets finaux
# =========================
best_time <- read_csv("outputs/final_best_time_instagram.csv", show_col_types = FALSE) %>%
  clean_names()

age_platform <- read_csv("outputs/final_age_groups_platforms.csv", show_col_types = FALSE) %>%
  clean_names()

# Sécurité: vérifier contenu
stopifnot(all(c("platform","day","hour","avg_engagement","avg_reach","n_posts") %in% names(best_time)))
stopifnot(all(c("age_group","platform","percentage","avg_daily_usage") %in% names(age_platform)))

# =========================
# Préparer l’ordre des jours / heures
# =========================
best_time <- best_time %>%
  mutate(
    hour = as.integer(hour),
    day = factor(as.character(day), levels = c("Mon","Tue","Wed","Thu","Fri","Sat","Sun"))
  )

# Si tes jours sont en français ou format lubridate différent, adapte ici.
# Exemple si day = "lun.", "mar.", etc., on fera une conversion.

# =========================
# A) HEATMAP - Engagement (jour x heure)
# =========================
p_heat_eng <- ggplot(best_time, aes(x = hour, y = day, fill = avg_engagement)) +
  geom_tile() +
  scale_x_continuous(breaks = seq(0, 23, 1)) +
  scale_fill_gradient(labels = label_number(accuracy = 0.001)) +
  labs(
    title = "Instagram — Heatmap des meilleurs créneaux (Engagement moyen)",
    subtitle = "Chaque case = engagement moyen pour (jour, heure)",
    x = "Heure de publication (0–23)",
    y = "Jour",
    fill = "Engagement moyen"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid = element_blank()
  )

# =========================
# (Option recommandé) HEATMAP - Reach (jour x heure)
# =========================
p_heat_reach <- ggplot(best_time, aes(x = hour, y = day, fill = avg_reach)) +
  geom_tile() +
  scale_x_continuous(breaks = seq(0, 23, 1)) +
  scale_fill_gradient(labels = label_number(accuracy = 1)) +
  labs(
    title = "Instagram — Heatmap des meilleurs créneaux (Reach moyen)",
    subtitle = "Chaque case = reach moyen pour (jour, heure)",
    x = "Heure de publication (0–23)",
    y = "Jour",
    fill = "Reach moyen"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid = element_blank()
  )

# =========================
# Mettre en évidence le TOP 10 (meilleures cases)
# =========================
top_slots <- best_time %>%
  arrange(desc(avg_engagement)) %>%
  slice_head(n = 10)

p_heat_eng_top <- p_heat_eng +
  geom_point(
    data = top_slots,
    aes(x = hour, y = day),
    inherit.aes = FALSE,
    size = 3
  ) +
  labs(caption = "Les points indiquent les 10 meilleurs créneaux selon l’engagement moyen.")

# =========================
# B) BARPLOT - % plateformes par groupe d’âge
# =========================
age_platform2 <- age_platform %>%
  mutate(
    age_group = factor(age_group, levels = c("teens","young_adults","adults","older_adults","seniors")),
    platform = as.factor(platform)
  )

# Option 1: barplot empilé (composition par âge)
p_bar_stacked <- ggplot(age_platform2, aes(x = age_group, y = percentage, fill = platform)) +
  geom_col() +
  scale_y_continuous(labels = label_percent(scale = 1)) +
  labs(
    title = "Répartition des plateformes par groupe d’âge",
    subtitle = "% des utilisateurs (dans chaque groupe d’âge) par plateforme",
    x = "Groupe d’âge",
    y = "Pourcentage",
    fill = "Plateforme"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold")
  )

# Option 2: barplot “comparatif” (facets) - très lisible
p_bar_facets <- ggplot(age_platform2, aes(x = platform, y = percentage)) +
  geom_col() +
  scale_y_continuous(labels = label_percent(scale = 1)) +
  facet_wrap(~ age_group, ncol = 2) +
  labs(
    title = "Plateformes préférées — comparaison par groupe d’âge",
    subtitle = "Chaque panneau = 1 groupe d’âge",
    x = "Plateforme",
    y = "Pourcentage"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 25, hjust = 1)
  )

# =========================
# Affichage
# =========================
p_heat_eng_top
p_heat_reach
p_bar_stacked
p_bar_facets

# =========================
# Export images (qualité rapport)
# =========================
dir.create("figures", showWarnings = FALSE)

ggsave("figures/heatmap_instagram_engagement_top10.png", p_heat_eng_top, width = 12, height = 5, dpi = 300)
ggsave("figures/heatmap_instagram_reach.png", p_heat_reach, width = 12, height = 5, dpi = 300)
ggsave("figures/bar_platforms_stacked.png", p_bar_stacked, width = 10, height = 6, dpi = 300)
ggsave("figures/bar_platforms_facets.png", p_bar_facets, width = 12, height = 7, dpi = 300)
