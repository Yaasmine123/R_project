library(tidyverse)
library(janitor)
library(scales)

best_time <- read_csv("outputs/final_best_time_instagram.csv", show_col_types = FALSE) %>%
  clean_names()

# Sécurité : formats
best_time <- best_time %>%
  mutate(
    hour = as.integer(hour),
    day  = factor(as.character(day), levels = c("Mon","Tue","Wed","Thu","Fri","Sat","Sun"))
  )

dir.create("figures", showWarnings = FALSE)

# =========================================================
# 1) "Quelles heures ont le reach le plus élevé ?" (global)
#    On agrège sur tous les jours -> reach moyen par heure
# =========================================================
reach_by_hour <- best_time %>%
  group_by(hour) %>%
  summarise(
    avg_reach_hour = weighted.mean(avg_reach, w = n_posts, na.rm = TRUE),
    total_posts = sum(n_posts, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(avg_reach_hour))

top_hours <- reach_by_hour %>% slice_head(n = 5)

p_reach_hour <- ggplot(reach_by_hour, aes(x = hour, y = avg_reach_hour)) +
  geom_line() +
  geom_point() +
  geom_point(data = top_hours, aes(x = hour, y = avg_reach_hour), size = 3) +
  scale_x_continuous(breaks = 0:23) +
  scale_y_continuous(labels = label_number()) +
  labs(
    title = "Instagram — Reach moyen par heure (tous les jours confondus)",
    subtitle = "Moyenne pondérée par le volume de posts (n_posts). Points = Top 5 heures",
    x = "Heure (0–23)",
    y = "Reach moyen"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

ggsave("figures/reach_par_heure_top5.png", p_reach_hour, width = 12, height = 5, dpi = 300)

# =========================================================
# 2) "Heures de reach élevé par jour" (ligne par jour)
#    -> utile pour voir si un créneau marche toujours ou seulement certains jours
# =========================================================
p_reach_by_day_lines <- ggplot(best_time, aes(x = hour, y = avg_reach, group = day)) +
  geom_line() +
  facet_wrap(~ day, ncol = 4) +
  scale_x_continuous(breaks = c(0, 6, 12, 18, 23)) +
  scale_y_continuous(labels = label_number()) +
  labs(
    title = "Instagram — Reach par heure, détaillé par jour",
    subtitle = "Chaque panneau représente un jour (variation intra-semaine)",
    x = "Heure",
    y = "Reach moyen"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

ggsave("figures/reach_par_heure_par_jour_facets.png", p_reach_by_day_lines, width = 12, height = 7, dpi = 300)

# =========================================================
# 3) "Fiabilité des heures" (stabilité)
#    On mesure la variabilité du reach selon les jours pour une même heure.
#    -> une heure "recommandée" = reach élevé ET stable
# =========================================================
stability_by_hour <- best_time %>%
  group_by(hour) %>%
  summarise(
    avg_reach_hour = weighted.mean(avg_reach, w = n_posts, na.rm = TRUE),
    sd_reach_hour  = sd(avg_reach, na.rm = TRUE),
    cv_reach_hour  = sd_reach_hour / avg_reach_hour,   # coefficient de variation
    total_posts    = sum(n_posts, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    # score simple : haut reach et faible variabilité (cv)
    score = scale(avg_reach_hour)[,1] - scale(cv_reach_hour)[,1]
  ) %>%
  arrange(desc(score))

top_recommended <- stability_by_hour %>% slice_head(n = 5)

p_recommend_scatter <- ggplot(stability_by_hour, aes(x = cv_reach_hour, y = avg_reach_hour)) +
  geom_point(aes(size = total_posts)) +
  geom_point(data = top_recommended, aes(x = cv_reach_hour, y = avg_reach_hour), size = 4) +
  scale_y_continuous(labels = label_number()) +
  labs(
    title = "Instagram — Heures recommandées (Reach élevé + stabilité)",
    subtitle = "À gauche = plus stable ; en haut = reach plus élevé. Points marqués = Top 5 recommandés",
    x = "Instabilité (CV = sd/mean) — plus petit = mieux",
    y = "Reach moyen par heure",
    size = "Volume total de posts"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

ggsave("figures/heures_recommandees_reach_stabilite.png", p_recommend_scatter, width = 12, height = 6, dpi = 300)

# =========================================================
# 4) Classement clair des heures recommandées (Top 10)
# =========================================================
top10 <- stability_by_hour %>% slice_head(n = 10)

p_top10_bar <- ggplot(top10, aes(x = reorder(as.factor(hour), score), y = score)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Instagram — Top 10 heures recommandées (score = reach élevé + stabilité)",
    subtitle = "Score combine reach (haut) et stabilité (faible variabilité)",
    x = "Heure",
    y = "Score recommandé"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

ggsave("figures/top10_heures_recommandees.png", p_top10_bar, width = 10, height = 6, dpi = 300)

# =========================================================
# 5) Heatmap "fiable" : on masque les cases avec trop peu de posts
#    (ex: n_posts < 5) pour éviter les fausses conclusions
# =========================================================
best_time_filtered <- best_time %>%
  mutate(valid = n_posts >= 5)

p_heat_reach_filtered <- ggplot(best_time_filtered, aes(x = hour, y = day, fill = avg_reach)) +
  geom_tile(aes(alpha = valid)) +
  scale_alpha_manual(values = c(`TRUE` = 1, `FALSE` = 0.25), guide = "none") +
  scale_x_continuous(breaks = 0:23) +
  scale_y_discrete(drop = FALSE) +
  scale_fill_gradient(labels = label_number()) +
  labs(
    title = "Instagram — Heatmap Reach (fiabilisée par volume de posts)",
    subtitle = "Cases pâles = n_posts < 5 (moins fiable)",
    x = "Heure",
    y = "Jour",
    fill = "Reach moyen"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid = element_blank()
  )

ggsave("figures/heatmap_reach_filtre_nposts.png", p_heat_reach_filtered, width = 12, height = 5, dpi = 300)

# Afficher dans RStudio
p_reach_hour
p_reach_by_day_lines
p_recommend_scatter
p_top10_bar
p_heat_reach_filtered
