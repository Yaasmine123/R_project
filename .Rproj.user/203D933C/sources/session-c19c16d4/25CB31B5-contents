# 09_benchmarks_multi_platform_graphes.R
# Objectif:
# 1) Lire un CSV benchmark: jours + heures recommandées par plateforme
# 2) Générer 5 graphes (jour x heure) : Facebook, Twitter, LinkedIn, Pinterest, Instagram
# 3) Générer 1 graphe "méthodes de connexion" : plateformes (Y) vs contextes (X)

library(tidyverse)
library(janitor)

# -----------------------------
# A) Charger les CSV (benchmark)
# -----------------------------
best_times <- read_csv("outputs/final_best_times_benchmark_platforms.csv", show_col_types = FALSE) %>%
  clean_names()

contexts <- read_csv("outputs/final_platform_connection_context.csv", show_col_types = FALSE) %>%
  clean_names()

# Ordre des jours (tu peux changer si tu veux commencer par Sunday)
day_levels <- c("Mon","Tue","Wed","Thu","Fri","Sat","Sun")

# -----------------------------
# B) Helper: convertir HH:MM -> minutes
# -----------------------------
to_minutes <- function(hhmm) {
  parts <- str_split(hhmm, ":", simplify = TRUE)
  h <- as.integer(parts[,1])
  m <- as.integer(parts[,2])
  h*60 + m
}

# -----------------------------
# C) Expand interval -> créneaux de 30 minutes
#    Ex: 12:00–13:00 => 12:00, 12:30
# -----------------------------
expand_half_hours <- function(start_time, end_time) {
  s <- to_minutes(start_time)
  e <- to_minutes(end_time)

  # Cas "23:59" -> on considère la fin de journée
  if (end_time == "23:59") e <- 24*60

  # Séquence de 30 minutes; on inclut start, on exclut end
  slots <- seq(s, e - 30, by = 30)
  tibble(slot_min = slots)
}

# -----------------------------
# D) Construire dataset long pour le plotting
# -----------------------------
expanded <- best_times %>%
  mutate(
    day = factor(day, levels = day_levels),
    start_min = map_int(start_time, to_minutes),
    end_min = map_int(end_time, ~ ifelse(.x == "23:59", 24*60, to_minutes(.x)))
  ) %>%
  select(platform, day, start_time, end_time, window_type, window_label, note) %>%
  mutate(expanded = pmap(list(start_time, end_time), expand_half_hours)) %>%
  unnest(expanded) %>%
  mutate(
    # pour affichage: 0.0, 0.5, 1.0 ... (heures)
    hour_dec = slot_min / 60,
    hour_label = sprintf("%02d:%02d", floor(slot_min/60), slot_min %% 60)
  )

# Grille complète (toutes les demi-heures)
grid <- expand_grid(
  platform = unique(expanded$platform),
  day = factor(day_levels, levels = day_levels),
  hour_dec = seq(0, 23.5, by = 0.5)
) %>%
  mutate(hour_label = sprintf("%02d:%02d", floor(hour_dec), ifelse(hour_dec %% 1 == 0.5, 30, 0))) %>%
  left_join(expanded %>% mutate(flag = 1), by = c("platform","day","hour_dec","hour_label")) %>%
  mutate(
    flag = if_else(is.na(flag), 0, flag),
    status = case_when(
      flag == 1 & window_type == "special" ~ "Recommandé (spécial)",
      flag == 1 ~ "Recommandé",
      TRUE ~ "—"
    )
  )

dir.create("figures", showWarnings = FALSE)

# -----------------------------
# E) Fonction: graphe jour x heure par plateforme
# -----------------------------
plot_schedule_platform <- function(df_platform, platform_name) {
  ggplot(df_platform, aes(x = hour_dec, y = day, fill = status)) +
    geom_tile(color = "white", linewidth = 0.2) +
    scale_x_continuous(
      breaks = seq(0, 23, by = 1),
      labels = sprintf("%02d", 0:23)
    ) +
    labs(
      title = paste0(platform_name, " — Meilleurs créneaux (benchmark)"),
      subtitle = "Axe X = heure (0–23). Axe Y = jour. Cases colorées = créneaux recommandés.",
      x = "Heure",
      y = "Jour",
      fill = ""
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid = element_blank()
    )
}

# Générer 5 graphes (1 par plateforme)
for (p in unique(grid$platform)) {
  g <- grid %>% filter(platform == p)
  plot_obj <- plot_schedule_platform(g, p)
  print(plot_obj)
  ggsave(
    filename = file.path("figures", paste0("schedule_", tolower(p), ".png")),
    plot = plot_obj,
    width = 14, height = 6, dpi = 300
  )
}

# -----------------------------
# F) 6e graphe: contextes de connexion (work/home/mobile/desktop)
#    Axe X = context, Axe Y = platform
# -----------------------------
context_levels <- c("home","work","mobile","desktop")

ctx_plot <- contexts %>%
  mutate(
    platform = factor(platform, levels = c("Facebook","Twitter","LinkedIn","Pinterest","Instagram")),
    context = factor(context, levels = context_levels),
    fill_group = if_else(mentioned == 1, as.character(platform), "Non mentionné"),
    label = case_when(
      mentioned == 1 & inferred == 1 ~ "✓*",
      mentioned == 1 ~ "✓",
      TRUE ~ ""
    )
  )

p_ctx <- ggplot(ctx_plot, aes(x = context, y = platform, fill = fill_group)) +
  geom_tile(color = "white", linewidth = 0.3) +
  geom_text(aes(label = label), size = 5) +
  labs(
    title = "Méthodes / contextes d'utilisation mentionnés (benchmark)",
    subtitle = "✓ = mention explicite. ✓* = interprétation (inférée) à partir du texte.",
    x = "Contexte (home / work / mobile / desktop)",
    y = "Plateforme",
    fill = ""
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid = element_blank()
  )

print(p_ctx)
ggsave("figures/connection_contexts_platforms.png", p_ctx, width = 10, height = 4.8, dpi = 300)

# FIN
