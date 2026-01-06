# --- Correction optionnelle : si tu confirmes que "6h" = "18h" pour l'après-midi
tab <- tab %>%
  mutate(apres_midi = if_else(day %in% c("Mardi","Mercredi") & apres_midi == "6h", "18h", apres_midi))

# Rebuild long en gardant la période
long <- tab %>%
  mutate(
    matin_hours = map(matin, extract_hours),
    apres_hours = map(apres_midi, extract_hours)
  ) %>%
  select(day, matin_hours, apres_hours) %>%
  pivot_longer(cols = c(matin_hours, apres_hours),
               names_to = "periode",
               values_to = "hours") %>%
  unnest(hours) %>%
  mutate(
    periode = recode(periode,
                     matin_hours = "Matin",
                     apres_hours = "Après-midi / Soir"),
    hour = hours
  ) %>%
  select(day, hour, periode) %>%
  distinct()

# Grille complète
grid <- expand_grid(
  day = levels(tab$day),
  hour = 0:23
) %>%
  mutate(day = factor(day, levels = levels(tab$day))) %>%
  left_join(long, by = c("day","hour")) %>%
  mutate(
    slot = case_when(
      periode == "Matin" ~ "Recommandé (Matin)",
      periode == "Après-midi / Soir" ~ "Recommandé (Après-midi/Soir)",
      TRUE ~ "Non recommandé"
    )
  )

# Plot
p_schedule <- ggplot(grid, aes(x = hour, y = day, fill = slot)) +
  geom_tile(color = "white", linewidth = 0.2) +
  scale_x_continuous(breaks = seq(0, 23, 1)) +
  labs(
    title = "Instagram — Créneaux recommandés (benchmark) par jour et par heure",
    subtitle = "Les cases colorées indiquent les heures recommandées (distinction matin vs après-midi/soir).",
    x = "Heure (0–23)",
    y = "Jour",
    fill = ""
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid = element_blank()
  )

p_schedule
ggsave("figures/instagram_benchmark_schedule_day_hour_v2.png", p_schedule, width = 14, height = 6, dpi = 300)
