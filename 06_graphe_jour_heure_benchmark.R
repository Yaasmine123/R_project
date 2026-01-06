library(tidyverse)
library(janitor)
library(stringr)

# 1) Charger la table (jour + matin + apres_midi)
tab <- read_csv("outputs/final_instagram_best_hours_table.csv", show_col_types = FALSE) %>%
  clean_names()

# Ordre des jours
tab <- tab %>%
  mutate(day = factor(day, levels = c("Lundi","Mardi","Mercredi","Jeudi","Vendredi","Samedi","Dimanche")))

# 2) Fonction: convertir une cellule texte -> liste d'heures (0-23)
# Gère: "7h", "11h à 14h", "4h à 5h du matin", "14h, 16h et 20h à 21h", etc.
extract_hours <- function(txt) {
  if (is.na(txt) || str_trim(txt) == "") return(integer(0))
  
  x <- tolower(txt)
  
  # uniformiser séparateurs
  x <- str_replace_all(x, "et", ",")
  x <- str_replace_all(x, ";", ",")
  x <- str_replace_all(x, "\\s+", " ")
  
  # Cas: "4h à 5h du matin" -> traiter comme plage 4-5
  # Convertir toutes les plages "a" ou "à" en forme standard "start-end"
  x <- str_replace_all(x, "([0-9]{1,2})h\\s*à\\s*([0-9]{1,2})h", "\\1-\\2")
  x <- str_replace_all(x, "([0-9]{1,2})h\\s*a\\s*([0-9]{1,2})h", "\\1-\\2")
  x <- str_replace_all(x, "([0-9]{1,2})\\s*à\\s*([0-9]{1,2})h", "\\1-\\2")
  x <- str_replace_all(x, "([0-9]{1,2})\\s*a\\s*([0-9]{1,2})h", "\\1-\\2")
  
  # Remplacer "7h" par "7"
  x <- str_replace_all(x, "([0-9]{1,2})h", "\\1")
  
  # Split en morceaux
  parts <- str_split(x, ",", simplify = TRUE) %>% as.character()
  parts <- str_trim(parts)
  parts <- parts[parts != ""]
  
  hours <- integer(0)
  
  for (p in parts) {
    # Extraire les nombres
    nums <- str_extract_all(p, "[0-9]{1,2}")[[1]]
    nums <- as.integer(nums)
    
    # Si contient une plage "start-end"
    if (str_detect(p, "-") && length(nums) >= 2) {
      start <- nums[1]
      end <- nums[2]
      # plage inclusive
      if (!is.na(start) && !is.na(end)) {
        if (start <= end) hours <- c(hours, seq(start, end))
      }
    } else if (length(nums) >= 1) {
      hours <- c(hours, nums[1])
    }
  }
  
  # garder 0-23 et unique
  hours <- hours[hours >= 0 & hours <= 23]
  sort(unique(hours))
}

# 3) Construire un dataset long Jour x Heure avec période (matin/apres_midi)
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
  select(day, hour, periode)

# 4) Créer la grille complète jour x heure (pour afficher toute la matrice)
grid <- expand_grid(
  day = levels(tab$day),
  hour = 0:23
) %>%
  mutate(day = factor(day, levels = levels(tab$day))) %>%
  left_join(long %>% mutate(recommended = 1), by = c("day","hour")) %>%
  mutate(
    recommended = if_else(is.na(recommended), 0, recommended),
    slot = if_else(recommended == 1, "Recommandé", "—")
  )

# 5) GRAPHE: planning hebdo (jour vs heure)
p_schedule <- ggplot(grid, aes(x = hour, y = day, fill = slot)) +
  geom_tile(color = "white", linewidth = 0.2) +
  scale_x_continuous(breaks = seq(0, 23, 1)) +
  labs(
    title = "Instagram — Créneaux recommandés (benchmark) par jour et par heure",
    subtitle = "Axe X = heure (0–23), Axe Y = jour. Les cases colorées = heures recommandées.",
    x = "Heure",
    y = "Jour",
    fill = ""
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid = element_blank()
  )

# Afficher
p_schedule

# Export
dir.create("figures", showWarnings = FALSE)
ggsave("figures/instagram_benchmark_schedule_day_hour.png", p_schedule, width = 14, height = 6, dpi = 300)
