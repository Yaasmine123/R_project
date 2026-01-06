# Projet reseaux sociaux (R)

## Objectif
- Determiner *quand publier sur Instagram* (donnees internes + benchmark)
- Comprendre *qui utilise quelles plateformes* (groupes d'age)

## Dossiers
- `data/` : donnees brutes (Kaggle) + CSV benchmark
- `outputs/` : datasets finaux (CSV) generes par les scripts
- `figures/` : graphes exportes (PNG)

## Scripts (ordre recommande)
1. `01_debut.R` : nettoyage + creation des datasets dans `outputs/`
2. `02_graphiques.R` : graphes principaux (heatmaps + barplots)
3. `03_graphes_avances.R` : analyses avancees (reach par heure, stabilite)
4. `06_graphe_jour_heure_benchmark.R` : planning Instagram Jour x Heure (benchmark Iconosquare)
5. `09_benchmarks_multi_platform_graphes.R` : 5 plannings multi-plateformes + graphe contextes (home/work/mobile/desktop)

## Points importants
- Le fichier Kaggle Instagram utilise ici une *heure de publication constante* -> impossible d'estimer des "meilleures heures" internes.
- Les "meilleures heures" sont donc traitees via les CSV benchmark generes a partir de sources web.

## Dependencies R
`tidyverse`, `lubridate`, `janitor`, `scales`
