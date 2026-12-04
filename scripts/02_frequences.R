library(dplyr)   
library(tidyverse)
source("scripts/01_structuration.R")

dir.create("figures",   showWarnings = FALSE)
dir.create("resultats", showWarnings = FALSE)

# On ne garde que les mentions avec référent
m <- mentions %>% filter(!is.na(ref))

# --- 1. Fréquences globales ---------------------------------------------
global <- m %>%
  count(ref, sort = TRUE, name = "n") %>%
  mutate(part = n / sum(n),
         rang = row_number())

print(global, n = 20)
write_csv(global, "resultats/frequences_globales.csv")

top <- global %>% slice_head(n = 15)

ggplot(top, aes(x = reorder(ref, n), y = n, fill = ref == "Isis")) +
  geom_col(show.legend = FALSE) +
  scale_fill_manual(values = c("grey60", "firebrick")) +
  coord_flip() +
  labs(title = "Divinités les plus citées",
       x = NULL, y = "Nombre de mentions") +
  theme_minimal()
ggsave("figures/frequences_globales.png", width = 8, height = 6, dpi = 300)

# --- 2. Fréquences par œuvre, brutes et normalisées ---------------------
par_oeuvre <- m %>%
  count(oeuvre, ref, name = "n") %>%
  left_join(taille, by = "oeuvre") %>%
  mutate(par_10k = n / taille_oeuvre * 1e4)

write_csv(par_oeuvre, "resultats/frequences_par_oeuvre.csv")

# Tableau large : une ligne par divinité, une colonne par œuvre
par_oeuvre %>%
  select(ref, oeuvre, par_10k) %>%
  pivot_wider(names_from = oeuvre, values_from = par_10k, values_fill = 0) %>%
  arrange(desc(rowSums(across(-ref)))) %>%
  print(n = 20)

# Graphique : les 10 divinités principales dans chaque œuvre
principales <- global %>% slice_head(n = 10) %>% pull(ref)

par_oeuvre %>%
  filter(ref %in% principales) %>%
  ggplot(aes(x = reorder(ref, par_10k), y = par_10k)) +
  geom_col() +
  coord_flip() +
  facet_wrap(~ oeuvre) +
  labs(title = "Mentions pour 10 000 mots",
       x = NULL, y = "Mentions / 10 000 mots") +
  theme_minimal()
ggsave("figures/frequences_par_oeuvre.png", width = 10, height = 7, dpi = 300)

# --- 3. Place d'Isis -----------------------------------------------------
isis <- m %>%
  group_by(oeuvre) %>%
  summarise(total_mentions = n(),
            mentions_isis  = sum(ref == "Isis"),
            part_isis      = mentions_isis / total_mentions,
            .groups = "drop") %>%
  left_join(taille, by = "oeuvre") %>%
  mutate(isis_par_10k = mentions_isis / taille_oeuvre * 1e4)

print(isis)
write_csv(isis, "resultats/isis_par_oeuvre.csv")

# Rang d'Isis dans chaque œuvre
m %>%
  count(oeuvre, ref) %>%
  group_by(oeuvre) %>%
  mutate(rang = rank(-n, ties.method = "min")) %>%
  filter(ref == "Isis")

# --- 4. Désignation : nom, épithète, périphrase -------------------------
designation <- m %>%
  mutate(subtype = replace_na(subtype, "non précisé")) %>%
  count(oeuvre, ref, subtype, name = "n")

write_csv(designation, "resultats/designations.csv")

designation %>%
  filter(ref == "Isis") %>%
  ggplot(aes(x = oeuvre, y = n, fill = subtype)) +
  geom_col() +
  labs(title = "Comment Isis est-elle désignée ?",
       x = NULL, y = "Mentions", fill = "Désignation") +
  theme_minimal()
ggsave("figures/isis_designations.png", width = 8, height = 5, dpi = 300)

# --- 5. Test statistique : la part d'Isis varie-t-elle selon les œuvres ? -
tab <- table(m$oeuvre, m$ref == "Isis")
print(tab)

if (nrow(tab) > 1 && ncol(tab) > 1) {
  print(fisher.test(tab, simulate.p.value = TRUE, B = 10000))
}

#Calcul de fréquence par oeuvre ou groupe d'oeuvres
freq_textes <- function(textes) {
  n_mots <- taille %>%
    filter(oeuvre %in% textes) %>%
    summarise(total = sum(taille_oeuvre)) %>%
    pull(total)
  
  m %>%
    filter(oeuvre %in% textes) %>%
    count(ref, name = "n") %>%
    mutate(part    = n / sum(n),
           par_10k = n / n_mots * 1e4) %>%
    arrange(desc(n))
}

freq_textes("Teradnat")                           # un seul texte
freq_textes(c("Teradnat", "Apologeticum"))        # deux textes regroupés