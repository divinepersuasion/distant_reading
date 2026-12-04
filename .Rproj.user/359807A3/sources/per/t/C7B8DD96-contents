library(tidyverse)
library(igraph)
library(ggraph)
source("scripts/01_structuration.R")

dir.create("figures",   showWarnings = FALSE)
dir.create("resultats", showWarnings = FALSE)

fenetre <- 50     # taille du bloc, en mots : à tester (20, 50, 100)
seuil   <- 2      # nombre minimal de blocs communs pour garder un lien

# --- 1. Fonction qui calcule les co-occurrences d'une sélection de textes ---
source("scripts/fonction_reseau.R")

# --- 2. Calcul sur l'ensemble du corpus --------------------------------------
res    <- cooc(mentions, taille, fenetre)
paires <- res$paires

paires %>% arrange(desc(n_ab)) %>% print(n = 20)
write_csv(paires, "resultats/cooccurrences_paires.csv")

# --- 3. Construction du graphe ----------------------------------------------
aretes <- paires %>%
  filter(n_ab >= seuil) %>%
  transmute(from = ref_a, to = ref_b, poids = n_ab, jaccard, pmi)

noeuds <- res$freq_bloc %>% rename(name = ref)

g <- graph_from_data_frame(aretes, directed = FALSE, vertices = noeuds)
g <- delete_vertices(g, degree(g) == 0)     # retire les divinités sans lien

# --- 4. Mesures ---------------------------------------------------------------
V(g)$degre      <- degree(g)                                  # nombre de voisins
V(g)$force      <- strength(g, weights = E(g)$poids)          # somme des co-occurrences
V(g)$interm     <- betweenness(g, weights = 1 / E(g)$poids)   # rôle d'intermédiaire
V(g)$communaute <- as.factor(membership(cluster_louvain(g, weights = E(g)$poids)))

mesures <- as_data_frame(g, "vertices") %>% arrange(desc(force))
print(mesures, n = 20)
write_csv(mesures, "resultats/mesures_reseau.csv")

# --- 5. Visualisation ---------------------------------------------------------
set.seed(1)       # fixe la disposition pour obtenir toujours la même image

ggraph(g, layout = "fr") +
  geom_edge_link(aes(width = poids), alpha = 0.4, colour = "grey40") +
  geom_node_point(aes(size = n_bloc, colour = communaute)) +
  geom_node_text(aes(label = name), repel = TRUE, size = 3.5) +
  scale_edge_width(range = c(0.3, 3), name = "Blocs communs") +
  scale_size(range = c(3, 12), name = "Blocs avec la divinité") +
  labs(title = paste0("Co-occurrences divines (blocs de ", fenetre, " mots)")) +
  theme_void()
ggsave("figures/reseau_global.png", width = 11, height = 8, dpi = 300)

