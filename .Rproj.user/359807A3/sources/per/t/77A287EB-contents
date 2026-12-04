library(igraph)

# --- 1. Fonction qui calcule les co-occurrences d'une sélection de textes ---
cooc <- function(mentions_sel, taille_sel, fenetre) {
  
  # un bloc = fenetre mots consécutifs, à l'intérieur d'un même texte
  presence <- mentions_sel %>%
    filter(!is.na(ref), !is.na(rang)) %>%
    mutate(bloc = (rang - 1) %/% fenetre) %>%
    distinct(oeuvre, bloc, ref)             # une divinité compte une fois par bloc
  
  N <- sum(ceiling(taille_sel$taille_oeuvre / fenetre))   # nombre total de blocs
  
  freq_bloc <- count(presence, ref, name = "n_bloc")
  
  paires <- presence %>%
    inner_join(presence, by = c("oeuvre", "bloc"),
               suffix = c("_a", "_b"), relationship = "many-to-many") %>%
    filter(ref_a < ref_b) %>%               # chaque paire une seule fois
    count(ref_a, ref_b, name = "n_ab") %>%
    left_join(rename(freq_bloc, ref_a = ref, n_a = n_bloc), by = "ref_a") %>%
    left_join(rename(freq_bloc, ref_b = ref, n_b = n_bloc), by = "ref_b") %>%
    mutate(jaccard = n_ab / (n_a + n_b - n_ab),
           pmi     = log2(n_ab * N / (n_a * n_b)))
  
  list(paires = paires, freq_bloc = freq_bloc, N = N)
}

faire_graphe <- function(res, seuil = 2) {
  aretes <- res$paires %>%
    filter(n_ab >= seuil) %>%
    transmute(from = ref_a, to = ref_b, poids = n_ab, jaccard, pmi)
  if (nrow(aretes) == 0) return(NULL)
  g <- graph_from_data_frame(aretes, directed = FALSE,
                             vertices = rename(res$freq_bloc, name = ref))
  delete_vertices(g, degree(g) == 0)
}
