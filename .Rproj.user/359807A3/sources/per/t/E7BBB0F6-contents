library(tidyverse)
library(igraph)
library(ggraph)
library(ggrepel)
source("scripts/01_structuration.R")
source("scripts/fonctions_reseau.R")

dir.create("figures",   showWarnings = FALSE)
dir.create("resultats", showWarnings = FALSE)

# =========================================================================
# 1. PRÉPARATION
# =========================================================================
meta <- read_delim("metadonnees.csv", delim = ",", show_col_types = FALSE)
names(meta) <- trimws(names(meta))        # enlève l'espace dans "oeuvre "

meta <- meta %>%
  mutate(date_milieu = (date_debut + date_fin) / 2,
         periode = cut(date_milieu, breaks = c(100, 200, 300, 400),
                       labels = c("IIe s.", "IIIe s.", "IVe s."),
                       include.lowest = TRUE))

setdiff(taille$oeuvre, meta$oeuvre)     # doit être vide : œuvres sans métadonnées
count(meta, region, auteur)             # voir la précaution 1 plus bas

m        <- mentions %>% filter(!is.na(ref)) %>% left_join(meta, by = "oeuvre")
taille_m <- taille   %>% left_join(meta, by = "oeuvre")

count(m, region)                        # combien de mentions par groupe ?
count(m, periode)
count(m, auteur)

# =========================================================================
# 2. FRÉQUENCES PAR RÉGION, PÉRIODE, ŒUVRE ET AUTEUR
# =========================================================================
freq_par <- function(var) {
  tg <- taille_m %>%
    group_by(across(all_of(var))) %>%
    summarise(n_mots = sum(taille_oeuvre), .groups = "drop")
  m %>%
    group_by(across(all_of(c(var, "ref")))) %>%
    summarise(n = n(), .groups = "drop") %>%
    left_join(tg, by = var) %>%
    mutate(par_10k = n / n_mots * 1e4)
}

carte <- function(f, var, n_top = 12) {
  top <- m %>% count(ref, sort = TRUE) %>% slice_head(n = n_top) %>% pull(ref)
  f %>% filter(ref %in% top) %>%
    ggplot(aes(x = .data[[var]], y = reorder(ref, par_10k), fill = par_10k)) +
    geom_tile(colour = "white") +
    geom_text(aes(label = n), colour = "white", size = 3) +
    scale_fill_viridis_c(name = "Mentions / 10 000 mots") +
    labs(x = NULL, y = NULL, title = paste("Fréquence des divinités par", var),
         caption = "Les nombres indiquent les mentions brutes") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1))
}

for (v in c("region", "periode", "oeuvre", "auteur")) {
  f <- freq_par(v)
  write_csv(f, paste0("resultats/freq_", v, ".csv"))
  print(carte(f, v))
  ggsave(paste0("figures/freq_", v, ".png"), width = 10, height = 6, dpi = 300)
}

# =========================================================================
# 3. ÉVOLUTION D'ISIS DANS LE TEMPS (couleur = région, forme = auteur)
# =========================================================================
isis <- m %>%
  group_by(oeuvre) %>% summarise(n_isis = sum(ref == "Isis"), .groups = "drop") %>%
  right_join(taille_m, by = "oeuvre") %>%
  mutate(n_isis = replace_na(n_isis, 0), isis_10k = n_isis / taille_oeuvre * 1e4)

ggplot(isis, aes(date_milieu, isis_10k, colour = region, shape = auteur)) +
  geom_segment(aes(x = date_debut, xend = date_fin, yend = isis_10k), linewidth = 1) +
  geom_point(size = 3) +
  geom_text_repel(aes(label = oeuvre), show.legend = FALSE) +
  labs(x = "Date", y = "Mentions d'Isis / 10 000 mots",
       colour = "Région", shape = "Auteur") +
  theme_minimal()
ggsave("figures/isis_chronologie.png", width = 9, height = 5, dpi = 300)

# Isis par auteur (somme des mots avant de diviser)
isis_auteur <- isis %>%
  group_by(auteur) %>%
  summarise(n_isis = sum(n_isis), n_mots = sum(taille_oeuvre),
            isis_10k = n_isis / n_mots * 1e4, .groups = "drop")
print(isis_auteur)
write_csv(isis_auteur, "resultats/isis_par_auteur.csv")

if (nrow(isis) >= 6) cor.test(isis$date_milieu, isis$isis_10k, method = "spearman")

# =========================================================================
# 4. LES DIFFÉRENCES SONT-ELLES SIGNIFICATIVES ?
# =========================================================================
tester <- function(var, n_top = 8) {
  top  <- m %>% count(ref, sort = TRUE) %>% slice_head(n = n_top) %>% pull(ref)
  keep <- m$ref %in% top & !is.na(m[[var]])
  tab  <- table(m[[var]][keep], m$ref[keep])
  print(tab)
  if (nrow(tab) < 2) { message("Un seul groupe : test impossible"); return(invisible(NULL)) }
  test <- chisq.test(tab, simulate.p.value = TRUE, B = 10000)
  print(test)
  as.data.frame(as.table(test$stdres)) %>%
    rename(groupe = Var1, ref = Var2, residu = Freq) %>%
    ggplot(aes(groupe, ref, fill = residu)) +
    geom_tile(colour = "white") +
    geom_text(aes(label = round(residu, 1)), size = 3) +
    scale_fill_gradient2(low = "steelblue", mid = "white", high = "firebrick",
                         limits = c(-4, 4), oob = scales::squish) +
    labs(x = NULL, y = NULL, fill = "Écart au hasard",
         title = paste("Écarts à la répartition attendue :", var)) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1))
}

for (v in c("region", "periode", "auteur")) {
  p <- tester(v)
  if (!is.null(p)) { print(p); ggsave(paste0("figures/ecarts_", v, ".png"),
                                      width = 9, height = 6, dpi = 300) }
}

# =========================================================================
# 5. RÉSEAUX PAR GROUPE (région, période, œuvre, auteur)
# =========================================================================
fenetre <- 50
seuil   <- 2

reseaux_par <- function(var) {
  groupes <- sort(unique(na.omit(as.character(meta[[var]]))))
  map(set_names(groupes), function(gr) {
    oeuvres <- meta$oeuvre[as.character(meta[[var]]) %in% gr]
    res <- cooc(filter(mentions, oeuvre %in% oeuvres),
                filter(taille,   oeuvre %in% oeuvres), fenetre)
    list(res = res, g = faire_graphe(res, seuil))
  })
}

# Même disposition pour tous les graphes, pour pouvoir les comparer à l'œil
g_tout <- faire_graphe(cooc(mentions, taille, fenetre), seuil = 1)
set.seed(1)
lay <- layout_with_fr(g_tout)
coord <- tibble(name = V(g_tout)$name, x = lay[, 1], y = lay[, 2])

dessiner <- function(g, titre) {
  i <- match(V(g)$name, coord$name)
  ggraph(g, layout = "manual", x = coord$x[i], y = coord$y[i]) +
    geom_edge_link(aes(width = poids), alpha = 0.4, colour = "grey40") +
    geom_node_point(aes(size = n_bloc), colour = "firebrick") +
    geom_node_text(aes(label = name), repel = TRUE, size = 3.5) +
    scale_edge_width(range = c(0.3, 3), name = "Blocs communs") +
    scale_size(range = c(3, 12), name = "Blocs avec la divinité") +
    labs(title = titre) + theme_void()
}

comparer_reseaux <- function(var) {
  r <- reseaux_par(var)
  
  iwalk(r, function(x, nom) {                       # une image par groupe
    if (!is.null(x$g)) {
      print(dessiner(x$g, paste0(var, " : ", nom)))
      ggsave(paste0("figures/reseau_", var, "_", make.names(nom), ".png"),
             width = 10, height = 8, dpi = 300)
    }
  })
  
  resume <- imap_dfr(r, function(x, nom) {          # résumé par groupe
    g <- x$g
    tibble(groupe = nom, blocs = x$res$N,
           noeuds  = if (is.null(g)) 0 else vcount(g),
           liens   = if (is.null(g)) 0 else ecount(g),
           densite = if (is.null(g)) NA_real_ else edge_density(g))
  })
  print(resume)
  write_csv(resume, paste0("resultats/reseau_resume_", var, ".csv"))
  
  partenaires <- imap_dfr(r, function(x, nom) {     # partenaires d'Isis par groupe
    x$res$paires %>%
      filter(ref_a == "Isis" | ref_b == "Isis") %>%
      mutate(partenaire = if_else(ref_a == "Isis", ref_b, ref_a), groupe = nom) %>%
      select(groupe, partenaire, n_ab, jaccard, pmi)
  })
  print(partenaires %>% arrange(groupe, desc(n_ab)), n = 40)
  write_csv(partenaires, paste0("resultats/partenaires_isis_", var, ".csv"))
  
  liens <- imap_dfr(r, function(x, nom)             # mêmes liens, groupe par groupe
    if (!is.null(x$g)) as_data_frame(x$g, "edges") %>% mutate(groupe = nom))
  if (nrow(liens) > 0)
    liens %>% select(from, to, groupe, jaccard) %>%
    pivot_wider(names_from = groupe, values_from = jaccard) %>%
    print(n = 30)
  
  invisible(r)
}

r_region  <- comparer_reseaux("region")
r_periode <- comparer_reseaux("periode")
r_oeuvre  <- comparer_reseaux("oeuvre")
r_auteur  <- comparer_reseaux("auteur")