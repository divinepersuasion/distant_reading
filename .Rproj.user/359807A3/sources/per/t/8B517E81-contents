library(tidyverse)
library(xml2)

# --- 1. Trouver tous les XML du dossier corpus --------------------------
fichiers <- list.files("corpus", pattern = "\\.xml$",
                       full.names = TRUE, ignore.case = TRUE)
stopifnot("Aucun fichier XML dans corpus/" = length(fichiers) > 0)
message(length(fichiers), " fichier(s) trouvé(s)")

# --- 2. Fonction qui traite UN fichier ----------------------------------
lire_oeuvre <- function(fichier) {
  oeuvre <- tools::file_path_sans_ext(basename(fichier))
  
  doc  <- read_xml(fichier)
  mots <- xml_find_all(doc, "//*[local-name()='w']")
  chemins_mots <- xml_path(mots)       # sert à calculer la position de chaque mot
  
  ents <- xml_find_all(doc,
                       "//*[(local-name()='persName' or local-name()='rs' or local-name()='placeName') and @type]")
  
  mentions <- map_dfr(ents, function(e) {
    w <- xml_find_all(e, ".//*[local-name()='w']")
    if (length(w) == 0)                # balise située à l'intérieur d'un <w>
      w <- xml_find_all(e, "ancestor::*[local-name()='w'][1]")
    if (length(w) == 0) return(tibble())   # liste d'autorités : ignorée
    
    w1 <- w[[1]]
    tibble(
      ID_XML  = coalesce(xml_attr(w1, "xml:id"), xml_attr(w1, "id")),
      rang    = match(xml_path(w1), chemins_mots),
      n_mots  = length(w),
      balise  = xml_name(e),
      type    = xml_attr(e, "type"),
      subtype = xml_attr(e, "subtype"),
      ref     = str_remove(xml_attr(e, "ref"), "^#"),
      forme   = str_squish(xml_text(e)),
      lemme   = xml_attr(w1, "lemma")
    )
  })
  
  if (nrow(mentions) > 0) mentions$oeuvre <- oeuvre
  
  list(mentions = mentions,
       taille   = tibble(oeuvre = oeuvre, taille_oeuvre = length(mots)))
}

# --- 3. Appliquer à tous les fichiers (un fichier en erreur n'arrête rien) --
resultats <- map(fichiers, function(f) {
  message("Lecture de ", basename(f))
  tryCatch(lire_oeuvre(f),
           error = function(e) {
             message("  ECHEC : ", conditionMessage(e))
             NULL
           })
})
resultats <- compact(resultats)        # retire les fichiers en échec

toutes <- map_dfr(resultats, "mentions")
taille <- map_dfr(resultats, "taille")

# --- 4. Garder les divinités --------------------------------------------
mentions <- toutes %>% filter(type == "deity")
# pour inclure les dérivés : filter(type %in% c("deity", "deity_derived"))

# --- 5. Contrôles -------------------------------------------------------
taille                                      # nombre de mots par œuvre
count(toutes, oeuvre, type, subtype)        # valeurs correctes ?
filter(mentions, is.na(ref))                # divinités sans référent
filter(toutes, is.na(rang))                 # doit être vide

# --- 6. Enregistrer -----------------------------------------------------
dir.create("resultats", showWarnings = FALSE)
write_csv(toutes, "resultats/entites_toutes.csv")
write_csv(taille, "resultats/taille_oeuvres.csv")

