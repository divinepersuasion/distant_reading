# distant-reading

Ce dépôt fait partie du projet **Les divinités païennes dans la patristique latine : une approche computationnelle**. Vue d'ensemble, conventions d'annotation et données : voir [DATA](https://github.com/[utilisateur]/DATA).

Il contient les scripts R d'exploitation statistique : structuration du CSV corrigé, analyse de réseaux, modélisation des co-occurrences et visualisations.

## Questions de recherche

1. Isis est-elle plus présente que les autres divinités païennes dans le corpus ?
2. Avec quelles figures divines est-elle mise en relation dans les mêmes passages ?
3. Quelles thématiques récurrentes entourent ses mentions ?

## Données d'entrée

Le CSV corrigé de `DATA/csv/`. Les quatre dépôts sont à cloner côte à côte : les scripts lisent les données par un chemin relatif (`../DATA/csv/`).

Les colonnes sont décrites dans [DATA](https://github.com/[utilisateur]/DATA). Le statut de chaque ligne (non relu, confirmé, corrigé, ajouté, faux positif) est calculé dans le script de structuration à partir de `Entity LatinCy` et `Entity corr`.

## Contenu

```
distant-reading/
  scripts/
    01_structuration.R    nettoyage, préfixes B-/I-, statuts
    02_frequences.R       fréquence comparative des divinités
    03_cooccurrences.R    fenêtres de co-occurrence, matrices
    04_reseaux.R          analyse de réseaux
  figures/                graphiques exportés
  resultats/              tableaux exportés
```

[À adapter aux noms réels des scripts.]

## Ordre d'exécution

1. `01_structuration.R` : lit le CSV, calcule le type d'entité sans préfixe (`str_remove(..., "^[BI]-")`), les statuts et les référents.
2. `02_frequences.R` : classement des divinités, par œuvre, auteur, siècle et genre, en valeurs brutes et normalisées par la taille du texte.
3. `03_cooccurrences.R` : fenêtre contextuelle [à définir : n mots ou paragraphe], matrice de co-occurrences entre référents.
4. `04_reseaux.R` : graphe de réseau centré sur Isis.

## Choix méthodologiques

- Les comptages se font par **référent**, pour regrouper noms, épithètes, périphrases et dérivés d'une même divinité. Selon la question : `DEITY` seul, ou `DEITY` et `DEITY_DER` avec le même référent.
- La fenêtre de co-occurrence est un paramètre : [valeur à compléter]. Tester plusieurs valeurs avant de conclure.
- La fréquence de mention ne mesure pas l'importance réelle d'un culte : elle doit être interprétée avec le genre et le registre de chaque œuvre.

## Reproduire les résultats

- R : [version]
- Packages : `xml2`, `dplyr`, `tidyr`, `stringr`, `readr`, `ggplot2`, `igraph` [compléter la liste réelle]
- Enregistrer l'environnement avec `sessionInfo()` ou le package `renv`.

Résultats obtenus avec DATA version : [v0.x]
