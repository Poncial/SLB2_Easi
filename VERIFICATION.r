# ============================================================
# VERIFICATION.R : audit du recodage élèves
# Autonome : relit tout sur disque, ne redéfinit aucun dictionnaire.
# Format de rapport unique : construireLigneVerif().
# Gravité "bloquant" : statut PROBLEME si non satisfait (arrête le script).
# Gravité "info"     : statut INFO si non satisfait (affiché, n'arrête pas).
#
# Rôle : contrôle qualité APRÈS NETTOYAGE.r. Ne modifie aucune donnée. Le
#        principe est de recalculer indépendamment (règles retapées ici à
#        dessein) ce que NETTOYAGE.r a produit, et de comparer.
# Entrées : dtElevesClean.rds, dtElevesBrute (nom lu dans metaRecodage.rds),
#           metaRecodage.rds, metaGroupVars.rds, codebook_recodage.csv
# Sortie  : rapportVerificationRecodage.csv (une ligne par contrôle)
# Utilisation : exécuter après chaque relance de NETTOYAGE.r. Si le script
#               s'arrête, lire le tableau « PROBLEMES » affiché à la fin.
# Dépendances : data.table, stringr, purrr, here
# ============================================================

# 0. Chargement ----
dirData       <- here::here("03_outputFiles", "02_dataEleves")
dtClean       <- readRDS(file.path(dirData, "dtElevesClean.rds"))
metaRecodage  <- readRDS(file.path(dirData, "metaRecodage.rds"))
metaGroupVars <- readRDS(file.path(dirData, "metaGroupVars.rds"))
codebook      <- data.table::fread(file.path(dirData, "codebook_recodage.csv"), encoding = "UTF-8")
data.table::setDT(dtClean)

# Éléments que NETTOYAGE.r doit avoir sauvegardés dans metaRecodage.rds
metasAttendues <- c(
  "scaleFamilies", 
  "qid60Cols", 
  "nominalCols", 
  "qid115Levels",
  "niveauCorrespondance",
  "specsConditionnels",
  "colsExclues", 
  "nominalLevels",
  "ageLevelsOrdered",
  "colsClasseParFiliere",
  "reglesCycle",
  "reglesProfilParental",
  "levelsGenreBinaire",
  "fichierBrut",
  "levelsModele"
)

metasManquantes <- setdiff(metasAttendues, names(metaRecodage))
if (length(metasManquantes) > 0) {
  stop("Métadonnées manquantes dans metaRecodage.rds : ", paste(metasManquantes, collapse = ", "))
}
# Charge chaque élément de la méta comme variable de travail (scaleFamilies, etc.)
list2env(metaRecodage[setdiff(metasAttendues, "fichierBrut")], envir = environment())

dtBrute <- readRDS(file.path(dirData, metaRecodage$fichierBrut))
data.table::setDT(dtBrute)

# 1. Outils ----
construireLigneVerif <- function(controle, cible, ok, detail = NA_character_, gravite = "bloquant") {
  # Un contrôle qui ne peut pas s'évaluer (ok NA ou de longueur != 1) est un PROBLEME
  ok <- isTRUE(ok)
  data.table::data.table(
    controle = as.character(controle),
    cible    = as.character(cible),
    ok       = ok,
    gravite  = gravite,
    statut   = if (ok) "OK" else if (gravite == "info") "INFO" else "PROBLEME",
    detail   = as.character(detail)
  )
}
# `ajouter()` enregistre un contrôle dans la liste `lignes`, assemblée en rapport
# à la fin. Usage : ajouter(nom du contrôle, variable ciblée, TRUE/FALSE, détail)
lignes <- list()
ajouter <- function(...) lignes[[length(lignes) + 1L]] <<- construireLigneVerif(...)

# TRUE si la valeur est NA ou une chaîne vide (avant normalisation, "" = absent)
vide <- function(x) is.na(x) | stringr::str_squish(as.character(x)) == ""

# 2. Conservation brut -> propre ----
# Vérifie qu'aucun répondant n'a été perdu et qu'aucune réponse n'a été effacée
# par le nettoyage (même nombre de valeurs non vides, colonne par colonne).
ajouter("conservation : recordId identiques", "recordId",
        setequal(dtBrute$recordId, dtClean$recordId) && !anyDuplicated(dtClean$recordId),
        sprintf("brut = %d lignes, propre = %d lignes", nrow(dtBrute), nrow(dtClean)))
stopifnot("recordId différents : arrêt" = setequal(dtBrute$recordId, dtClean$recordId))

brutAligne <- dtBrute[match(dtClean$recordId, recordId)]   # même ordre que dtClean

colsQid <- grep("^qid", names(dtBrute), value = TRUE)
for (col in colsQid) {
  nBrut  <- sum(!vide(brutAligne[[col]]))
  nPropre <- sum(!vide(dtClean[[col]]))
  ajouter("conservation : valeurs non vides", col, nBrut == nPropre,
          sprintf("brut = %d, propre = %d", nBrut, nPropre))
}

# 3. Texte : apostrophes et insécables résiduels ----
colsTexte <- setdiff(
  names(dtClean)[vapply(dtClean, \(x) is.character(x) || is.factor(x), logical(1))],
  grep("Text$", names(dtClean), value = TRUE)
)
for (col in colsTexte) {
  n <- sum(stringr::str_detect(as.character(dtClean[[col]]), "[\u2018\u2019\u02bc\u00a0\u202f]"), na.rm = TRUE)
  ajouter("texte : apostrophe/insécable résiduel", col, n == 0, paste(n, "cellules"))
}

# 4. Échelles numériques ----
# Pour chaque colonne recodée : (a) aucune modalité non mappée, (b) le nombre de
# NA ajoutés égale le nombre de modalités volontairement NA, (c) les codes sont
# identiques à un recalcul direct à partir du dictionnaire.
for (spec in scaleFamilies) {
  naVolontaires <- names(spec$dict)[is.na(spec$dict)]
  for (col in spec$cols) {
    cible <- paste0(spec$prefix, col)
    if (!cible %in% names(dtClean)) {
      ajouter("échelle : colonne cible présente", cible, FALSE, "colonne absente")
      next
    }
    src     <- as.character(dtClean[[col]])
    dest    <- dtClean[[cible]]
    nonMap  <- setdiff(unique(src[!is.na(src)]), names(spec$dict))
    attendu <- unname(spec$dict[src])                    # recalcul indépendant
    nExtraNa <- sum(is.na(dest)) - sum(is.na(src))
    nNaVolontaires <- sum(src %in% naVolontaires)
    problemes <- c(
      if (!is.numeric(dest)) "type non numérique",
      if (length(nonMap) > 0) paste("modalités non mappées :", paste(nonMap, collapse = " | ")),
      if (nExtraNa != nNaVolontaires) sprintf("NA en trop : %d (attendu %d)", nExtraNa, nNaVolontaires),
      if (!isTRUE(all.equal(unname(dest), attendu))) "valeurs différentes du recalcul indépendant"
    )
    ajouter(paste0("échelle : ", spec$family), cible, length(problemes) == 0,
            if (length(problemes) == 0) NA_character_ else paste(problemes, collapse = " ; "))
  }
}

# 4b. Items exclus : documentés (info) ----
ajouter("exclusion : colonnes exclues documentées dans le codebook", paste(colsExclues, collapse = ", "),
        all(colsExclues %in% codebook$sourceVariable), gravite = "info")

# 5. Binaires qid60 ----
# L'indicateur hasDevice_ doit valoir 1 exactement quand la case est cochée dans
# le brut, sans NA, en entier 0/1.
for (col in qid60Cols) {
  cible   <- paste0("hasDevice_", col)
  attendu <- as.integer(!vide(brutAligne[[col]]))
  y <- dtClean[[cible]]
  problemes <- c(
    if (!is.integer(y)) "type non entier",
    if (anyNA(y)) "NA présents",
    if (!isTRUE(all(y %in% 0:1))) "valeurs hors 0/1",
    if (!identical(unname(y), attendu)) "1 != 'case cochée dans le brut'",
    if (isTRUE(mean(y) == 1)) "prévalence de 100 % (cases vides lues comme cochées ?)"
  )
  ajouter("binaire : indicateur multi-select", cible, length(problemes) == 0,
          if (length(problemes) == 0) NA_character_ else paste(problemes, collapse = " ; "))
}
# Contrôles croisés (info) : incohérences possibles dans les réponses elles-mêmes
ajouter("binaire : « Aucun » coché avec un autre écran", "hasDevice_qid60_8",
        sum(dtClean$hasDevice_qid60_8 == 1L & rowSums(dtClean[, paste0("hasDevice_qid60_", 1:7), with = FALSE]) > 0) == 0,
        gravite = "info")
ajouter("binaire : smartphone personnel (qid106 = Oui) sans smartphone coché", "qid106 x qid60_1",
        sum(dtClean$qid106 == "Oui" & dtClean$hasDevice_qid60_1 == 0L, na.rm = TRUE) == 0,
        gravite = "info")

# 6. NA structurels (DisplayLogic) ----
# Une question non affichée à l'élève (selon ses réponses précédentes) doit rester
# NA. On vérifie : (bloquant) aucune réponse n'existe hors affichage ; (info)
# combien d'élèves ont vu la question sans répondre.
# Strict : question non affichée => NA. Info : question affichée mais rien coché
# (ForceResponse est OFF dans le .qsf, donc c'est légitime).
affichee <- function(spec) {
  refs <- spec$refCols[[1]]
  if (spec$mode == "selected") {
    as.character(dtClean[[refs]]) %chin% spec$refValue
  } else {
    Reduce(`|`, lapply(refs, \(r) !(as.character(dtClean[[r]]) %chin% spec$refValue)))
  }
}
for (i in seq_len(nrow(specsConditionnels))) {
  spec <- specsConditionnels[i]
  aff  <- affichee(spec)
  for (col in spec$cols[[1]]) {
    valeurs <- dtClean[[col]]
    nHors  <- sum(!aff & !is.na(valeurs))
    nVides <- sum(aff & is.na(valeurs))
    ajouter("conditionnel : réponse hors affichage", col, nHors == 0,
            sprintf("%s : %d réponses alors que la question n'est pas affichée", spec$bloc, nHors))
    ajouter("conditionnel : affichée mais vide (info)", col, nVides == 0,
            sprintf("%s : %d affichées sans réponse", spec$bloc, nVides), gravite = "info")
  }
}

# 7. Facteurs ----
# Niveaux identiques aux métadonnées, et aucun NA créé par la conversion.
for (col in names(nominalLevels)) {
  x <- dtClean[[col]]
  nNaAjoutes <- sum(is.na(x)) - sum(vide(brutAligne[[col]]))
  ajouter("facteur : niveaux = métadonnées", col,
          is.factor(x) && identical(levels(x), nominalLevels[[col]]),
          paste(levels(x), collapse = " | "))
  ajouter("facteur : aucun NA ajouté", col, nNaAjoutes == 0, paste(nNaAjoutes, "NA ajoutés"))
}
ajouter("facteur : niveaux = métadonnées", "factQid115",
        is.factor(dtClean$factQid115) && identical(levels(dtClean$factQid115), qid115Levels))
ajouter("facteur : aucun NA ajouté", "factQid115",
        sum(is.na(dtClean$factQid115)) == sum(vide(brutAligne$qid115)))
ajouter("facteur : âge ordonné, niveaux = métadonnées", "qid5",
        is.ordered(dtClean$qid5) && identical(levels(dtClean$qid5), ageLevelsOrdered))
ajouter("facteur : aucun NA ajouté", "qid5",
        sum(is.na(dtClean$qid5)) == sum(vide(brutAligne$qid5)))

# 8. Variables dérivées : recalcul indépendant (règles retapées ici À DESSEIN : c'est un audit) ----
classeBrute <- data.table::fcoalesce(
  as.character(dtClean$qid6), as.character(dtClean$qid107),
  as.character(dtClean$qid108), as.character(dtClean$qid109)
)
niveauAttendu <- vapply(seq_len(nrow(dtClean)), \(i) {
  if (is.na(classeBrute[i])) return(NA_real_)
  v <- niveauCorrespondance[filiere == as.character(dtClean$qid97[i]) & classeValue == classeBrute[i], niveau]
  if (length(v) == 1L) v else NA_real_
}, numeric(1))
ajouter("dérivée : niveau (recalcul ligne par ligne)", "niveau",
        isTRUE(all.equal(unname(dtClean$niveau), niveauAttendu)))
ajouter("dérivée : niveau sans perte", "niveau", sum(!is.na(classeBrute)) == sum(!is.na(dtClean$niveau)))

cycleAttendu <- data.table::fcase(
  dtClean$niveau %in% 5:7, "Niveau inférieur",
  dtClean$niveau %in% 1:4, "Niveau supérieur"
)
ajouter("dérivée : cycleNiveau (recalcul fcase)", "cycleNiveau",
        identical(as.character(dtClean$cycleNiveau), cycleAttendu))

profilAttendu <- data.table::fcase(
  dtClean$qid68 == "Oui" & dtClean$qid115 == "Oui", "Règles + contrôle",
  dtClean$qid68 == "Oui" & dtClean$qid115 == "Non", "Règles seules",
  dtClean$qid68 == "Non" & dtClean$qid115 == "Oui", "Contrôle seul",
  dtClean$qid68 == "Non" & dtClean$qid115 == "Non", "Aucune régulation"
)
ajouter("dérivée : profilParental (recalcul fcase, exact)", "profilParental",
        identical(as.character(dtClean$profilParental), profilAttendu))

genreAttendu <- data.table::fifelse(dtClean$qid4 %chin% c("Un garçon", "Une fille"),
                                    as.character(dtClean$qid4), NA_character_)
ajouter("dérivée : genreBinaire", "genreBinaire",
        identical(as.character(dtClean$genreBinaire), genreAttendu))

for (v in c("genreBinaire", "cycleNiveau", "profilParental")) {
  ajouter("dérivée : facteur avec niveaux attendus", v, is.factor(dtClean[[v]]),
          paste(levels(dtClean[[v]]), collapse = " | "))
}

ajouter("dérivée : modeleRestriction", "modeleRestriction",
        identical(as.character(dtClean$modeleRestriction),
                  data.table::fifelse(is.na(dtClean$modele), NA_character_, paste("Modèle", dtClean$modele))))


# 9. metaGroupVars ----
# Chaque modalité observée doit avoir une couleur : sinon un graphique
# afficherait une modalité sans couleur ou la omettrait.
for (v in names(metaGroupVars)) {
  meta <- metaGroupVars[[v]]
  observees <- unique(as.character(stats::na.omit(dtClean[[v]])))
  ajouter("metaGroupVars : couleurs nommées et complètes", v,
          !is.null(names(meta$colors)) && setequal(names(meta$colors), meta$levels))
  ajouter("metaGroupVars : modalités observées couvertes", v,
          length(setdiff(observees, meta$levels)) == 0,
          paste(setdiff(observees, meta$levels), collapse = " | "))
}

# 10. Codebook ----
# Cohérence entre la documentation (codebook) et les données : variables
# présentes, toutes les colonnes construites documentées, libellés uniques.
colsCodebook <- unique(codebook$targetVariable)
colsConstruites <- c(
  grep("^(num|fact|has)", names(dtClean), value = TRUE),
  "niveau", "genreBinaire", "cycleNiveau", "profilParental", "modeleRestriction"
) |> unique()
ajouter("codebook : variables cibles présentes dans les données", "codebook",
        all(colsCodebook %in% names(dtClean)),
        paste(setdiff(colsCodebook, names(dtClean)), collapse = ", "))
ajouter("codebook : toute colonne construite est documentée", "codebook",
        all(colsConstruites %in% colsCodebook),
        paste(setdiff(colsConstruites, colsCodebook), collapse = ", "))
dicoLabels <- unique(codebook[, .(targetVariable, label, labelCourt)])
ajouter("codebook : un seul label/labelCourt par variable", "codebook",
        !anyDuplicated(dicoLabels$targetVariable))
ajouter("codebook : label et labelCourt renseignés", "codebook",
        !anyNA(dicoLabels$label) && !anyNA(dicoLabels$labelCourt) &&
          all(nzchar(dicoLabels$label)) && all(nzchar(dicoLabels$labelCourt)))
ajouter("codebook : labelCourt uniques (sinon heatmap fusionnée)", "codebook",
        !anyDuplicated(dicoLabels$labelCourt),
        paste(dicoLabels$labelCourt[duplicated(dicoLabels$labelCourt)], collapse = " | "))
ajouter("codebook : labelCourt > 45 caractères identique au label", "codebook",
        dicoLabels[nchar(labelCourt) > 45 & labelCourt == label, .N] == 0, gravite = "info")
# Cohérence cible/source : on exclut les dérivées multi-items (source « qid68 x qid115 »)
sourcesAttendues <- unique(codebook[recodingType != "derived_factor", sourceVariable])
ajouter("codebook : variables sources présentes dans les données", "codebook",
        all(sourcesAttendues %in% names(dtClean)),
        paste(setdiff(sourcesAttendues, names(dtClean)), collapse = ", "))
ajouter("codebook : colonnes rangItem et noteLecture présentes", "codebook",
        all(c("rangItem", "noteLecture") %in% names(codebook)))

# 11. Données personnelles retirées ----
persos <- c("ipAddress", "recipientLastName", "recipientFirstName", "recipientEmail",
            "externalDataReference", "locationLatitude", "locationLongitude")
ajouter("confidentialité : colonnes personnelles absentes", "dtElevesClean",
        !any(persos %in% names(dtClean)), paste(intersect(persos, names(dtClean)), collapse = ", "))

# 12. Rapport ----
# Écrit le rapport complet, affiche un résumé, et arrête le script (stopifnot en
# fin de fichier) si au moins un contrôle BLOQUANT a échoué.
rapport <- data.table::rbindlist(lignes)
nProblemes <- rapport[statut == "PROBLEME", .N]
nInfos     <- rapport[statut == "INFO", .N]

cat("\n============================================================\n")
cat(" RAPPORT DE VERIFICATION DU RECODAGE (élèves, v2)\n")
cat("============================================================\n")
cat(sprintf(" Contrôles : %d | OK : %d | INFO : %d | PROBLEME : %d\n",
            nrow(rapport), rapport[statut == "OK", .N], nInfos, nProblemes))
cat("============================================================\n\n")

if (nInfos > 0) {
  cat("Informations (non bloquantes) :\n")
  print(rapport[statut == "INFO", .(controle, cible, detail)])
}
if (nProblemes > 0) {
  cat("\nPROBLEMES :\n")
  print(rapport[statut == "PROBLEME", .(controle, cible, detail)])
} else {
  cat("\nAucun problème bloquant.\n")
}

data.table::fwrite(rapport, file.path(dirData, "rapportVerificationRecodage.csv"), bom = TRUE)
stopifnot("Des contrôles bloquants ont échoué : voir le rapport ci-dessus." = nProblemes == 0)
