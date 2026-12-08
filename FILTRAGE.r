# ============================================================
# FILTRAGE.R : volet ÉLÈVES
# Lit dtElevesClean.rds + metaRecodage.rds, écrit dtElevesFiltre.rds
#
# Rôle : exclure les répondants dont le questionnaire est trop incomplet.
#
# Règle retenue : un élève est CONSERVÉ si
#   (1) son taux de réponse >= 60 %, calculé uniquement sur les questions qui lui
#       ont été AFFICHÉES (une question sautée par la logique du questionnaire
#       ne pénalise pas l'élève), ET
#   (2) l'âge (qid5) et la possession d'un smartphone (qid106) sont renseignés.
# La durée de passation n'exclut personne : elle est seulement signalée.
#
# Sorties (dans 03_outputFiles/02_dataEleves/) : dtElevesFiltre.rds,
#   metaFiltrageEleves.rds, participantsExclusEleves.csv (trace des exclus),
#   sensibiliteSeuilEleves.csv (effectifs selon le seuil de 50 % à 100 %).
# Le jeu nettoyé en entrée n'est pas modifié.
# Dépendances : data.table, purrr, here
# ============================================================

dirData <- here::here("03_outputFiles", "02_dataEleves")
# Seuil de complétude : voir la sensibilité plus bas (sections 3 et 5) avant de le changer
seuilTauxReponse <- 0.60
colsObligatoires <- c("qid5", "qid106") 
seuilDureeSecondes <- 90 # signalement seul, pas d'exclusion

# 0. Fonction de calcul (destinée au package, compatible avec l'ancien format des profs) ----
# Un item : id, cols (répondu si AU MOINS UNE colonne non NA), et optionnellement :
#   condition = list(refCols, mode, refValue)   mode "selected" ou "notSelected"
#     - "selected"    : affiché si refCols[1] est dans refValue (NA = non affiché)
#     - "notSelected" : affiché si AU MOINS UNE refCol n'est pas dans refValue (NA = affiché)
#   ou l'ancien format conditionCol + conditionValues (équivalent à mode "selected")
# Renvoie, pour chaque répondant : nombre d'items affichés, nombre répondus, taux.
# Un item non affiché n'entre ni au numérateur ni au dénominateur.
calculerTauxReponse <- function(dt, itemsSpec) {
  stopifnot(data.table::is.data.table(dt), is.list(itemsSpec), length(itemsSpec) > 0)
  ids <- vapply(itemsSpec, \(it) it$id, character(1))
  stopifnot("Identifiants d'items dupliqués" = !anyDuplicated(ids))

  normaliserCondition <- function(it) {
    if (!is.null(it$condition)) {
      return(it$condition)
    }
    if (!is.null(it$conditionCol)) {
      return(list(refCols = it$conditionCol, mode = "selected", refValue = it$conditionValues))
    }
    NULL
  }
  conditions <- lapply(itemsSpec, normaliserCondition)

  colsUtilisees <- unique(c(
    unlist(lapply(itemsSpec, \(it) it$cols)),
    unlist(lapply(conditions, \(cd) cd$refCols))
  ))
  manquantes <- setdiff(colsUtilisees, names(dt))
  if (length(manquantes) > 0) stop("Colonnes absentes : ", paste(manquantes, collapse = ", "))

  nLignes <- nrow(dt)
  estAffichee <- function(cd) {
    if (is.null(cd)) {
      return(rep(TRUE, nLignes))
    }
    stopifnot(cd$mode %in% c("selected", "notSelected"))
    if (cd$mode == "selected") {
      stopifnot("mode 'selected' : une seule colonne de référence" = length(cd$refCols) == 1L)
      as.character(dt[[cd$refCols]]) %chin% cd$refValue
    } else {
      Reduce(`|`, lapply(cd$refCols, \(r) !(as.character(dt[[r]]) %chin% cd$refValue)))
    }
  }

  nAffiches <- integer(nLignes)
  nRepondus <- integer(nLignes)
  for (i in seq_along(itemsSpec)) {
    affiche <- estAffichee(conditions[[i]])
    repondu <- Reduce(`|`, lapply(itemsSpec[[i]]$cols, \(col) !is.na(dt[[col]])))
    nAffiches <- nAffiches + as.integer(affiche)
    nRepondus <- nRepondus + as.integer(affiche & repondu)
  }
  data.table::data.table(
    nItemsAffiches = nAffiches,
    nItemsRepondus = nRepondus,
    tauxReponse = data.table::fifelse(nAffiches > 0, nRepondus / nAffiches, NA_real_)
  )
}

# 1. Chargement ----
dtEleves <- readRDS(file.path(dirData, "dtElevesClean.rds"))
metaRecodage <- readRDS(file.path(dirData, "metaRecodage.rds"))
data.table::setDT(dtEleves)
stopifnot("recordId dupliqués" = !anyDuplicated(dtEleves$recordId))
specsConditionnels <- metaRecodage$specsConditionnels
qid60Cols <- metaRecodage$qid60Cols
colsExclues <- metaRecodage$colsExclues # qid63_9, qid114_9, qid87_15
nAvant <- nrow(dtEleves)

# 2. Items ----
# Un « item » = une question (ou une ligne de matrice). Le choix multiple qid60
# compte pour un seul item : répondu dès qu'une case est cochée.
# Ces listes reflètent le questionnaire : à mettre à jour s'il change.
# Items toujours posés à tous les élèves :
itemsToujoursAffiches <- c(
  list(list(id = "qid60", cols = qid60Cols)), # choix multiple : 1 item
  purrr::map(
    c(
      "qid5", 
      "qid4", 
      "qid97", 
      "qid13", 
      "qid59", 
      "qid106", 
      "qid67",
      "qid68", 
      "qid115",
      "qid69", 
      "qid122",
      "qid70", 
      paste0("qid103_", 1:3), 
      paste0("qid125_", c(1, 5, 6)),
      paste0("qid117_", 5:8)
    ),
    \(col) list(id = col, cols = col)
  )
)
# Items conditionnels : dérivés de specsConditionnels (source unique, pas de copie du .qsf)
itemsConditionnels <- purrr::map(seq_len(nrow(specsConditionnels)), \(i) {
  spec <- specsConditionnels[i]
  cond <- list(refCols = spec$refCols[[1]], mode = spec$mode, refValue = spec$refValue)
  purrr::map(setdiff(spec$cols[[1]], colsExclues), \(col) list(id = col, cols = col, condition = cond))
}) |> purrr::list_flatten()

itemsQuestionnaire <- c(itemsToujoursAffiches, itemsConditionnels)

# Garde : toute colonne brute qid* est couverte ou explicitement exclue
colsCouvertes <- unlist(lapply(itemsQuestionnaire, \(it) it$cols))
colsNonCouvertes <- setdiff(
  grep("^qid", names(dtEleves), value = TRUE),
  c(colsCouvertes, colsExclues, grep("Text$", names(dtEleves), value = TRUE))
)
if (length(colsNonCouvertes) > 0) {
  stop("Colonnes qid non couvertes par les items : ", paste(colsNonCouvertes, collapse = ", "))
}
stopifnot("colonne couverte deux fois" = !anyDuplicated(colsCouvertes))

# 3. Calcul ----
# dureeCourte : signalement des passations <= 90 s (information, sans exclusion)
metriques <- calculerTauxReponse(dtEleves, itemsQuestionnaire)
dtEleves[, c("nItemsAffiches", "nItemsRepondus", "tauxReponse") := metriques]
dtEleves[, dureeCourte := as.numeric(duration) <= seuilDureeSecondes]

# 4. Filtre ----
# La tolérance 1e-9 évite qu'un taux de 0,6 exact soit exclu par erreur d'arrondi.
# Un taux NA (aucun item affiché) est exclu.
estConserve <- dtEleves$tauxReponse >= seuilTauxReponse - 1e-9
for (col in colsObligatoires) estConserve <- estConserve & !is.na(dtEleves[[col]])
estConserve[is.na(estConserve)] <- FALSE

# Comparaison avec l'ancienne règle (dataCleaning.R : progression > 60 % et durée
# > 90 s). Sert uniquement à documenter l'écart entre les deux méthodes.
ancienneRegle <- as.numeric(dtEleves$progress) > 60 & as.numeric(dtEleves$duration) > 90 &
  !is.na(dtEleves$qid5) & !is.na(dtEleves$qid106)
ancienneRegle[is.na(ancienneRegle)] <- FALSE
comparaisonRegles <- dtEleves[, .N, by = .(ancienneRegle = ancienneRegle, nouvelleRegle = estConserve)]

colsTrace <- intersect(
  c(
    "recordId", 
    "ecole", 
    "modele", 
    "progress", 
    "finished", 
    "userLanguage", 
    "duration",
    "dureeCourte",
    "nItemsAffiches",
    "nItemsRepondus", 
    "tauxReponse"
  ), 
  names(dtEleves)
)
participantsExclus <- dtEleves[!estConserve, ..colsTrace]

# Sensibilité : effectifs conservés/exclus si le seuil était 50 %, 60 %... 100 %
sensibiliteSeuil <- purrr::map(c(0.5, 0.6, 0.7, 0.8, 0.9, 1), \(s) {
  ok <- dtEleves$tauxReponse >= s - 1e-9 & !is.na(dtEleves$tauxReponse)
  for (col in colsObligatoires) ok <- ok & !is.na(dtEleves[[col]])
  data.table::data.table(
    seuil = s, nConserves = sum(ok), nExclus = sum(!ok),
    nConservesDureeCourte = sum(ok & dtEleves$dureeCourte, na.rm = TRUE)
  )
}) |> data.table::rbindlist()

# Jeu filtré + contrôles : conservés + exclus = total initial, aucun taux sous le seuil
dtElevesFiltre <- dtEleves[estConserve]
stopifnot(
  "Aucun répondant conservé" = nrow(dtElevesFiltre) > 0,
  "Lignes perdues ou dupliquées" = nrow(dtElevesFiltre) + nrow(participantsExclus) == nAvant,
  "Taux sous le seuil dans le jeu filtré" = all(dtElevesFiltre$tauxReponse >= seuilTauxReponse - 1e-9)
)

# 5. Rapport ----
cat(sprintf(
  "\nSeuil %.0f%% | avant : %d | conservés : %d | exclus : %d\n",
  100 * seuilTauxReponse, nAvant, nrow(dtElevesFiltre), nrow(participantsExclus)
))
cat("\nItems affichés (conservés) :\n")
print(summary(dtElevesFiltre$nItemsAffiches))
cat("\nAncienne règle x nouvelle règle :\n")
print(comparaisonRegles)
cat("\nSensibilité au seuil :\n")
print(sensibiliteSeuil)
cat("\nPar école (taux d'exclusion décroissant) :\n")
print(
  data.table::data.table(ecole = dtEleves$ecole, conserve = estConserve)[
    , .(nAvant = .N, nConserves = sum(conserve), tauxExclusion = round(1 - mean(conserve), 3)),
    by = ecole
  ][order(-tauxExclusion)]
)

if (any(participantsExclus$progress == 100, na.rm = TRUE)) {
  message("ATTENTION : des exclus ont progress = 100 (terminé en sautant beaucoup d'items).")
}

# 6. Sauvegardes (le jeu nettoyé n'est pas modifié) ----
metaFiltrage <- list(
  seuilTauxReponse = seuilTauxReponse, 
  colsObligatoires = colsObligatoires,
  seuilDureeSecondes = seuilDureeSecondes,
  itemsQuestionnaire = itemsQuestionnaire,
  colsExclues = colsExclues, 
  nAvant = nAvant, 
  nConserves = nrow(dtElevesFiltre),
  nExclus = nrow(participantsExclus),
  sensibiliteSeuil = sensibiliteSeuil,
  comparaisonRegles = comparaisonRegles
)

saveRDS(dtElevesFiltre, file.path(dirData, "dtElevesFiltre.rds"))
saveRDS(metaFiltrage, file.path(dirData, "metaFiltrageEleves.rds"))
data.table::fwrite(participantsExclus, file.path(dirData, "participantsExclusEleves.csv"), bom = TRUE)
data.table::fwrite(sensibiliteSeuil, file.path(dirData, "sensibiliteSeuilEleves.csv"), bom = TRUE)
message("FILTRAGE terminé : ", nrow(dtElevesFiltre), " élèves conservés sur ", nAvant, ".")
