# ============================================================
# NETTOYAGE.R : volet élèves, version 2
# Autonome : lit le brut sur disque, n'attend aucun objet en mémoire.
# Sorties : dtElevesClean.rds, metaRecodage.rds, metaGroupVars.rds,
#           codebook_recodage.csv
#
# Rôle : transformer le brut Qualtrics en un jeu « propre » prêt à analyser,
#        SANS supprimer de répondants (le filtrage est fait dans FILTRAGE.r).
#
# Principes à connaître avant de modifier ce script :
#   1. Chaque dictionnaire de recodage est défini UNE seule fois (section 2) et
#      sert à la fois au recodage, au codebook et à VERIFICATION.r.
#   2. Le script s'arrête (stop) plutôt que de produire un NA silencieux :
#      modalité inconnue, classe non reconnue, doublon, etc.
#   3. Aucune imputation. Les NA « structurels » (question non affichée selon
#      la logique du questionnaire) sont conservés tels quels.
#   4. Les colonnes brutes (qid...) sont conservées ; les versions recodées sont
#      AJOUTÉES avec un préfixe (numAccord_, numFreqUsage_, hasDevice_...).
#
# Dépendances : data.table, stringr, purrr, here, et le package maison
#               packageOejqs (recodeNumeric, recodeBinary).
# Ordre d'exécution du pipeline : extraction -> NETTOYAGE -> VERIFICATION -> FILTRAGE
# ============================================================

# 0. Chemins ----
dirData <- here::here("03_outputFiles", "02_dataEleves")
fichierBrut <- file.path(dirData, "20260903_dtElevesBrute.rds") # DÉCISION À CONFIRMER : nom du brut

# 1. Import défensif et normalisation du texte ----
stopifnot(file.exists(fichierBrut))
dtEleves <- readRDS(fichierBrut)
data.table::setDT(dtEleves)

# Les colonnes « haven_labelled » (codes numériques + étiquettes) ne sont pas
# gérées : les dictionnaires attendent des libellés texte.
colsLabelled <- names(dtEleves)[
  vapply(dtEleves, inherits, logical(1), what = "haven_labelled")
]
if (length(colsLabelled) > 0) {
  stop("Colonnes haven_labelled non supportées : ", paste(colsLabelled, collapse = ", "))
}
stopifnot(
  "recordId absent" = "recordId" %in% names(dtEleves),
  "recordId manquant" = !anyNA(dtEleves$recordId),
  "recordId dupliqués" = !anyDuplicated(dtEleves$recordId)
)
# Mémorisé pour vérifier en fin de script qu'aucune ligne n'a été perdue
nLignesBrut <- nrow(dtEleves)

# Un RDS ne garantit pas les conventions de fread : facteurs -> caractère
colsFacteur <- names(dtEleves)[vapply(dtEleves, is.factor, logical(1))]
if (length(colsFacteur) > 0) {
  dtEleves[, (colsFacteur) := lapply(.SD, as.character), .SDcols = colsFacteur]
}

# Normalisation unique : apostrophes typographiques, insécables, "" -> NA.
# Les champs de texte libre (...Text) restent intacts.
# Pourquoi : Qualtrics mélange apostrophe courbe (’) et droite ('). Sans
# normalisation, le dictionnaire ne reconnaîtrait qu'une partie des réponses.
normaliserTexte <- function(x) {
  x <- stringr::str_replace_all(x, "[\u2018\u2019\u02bc]", "'")
  x <- stringr::str_replace_all(x, "[\u00a0\u202f]", " ")
  x <- stringr::str_squish(x)
  x[!is.na(x) & x == ""] <- NA_character_
  x
}
colsTexteLibre <- grep("Text$", names(dtEleves), value = TRUE)
colsANormaliser <- setdiff(
  names(dtEleves)[vapply(dtEleves, is.character, logical(1))],
  colsTexteLibre
)
nTypo <- sum(vapply(
  colsANormaliser,
  \(col) sum(stringr::str_detect(dtEleves[[col]], "[\u2018\u2019\u02bc\u00a0\u202f]"), na.rm = TRUE),
  numeric(1)
))
message("Cellules avec apostrophe typographique ou insécable : ", nTypo)
dtEleves[, (colsANormaliser) := lapply(.SD, normaliserTexte), .SDcols = colsANormaliser]

# 2. Dictionnaires de recodage (définis UNE fois) ----
# Convention : nom du vecteur = modalité telle qu'écrite dans le questionnaire,
# valeur = code numérique. Toutes les échelles sont ORDINALES : les codes
# donnent un ordre, pas une distance réelle entre modalités.
recodAccord <- c(
  "Pas du tout d'accord" = 1,
  "Plutôt pas d'accord" = 2,
  "Ni d'accord, ni pas d'accord" = 3,
  "Ni d'accord, ni en désaccord" = 3, # variante de qid59 (cf. .qsf)
  "Plutôt d'accord" = 4,
  "Tout à fait d'accord" = 5
)
recodFreqUsage <- c(
  "Jamais" = 0, 
  "Moins d'une fois par mois" = 1,
  "Une à deux fois par mois" = 2,
  "Une à deux fois par semaine" = 3,
  "Plusieurs fois par semaine" = 4,
  "Une fois par jour" = 5, 
  "Plusieurs fois par jour" = 6
)
recodFreqQual <- c(
  "Jamais" = 0,
  "Rarement" = 1, 
  "Parfois" = 2, 
  "Souvent" = 3, 
  "Très souvent" = 4
  )

# Durée : rang de la tranche (1 à 9), PAS un nombre d'heures.
recodDuree <- c(
  "Moins d'1 heure" = 1,
  "1-2 h" = 2,
  "2-3 h" = 3,
  "3-4 h" = 4, 
  "4-5 h" = 5,
  "5-6 h" = 6,
  "6-7 h" = 7, 
  "7-8 h" = 8, 
  "Plus de 8 heures" = 9
)

# Sommeil : le rang 2 (« week-end ou vacances ») est une hypothèse d'ordre
recodSommeilFreq <- c(
  "Jamais" = 0,
  "Rarement" = 1,
  "Uniquement le week-end ou pendant les vacances" = 2,
  "3 à 4 fois par semaine" = 3, 
  "Tous les soirs ou presque" = 4
)

recodOuiNon <- c(
  "Non" = 0,
  "Oui" = 1
  )

# Tables de correspondance classe -> niveau, une par filière.
# Le questionnaire pose une question de classe différente selon la filière (qid97).
# Pour comparer les filières, on les ramène à un niveau commun de 1 à 7 :
# 7 = première année du secondaire, 1 = dernière année (attention : l'ordre est
# inversé par rapport à l'intuition).

dtCorrEsg <- data.table::data.table(
  classeValue = c(
    "1 G", "1 SGED", "2 G", "3 G", "4 G", "5 AD", "5 CIP",
    "5 G", "5 P", "6 G", "6 P", "7 G", "7 P"
  ),
  niveau = c(1, 1, 2, 3, 4, 5, 5, 5, 5, 6, 6, 7, 7)
)

dtCorrEsc <- data.table::data.table(
  classeValue = c("1 C", "2 C", "3 C", "4 C", "5 C", "6 C", "7 C"),
  niveau      = c(1, 2, 3, 4, 5, 6, 7)
)

dtCorrEsi <- data.table::data.table(
  classeValue = c("1 BI", "2 BI", "3 I", "4 I", "5 I", "6 I", "7 I"),
  niveau      = c(1, 2, 3, 4, 5, 6, 7)
)


# Formation professionnelle : correspondance à confirmer (DÉCISION À CONFIRMER),
# car les années CCP/DAP et les classes « T » ne se superposent pas exactement.
dtCorrEspro <- data.table::data.table(
  classeValue = c(
    "1 T", "3e année CCP", "3 T", "3e année DAP", "2 T",
    "2e année CCP", "2e année DAP", "1ere année DAP",
    "1ere année CCP", "4 T"
  ),
  niveau = c(1, 2, 2, 2, 2, 3, 3, 4, 4, 4)
)

# Empilement en une seule table de correspondance, avec identifiant de filière correspondant exactement aux modalités de qid97
niveauCorrespondance <- data.table::rbindlist(list(
  dtCorrEsg[, .(filiere = "Enseignement secondaire général", classeValue, niveau)],
  dtCorrEsc[, .(filiere = "Enseignement secondaire classique", classeValue, niveau)],
  dtCorrEsi[, .(filiere = "Enseignement international", classeValue, niveau)],
  dtCorrEspro[, .(filiere = "Formation professionnelle", classeValue, niveau)]
  )
  )

# Colonne qui contient la classe pour chaque filière (une seule est remplie par élève)
colsClasseParFiliere <- c(
  "Enseignement secondaire général"    = "qid6",
  "Enseignement secondaire classique"  = "qid107",
  "Enseignement international"         = "qid108",
  "Formation professionnelle"          = "qid109"
)

# Règles des variables de regroupement, définies une seule fois
# (elles alimentent à la fois le calcul ET le codebook)
levelsGenreBinaire <- c("Un garçon", "Une fille")
levelsCycle <- c("Niveau inférieur", "Niveau supérieur")
reglesCycle <- data.table::data.table(
  niveau = c(7, 6, 5, 4, 3, 2, 1),
  cycleNiveau = c(rep("Niveau inférieur", 3), rep("Niveau supérieur", 4))
)

# « Modèle » = règle de restriction du smartphone appliquée par l'école
# (provient du fichier de métadonnées, pas du questionnaire).
levelsModele <- paste("Modèle", 1:3)
descriptionsModele <- c(
  "Modèle 1" = "Application stricte de la loi : pas de smartphone en classe",
  "Modèle 2" = "Modèle 1 + restrictions supplémentaires",
  "Modèle 3" = "Smartphone interdit dans l'enceinte de l'école"
)


reglesProfilParental <- data.table::data.table(
  qid68 = c("Non", "Non", "Oui", "Oui"),
  qid115 = c("Non", "Oui", "Non", "Oui"),
  profilParental = c("Aucune régulation", "Contrôle seul", "Règles seules", "Règles + contrôle")
)

# 3. Groupement des colonnes par famille ----
# Les colonnes sont repérées par motif (expression régulière) sur leur nom, puis
# triées en « ordre naturel » (qid87_4 avant qid87_10). Chaque famille reçoit
# ensuite le dictionnaire qui lui correspond.
trierNaturel <- function(x) stringr::str_sort(x, numeric = TRUE)
nomsBruts <- names(dtEleves)

accordCols <- grep(
  "^qid(13|59|70|98)$|^qid(101|120|103|125)_\\d+$"
  , nomsBruts,
  value = TRUE
  ) |> 
  trierNaturel()

freqUsageCols <- grep(
  "^qid63_\\d+$",
  nomsBruts,
  value = TRUE
  ) |> 
  trierNaturel()

freqQualCols <- grep(
  "^qid(87|99|117)_\\d+$",
  nomsBruts, value = TRUE
  ) |> 
  trierNaturel()

dureeCols <- c(
  "qid67",
  grep(
    "^qid114_\\d+$",
    nomsBruts,
    value = TRUE
    ) |> 
    trierNaturel())

sommeilCols <- c("qid69", "qid122")
ouiNonCols <- c("qid106", "qid68")

qid60Cols <- grep(
  "^qid60_\\d+$", 
  nomsBruts, 
  value = TRUE
  ) |> 
  trierNaturel()

nominalCols <- c(
  "qid4",
  "qid97", 
  "qid6",
  "qid107",
  "qid108", 
  "qid109"
  )

ageCol <- "qid5"
threeLevelFactorCols <- "qid115"

# Colonnes sans analyse (Autre / non applicable) : conservées, mais documentées.
# Elles sont recodées comme les autres, mais ignorées par le filtrage et les analyses.
colsExclues <- c("qid63_9", "qid114_9", "qid87_15")

# 4. Vérification : chaque qid* (hors texte libre) dans exactement une famille ----
# Garde-fou : si le questionnaire gagne une question, le script s'arrête ici
# plutôt que de la laisser non recodée sans que personne ne le remarque.
qidCols <- setdiff(grep("^qid", nomsBruts, value = TRUE), grep("Text$", nomsBruts, value = TRUE))
classifiedCols <- c(
  accordCols,
  freqUsageCols,
  freqQualCols,
  dureeCols, 
  sommeilCols,
  ouiNonCols,
  threeLevelFactorCols,
  qid60Cols, 
  nominalCols,
  ageCol
)

unclassified <- setdiff(qidCols, classifiedCols)
duplicatedCols <- unique(classifiedCols[duplicated(classifiedCols)])
if (length(unclassified) > 0) stop("Colonnes qid* non classées : ", paste(unclassified, collapse = ", "))
if (length(duplicatedCols) > 0) stop("Colonnes classées en double : ", paste(duplicatedCols, collapse = ", "))
stopifnot(
  "colonnes de base manquantes" = all(c("progress", "duration", "qid96Text") %in% nomsBruts)
)
message("Vérification OK : toutes les colonnes qid* sont classées, sans doublon.")

# Texte descriptif des deux extrémités d'une échelle (pour le codebook)
ancrageEchelle <- function(dict) {
  valides <- dict[!is.na(dict)]
  paste0(
    min(valides), 
    " = ", 
    names(valides)[which.min(valides)],
    " … ",
    max(valides),
    " = ",
    names(valides)[which.max(valides)]
  )
}
creerFamille <- function(family, cols, prefix, dict, type) {
  list(
    family = family, 
    cols = cols,
    prefix = prefix, 
    dict = dict, 
    type = type,
    ancrage = ancrageEchelle(dict)
  )
}

# Une « famille » = un ensemble de colonnes qui partagent le même dictionnaire.
# Nom conservé (scaleFamilies) pour rester compatible avec VERIFICATION.R
scaleFamilies <- list(
  creerFamille("Echelle d'accord (Likert 5 pts)", accordCols, "numAccord_", recodAccord, "ordinal_numeric"),
  creerFamille("Frequence d'usage (qid63)", freqUsageCols, "numFreqUsage_", recodFreqUsage, "ordinal_numeric"),
  creerFamille("Frequence qualitative (qid87/99/117)", freqQualCols, "numFreqQual_", recodFreqQual, "ordinal_numeric"),
  creerFamille("Duree (rang ordinal, qid67/114)", dureeCols, "numDuree_", recodDuree, "ordinal_numeric"),
  creerFamille("Frequence de sommeil (qid69/122)", sommeilCols, "numSommeil_", recodSommeilFreq, "ordinal_numeric"),
  creerFamille("Oui / Non", ouiNonCols, "num_", recodOuiNon, "binary_numeric")
)

# NA structurels (DisplayLogic du .qsf) : spécification déclarative, relue par VERIFICATION.R
#  - "notSelected" : affichée si AU MOINS UNE colonne de référence n'a pas la valeur refValue
#                    (NA compte comme "non sélectionné", donc question affichée)
#  - "selected"    : affichée si la colonne de référence vaut refValue
specCond <- function(bloc, mode, refCols, refValue, cols) {
  data.table::data.table(
    bloc = bloc, 
    mode = mode, 
    refCols = list(refCols),
    refValue = refValue, 
    cols = list(cols)
  )
}
specsConditionnels <- data.table::rbindlist(c(
  list(
    specCond("qid63 (si qid60_8 != Aucun)", "notSelected", "qid60_8", "Aucun", paste0("qid63_", 1:8)),
    specCond("qid99 (si IA != Jamais)", "notSelected", "qid63_3", "Jamais", paste0("qid99_", c(1, 3, 4, 5))),
    specCond(
      "qid117 usage (si RS, streaming ou discussions != Jamais)", "notSelected",
      c("qid63_1", "qid63_5", "qid63_8"), "Jamais", paste0("qid117_", c(1, 3, 4))
    ),
    specCond(
      "smartphone personnel (qid106 != Non)", "notSelected", "qid106", "Non",
      c("qid98", "qid101_6", "qid101_7", "qid120_6", "qid120_7", paste0("qid87_", 4:15))
    )
  ),
  purrr::map(1:8, \(k) specCond(
    paste0("qid114_", k, " (si qid63_", k, " != Jamais)"), "notSelected",
    paste0("qid63_", k), "Jamais", paste0("qid114_", k)
  )),
  purrr::imap(colsClasseParFiliere, \(col, filiere) specCond(
    paste0(col, " (si qid97 = ", filiere, ")"), "selected", "qid97", filiere, col
  ))
))

# 5. Libellés ----
# Textes des questions, utilisés uniquement pour le codebook (documentation) ;
# ils n'influencent pas le recodage des données. « stem » = énoncé commun à
# plusieurs items d'une même matrice de questions.
stemEcrans60 <- "Quels types d'écrans utilises-tu tous les jours en-dehors des heures de cours ?"
stemFreq63 <- "À quelle fréquence pratiques-tu les activités suivantes sur un écran en-dehors des heures de cours ?"
stemDuree114 <- "En moyenne, combien de temps passes-tu chaque jour sur un écran pour les activités suivantes ?"
stemLimitation101 <- "Avec la limitation de l'usage des smartphones dans mon lycée..."
stemLimitation103 <- "Avec la limitation de l'usage des smartphones au lycée..."
stemActivites87 <- "Quand je n'ai pas accès à mon smartphone au lycée, je consacre plus de temps à..."
stemIA99 <- "Utilisation de l'intelligence artificielle (IA)"
stemReseaux117 <- "Réseaux sociaux et cyberharcèlement"

labelDict <- data.table::data.table(
  variable = c(
    "qid5", 
    "qid4", 
    "qid97", 
    "qid6", 
    "qid107", 
    "qid108", 
    "qid109",
    "qid13", 
    "qid59", 
    "qid106",
    paste0("qid60_", 1:9),
    "qid67",
    paste0("qid63_", 1:9),
    paste0("qid114_", 1:9),
    "qid68", 
    "qid115",
    "qid69", 
    "qid122", 
    "qid70", 
    "qid98",
    "qid101_6", 
    "qid101_7",
    "qid120_6", 
    "qid120_7",
    "qid103_1", 
    "qid103_2", 
    "qid103_3",
    paste0("qid87_", 4:15),
    "qid125_1",
    "qid125_5", 
    "qid125_6",
    "qid99_1", 
    "qid99_3", 
    "qid99_4", 
    "qid99_5",
    "qid117_1", 
    "qid117_3", 
    "qid117_4",
    "qid117_5",
    "qid117_6", 
    "qid117_7", 
    "qid117_8"
  ),
  label = c(
    "Quel âge as-tu ?",
    "Es-tu...",
    "Dans quel type d'enseignement es-tu inscrit ?",
    "Dans quelle classe es-tu ? (enseignement secondaire général)",
    "Dans quelle classe es-tu ? (enseignement secondaire classique)",
    "Dans quelle classe es-tu ? (enseignement international)",
    "Dans quelle classe es-tu ? (formation professionnelle)",
    "Je pense que je réussis bien à l'école.",
    "Je me sens souvent stressé à propos de l'école.",
    "As-tu un smartphone personnel (qui t'appartient) ?",
    paste(stemEcrans60, "- Smartphone"),
    paste(stemEcrans60, "- Ordinateur"),
    paste(stemEcrans60, "- Tablette"),
    paste(stemEcrans60, "- Montre connectée"),
    paste(stemEcrans60, "- Console de jeux"),
    paste(stemEcrans60, "- Liseuse électronique / e-reader"),
    paste(stemEcrans60, "- Télévision"),
    paste(stemEcrans60, "- Aucun"),
    paste(stemEcrans60, "- Autre"),
    "Quel temps moyen passes-tu chaque jour devant un écran en dehors des heures de cours (hors usage scolaire) ?",
    paste(stemFreq63, "- Réseaux sociaux"),
    paste(stemFreq63, "- Jeux vidéo"),
    paste(stemFreq63, "- Intelligence artificielle / IA"),
    paste(stemFreq63, "- Sites d'information / actualité"),
    paste(stemFreq63, "- Streaming / vidéos"),
    paste(stemFreq63, "- Devoirs scolaires / travail pour l'école"),
    paste(stemFreq63, "- Navigation sur Internet"),
    paste(stemFreq63, "- Discussions en ligne"),
    paste(stemFreq63, "- Autre"),
    paste(stemDuree114, "- Réseaux sociaux"),
    paste(stemDuree114, "- Jeux vidéo"),
    paste(stemDuree114, "- Intelligence artificielle / IA"),
    paste(stemDuree114, "- Sites d'information / actualité"),
    paste(stemDuree114, "- Streaming / vidéos"),
    paste(stemDuree114, "- Devoirs scolaires / travail pour l'école"),
    paste(stemDuree114, "- Navigation sur Internet"),
    paste(stemDuree114, "- Discussions en ligne"),
    paste(stemDuree114, "- Autre"),
    "À la maison, il y a des règles concernant l'utilisation des écrans.",
    "Un contrôle parental (ou limites imposées) est activé sur mon smartphone ou mon accès à Internet.",
    "Je passe du temps sur un écran dans les 30 minutes avant de m'endormir.",
    "Il m'arrive de retarder l'heure à laquelle je vais dormir parce que je suis sur un écran.",
    "Je pense que l'usage d'un smartphone ou d'un écran le soir nuit à la qualité de mon sommeil.",
    "Je pense que j'ai une forme de dépendance à mon smartphone.",
    paste(stemLimitation101, "- Je me sens plus concentré en classe."),
    paste(stemLimitation101, "- Je participe plus activement en classe."),
    paste(stemLimitation101, "- Ne pas avoir mon téléphone à portée de mains me stresse."),
    paste(stemLimitation101, "- Je me sens obligé de vérifier ce que j'ai raté sur mon smartphone après les cours."),
    paste(stemLimitation103, "- Je trouve que l'ambiance en classe est plus agréable."),
    paste(stemLimitation103, "- J'ai plus d'échanges en face à face avec mes camarades pendant les pauses."),
    paste(stemLimitation103, "- Je parle plus souvent avec mes enseignants."),
    paste(stemActivites87, "chanter ou participer à une activité musicale"),
    paste(stemActivites87, "écouter, jouer ou pratiquer de la musique"),
    paste(stemActivites87, "lire"),
    paste(stemActivites87, "faire du sport ou une activité physique"),
    paste(stemActivites87, "discuter avec d'autres élèves"),
    paste(stemActivites87, "dessiner, bricoler, écrire ou une activité créative"),
    paste(stemActivites87, "jouer à des jeux de société ou collectifs"),
    paste(stemActivites87, "participer à une activité organisée par le lycée"),
    paste(stemActivites87, "travailler ou réviser"),
    paste(stemActivites87, "me reposer ou prendre un moment calme"),
    paste(stemActivites87, "je ne consacre pas plus de temps à d'autres activités"),
    paste(stemActivites87, "non applicable"),
    "Je suis favorable à la régulation du smartphone pendant la journée au lycée.",
    "Je pense que la régulation du smartphone devrait être assouplie dans mon lycée.",
    "Je pense que la régulation du smartphone devrait être renforcée dans mon lycée.",
    paste(stemIA99, "- Je vérifie la fiabilité des informations que l'IA me présente."),
    paste(stemIA99, "- Je me tourne vers l'IA quand j'ai besoin de quelqu'un à qui parler."),
    paste(stemIA99, "- J'ai du mal à accomplir mon travail scolaire sans l'aide de l'IA."),
    paste(stemIA99, "- Il m'arrive d'utiliser l'IA alors que je m'étais dit le contraire."),
    paste(stemReseaux117, "- Je préfère les réseaux sociaux aux échanges en face à face."),
    paste(stemReseaux117, "- Je ressens une pression à publier/être actif en ligne."),
    paste(stemReseaux117, "- J'ai du mal à arrêter d'utiliser les réseaux sociaux."),
    paste(stemReseaux117, "- J'ai déjà reçu des insultes, menaces ou messages blessants en ligne."),
    paste(stemReseaux117, "- Des rumeurs/moqueries/infos fausses sur moi ont circulé en ligne."),
    paste(stemReseaux117, "- J'ai déjà été volontairement exclu d'un groupe en ligne."),
    paste(stemReseaux117, "- Le comportement d'autrui en ligne m'a fait ressentir stress/tristesse/peur/anxiété.")
  )
)

# Libellés courts : SEULE source, jamais retapés ailleurs.
labelsCourtsManuels <- c(
  modeleRestriction = "Modèle de restriction du smartphone",
  # Démographie et regroupements
  qid5 = "Âge",
  qid4 = "Genre",
  qid97 = "Filière",
  qid6 = "Classe (général)",
  qid107 = "Classe (classique)",
  qid108 = "Classe (international)",
  qid109 = "Classe (formation professionnelle)",
  niveau = "Niveau scolaire",
  genreBinaire = "Genre (deux modalités)",
  cycleNiveau = "Cycle scolaire",
  profilParental = "Profil de régulation parentale",
  # Contexte familial
  num_qid106 = "Possède un smartphone personnel",
  num_qid68 = "Règles à la maison sur les écrans",
  factQid115 = "Contrôle parental activé",
  # Scolaire, bien-être, sommeil
  numAccord_qid13 = "Réussite perçue",
  numAccord_qid59 = "Stress scolaire",
  numAccord_qid98 = "Dépendance smartphone",
  numAccord_qid70 = "Perçoit que l'écran nuit à son sommeil",
  numSommeil_qid69 = "Écran dans les 30 min avant de s'endormir",
  numSommeil_qid122 = "Retarde le coucher à cause de l'écran",
  # Usages
  numFreqUsage_qid63_1 = "Fréq. réseaux sociaux",
  numFreqUsage_qid63_2 = "Fréq. jeux vidéo",
  numFreqUsage_qid63_3 = "Fréq. intelligence artificielle",
  numFreqUsage_qid63_4 = "Fréq. sites d'information",
  numFreqUsage_qid63_5 = "Fréq. streaming/vidéos",
  numFreqUsage_qid63_6 = "Fréq. devoirs sur écran",
  numFreqUsage_qid63_7 = "Fréq. navigation Internet",
  numFreqUsage_qid63_8 = "Fréq. discussions en ligne",
  numFreqUsage_qid63_9 = "Fréq. autre activité (exclue)",
  numDuree_qid67 = "Temps d'écran total (rang)",
  numDuree_qid114_1 = "Durée réseaux sociaux (rang)",
  numDuree_qid114_2 = "Durée jeux vidéo (rang)",
  numDuree_qid114_3 = "Durée intelligence artificielle (rang)",
  numDuree_qid114_4 = "Durée sites d'information (rang)",
  numDuree_qid114_5 = "Durée streaming/vidéos (rang)",
  numDuree_qid114_6 = "Durée devoirs sur écran (rang)",
  numDuree_qid114_7 = "Durée navigation Internet (rang)",
  numDuree_qid114_8 = "Durée discussions en ligne (rang)",
  numDuree_qid114_9 = "Durée autre activité (rang, exclue)",
  # Perception de la mesure
  numAccord_qid101_6 = "Plus concentré en classe",
  numAccord_qid101_7 = "Participe plus activement en classe",
  numAccord_qid103_1 = "Ambiance de classe plus agréable",
  numAccord_qid103_2 = "Plus d'échanges en face à face aux pauses",
  numAccord_qid103_3 = "Parle plus souvent avec les enseignants",
  numAccord_qid120_6 = "Stressé sans téléphone à portée de main",
  numAccord_qid120_7 = "Obligé de vérifier ce qu'il a raté après les cours",
  numAccord_qid125_1 = "Favorable à la régulation du smartphone",
  numAccord_qid125_5 = "Régulation à assouplir",
  numAccord_qid125_6 = "Régulation à renforcer",
  # Réseaux sociaux : usage (117_1/3/4) puis victimisation (117_5 à 8), deux construits distincts
  numFreqQual_qid117_1 = "Préfère parfois les réseaux sociaux au face à face",
  numFreqQual_qid117_3 = "Pression à publier / réagir / être actif en ligne",
  numFreqQual_qid117_4 = "Du mal à arrêter les réseaux sociaux une fois commencé",
  numFreqQual_qid117_5 = "A reçu insultes/menaces en ligne",
  numFreqQual_qid117_6 = "Rumeurs/moqueries en ligne à son sujet",
  numFreqQual_qid117_7 = "Exclu volontairement d'un groupe en ligne",
  numFreqQual_qid117_8 = "Stress/tristesse suite à un comportement en ligne",
  # IA
  numFreqQual_qid99_1 = "Vérifie la fiabilité des informations de l'IA",
  numFreqQual_qid99_3 = "Se tourne vers l'IA quand il/elle a besoin de parler",
  numFreqQual_qid99_4 = "Du mal à faire son travail scolaire sans l'IA",
  numFreqQual_qid99_5 = "Utilise l'IA malgré l'intention de ne pas le faire",
  numFreqQual_qid87_4 = "Chanter / activité musicale",
  numFreqQual_qid87_5 = "Écouter, jouer ou pratiquer de la musique",
  numFreqQual_qid87_6 = "Lire",
  numFreqQual_qid87_7 = "Faire du sport / activité physique",
  numFreqQual_qid87_8 = "Discuter avec d'autres élèves",
  numFreqQual_qid87_9 = "Dessiner, bricoler, activité créative",
  numFreqQual_qid87_10 = "Jeux de société / cartes / collectifs",
  numFreqQual_qid87_11 = "Participer à une activité organisée par le lycée",
  numFreqQual_qid87_12 = "Travailler ou réviser",
  numFreqQual_qid87_13 = "Se reposer / moment calme",
  numFreqQual_qid87_14 = "Ne consacre pas plus de temps à d'autres activités",
  numFreqQual_qid87_15 = "Non applicable (exclue)"
)
# Équipements : libellés courts générés (pas de dictionnaire à retaper)
qid60Courts <- c(
  "Smartphone", 
  "Ordinateur", 
  "Tablette", 
  "Montre connectée", 
  "Console de jeux",
  "Liseuse électronique", 
  "Télévision", 
  "Aucun écran", 
  "Autre écran"
)
stopifnot(length(qid60Courts) == length(qid60Cols))
labelsCourtsAuto <- stats::setNames(
  paste0("Écran quotidien : ", qid60Courts), paste0("hasDevice_", qid60Cols)
)
labelsCourts <- c(labelsCourtsManuels, labelsCourtsAuto)
stopifnot("clés dupliquées dans labelsCourts" = !anyDuplicated(names(labelsCourts)))

# notes de lecture (items dont un score élevé est défavorable)
noteLectureManuelle <- c(
  numAccord_qid59 = "Score élevé = stress scolaire plus fort",
  numAccord_qid98 = "Score élevé = dépendance perçue plus forte",
  numSommeil_qid69 = "Score élevé = écran plus fréquent avant de s'endormir",
  numSommeil_qid122 = "Score élevé = coucher retardé plus souvent",
  numAccord_qid120_6 = "Score élevé = plus de stress sans téléphone",
  numAccord_qid120_7 = "Score élevé = plus d'obligation de vérifier après les cours",
  stats::setNames(
    rep("Score élevé = comportement potentiellement problématique", 3),
    paste0("numFreqQual_qid99_", c(3, 4, 5))
  ),
  stats::setNames(
    rep("Score élevé = usage plus problématique des réseaux sociaux", 3),
    paste0("numFreqQual_qid117_", c(1, 3, 4))
  ),
  stats::setNames(
    rep("Score élevé = exposition plus fréquente à la victimisation en ligne", 4),
    paste0("numFreqQual_qid117_", 5:8)
  ),
  niveau = "7 = première année du secondaire, 1 = dernière année"
)

# 6. Codebook (documentation), construit à partir des MÊMES spécifications ----
# Le codebook est généré à partir des dictionnaires ci-dessus (pas retapé à la
# main) : il ne peut donc pas diverger du recodage réellement appliqué.
# Il est écrit dans codebook_recodage.csv (une ligne par modalité recodée).
buildScaleCodebook <- function(familySpec) {
  data.table::data.table(
    variableFamily = familySpec$family,
    sourceVariable = rep(familySpec$cols, each = length(familySpec$dict)),
    targetVariable = paste0(familySpec$prefix, rep(familySpec$cols, each = length(familySpec$dict))),
    recodingType = familySpec$type,
    sourceValue = rep(names(familySpec$dict), times = length(familySpec$cols)),
    recodedValue = rep(as.character(unname(familySpec$dict)), times = length(familySpec$cols))
  )
}
scaleCodebook <- data.table::rbindlist(purrr::map(scaleFamilies, buildScaleCodebook))

scaleCodebook[
  , notes := ifelse(.N > 1, "Regroupe plusieurs libellés vers une même modalité", NA_character_),
  by = .(targetVariable, recodedValue)
]
scaleCodebook[
  variableFamily == "Duree (rang ordinal, qid67/114)" & is.na(notes),
  notes := "Codage ordinal (rang) ; ne représente pas un nombre d'heures réel"
]
scaleCodebook[
  variableFamily == "Frequence de sommeil (qid69/122)" &
    sourceValue == "Uniquement le week-end ou pendant les vacances",
  notes := "Rang 2 : hypothèse d'ordre (week-end ≈ 1 à 2 soirs/semaine)"
]
scaleCodebook[
  sourceVariable %chin% colsExclues,
  notes := data.table::fifelse(
    is.na(notes), "Exclue des analyses",
    paste(notes, "Exclue des analyses", sep = " | ")
  )
]

qid60ItemValues <- c(
  qid60_1 = "Smartphone", 
  qid60_2 = "Ordinateur",
  qid60_3 = "Tablette",
  qid60_4 = "Montre connectée", 
  qid60_5 = "Console de jeux",
  qid60_6 = "Liseuse électronique / e-reader (Kindle, Kobo, etc.)",
  qid60_7 = "Télévision", 
  qid60_8 = "Aucun", qid60_9 = "Autre :"
)
binaryCodebook <- data.table::rbindlist(purrr::map(qid60Cols, \(sourceCol) {
  itemLabel <- qid60ItemValues[[sourceCol]]
  data.table::data.table(
    variableFamily = "Equipements possedes (multi-select, qid60)",
    sourceVariable = sourceCol,
    targetVariable = paste0("hasDevice_", sourceCol),
    recodingType = "binary_indicator",
    sourceValue = c("Manquant (NA)", itemLabel),
    recodedValue = c("0", "1"),
    notes = c(NA_character_, paste0("Item concerné : ", itemLabel))
  )
}))

nominalLevels <- list(
  qid4 = c("Un garçon", "Une fille", "Autre genre", "Je préfère ne pas répondre"),
  qid97 = names(colsClasseParFiliere),
  qid6 = c("1 G", "1 SGED", "2 G", "3 G", "4 G", "5 AD", "5 CIP", "5 G", "5 P", "6 G", "6 P", "7 G", "7 P"),
  qid107 = c("1 C", "2 C", "3 C", "4 C", "5 C", "6 C", "7 C"),
  qid108 = c("1 BI", "2 BI", "3 I", "4 I", "5 I", "6 I", "7 I"),
  qid109 = c(
    "1 T", "1ere année CCP", "1ere année DAP", "2e année CCP", "2e année DAP",
    "3 T", "3e année CCP", "3e année DAP", "4 T"
  )
)
nominalCodebook <- data.table::rbindlist(purrr::imap(nominalLevels, \(lvls, colName) {
  data.table::data.table(
    variableFamily = "Variable demographique (facteur nominal)",
    sourceVariable = colName, targetVariable = colName,
    recodingType = "categorical_factor",
    sourceValue = lvls, recodedValue = lvls, notes = NA_character_
  )
}))

qid115Levels <- c("Non", "Oui", "Je ne sais pas")
qid115Codebook <- data.table::data.table(
  variableFamily = "Oui / Non / Je ne sais pas (facteur nominal)",
  sourceVariable = "qid115", 
  targetVariable = "factQid115",
  recodingType = "categorical_factor",
  sourceValue = qid115Levels, recodedValue = qid115Levels,
  notes = c(
    NA_character_, 
    NA_character_,
    "Modalité conservée telle quelle (pas de NA) : 'Je ne sais pas' est une réponse substantielle."
  )
)

ageLevelsOrdered <- c("11 ans", "12 ans", "13 ans", "14 ans", "15 ans", "16 ans", "17 ans", "18 ans et plus")
ageCodebook <- data.table::data.table(
  variableFamily = "Age (facteur ordonne)",
  sourceVariable = "qid5", 
  targetVariable = "qid5", 
  recodingType = "ordinal_factor",
  sourceValue = ageLevelsOrdered, 
  recodedValue = as.character(seq_along(ageLevelsOrdered)),
  notes = NA_character_
)

niveauCodebook <- niveauCorrespondance[, .(
  variableFamily = "Niveau scolaire harmonise (toutes filieres)",
  sourceVariable = unname(colsClasseParFiliere[filiere]),
  targetVariable = "niveau",
  recodingType = "ordinal_numeric",
  sourceValue = classeValue,
  recodedValue = as.character(niveau),
  notes = paste0("Filiere : ", filiere)
)]
niveauCodebook[
  sourceValue == "3 T",
  notes := paste0(notes, " '3 T' -> 2 (les autres T suivent leur numéro)")
]

baseCodebook <- data.table::rbindlist(
  list(scaleCodebook, 
       binaryCodebook, 
       nominalCodebook, 
       ageCodebook, 
       qid115Codebook, 
       niveauCodebook),
  use.names = TRUE
)
baseCodebook <- merge(
  baseCodebook, 
  labelDict,
  by.x = "sourceVariable",
  by.y = "variable", 
  all.x = TRUE,
  sort = FALSE
)
# niveau : un seul libellé (au lieu d'un par filière)
baseCodebook[targetVariable == "niveau", label := "Niveau scolaire harmonisé (toutes filières)"]
stopifnot(
  "libellé complet manquant dans labelDict" = !anyNA(baseCodebook$label)
)

derivedCodebook <- data.table::rbindlist(list(
  data.table::data.table(
    variableFamily = "Variable derivee (regroupement)",
    sourceVariable = "qid4", 
    targetVariable = "genreBinaire",
    label = "Genre (deux modalités majoritaires)",
    recodingType = "derived_factor",
    sourceValue = levelsGenreBinaire, 
    recodedValue = levelsGenreBinaire,
    notes = "NA si « Autre genre » ou « Je préfère ne pas répondre »"
  ),
  data.table::data.table(
    variableFamily = "Variable derivee (regroupement)", 
    sourceVariable = "modele",
    targetVariable = "modeleRestriction", 
    label = "Modèle de restriction du smartphone au lycée",
    recodingType = "derived_factor", 
    sourceValue = as.character(1:3),
    recodedValue = levelsModele,
    notes = unname(descriptionsModele)
  ),
  reglesCycle[, .(
    variableFamily = "Variable derivee (regroupement)",
    sourceVariable = "niveau", 
    targetVariable = "cycleNiveau",
    label = "Cycle scolaire (regroupement des niveaux)",
    recodingType = "derived_factor",
    sourceValue = as.character(niveau), 
    recodedValue = cycleNiveau,
    notes = NA_character_
  )],
  reglesProfilParental[, .(
    variableFamily = "Variable derivee (regroupement)",
    sourceVariable = "qid68 x qid115", 
    targetVariable = "profilParental",
    label = "Profil de régulation parentale (règles x contrôle)",
    recodingType = "derived_factor",
    sourceValue = paste0("qid68 = ", qid68, " ; qid115 = ", qid115),
    recodedValue = profilParental,
    notes = "NA si qid68 manquant ou qid115 = « Je ne sais pas »"
  )]
))

fullCodebook <- data.table::rbindlist(list(baseCodebook, derivedCodebook), use.names = TRUE, fill = TRUE)

# labelCourt : défaut = label complet, raccourci une seule fois ici
fullCodebook[, labelCourt := label]
dtCourts <- data.table::data.table(
  targetVariable = names(labelsCourts), 
  labelCourtManuel = unname(labelsCourts)
)
inconnues <- setdiff(dtCourts$targetVariable, fullCodebook$targetVariable)
if (length(inconnues) > 0) stop("labelsCourts : variables inconnues : ", paste(inconnues, collapse = ", "))
fullCodebook[dtCourts, labelCourt := i.labelCourtManuel, on = "targetVariable"]

fullCodebook[, noteLecture := NA_character_]
dtNotes <- data.table::data.table(
  targetVariable = names(noteLectureManuelle), 
  noteManuelle = unname(noteLectureManuelle)
)
inconnuesNotes <- setdiff(dtNotes$targetVariable, fullCodebook$targetVariable)
if (length(inconnuesNotes) > 0) stop("noteLecture : variables inconnues : ", paste(inconnuesNotes, collapse = ", "))
fullCodebook[dtNotes, noteLecture := i.noteManuelle, on = "targetVariable"]

# Ordre naturel des items (qid87_4 avant qid87_10), utilisable par les forest plots
fullCodebook[
  , rangItem := match(targetVariable, unique(targetVariable[stringr::str_order(targetVariable, numeric = TRUE)])),
  by = variableFamily
]

# Contrôles défensifs du codebook
controles <- fullCodebook[, .(nLabel = uniqueN(label), nCourt = uniqueN(labelCourt)), by = targetVariable]
stopifnot(
  "plusieurs label/labelCourt pour une même variable cible" = all(controles$nLabel == 1L & controles$nCourt == 1L),
  "label ou labelCourt manquant" = !anyNA(fullCodebook$label) && !anyNA(fullCodebook$labelCourt)
)
labelsCourtsDupliques <- unique(fullCodebook[, .(targetVariable, labelCourt)])[, .N, by = labelCourt][N > 1]
if (nrow(labelsCourtsDupliques) > 0) {
  print(labelsCourtsDupliques)
  stop("labelCourt identique pour plusieurs variables (deux libellés fusionneraient dans une heatmap).")
}
nonRaccourcis <- unique(fullCodebook[nchar(labelCourt) > 45 & labelCourt == label, targetVariable])
if (length(nonRaccourcis) > 0) {
  warning("labelCourt probablement non raccourci : ", paste(nonRaccourcis, collapse = ", "))
}

data.table::setcolorder(fullCodebook, c(
  "variableFamily", 
  "sourceVariable",
  "targetVariable",
  "label", 
  "labelCourt", 
  "noteLecture",
  "recodingType", 
  "sourceValue", 
  "recodedValue",
  "notes", 
  "rangItem"
))
data.table::setorder(fullCodebook, variableFamily, rangItem, recodedValue)
data.table::fwrite(fullCodebook, file.path(dirData, "codebook_recodage.csv"), bom = TRUE)
message("Codebook exporté : ", nrow(fullCodebook), " lignes, ", uniqueN(fullCodebook$targetVariable), " variables.")

# 7. Recodage effectif ----
# Tout ce qui précède ne faisait que DÉFINIR des règles. C'est ici que les
# données sont réellement modifiées (colonnes ajoutées, brutes conservées).
# D'abord : toute modalité observée doit exister dans son dictionnaire.
checkCoverage <- function(familySpec, referenceDt) {
  purrr::map(familySpec$cols, \(colName) {
    uncovered <- setdiff(unique(stats::na.omit(referenceDt[[colName]])), names(familySpec$dict))
    data.table::data.table(
      family = familySpec$family, 
      variable = colName,
      nUncovered = length(uncovered),
      uncoveredValues = paste(uncovered, collapse = " | ")
    )
  }) |> data.table::rbindlist()
}
coverageReport <- purrr::map(scaleFamilies, checkCoverage, referenceDt = dtEleves) |> data.table::rbindlist()
if (nrow(coverageReport[nUncovered > 0]) > 0) {
  print(coverageReport[nUncovered > 0])
  stop("Modalités non couvertes : corrigez les dictionnaires avant de poursuivre.")
}
message("Vérification de couverture OK.")

purrr::walk(scaleFamilies, \(familySpec) {
  recodeNumeric(
    dtEleves,
    colonnesSource = familySpec$cols, 
    recod = familySpec$dict,
    prefix = familySpec$prefix,
    verbose = FALSE,
    stopOnIncoherence = TRUE,
    allowOverwrite = FALSE
  )
})
colsNumCreees <- unlist(purrr::map(scaleFamilies, \(f) paste0(f$prefix, f$cols)))
dtEleves[, (colsNumCreees) := lapply(.SD, unname), .SDcols = colsNumCreees] # retire les noms hérités de recod[...]

# qid60 (équipements possédés) est un choix multiple : case cochée = 1, vide = 0.
# Note : dans l'export, une case non cochée est vide ; ici c'est bien une
# absence d'équipement (la question est toujours affichée).
recodeBinary(
  dtEleves,
  colonnesSource = qid60Cols,
  prefix = "hasDevice_",
  naValues = "", 
  verbose = FALSE, 
  stopOnIncoherence = TRUE,
  allowOverwrite = FALSE
)
colsHasDevice <- paste0("hasDevice_", qid60Cols)
prevalences <- unlist(dtEleves[, lapply(.SD, mean), .SDcols = colsHasDevice])
if (any(prevalences == 1)) {
  warning(
    "Prévalence de 100 % pour : ", paste(names(prevalences)[prevalences == 1], collapse = ", "),
    " (cases vides lues comme cochées ?)"
  )
}

# 8. Niveau scolaire harmonisé, puis variables de regroupement (une seule fois) ----
# La classe est dans une colonne différente selon la filière : on prend la
# première non vide, puis on la convertit en niveau (1 à 7) via la table de
# correspondance. Le script s'arrête en cas de classe inconnue ou ambiguë.
dtEleves[, classeBrute := data.table::fcoalesce(qid6, qid107, qid108, qid109)]

nSourcesRenseignees <- dtEleves[, rowSums(!is.na(.SD)), .SDcols = unname(colsClasseParFiliere)]
if (any(nSourcesRenseignees > 1)) {
  stop("Plusieurs colonnes de classe renseignées pour une même ligne : vérifier la cohérence avec qid97.")
}
combosObserves <- unique(dtEleves[!is.na(classeBrute), .(filiere = qid97, classeValue = classeBrute)])
combosNonCouverts <- combosObserves[!niveauCorrespondance, on = c("filiere", "classeValue")]
if (nrow(combosNonCouverts) > 0) {
  print(combosNonCouverts)
  stop("Combinaisons (filière, classe) non couvertes par niveauCorrespondance.")
}
dtEleves[niveauCorrespondance, niveau := i.niveau, on = c(qid97 = "filiere", classeBrute = "classeValue")]
if (sum(!is.na(dtEleves$classeBrute)) != sum(!is.na(dtEleves$niveau))) {
  stop("Perte détectée lors du recodage du niveau.")
}
dtEleves[, classeBrute := NULL]

# Genre à deux modalités (qid4 reste intact, avec ses 4 modalités)
dtEleves[, genreBinaire := factor(
  data.table::fifelse(qid4 %chin% levelsGenreBinaire, qid4, NA_character_),
  levels = levelsGenreBinaire
)]

# Cycle scolaire : niveaux 5 à 7 = « inférieur », 1 à 4 = « supérieur »
dtEleves[reglesCycle, cycleNiveau := i.cycleNiveau, on = "niveau"]
if (any(is.na(dtEleves$cycleNiveau) & !is.na(dtEleves$niveau))) {
  stop("Niveau renseigné mais non couvert par reglesCycle.")
}
dtEleves[, cycleNiveau := factor(cycleNiveau, levels = levelsCycle)]

# Profil parental : croisement règles à la maison (qid68) x contrôle parental (qid115).
# NA si l'élève a répondu « Je ne sais pas » à qid115 (profil indéterminable).
# (qid68 et qid115 encore au format texte à ce stade)
dtEleves[reglesProfilParental, profilParental := i.profilParental, on = c("qid68", "qid115")]
dtEleves[, profilParental := factor(profilParental, levels = reglesProfilParental$profilParental)]
stopifnot(
  "profilParental : NA inattendus" =
    sum(!is.na(dtEleves$profilParental)) == dtEleves[!is.na(qid68) & qid115 %chin% c("Oui", "Non"), .N]
)

horsModele <- setdiff(as.character(unique(stats::na.omit(dtEleves$modele))), as.character(1:3))
if (length(horsModele) > 0) stop("Valeurs inattendues de `modele` : ", paste(horsModele, collapse = ", "))
dtEleves[, modeleRestriction := factor(paste("Modèle", modele), levels = levelsModele)]


# Facteurs nominaux, âge, qid115 : conversion en facteurs à niveaux imposés.
# Une modalité inattendue arrête le script (elle deviendrait sinon un NA muet).
purrr::iwalk(nominalLevels, \(levelsVec, colName) {
  horsNiveaux <- setdiff(unique(stats::na.omit(dtEleves[[colName]])), levelsVec)
  if (length(horsNiveaux) > 0) stop("Niveaux manquants pour '", colName, "' : ", paste(horsNiveaux, collapse = ", "))
  dtEleves[, (colName) := factor(get(colName), levels = levelsVec)]
})
horsQid115 <- setdiff(unique(stats::na.omit(dtEleves$qid115)), qid115Levels)
if (length(horsQid115) > 0) stop("Modalités inattendues pour qid115 : ", paste(horsQid115, collapse = ", "))
dtEleves[, factQid115 := factor(qid115, levels = qid115Levels)]

horsAge <- setdiff(unique(stats::na.omit(dtEleves$qid5)), ageLevelsOrdered)
if (length(horsAge) > 0) stop("Niveaux d'âge manquants : ", paste(horsAge, collapse = ", "))
dtEleves[, qid5 := factor(qid5, levels = ageLevelsOrdered, ordered = TRUE)]

# retrait des données personnelles (le brut reste intact sur disque)
# Le jeu « propre » ne doit contenir aucune donnée permettant d'identifier une
# personne : c'est celui-ci qui est partagé et analysé.
colsPersonnelles <- intersect(
  c(
    "ipAddress", "recipientLastName", "recipientFirstName", "recipientEmail",
    "externalDataReference", "locationLatitude", "locationLongitude"
  ),
  names(dtEleves)
)
dtEleves[, (colsPersonnelles) := NULL]

stopifnot(nrow(dtEleves) == nLignesBrut, !anyDuplicated(dtEleves$recordId))

# 9. metaGroupVars : couleurs associées PAR NOM de modalité ----
# Métadonnées d'affichage des variables de regroupement (ordre des modalités,
# couleurs, titres d'axe). Ne concerne que les graphiques : n'affecte pas les
# données. Les couleurs suivent la charte graphique du projet.
construireMeta <- function(levels, colors, axisTitle, legendTitle) {
  stopifnot(length(levels) == length(colors), !anyDuplicated(levels))
  # Seul endroit où modalité et couleur sont appariées par position
  list(
    levels = levels, 
    colors = stats::setNames(colors, levels),
    axisTitle = axisTitle, 
    legendTitle = legendTitle
  )
}
metaGroupVars <- list(
  modeleRestriction = construireMeta(
    levelsModele, 
    c(
      "#F39200",
      "#951B81", 
      "#575783"),
    "Modèle de restriction", 
    "Modèle"
    ),
  qid4 = construireMeta(
    nominalLevels$qid4, 
    c(
      "#F39200", 
      "#951B81",
      "#575783", 
      "#9D9D9D"
      ), 
    "Genre", 
    "Genre"
  ),
  genreBinaire = construireMeta(
    levelsGenreBinaire, c("#F39200", "#951B81"), "Genre", "Genre"
  ),
  cycleNiveau = construireMeta(
    levelsCycle, c("#E84E0F", "#575783"), "Cycle scolaire", "Cycle scolaire"
  ),
  niveau = construireMeta(
    as.character(7:1),
    c(
      "#F39200", 
      "#951B81", 
      "#E71E73", 
      "#662483", 
      "#E84E0F", 
      "#C3004D", 
      "#575783"
      ),
    "Niveau scolaire",
    "Niveau"
  ),
  profilParental = construireMeta(
    reglesProfilParental$profilParental,
    c(
      "#E84E0F", 
      "#951B81",
      "#F39200",
      "#575783"
      ),
    "Profil de régulation parentale", "Profil parental"
  ),
  factQid115 = construireMeta(
    qid115Levels, c(
      "#F39200",
      "#951B81",
      "#575783"
      ), 
    "Contrôle parental activé", 
    "Contrôle parental"
  ),
  qid68 = construireMeta(
    c("Non", "Oui"), c("#F39200", "#951B81"),
    "Règles à la maison sur les écrans", "Règles à la maison"
  )
)
purrr::iwalk(metaGroupVars, \(meta, varName) {
  stopifnot(varName %in% names(dtEleves))
  observees <- unique(as.character(stats::na.omit(dtEleves[[varName]])))
  horsMeta <- setdiff(observees, meta$levels)
  if (length(horsMeta) > 0) {
    stop("metaGroupVars$", varName, " : modalités observées absentes de levels : ", paste(horsMeta, collapse = ", "))
  }
})

# 10. Sauvegarde (RDS pour les données et les métadonnées) ----
# metaRecodage regroupe les règles utilisées : VERIFICATION.r et FILTRAGE.r les
# relisent depuis ce fichier au lieu de les redéfinir. Si vous ajoutez un
# élément ici, ajoutez-le aussi à `metasAttendues` dans VERIFICATION.r.
metaRecodage <- list(
  levelsModele = levelsModele,
  scaleFamilies = scaleFamilies,
  qid60Cols = qid60Cols,
  nominalCols = nominalCols,
  qid115Levels = qid115Levels,
  niveauCorrespondance = niveauCorrespondance,
  specsConditionnels = specsConditionnels,
  colsExclues = colsExclues,
  nominalLevels = nominalLevels,
  ageLevelsOrdered = ageLevelsOrdered,
  colsClasseParFiliere = colsClasseParFiliere,
  reglesCycle = reglesCycle,
  reglesProfilParental = reglesProfilParental,
  levelsGenreBinaire = levelsGenreBinaire,
  fichierBrut = basename(fichierBrut)
)
saveRDS(dtEleves, file.path(dirData, "dtElevesClean.rds"))
saveRDS(metaRecodage, file.path(dirData, "metaRecodage.rds"))
saveRDS(metaGroupVars, file.path(dirData, "metaGroupVars.rds"))
message("Nettoyage terminé : ", nrow(dtEleves), " lignes, ", ncol(dtEleves), " colonnes.")
