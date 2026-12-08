# Pipeline de préparation des données élèves (SLB2)

Ce dossier contient les scripts qui transforment les réponses brutes du questionnaire élèves (Qualtrics) en un jeu de données propre et filtré, prêt pour l’analyse.

## Ordre d’exécution

Les scripts sont **autonomes** : chacun lit le résultat du précédent sur disque et n’attend aucun objet en mémoire. Ils doivent être lancés dans cet ordre. Le script *“dataExtractionStudentsSlb2.R”* reste en interne, puisqu’une clef API est nécessaire pour l’utiliser.

| \# | Script | Rôle | Lit | Écrit (dans `03_outputFiles/02_dataEleves/`) |
|----|----|----|----|----|
| 1 | `../dataExtractionStudentsSlb2.R` | Télécharge les questionnaires de chaque école depuis Qualtrics et les empile | API Qualtrics, `02_inputFiles/20260115_metaDataSlb2.csv` | `dtElevesBrute.rds`, `<date>_dicLabels.csv` |
| 2 | `NETTOYAGE.r` | Normalise le texte, recode les échelles, construit les variables dérivées, retire les données personnelles, génère le codebook | le brut | `dtElevesClean.rds`, `metaRecodage.rds`, `metaGroupVars.rds`, `codebook_recodage.csv` |
| 3 | `VERIFICATION.r` | Audit indépendant du recodage (ne modifie rien) | brut, propre, métadonnées, codebook | `rapportVerificationRecodage.csv` |
| 4 | `FILTRAGE.r` | Exclut les répondants trop incomplets | `dtElevesClean.rds`, `metaRecodage.rds` | `dtElevesFiltre.rds`, `metaFiltrageEleves.rds`, `participantsExclusEleves.csv`, `sensibiliteSeuilEleves.csv` |

<img src="schema_pipeline.svg" role="img" aria-label="Enchaînement des scripts : Qualtrics, extraction, nettoyage, puis vérification et filtrage, puis analyses" alt="Enchaînement des scripts : Qualtrics, extraction, nettoyage, puis vérification et filtrage, puis analyses" />

Enchaînement des scripts : Qualtrics, extraction, nettoyage, puis vérification et filtrage, puis analyses

Le fichier à utiliser pour les analyses est `dtElevesFiltre.rds`.

## Avant de lancer

- **Répertoire de travail** : la racine du projet (ouvrir `SLB2.Rproj`). Les chemins sont relatifs, ou construits avec `here::here()`.
- **Packages** : `data.table`, `dplyr`, `purrr`, `stringr`, `stringi`, `snakecase`, `qualtRics`, `here`, plus le package maison `packageOejqs` (fonctions `recodeNumeric` et `recodeBinary`). Les versions utilisées sont dans `versions.txt` à la racine. Ces packages ne sont pas chargés par les scripts : les charger au préalable avec `library()`.
- **Fonction maison** : l’extraction utilise `extractLabels()`, définie dans `04_functions/funExtractLabels.R` (à charger avec `source()`).
- **Clé d’API Qualtrics** : requise pour l’étape 1 uniquement (`qualtRics::qualtrics_api_credentials()`). Sans accès, partir de l’étape 2 avec un brut déjà extrait.

## Points d’attention

- **Arrêts volontaires.** Les scripts s’arrêtent avec un message d’erreur plutôt que de produire des valeurs manquantes silencieuses (modalité inconnue, classe non reconnue, doublon de `recordId`, nouvelle question non classée). Lire le message : il indique la variable en cause.
- **Si le questionnaire change** : mettre à jour les dictionnaires et les familles de colonnes dans `NETTOYAGE.r`, la liste des items dans `FILTRAGE.r`, et le seuil de 98 colonnes dans l’extraction.
- **Relancer la chaîne.** Toute modification de `NETTOYAGE.r` impose de relancer `VERIFICATION.r` puis `FILTRAGE.r`.

## Règles de traitement en bref

- Aucune imputation, aucune pondération.
- Les valeurs manquantes dues à la logique d’affichage du questionnaire sont conservées telles quelles.
- Un élève est conservé si son taux de réponse atteint 60 % des questions qui lui ont été affichées et si l’âge (`qid5`) et la possession d’un smartphone (`qid106`) sont renseignés.
- Les données personnelles (adresse IP, coordonnées du destinataire, localisation) sont retirées du jeu propre ; le brut reste intact.

Description détaillée : `06_doc/noteMethodologique.qmd`.
