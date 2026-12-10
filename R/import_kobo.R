# Import et nettoyage d'un export KoboToolbox.
# Textes en ASCII (sans accents) pour la compatibilite des fichiers source.

#' Importer et nettoyer un export KoboToolbox
#'
#' Lit un fichier .xlsx, .xls ou .csv exporte depuis KoboToolbox et le prepare
#' pour l'analyse : suppression des doublons, des refus de consentement, des
#' colonnes techniques, des notes de formulaire et des champs texte libres,
#' suppression des espaces parasites, et noms de colonnes courts.
#'
#' @param chemin Chemin du fichier exporte.
#' @param feuille Feuille a lire (xlsx). Par defaut la premiere.
#' @param motif_consentement Texte repere dans l'intitule de la question de
#'   consentement. Seules les reponses "Oui" sont conservees.
#' @param garder_libres Logique. TRUE pour conserver les champs texte libres
#'   (ils peuvent contenir des informations identifiantes).
#' @return data.frame nettoye. Attributs : "dictionnaire" (nom d'origine et nom
#'   court) et "rapport" (effectifs avant et apres nettoyage).
#' @examples
#' \dontrun{
#' d <- importer_kobo("mon_export_kobo.xlsx")
#' attr(d, "rapport")
#' attr(d, "dictionnaire")
#' }
#' @export
importer_kobo <- function(chemin, feuille = 1, motif_consentement = "consentement",
                          garder_libres = FALSE) {
  checkmate::assert_file_exists(chemin)
  checkmate::assert_flag(garder_libres)
  ext <- tolower(tools::file_ext(chemin))
  if (ext %in% c("xlsx", "xls")) {
    brut <- as.data.frame(readxl::read_excel(chemin, sheet = feuille,
                                             .name_repair = "minimal"),
                          stringsAsFactors = FALSE)
  } else if (ext == "csv") {
    brut <- utils::read.csv(chemin, stringsAsFactors = FALSE, check.names = FALSE,
                            fileEncoding = "UTF-8")
  } else {
    stop("Format non pris en charge : utilisez .xlsx, .xls ou .csv.", call. = FALSE)
  }
  n_brut <- nrow(brut)
  noms0 <- names(brut)

  # 1. Doublons de soumission (identifiant _uuid)
  n_doublons <- 0L
  if ("_uuid" %in% noms0) {
    doublon <- duplicated(brut[["_uuid"]])
    n_doublons <- sum(doublon)
    brut <- brut[!doublon, , drop = FALSE]
  }

  # 2. Consentement : seules les reponses "Oui" sont conservees
  n_refus <- 0L
  col_cons <- noms0[grepl(motif_consentement, noms0, ignore.case = TRUE) &
                       !grepl("^\\*\\*", noms0)]
  if (length(col_cons) > 0) {
    reponse <- trimws(as.character(brut[[col_cons[1]]]))
    garde <- !is.na(reponse) & reponse == "Oui"
    n_refus <- sum(!garde)
    brut <- brut[garde, , drop = FALSE]
  }
  if (nrow(brut) == 0) stop("Aucune ligne retenue apres filtrage du consentement.", call. = FALSE)

  # 3. Colonnes a retirer : techniques, notes de formulaire, texte libre, refus, vides
  nom_techn <- grepl("^_|^meta/|^start$|^end$", noms0)
  note <- grepl("^\\*\\*", noms0)
  libre <- grepl("cisez", noms0) & !garder_libres
  refus_col <- grepl("refus", noms0, ignore.case = TRUE)
  vide <- vapply(brut, function(x) all(is.na(x) | trimws(as.character(x)) == ""),
                 logical(1))
  supprimer <- nom_techn | note | libre | refus_col | vide | noms0 %in% col_cons
  brut <- brut[, !supprimer, drop = FALSE]

  # 4. Noms courts et dictionnaire
  noms_gardes <- names(brut)
  noms_courts <- make.unique(vapply(noms_gardes, nom_court_kobo, character(1),
                                    USE.NAMES = FALSE), sep = "_")
  names(brut) <- noms_courts

  # 5. Valeurs : espaces retires, vides en NA, cases a cocher 0/1 en entier
  for (j in seq_along(brut)) {
    x <- brut[[j]]
    if (is.character(x)) {
      x <- trimws(x)
      x[!nzchar(x)] <- NA
      num <- suppressWarnings(as.numeric(x))
      if (any(!is.na(x)) && all(num[!is.na(x)] %in% c(0, 1))) x <- as.integer(num)
      brut[[j]] <- x
    }
  }

  rapport <- list(lignes_brutes = n_brut,
                  doublons_supprimes = n_doublons,
                  sans_consentement_oui = n_refus,
                  lignes_retenues = nrow(brut),
                  colonnes_supprimees = noms0[supprimer],
                  colonnes_conservees = ncol(brut))
  message(sprintf(
    "Import : %d lignes, %d doublon(s), %d sans consentement 'Oui', %d retenues, %d colonnes conservees.",
    n_brut, n_doublons, n_refus, nrow(brut), ncol(brut)))

  attr(brut, "dictionnaire") <- data.frame(origine = noms_gardes, nom = noms_courts,
                                           stringsAsFactors = FALSE)
  attr(brut, "rapport") <- rapport
  brut
}

# Transforme un intitule de question Kobo en nom court.
# "15. Que fait le menage ?/Rien" -> "que_fait_le_menage__rien"
nom_court_kobo <- function(x) {
  if (grepl("/", x, fixed = TRUE)) {
    a <- sub("/.*$", "", x)
    b <- sub("^[^/]*/", "", x)
    return(paste(nom_court_kobo(a), nom_court_kobo(b), sep = "__"))
  }
  y <- sub("^[0-9]+\\.[[:space:]]*", "", x)
  y <- iconv(y, from = "UTF-8", to = "ASCII//TRANSLIT")
  if (is.na(y)) y <- x
  y <- tolower(y)
  y <- gsub("[^a-z0-9]+", "_", y)
  y <- gsub("^_+|_+$", "", y)
  if (!nzchar(y)) y <- "col"
  y
}
