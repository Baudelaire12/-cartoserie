# Fonds de carte des pays, téléchargés depuis geoBoundaries (gbOpen).
code_pays <- function(pays) jsonlite::fromJSON(system.file("fonds", "pays.json", package = "cartoserie"))[[norm(pays)]]
est_pays <- function(fond) !fond %in% FONDS_INCLUS && !(file.exists(fond) && !dir.exists(fond)) && !nzchar(tools::file_ext(fond)) && !is.null(code_pays(fond))

#' Télécharge les limites administratives d'un pays
#'
#' Les limites viennent de geoBoundaries (<https://www.geoboundaries.org>, collection gbOpen, données ouvertes).
#' Un fichier déjà présent n'est pas téléchargé de nouveau. [carte_auto()] appelle cette fonction quand `fond`
#' est un nom de pays.
#'
#' @param pays nom français ou anglais du pays, ou son code à trois lettres.
#' @param niveau niveau administratif : 1 (régions), 2 (départements, préfectures...), puis 3 et plus selon les pays.
#' @param dossier dossier où écrire le fichier. Par défaut (`NULL`), le dossier temporaire de la session R.
#' @return Le chemin du fichier GeoJSON, dont la colonne `shapeName` contient les noms. Un fichier `.json` voisin
#'   indique l'année, la source et la licence, à citer.
#' @examples
#' if (interactive()) {
#'   f <- telecharger_fond("Togo", niveau = 2)
#'   sf::st_read(f)$shapeName
#' }
#' @export
telecharger_fond <- function(pays, niveau = 1, dossier = NULL) {
  iso <- code_pays(pays); if (is.null(iso)) stop("Pays inconnu : ", pays, ". Essayez son nom fran\u00e7ais ou anglais, ou son code \u00e0 trois lettres.", call. = FALSE)
  if (!niveau %in% 0:5) stop("niveau : un entier de 0 \u00e0 5.", call. = FALSE)
  base <- file.path(if (is.null(dossier)) tempdir() else dossier, paste0(iso, "_ADM", niveau)); f <- paste0(base, ".geojson"); j <- paste0(base, ".json")
  if (file.exists(f) && file.exists(j)) return(f)
  op <- options(timeout = max(300, getOption("timeout"))); on.exit(options(op)); t1 <- tempfile(); t2 <- tempfile(); on.exit(unlink(c(t1, t2)), add = TRUE); msg <- ""
  prendre <- function(url, vers) tryCatch(withCallingHandlers(utils::download.file(url, vers, mode = "wb", quiet = TRUE) == 0,
    warning = function(w) { msg <<- paste(msg, conditionMessage(w)); invokeRestart("muffleWarning") }), error = function(e) FALSE)
  if (!prendre(sprintf("https://www.geoboundaries.org/api/current/gbOpen/%s/ADM%s/", iso, niveau), t1)) {
    if (grepl("404", msg)) stop("geoBoundaries n'a pas de niveau ", niveau, " pour ", pays, " (", iso, "). Essayez un niveau plus petit.", call. = FALSE)
    stop("T\u00e9l\u00e9chargement du fond de carte impossible : v\u00e9rifiez la connexion Internet ou r\u00e9essayez plus tard.", call. = FALSE)
  }
  m <- jsonlite::fromJSON(t1)
  if (!prendre(m$simplifiedGeometryGeoJSON, t2) || is.null(tryCatch(jsonlite::fromJSON(t2, simplifyVector = FALSE), error = function(e) NULL))) stop("T\u00e9l\u00e9chargement du fond de carte incomplet : r\u00e9essayez plus tard.", call. = FALSE)
  dir.create(dirname(f), showWarnings = FALSE, recursive = TRUE); file.copy(t2, f, overwrite = TRUE)
  infos <- list(pays = iso, niveau = niveau, annee = m$boundaryYearRepresented, source = m$boundarySource, licence = m$boundaryLicense)
  con <- file(j, "wb"); writeLines(enc2utf8(jsonlite::toJSON(infos, auto_unbox = TRUE, pretty = TRUE)), con, useBytes = TRUE); close(con)
  f
}
source_pays <- function(f) { i <- jsonlite::fromJSON(sub("geojson$", "json", f)); sprintf("geoBoundaries, %s ADM%s, %s (%s ; %s)", i$pays, i$niveau, i$annee, i$source, i$licence) }
