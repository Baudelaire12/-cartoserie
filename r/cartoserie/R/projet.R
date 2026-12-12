#' Crée un projet à partir d'un modèle ou d'un exemple
#'
#' Copie un fichier YAML, et les données réelles des exemples, dans un dossier de votre choix.
#'
#' @param dossier dossier à créer ou à compléter. Aucun fichier existant n'est écrasé.
#' @param exemple `"modele"` (fichier commenté à remplir), `"mais_benin"` (prix du maïs, PAM, CC BY-IGO ; rendement
#'   des céréales, Banque mondiale, CC BY 4.0) ou `"mobile_money_afrique"` (Global Findex, CC BY 4.0).
#' @return Le chemin du fichier YAML, à donner à [lancer_config()].
#' @examples
#' creer_projet(file.path(tempdir(), "mon_etude"))
#' @export
creer_projet <- function(dossier, exemple = c("modele", "mais_benin", "mobile_money_afrique")) {
  exemple <- match.arg(exemple); d <- system.file("exemples", exemple, package = "cartoserie"); f <- list.files(d, full.names = TRUE)
  deja <- basename(f)[file.exists(file.path(dossier, basename(f)))]
  if (length(deja)) stop("Fichier(s) d\u00e9j\u00e0 pr\u00e9sent(s) dans ", dossier, " : ", enumerer(deja), call. = FALSE)
  dir.create(dossier, showWarnings = FALSE, recursive = TRUE)
  if (!all(file.copy(f, dossier))) stop("Copie impossible dans ", dossier, call. = FALSE)
  file.path(dossier, paste0(exemple, ".yaml"))
}

