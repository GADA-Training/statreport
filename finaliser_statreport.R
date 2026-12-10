# ============================================================
# finaliser_statreport.R  (version 2)
# ============================================================

chemin_pkg <- "C:/Users/BAGALWA/Documents/statreport"
setwd(chemin_pkg)
stopifnot(file.exists("DESCRIPTION"),
          file.exists("R/tests_complets_fromont_article.R"))

# 1. Correction des p-valeurs : x$p_value -> x$p.value dans decider_test()
f <- "R/tests_complets_fromont_article.R"
lignes <- readLines(f, encoding = "UTF-8", warn = FALSE)

motif_faux <- "decider_test\\([^,]*\\$p_value"
avant <- sum(grepl(motif_faux, lignes))
lignes <- gsub("(decider_test\\([^,]*)\\$p_value", "\\1$p.value", lignes)
apres <- sum(grepl(motif_faux, lignes))

message(avant, " correction(s) appliquee(s), ", apres, " restante(s).")
stopifnot(apres == 0)
writeLines(lignes, f, useBytes = TRUE)

# 2. Sortie des scripts de travail hors du package (ignore si deja deplaces)
dossier_scripts <- file.path("..", "scripts_statreport")
dir.create(dossier_scripts, showWarnings = FALSE)
for (src in c("Tu peux nommer ce script finaliser_statreport_v030.R",
              "preparer_readme_et_tests.R")) {
  if (file.exists(src)) {
    file.rename(src, file.path(dossier_scripts, src))
    message("Deplace : ", src)
  }
}

# 3. Documentation
devtools::document()

# 4. Tests
res_test <- devtools::test(reporter = "summary", stop_on_failure = FALSE)
df_test <- as.data.frame(res_test)
message("Tests : ", sum(df_test$passed), " reussis, ",
        sum(df_test$failed), " echoues, ",
        sum(df_test$error), " erreurs.")

# 5. Check
res_check <- devtools::check(error_on = "never", quiet = TRUE)
print(res_check)

# 6. Resume
n_err  <- length(res_check$errors)
n_warn <- length(res_check$warnings)
n_note <- length(res_check$notes)
if (n_err == 0 && n_warn == 0 && n_note == 0) {
  message("OK : 0 errors | 0 warnings | 0 notes")
} else {
  message("Restant : ", n_err, " error(s), ", n_warn, " warning(s), ",
          n_note, " note(s). Copiez la sortie de print(res_check).")
}

