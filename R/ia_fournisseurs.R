# Fournisseurs de modeles de langage gratuits.
# La plupart exposent le format OpenAI (chat/completions) : un seul code
# d'appel sert pour tous, seules l'URL, le modele et la variable de cle changent.
# Les cles ne sont jamais ecrites ici : elles viennent de variables d'environnement.
#
# statut_cgu : "a_verifier" (conditions a lire avant diffusion),
#              "prudence" (usage personnel/evaluation seulement, ou clause recente).
# Exclus volontairement : Cohere (usage personnel interdit), NVIDIA et GitHub Models
# (evaluation/prototypage seulement), selon le README de FreeLLMAPI (mai 2026).
# Noms de modeles et quotas : a verifier sur la documentation de chaque fournisseur.

ia_fournisseurs_config <- function() {
  list(
    groq = list(
      nom = "Groq",
      base_url = "https://api.groq.com/openai/v1",
      cle_env = "GROQ_API_KEY",
      modele = "openai/gpt-oss-120b",
      quota_jour = 500,
      statut_cgu = "a_verifier"
    ),
    cerebras = list(
      nom = "Cerebras",
      base_url = "https://api.cerebras.ai/v1",
      cle_env = "CEREBRAS_API_KEY",
      modele = "llama3.1-8b",
      quota_jour = 500,
      statut_cgu = "a_verifier"
    ),
    mistral = list(
      nom = "Mistral",
      base_url = "https://api.mistral.ai/v1",
      cle_env = "MISTRAL_API_KEY",
      modele = "mistral-small-latest",
      quota_jour = 300,
      statut_cgu = "a_verifier"
    ),
    gemini = list(
      nom = "Google Gemini",
      base_url = "https://generativelanguage.googleapis.com/v1beta/openai",
      cle_env = "GEMINI_API_KEY",
      modele = "gemini-2.5-flash",
      quota_jour = 200,
      statut_cgu = "prudence"
    ),
    openrouter = list(
      nom = "OpenRouter",
      base_url = "https://openrouter.ai/api/v1",
      cle_env = "OPENROUTER_API_KEY",
      modele = "meta-llama/llama-3.3-70b-instruct:free",
      quota_jour = 200,
      statut_cgu = "a_verifier"
    )
  )
}

# Appel HTTP vers un fournisseur. Renvoie toujours une liste :
# ok = TRUE + texte, ou ok = FALSE + raison (limite, reseau, serveur, cle_absente...).
ia_appeler_fournisseur <- function(f, messages, timeout = 60) {
  cle <- Sys.getenv(f$cle_env, "")
  if (!nzchar(cle)) return(list(ok = FALSE, raison = "cle_absente"))
  
  corps <- list(model = f$modele, messages = messages,
                temperature = 0.2, max_tokens = 800)
  
  resp <- tryCatch(
    httr2::request(paste0(f$base_url, "/chat/completions")) |>
      httr2::req_headers(Authorization = paste("Bearer", cle)) |>
      httr2::req_body_json(corps) |>
      httr2::req_timeout(timeout) |>
      httr2::req_error(is_error = function(r) FALSE) |>
      httr2::req_perform(),
    error = function(e) NULL
  )
  if (is.null(resp)) return(list(ok = FALSE, raison = "reseau"))
  
  statut <- httr2::resp_status(resp)
  if (statut == 429) return(list(ok = FALSE, raison = "limite"))
  if (statut %in% c(401, 403)) return(list(ok = FALSE, raison = "cle_refusee"))
  if (statut >= 500) return(list(ok = FALSE, raison = "serveur"))
  if (statut >= 400) return(list(ok = FALSE, raison = "requete_invalide"))
  
  contenu <- httr2::resp_body_json(resp)
  texte <- tryCatch(contenu$choices[[1]]$message$content, error = function(e) NULL)
  if (is.null(texte) || !nzchar(texte)) return(list(ok = FALSE, raison = "reponse_vide"))
  
  list(ok = TRUE, texte = texte)
}