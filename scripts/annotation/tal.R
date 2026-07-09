library(here)

# data management ----
library(tidyverse)
fiches = readxl::read_excel(here("sorties", "résultat_a_encoder_PC.xlsx"))

fiches_long = fiches |>
  select(-appariement_phrases, -champ_statistique) |> 
  pivot_longer(objectifs:partenaires,
               names_to = "categorie", values_to = "text")

# script python ----- 
library(reticulate)

virtualenv_create(envname  = here("py_env"),
                  packages = c("numpy", "pandas", "transformers", "scikit-learn",
                               "requests", "nltk", "sentence-transformers", "gensim",
                               "sentencepiece", "protobuf"))


Sys.setenv(RETICULATE_PYTHON = here("py_env", "Scripts", "python.exe"))

use_virtualenv(here("py_env"), required = T)
py_config()

# recherche sémantique (attention : long) ----
source_python(here("scripts", "annotation", "recherche.py"))

set_phrases = c(
  "Les données de l'enquête sont couplées à des fichiers administratifs.",
  "Les données collectées sont rapprochées de sources administratives.",
  "Les réponses des enquêtés sont enrichies par des données administratives.",
  "Les données individuelles de l'enquête sont chaînées avec des sources administratives."
)

fiches_semantic = fiches_long |> 
  tidytext::unnest_sentences(phrase, text) |>
  mutate(score_appariement = 
           semantic_search(phrase, 
                           set_phrases,
                           batch = 29L # semble être le plus rapide
                           )
         )

# on enregistre au cas où
writexl::write_xlsx(fiches_semantic, here("sorties", "phrasesBERT.xlsx"))

# fusion
fiches_final =  fiches |> 
  full_join(fiches_semantic |>
              group_by(nom, periode) |>
              summarise(maxscore_bert = max(score_appariement, na.rm = T),
                        maxscore_cat = categorie[score_appariement == maxscore_bert][1]) |> 
              ungroup()) |> 
  relocate(maxscore_bert, maxscore_cat, .before = champ_statistique) |> 
  rowwise() |> 
  mutate(`NA` = "",
         maxscore_text = case_when(!is.na(maxscore_cat) ~ get(maxscore_cat)),
         .after = maxscore_cat, .keep = "unused") |> 
  select(-`NA`) |> 
  ungroup()
  

writexl::write_xlsx(fiches_final, here("sorties", "resultat_BERT.xlsx"))







# ------------

# library(purrr)
# intercaler_prefixed <- function(.data, prefix, orphan = c("keep", "end", "drop")) {
#   orphan <- match.arg(orphan)
#   
#   if (prefix == "") {
#     stop("`prefix` ne peut pas être vide.")
#   }
#   
#   nms <- names(.data)
#   
#   prefixed_vars <- nms[startsWith(nms, prefix)]
#   
#   pairs <- tibble::tibble(
#     prefixed_var = prefixed_vars,
#     base_var = substring(prefixed_vars, nchar(prefix) + 1)
#   )
#   
#   valid_pairs <- pairs |>
#     filter(base_var %in% nms)
#   
#   orphan_vars <- pairs |>
#     filter(!base_var %in% nms) |>
#     pull(prefixed_var)
#   
#   out <- reduce2(
#     valid_pairs$prefixed_var,
#     valid_pairs$base_var,
#     .init = .data,
#     .f = function(data, prefixed_var, base_var) {
#       data |>
#         relocate(all_of(prefixed_var), .after = all_of(base_var))
#     }
#   )
#   
#   if (orphan == "end" && length(orphan_vars) > 0) {
#     out <- out |>
#       relocate(any_of(orphan_vars), .after = last_col())
#   }
#   
#   if (orphan == "drop" && length(orphan_vars) > 0) {
#     out <- out |>
#       select(-any_of(orphan_vars))
#   }
#   
#   out
# }


