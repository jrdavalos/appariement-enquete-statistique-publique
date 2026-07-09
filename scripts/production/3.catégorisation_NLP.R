library(here)
library(tidyverse)

# data management ----

# on part des fiches vérifiées par Paul
fiches = readxl::read_excel(here("sorties", "résultat_a_encoder_PC.xlsx"))

# on met en long 
fiches_long = fiches |>
  select(-appariement_phrases, -champ_statistique) |> 
  pivot_longer(objectifs:partenaires,
               names_to = "categorie", values_to = "text")


# script python ----- 
# on crée un environnement python pour pouvoir faire l'encodage (camemBERT)
library(reticulate)

virtualenv_create(envname  = here("py_env"),
                  packages = c("numpy", "pandas", "transformers", "scikit-learn",
                               "requests", "nltk", "sentence-transformers", "gensim",
                               "sentencepiece", "protobuf"))


Sys.setenv(RETICULATE_PYTHON = here("py_env", "Scripts", "python.exe"))

use_virtualenv(here("py_env"), required = T)
py_config()


# recherche sémantique (attention : long) ----
# on intègre les fonctions créées en python
source_python(here("scripts", "production", "A.bert.py"))

# on invente des phrases test à comparer
set_phrases = c(
  "Les données de l'enquête sont couplées à des fichiers administratifs.",
  "Les données collectées sont rapprochées de sources administratives.",
  "Les réponses des enquêtés sont enrichies par des données administratives.",
  "Les données individuelles de l'enquête sont chaînées avec des sources administratives."
)

# chaque phrase est comparée au set
fiches_semantic = fiches_long |> 
  tidytext::unnest_sentences(phrase, text) |>
  mutate(score_appariement = 
           semantic_search(phrase, 
                           set_phrases,
                           batch = 29L # semble être le plus rapide après un rapide benchmark
                           )
         )

# on enregistre au cas où (éviter les longueurs)
writexl::write_xlsx(fiches_semantic, here("sorties", "phrases_BERT.xlsx"))

# fusion avec les fiches : on garde le paragraphe avec la phrase le meilleur score (cos = 1 => signification identique (angle = 0°))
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
  
# on enregistre et on vérifie manuellement
writexl::write_xlsx(fiches_final, here("sorties", "resultat_BERT.xlsx"))



