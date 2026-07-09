
###### Reconnaissance de l'appariement #######

# après scraping et construction de données
# source(here::here("scripts", "production", "scrap.R"))

# On veut trouver les phrases avec mention d'appariement
library(tidytext)

# fonction paste sans compter les NA
pasteNA <- function(..., sep = " ", collapse = NULL) {
  paste.na <- function(x, sep) {# on transforme les NA en ""
    x <- gsub("^\\s+|\\s+$", "", x)
    ret <- paste(na.omit(x), collapse = sep)
    is.na(ret) <- ret == ""
    return(ret)
  }
  df <- data.frame(..., stringsAsFactors = F)
  ret <- apply(df, 1, FUN = function(x) paste.na(x, sep))
  if (is.null(collapse))
    ret
  else {
    paste.na(ret, sep = collapse)
  }
}

# on crée une fonction pour chercher les mots avec radical appar- dans tous les items
# l'idée est ensuite de vérifier "à la main" donc ici on cherche à pointer des phrases candidates
find_apparie = function(bdd, var, nom = "") {
  nom_var = deparse(substitute(var))
  bdd |> 
    unnest_sentences(phrase_var, {{var}}) |> 
    rename_with(~str_replace(.x, "var$", nom_var)) |> 
    filter(if_any(starts_with("phrase"), 
                  ~(str_detect(.x, "\\bappari[[:alpha:]]+\\b") & !str_detect(.x, "apparition")) |> # sauf apparition
                    coalesce(FALSE))
    ) |> 
    select(id, starts_with("phrase")) |> 
    group_by(id) |> 
    mutate(nphrase = row_number()) |> 
    pivot_wider(names_from = nphrase, 
                names_prefix = paste(nom, "phrase", sep = "_"),
                values_from = starts_with("phrase")) |> 
    ungroup()
}
find_apparie(table_texte, objectifs)

# on applique sur tous les champs avec du texte libre
table_apparie = table_texte |> 
  select(objectifs:partenaires) |> 
  names() |> 
  purrr::set_names() |> 
  # pour chaque champ, on tokenise par phrase, on cherche appar- puis on renvoie la phrase
  imap(~find_apparie(table_texte, .x, .y)) |> 
  reduce(full_join, by = "id")

# on transfère les différentes phrases trouvées dans la table d'origine
table_final = left_join(table_texte, table_apparie) |> 
  mutate(appariement = if_any(matches("phrase\\d"), ~!is.na(.x)) |> 
           if_else("Oui", "Non"),
         appariement_phrases = pasteNA(pick(matches("phrase\\d")), sep = "\n\n\n\n"),
         .before = objectifs, .keep = "unused") |> 
  select(-id) |> 
  relocate(appariement, appariement_phrases, .after = producteur) |> 
  mutate(across(where(is.character), ~str_remove(.x, "^[\\s\n\r]+|[\\s\n\r]+$"))) 



# ici on met tout dans un Excel pour relecture
library(openxlsx2)

make_red <- function(x) {
  if (length(x) == 0 || all(is.na(x))) {
    return(fmt_txt(""))
  }
  
  motif <- "\\bappari[[:alpha:]]+\\b"
  mots <- str_extract_all(x, motif)[[1]]
  
  if (length(mots) == 0) {
    return(fmt_txt(x))
  }
  
  morceaux <- str_split(x, motif)[[1]]
  
  # construire interval : normal + rouge + normal + rouge...
  parties <- map2(
    morceaux[-length(morceaux)],
    mots,
    ~ fmt_txt(.x) +
      fmt_txt(
        .y,
        bold = TRUE,
        color = wb_color("red")
      )
  )
  
  # on combine tout
  reduce(parties, `+`) + fmt_txt(morceaux[[length(morceaux)]])
}

# test
make_red(table_final$appariement_phrases[[113]]) |> as.character()


# Fonction pour convertir un numéro de colonne Excel en lettre
num_to_col <- function(n) {
  res <- ""
  while (n > 0) {
    r <- (n - 1) %% 26
    res <- paste0(LETTERS[r + 1], res)
    n <- (n - 1) %/% 26
  }
  res
}

table_num_col = function(tab, nom) {
  num_to_col(which(names(tab) == nom))
}


# Créer le classeur
wb <- wb_workbook()
wb$add_worksheet("CNIS")

table_export = table_final |> expss::if_na("") |> 
  mutate(theme = "", .after = nom) |> 
  mutate(base1 = "", base2 = "", base3 = "",
         nature_base1 = "", nature_base2 = "", nature_base3 = "",
         .after = appariement_phrases)

# Écrire tout le tableau normalement
wb$add_data(
  dims = "A1",
  x = table_export
)

# Auto pour les largeurs de colonnes
options(openxlsx2.maxWidth = 80)
wb$set_col_widths(
  cols = seq_along(table_export),
  widths = "auto"
)

#  Autoriser les sauts de ligne
wb$add_cell_style(
  dims = paste0("A2:", 
                table_num_col(table_export, "appariement_phrases"), nrow(table_export) + 1),
  wrap_text = TRUE,
  vertical = "top"
)

# Construire les textes enrichis pour la colonne ciblée
txts <- table_export$appariement_phrases |> 
  map(make_red)

# Réécrire uniquement cette colonne avec le rich text
iwalk(
  txts,
  ~ wb$add_data(
    dims = paste0(table_num_col(table_export, "appariement_phrases"), .y + 1),  # +1 car ligne 1 = en-tête
    x = .x
  )
)


# 4. Sauvegarder
wb_save(wb, here("sorties", "résultat.xlsx"))

