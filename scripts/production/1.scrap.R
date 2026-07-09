library(rvest)
library(tidyverse)
library(purrr)
library(here)

###### Aspiration des données du CNIS #######


# crawler
url = "https://www.cnis.fr/enquetes/?_status=interet-general&_unit_static=individu-ou-menages&_pagination="


# il y a 7 pages sur le site, on prend l'ensemble des liens pour chaque liste
liens_projets = 1:7 |> 
  map(~url |> 
        paste0(.x) |> 
        read_html() |> 
        html_nodes(xpath = "//td/a") |> # la balise qui nous intéresse
        html_attr("href")) |> 
  unlist()

# à partir des liens, on enregistre la page html (pour archivage)
liens_projets |> 
  purrr::set_names(~str_remove(.x, "\\/$") |> 
                     str_extract("([^\\/]*)$")) |> 
  iwalk(~read_html(.x) |> 
          xml2::write_html(file = here("Sorties", "fiches", paste0(.y, ".html"))))

# à partir de là on crée des fonctions pour mieux décomposer les étapes
## extraction des titres
get_title = function(html) {
  html |> 
    html_element('#content > header > div > div:nth-child(1) > h1') |> 
    html_text() |> 
    str_remove_all("\\n")
}

## extraction des différentes périodes le cas échéant (un seul tab si une période)
get_tabs = function(html) {
  html |> 
    html_elements(".tabs__panel")
}

## extraction des champs des tableaux (le nombre peut différer d'une enquête à l'autre)
extract_champs = function(html) {
    tibble(
      variable = html|>
        html_element("h3.data__title") |>
        html_text2(),
      valeur = html |>
        html_element(".read-more__content.wysiwyg") |>
        html_text2()
    ) |> 
    # au final on aura une colonne par champ possible
    pivot_wider(names_from = variable, values_from = valeur) |> 
    janitor::clean_names()
}
    
## ici on combine tous les éléments d'une seule période en un data.frame
extract_tabs = function(tab) {
  tibble(
    periode = html_attr(tab, "aria-labelledby"),
    date_cnis =  html_element(tab, ".data__card") |>
      html_element(".data__label-and-value") |>
      html_text2() |>
      str_extract("\\d+/\\d+/\\d+"),
    producteur = html_element(tab, ".data__producer") |> 
      html_text() |> 
      str_remove_all("[\n\t]"),
    renseignements = html_elements(tab, "div.data--columns") |>
      map(extract_champs) |>
      list_cbind()
    )
}

## ici on crée une ligne par période pour chaque enquête (combinaison de tout ce qui précède)
make_table = function(html) {
  html |> 
    get_tabs() |> 
    map(extract_tabs) |> 
    list_rbind() |> 
    mutate(nom = get_title(html), .before = 1)
}


# création de la base finale
table_texte = list.files(here("Sorties", "fiches"), full.names = T) |> # on part de nos fichiers
  map(~read_html(.x) |> make_table(), .progress = T) |>
  list_rbind() |> 
  unpack(renseignements) |> 
  select(-where(~all(is.na(.x))),
         # variables ne faisant jamais mention d'appariements et pas intéressantes
         -visas_attribues_sur_la_periode,
         -concertation_avec_les_utilisateurs,
         -precisions_champ_geographique,
         -periode_de_collecte, 
         -taille_echantillon_visee
         ) |> 
  mutate(id = paste(nom, periode), .before = 1)


