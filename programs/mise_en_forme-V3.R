# CODE DE MISE EN FORME DES DONNEES FLORILEGES POUR LEUR TRAITEMENT
# Auteur : Gabriel SAGOT


#' Fonction pour générer toutes les combinaisons triees
#'
#' @param modalites Un vecteur de chaines de characteres avec toutes les entites a combiner
#' @param separateur Une chaine de characteres qui contient l'element separateur entre les futures combinaison
#'
#' @return Un vecteur de chaine de characteres contenant l'ensemble des combinaisons possibles entre toutes les entites
#' @export
#'
#' @examples
combi_tri <- function(modalites, separateur = " - ") {
  combis <- unlist(
    lapply(1:length(modalites), function(n) {
      combn(modalites, n, FUN = function(x) paste(sort(factor(x, levels = modalites)), collapse = separateur))
    }),
    use.names = FALSE
  )
  return(unique(combis))
}




#' Extraction et transformation des noms des modalites d'une variable
#' 
#'  Fonction pour extraire, renommer et combiner des informations dans une colonne texte,
#'  puis la transformer en facteur avec des niveaux cohérents.
#'
#' @param df Dataframe contenant les donnees florileges
#' @param var Symbole du nom de la variable cible
#' @param names_to_extract Vecteur de chaine de caractere representant les modalites a extraire de la variable
#' @param combinaisons_possibles Booleen qui indique s'il existe ou non des combinaisons possibles entre les modalites de la variable
#' @param names_to_change Dictionnaire pour renommer les modalites extraites
#' @param alternative_NA Chaine de caracteres a transformer en NA (ex: 'non renseigne' ou '[]')
#' @param separateur Chaine de caracteres representant le separateur entre les modalites combinees 
#'
#' @return
#' @export
#'
#' @examples
extraction_infos_variable <- function(df, var_str, names_to_extract,
                                      combinaisons_possibles = FALSE,
                                      names_to_change = NULL,
                                      alternative_NA = NULL,
                                      separateur = " - ") {
  
  # 0. Verification : si un dictionnaire de renommage est fourni tous les noms a renommer doivent figurer dans names_to_extract
  if (!is.null(names_to_change)) {
    if (!all(names(names_to_change) %in% names_to_extract)) {
      stop("Tous les noms dans names_to_change doivent exister dans names_to_extract")
    }
  }
  
  # 1. On recupere la colonne ciblee dans le data.frame
  col_raw <- df[[var_str]]
  
  # 2. Creation d'une expression reguliere pour detecter les modalites a extraire
  # On echappe les caracteres speciaux pour eviter les erreurs de regex
  names_to_extract_str <- paste(
    stringr::str_replace_all(
      names_to_extract,
      "([\\[\\].|(){}^$*+?\\\\])",  # caracteres speciaux a echapper
      "\\\\\\1"
    ),
    collapse = "|"
  )
  
  # 3. Remplacement des valeurs alternatives a NA (si specifie)
  if (!is.null(alternative_NA)) {
    col_raw[col_raw == alternative_NA] <- NA_character_
  }
  
  # 4. Extraction + tri + renommage eventuel des modalites
  new_col <- sapply(
    str_extract_all(col_raw, names_to_extract_str),
    function(x) {
      # On trie les modalites selon l'ordre fourni par l'utilisateur
      x <- sort(factor(x, levels = names_to_extract))
      
      # Si un changement de nom est demande, on applique le dictionnaire
      if (!is.null(names_to_change)) {
        x <- unname(names_to_change[as.character(x)])
      }
      
      # On fusionne les modalites avec le separateur demande
      paste(x, collapse = separateur)
    }
  )
  
  # 5. Definition des noms finaux pour les niveaux du facteur
  if (!is.null(names_to_change)) {
    noms_finaux <- unname(names_to_change[names_to_extract])
  } else {
    noms_finaux <- names_to_extract
  }
  
  # 6. Generation de tous les niveaux possibles (combinaisons ou non)
  if (combinaisons_possibles) {
    niveaux <- combi_tri(noms_finaux, separateur = separateur)
  } else {
    niveaux <- noms_finaux
  }
  
  # 7. On retourne le data.frame avec la colonne modifiee comme facteur
  df_new <- df
  df_new[[var_str]] <- droplevels(factor(new_col, levels = niveaux))
  
  return(df_new)
}





#' Transforme le format des variables illisible obtenues a partir d'une extraction Florileges
#'
#' @param df Un dataframe qui contient l'exctraction des donnees brutes de
#'   Florileges, avec au moins les 7 colonnes de gestion (fauche : type,
#'   frequence, periode, export ; paturage : type, pression, duree)
#'
#' @returns Un dataframe qui contient les mêmes colonnes mais avec une version  
#' plus lisible pour chaque variable de gestion
#' @export
#'
#' @examples
mise_en_forme_variables <- function(df,
                                  var_fauche_type = "fauche", 
                                  var_fauhce_periode = "periodes_fauches", 
                                  var_fauche_frequence = "frequence_fauches", 
                                  var_fauche_residus = "exportation_residus", 
                                  var_paturage_type = "paturages", 
                                  var_paturage_duree = "duree_annuelle_paturage", 
                                  var_paturage_pression = "pression_paturage",
                                  var_semis = "semis_sursemis",
                                  var_phyto = "traitements_phyto",
                                  var_frequentation = "frequentation",
                                  var_milieux = "milieux", 
                                  var_pression = "pressions",
                                  var_objectifs = "objectifs",
                                  var_amendement = "amendements",
                                  var_travaux_sol = "travaux_sol_anterieurs",
                                  var_travaux = "travaux_anterieurs",
                                  var_occupation_sol = "occupations_sol_anterieures"){
  
  
  df_new <- df    
  
  #### Fauche ####
  ##### Type ######

  if (var_fauche_type %in% names(df)){
    df_new <- extraction_infos_variable(df = df_new,
                              var_str = var_fauche_type,
                              names_to_extract = c("Pas de fauche","faux", "broyage", "Je ne sais pas"),
                              combinaisons_possibles = F,
                              names_to_change = c("Pas de fauche" = "PF", "faux" = "FC", "broyage" = "FB", "Je ne sais pas" = "NSP"))
  }else{
    warning("La variable sur le type de fauche n'a pas ete traitee. Mauvais nom ou colonne absente.")
  }

  
  ##### Periode ######
  
  if (var_fauhce_periode %in% names(df)){
    df_new <- extraction_infos_variable(df = df_new,
                                        var_str = var_fauhce_periode,
                                        names_to_extract = c("[]","precoce", "estivale", "tardive", "je-ne-sais-pas"),
                                        combinaisons_possibles = T,
                                        names_to_change = c("[]" = "PF", "precoce" = "P", "estivale" = "E", "tardive" = "T", "je-ne-sais-pas" = "NSP"),
                                        separateur = "")
  }else{
    warning("La variable sur la periode de fauche n'a pas ete traitee. Mauvais nom ou colonne absente.")
  }
  
  
  ##### Frequence #######
  if (var_fauche_frequence %in% names(df)){
    df_new <- extraction_infos_variable(df = df_new,
                                        var_str = var_fauche_frequence,
                                        names_to_extract = c( "< 1/an","1/an", "2/an", "> 2/an","Je ne sais pas"),
                                        combinaisons_possibles = F,
                                        names_to_change = c( "< 1/an" = "M1", "1/an" = "E1", "2/an" = "E2", "> 2/an" = "P2", "Je ne sais pas" = "NSP"))
  }else{
    warning("La variable sur la frequence de fauche n'a pas ete traitee. Mauvais nom ou colonne absente.")
  }
  
  
  ##### Exportation des residus ######
  
  if (var_fauche_residus %in% names(df)){
    df_new[[var_fauche_residus]] <- tolower(df_new[[var_fauche_residus]]) # Pour eviter problemes de majuscule
    df_new <- extraction_infos_variable(df = df_new,
                                        var_str = var_fauche_residus,
                                        names_to_extract = c( "non","oui","je ne sais pas"),
                                        combinaisons_possibles = F,
                                        names_to_change = c( "non" = "NEx", "oui" = "Ex", "je ne sais pas" = "NSP"))
  }else{
    warning("La variable sur l'exportation des residus de fauche n'a pas ete traitee. Mauvais nom ou colonne absente.")
  }
  
  #### Paturage ####
  
  ##### Type #####
  if (var_paturage_type %in% names(df)){
    df_new <- extraction_infos_variable(df = df_new,
                                        var_str = var_paturage_type,
                                        names_to_extract = c("pas-de-paturage", "bovin", "caprin", "equide", "ovin", "autre","je-ne-sais-pas"),
                                        combinaisons_possibles = T,
                                        names_to_change = c("pas-de-paturage" = "NoPAT", "bovin" = "Pb", "caprin" = "Pc", "equide" = "Pe", "ovin" = "Po", "autre" = "Pautre","je-ne-sais-pas" = "NSP"),
                                        alternative_NA = "[]",
                                        separateur = "-")
  }else{
    warning("La variable sur le type de paturage pratique n'a pas ete traitee. Mauvais nom ou colonne absente.")
  }
  
  df_new <- df_new %>%
    mutate(paturages_cat = ifelse(startsWith(as.character(as.factor(paturages)), "P"), "PAT", as.character(as.factor(paturages))))
  
  df_new <- df_new %>% 
    mutate(paturages_cat = factor(paturages_cat, levels = c("NoPAT", "PAT", "NSP")))
  
  
  ##### Duree annuelle #####
  if (var_paturage_duree %in% names(df)){
  df_new = df_new %>% 
    mutate(duree_annuelle_paturage = case_when(
      duree_annuelle_paturage == "null" ~ NA,
      TRUE ~ as.integer(duree_annuelle_paturage)
    ))
  
  df_new = df_new %>% 
    mutate(duree_annuelle_paturage_cat = case_when(
      is.na(duree_annuelle_paturage) ~ NA,
      duree_annuelle_paturage == 0 ~ "NoPAT",
      duree_annuelle_paturage <= 3 ~ "M3m",
      duree_annuelle_paturage <= 6 ~ "M6m",
      duree_annuelle_paturage > 6 ~ "P6m",
    ))
  df_new = df_new %>% 
    mutate(duree_annuelle_paturage_cat = factor(duree_annuelle_paturage_cat, levels = c("NoPAT","M3m","M6m","P6m")))
  
  }else{
    warning("La variable sur la duree annuelle de paturage n'a pas ete traitee. Mauvais nom ou colonne absente.")
  }
  
    
  ##### Pression #####
  if (var_paturage_pression %in% names(df)){
  df_new = df_new %>% 
    mutate(pression_paturage = case_when(
      pression_paturage == "null" ~ NA,
      TRUE ~ as.integer(pression_paturage)
    ))
  
  df_new = df_new %>% 
    mutate(pression_paturage_cat = case_when(
      is.na(pression_paturage) ~ NA,
      pression_paturage == 0 ~ "NoPAT",
      pression_paturage <= 5 ~ "M5b",
      pression_paturage <= 10 ~ "M10b",
      pression_paturage <= 20 ~ "M20b",
      pression_paturage <= 40 ~ "M40b",
      pression_paturage > 40 ~ "P40b"
    ))
  df_new = df_new %>% 
    mutate(pression_paturage_cat = factor(pression_paturage_cat, levels = c("NoPAT","M5b","M10b","M20b","M40b","P40b")))
  
  }else{
    warning("La variable sur la duree annuelle de paturage n'a pas ete traitee. Mauvais nom ou colonne absente.")
    }
  
  
  #### Semis sursemis ####
  if (var_phyto %in% names(df)){
    df_new <- extraction_infos_variable(df = df_new,
                                        var_str = var_semis,
                                        names_to_extract = c("Non","Oui","Je ne sais pas"),
                                        names_to_change = c("Non" = "Non", "Oui" = "Oui", "Je ne sais pas" = "NSP"),
                                        combinaisons_possibles = F)
  }else{
    warning("La variable sur le semis n'a pas ete traitee. Mauvais nom ou colonne absente.")
  }
  
  
  #### Traitement phyto ####
  if (var_phyto %in% names(df)){
    df_new <- extraction_infos_variable(df = df_new,
                                        var_str = var_phyto,
                                        names_to_extract = c("aucun","herbicide","fongicide", "anti-limaces", "anti-mousses", "autre", "je-ne-sais-pas"),
                                        combinaisons_possibles = T,
                                        alternative_NA = "[]",
                                        separateur = " - ")
  }else{
    warning("La variable sur les traitements phytosanitaires n'a pas ete traitee. Mauvais nom ou colonne absente.")
  }
  
  
  #### Frequentation ####
  
  if (var_frequentation %in% names(df)){
  df_new[[var_frequentation]] <- factor(df[[var_frequentation]], levels = c("Nulle","Faible","Forte"))
  }else{
    warning("La variable sur la frequentation du site n'a pas ete traitee. Mauvais nom ou colonne absente.")
  }
  

  #### Milieux ####
  
  if (var_milieux %in% names(df)){
    df_new <- extraction_infos_variable(df = df_new,
                                        var_str = var_milieux,
                                        names_to_extract = c("aucune","chemin","voie-ferree", "route", "bati", "bois", "prairie","friche","gazon","culture","eau","autre"),
                                        combinaisons_possibles = T,
                                        alternative_NA = "[]",
                                        separateur = " - ")
  }else{
    warning("La variable sur les milieux environnants le site n'a pas ete traitee. Mauvais nom ou colonne absente.")
  }
  
  
  #### Pression ####
  if (var_pression %in% names(df)){
    df_new <- extraction_infos_variable(df = df_new,
                                        var_str = var_pression,
                                        names_to_extract = c("aucune","cueillette","paturage-et-terriers", "traveaux", "incendies", "autre", "je-ne-sais-pas"),
                                        combinaisons_possibles = T,
                                        alternative_NA = "[]",
                                        separateur = " - ")
  }else{
    warning("La variable sur les pressions exercees sur le site n'a pas ete traitee. Mauvais nom ou colonne absente.")
  }
  
  
  
  #### Objectifs ####
  if (var_objectifs %in% names(df)){
    df_new <- extraction_infos_variable(df = df_new,
                                        var_str = var_objectifs,
                                        names_to_extract = c("biodiversite","esthetique","fourrage","paturage", "recreatif", "reduction-des-couts", "autre"),
                                        combinaisons_possibles = T,
                                        alternative_NA = "[]",
                                        separateur = " - ")
  }else{
    warning("La variable sur objectifs lies a l'entretien du site n'a pas ete traitee. Mauvais nom ou colonne absente.")
  }
  
  
  #### Amendements ####
  if (var_amendement %in% names(df)){
    df_new <- extraction_infos_variable(df = df_new,
                                        var_str = var_amendement,
                                        names_to_extract = c("aucun","engrais-chimique","engrais-organique","fumier", "compost", "autre", "je-ne-sais-pas"),
                                        combinaisons_possibles = T,
                                        alternative_NA = "[]",
                                        separateur = " - ")
  }else{
    warning("La variable sur les amebdements du site n'a pas ete traitee. Mauvais nom ou colonne absente.")
  }
  
  #### Travaux anterieurs du sol ####
  if (var_travaux_sol %in% names(df)){
    df_new <- extraction_infos_variable(df = df_new,
                                        var_str = var_travaux_sol,
                                        names_to_extract = c("aucun","etrepage","hersage", "labour", "autre", "je-ne-sais-pas"),
                                        combinaisons_possibles = T,
                                        alternative_NA = "[]",
                                        separateur = " - ")
  }else{
    warning("La variable sur les travaux anterieures du sol sur le site n'a pas ete traitee. Mauvais nom ou colonne absente.")
  }
  
  #### Travaux anterieurs ####
  if (var_travaux %in% names(df)){
    df_new <- extraction_infos_variable(df = df_new,
                                        var_str = var_travaux,
                                        names_to_extract = c("aucun","terre-vegetale","remblais", "autre"),
                                        combinaisons_possibles = T,
                                        alternative_NA = "[]",
                                        separateur = " - ")
  }else{
    warning("La variable sur les travaux anterieures menes sur le site n'a pas ete traitee. Mauvais nom ou colonne absente.")
  }
  
  #### Occupations anterieures du sol ####
  if (var_occupation_sol %in% names(df)){
    df_new <- extraction_infos_variable(df = df_new,
                                        var_str = var_occupation_sol,
                                        names_to_extract = c("bati", "industrie", "carriere","decharge", "culture", "boisement", "gazon", "friche","autre"),
                                        combinaisons_possibles = T,
                                        alternative_NA = "[]",
                                        separateur = " - ")
  }else{
    warning("La variable sur les occupations anterieures du site le site n'a pas ete traitee. Mauvais nom ou colonne absente.")
  }
  
  
  return(df_new)
}

