source(here("programs","libraries.R"))



## REDONDANCE ESPECE MEME SESSION ##

func_fusion_especes_redond = function(df_flore, ref_session = session_id, ref_spe = cd_nom, ref_observation = observation_id, quadrat_cols = c(paste0("taxon_count_Q", 1:10),"taxon_count_hors_quadrat")){
  # Fusionne les lignes qui ont la meme espece pour la meme session 
  df_corrige <- df_flore %>%
    group_by({{ref_session}}, {{ref_spe}}) %>% 
    summarise(
      observation_id = first({{ref_observation}}), 
      across(all_of(quadrat_cols), max), # pour chaque quadrat garde l'infos de presence (si 0 et 0 devient 0, si 1 et 0 devient 1, si 1 et 1 devient 1)
      .groups = "drop"
    )

  # Join pour recuperer les donnees perdues (nom scientifique, liste florilege, etc.)
  df_final = df_corrige %>% 
    left_join(df_flore %>% 
                filter({{ref_observation}} %in% df_corrige$observation_id) %>% 
                dplyr::select(-all_of(quadrat_cols), -{{ref_spe}}, -{{ref_session}}),
              by = c("observation_id" = as_string(ensym(ref_observation)))) %>% 
    relocate(observation_id, {{ref_session}}, {{ref_spe}}) %>% 
    rename(!!ensym(ref_observation) := "observation_id")
  return(df_final)
}


## ABONDANCE POUR CHAQUE ESPECE ##

func_abond_spe = function(df_flore, pattern_name_qudrat = "taxon_count_Q"){
  df_abond = df_flore %>% 
    rowwise() %>% 
    mutate(abond_spe = sum(c_across(starts_with(pattern_name_qudrat)))) %>% 
    ungroup()
  return(df_abond)
}


## MATRICE SESSION X ESPECES ##

# Construction de la matrice sessions x especes
func_matrice_especes_par_session = function(df_flore, ref_spe = cd_nom, ref_session = session_id, ref_abond_spe = abond_spe, only_60spe = T, ref_list_florilege = taxon_liste_florilege, method = "abondance"){
  # Recupere nom des variables 
  ref_abond_spe_str = as_string(ensym(ref_abond_spe))
  ref_spe_str <- as_string(ensym(ref_spe))
  
  # Enleve ou non les especes en dehors de florileges 
  if(only_60spe){
    df = df_flore %>% 
      filter({{ref_list_florilege}} ==1 )
  }else{
    df = df_flore 
  }
 
  # Choix de la methode
  if(method == "presence"){
    df = df %>% 
      mutate(indice_spe = ifelse({{ref_abond_spe}} == 0, 0, 1))
      
    }else{
      if(method != "abondance"){
        warning("method must be 'abondance' or 'presence', 'abondance' method have been applied")
      }
      df = df %>% 
        rename(indice_spe = ref_abond_spe_str)
    }

  # Calcul de la matrice
  mat_session_spe_tot <- df %>%
    dplyr::select({{ref_session}}, {{ref_spe}}, indice_spe) %>%
    pivot_wider(names_from = {{ref_session}}, 
                values_from = indice_spe, 
                values_fill = 0) %>%
    column_to_rownames(ref_spe_str)
  
  return(t(mat_session_spe_tot))
}



## CALCUL INDICES ECOLOGIQUES ##

func_indices_div_taxo_df = function(df_flore, ref_spe = cd_nom, ref_session = session_id, ref_abond_spe = abond_spe, only_60spe = T, ref_list_florilege = taxon_liste_florilege, method = "abondance"){

  # Calcul de la matrice de presence/abondance par sessions
  mat_session_spe_tot = func_matrice_especes_par_session(df_flore, ref_spe, ref_session, ref_abond_spe, only_60spe, ref_list_florilege, method)
  
  # Calcul de la richesse et abondance total par session
  richesse_all <- vegan::specnumber(mat_session_spe_tot)
  abondance_totale_all <- colSums(t(mat_session_spe_tot))
  shannon_all <- vegan::diversity(mat_session_spe_tot, index = "shannon")
  simpson_all <- vegan::diversity(mat_session_spe_tot, index = "simpson")
  # Dataframe avec les infos de richesse et abondance totale par session
  df_indices_div <- data.frame(
    session_id = names(richesse_all),
    richesse = richesse_all,
    abondance_totale = abondance_totale_all,
    shannon = shannon_all,
    pielou = shannon_all/log(richesse_all),
    simpson = simpson_all
  ) 
  return(df_indices_div)
}

func_indices_div_taxo_mat = function(mat_spe_par_session){

  # Calcul de la richesse et abondance total par session
  richesse_all <- vegan::specnumber(mat_spe_par_session)
  abondance_totale_all <- colSums(t(mat_spe_par_session))
  shannon_all <- vegan::diversity(mat_spe_par_session, index = "shannon")
  simpson_all <- vegan::diversity(mat_spe_par_session, index = "simpson")
  
  # Dataframe avec les infos de richesse et abondance totale par session
  df_indices_div <- data.frame(
    session_id = names(richesse_all),
    richesse = richesse_all,
    abondance_totale = abondance_totale_all,
    shannon = shannon_all,
    pielou = shannon_all/log(richesse_all),
    simpson = simpson_all
  ) 
  return(df_indices_div)
}

