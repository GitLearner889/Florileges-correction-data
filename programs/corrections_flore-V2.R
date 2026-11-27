try(dir.create(tempdir()))

# 0. IMPORATATION DES DONNEES ----
source(here::here("programs","libraries.R"))
if(!exists("df_florilege_spe")){source(here("programs","data_recovery.R"))}
source(here("functions","functions_operations_flore.R"))


# 1. ELIMINATION DES OBSERVATIONS SANS ESPECE DETERMINEE ----
# Existe un peu plus de 200 observations ou aucune espece n'est indique (cd_nom = 0 ou taxon = "A determiner")
df_spe_corr1 = df_florilege_spe %>% 
  filter(cd_nom != 0) |> 
  mutate(cd_nom = as.character(cd_nom))

# 2. FOMRATAGE NOMMENCLATURE ESPECES LISTE FLORILEGES ----
# Recupere les cd nom et les noms valides des especes de la liste Florileges
cd_nom_florilege = df_spe_corr1 %>% 
  filter(taxon_liste_florilege == 1) %>% 
  distinct(cd_nom,taxon) %>% 
  rename(taxon_corr = "taxon")
cd_nom_florilege = cd_nom_florilege %>%
  filter(taxon_corr !="Picride fausse éperviaire")

if(nrow(cd_nom_florilege) > 60){
  warning("\n\n------------------\nATTENTION PLUS DE 60 ESPECES FLORILEGES\n------------------\n")
  #stop()
}

# Ajoute une colonne avec les noms valides 
df_spe_corr2 = df_spe_corr1 %>% 
  left_join(cd_nom_florilege, by = "cd_nom")
# Modifie la liste des noms (taxon) pour corriger tous les noms des 60 especes Florileges en nom valide.
df_spe_corr2 = df_spe_corr2 %>% 
  mutate(taxon_liste_florilege = case_when(
    cd_nom %in% cd_nom_florilege$cd_nom ~ 1,
    TRUE ~ 0),
    taxon = case_when(
      cd_nom %in% cd_nom_florilege$cd_nom ~ taxon_corr,
      TRUE ~ taxon
    )) %>% 
    dplyr::select(-taxon_corr)


# 3. CORRECTION DES OSBERVATIONS REDONDANTES ----
# Noms des colonnes correspondant aux quadrats
quadrat_cols <- c(paste0("taxon_count_Q", 1:10),"taxon_count_hors_quadrat") 

# Regroupe observations par cd_nom et espece, pour chaque quadrat garde l'infos de presence (valeur max), et garde une seule observation (arbitrairement, la premiere)

df_spe_corr3 <- func_fusion_especes_redond(df_flore = df_spe_corr2,
                                           ref_session = session_id,
                                           ref_spe = cd_nom,
                                           ref_observation = observation_id,
                                           quadrat_cols = quadrat_cols) %>%
  relocate(observation_id, session_id, cd_nom, taxon, taxon_nom_scientifique)

# MODIF EN DURE
# Taxons de la liste non rentres, precise dans les commentaires
df_spe_corr3 =  df_spe_corr3 %>%
  mutate(taxon_count_Q6 = case_when(
    session_id == 10592 & cd_nom == 107649 ~ 1, # Medicago lupulina
    session_id == 10592 & cd_nom == 113474 ~ 1, # Picris hieraciodes
    TRUE ~ taxon_count_Q6
  ),
         taxon_count_Q7 = case_when(
           session_id == 10592 & cd_nom == 113474 ~ 1, # Picris hieraciodes
           TRUE ~ taxon_count_Q7
         ),
         taxon_count_Q9 = case_when(
           session_id == 10592 & cd_nom == 113474 ~ 1, # Picris hieraciodes
           session_id == 10592 & cd_nom == 83499 ~ 1, # Arctium lappa
           TRUE ~ taxon_count_Q9
         ))
    
  
  
  
# 4. CORRECTION CD_NOM DIFFERENTS MEME ESPECE ----
# Import fichier taxref avec toutes les associations entre les cd_nom passes et actuels
df_taxref18 = read_excel(here("data/rdata/data_flore","TaxonsRevusTaxref18.xlsx"))
df_taxref18 = read_excel(here("data/rdata/data_flore/TaxonsRevusTaxref18_2026-11-27.xlsx"), col_types = rep("text",12))
# Enleve les colonnes inutiles
df_taxref18_red <- df_taxref18 %>% 
  dplyr::select(-id,-taxon) %>% 
  distinct() %>% # probleme colonne 'taxon', avec especes de la liste florileges en double, une fois vernaculaire,une fois latin 
  dplyr::select(cd_nom,CD_REFminESP,Nom_valide_minESP,rangminESP,Groupe_taxo,Famille,ListeFlorileges)

# Ajoute les infos tax ref
df_spe_corr4 = df_spe_corr3 %>% 
  left_join(df_taxref18_red, by = "cd_nom")
# Renomme les colonnes pour mettre en avant les nomenclatures taxref
df_spe_corr4 <- df_spe_corr4 %>% 
  rename(cd_nom_old = "cd_nom",
         cd_nom = "CD_REFminESP",
         famille = "Famille",
         groupe_taxo = "Groupe_taxo",
         taxon_liste_florilege_old ="taxon_liste_florilege",
         taxon_liste_florilege = "ListeFlorileges",
         taxon_min = 'Nom_valide_minESP')

# Message alerte si taxon inconnus identifies
if(any(is.na(df_spe_corr4$cd_nom))){
  warnings("\n\n------------------------",paste("ATTENTION", df_spe_corr4 |>  filter(is.na(cd_nom)) |> distinct(cd_nom_old) |> nrow() ,"NOUVEAUX TAXONS NON ENREGISTRES IDENTIFIES\nPensez a actualise le fichier taxref (TaxonsRevusTaxref18.xlsx)\n--------------------------\n\n "))
}
# Cas ou il n'y pas de correspondances avec liste taxref, alors taxon sont forcement hors liste Florileges (permet de continuier a utiliser le jeu de donnees meme quand pas infos) 
df_spe_corr4 <- df_spe_corr4 %>%
  mutate(taxon_liste_florilege = ifelse(is.na(taxon_liste_florilege),0,taxon_liste_florilege))

# Illustration des cas d'especes Florileges non renseignees commme telles 
if(F){
  spare = df_spe_corr4 %>%
    filter(taxon_liste_florilege_old == 0 & taxon_liste_florilege == 1)
  spare %>% View()
}

# En faisant ces correction on a cree des doublons de cd_noms dans les sessions
# Suppressions des doublons
df_spe_corr5_AM = func_fusion_especes_redond(df_spe_corr4)


# 5. FORMATAGE DES DONNES DE FLORES : RICHESSE ET ABONDANCE TOTALE ----

## 5.1 Abondance pour chaque espece ----
df_spe_corr6_AM = func_abond_spe(df_spe_corr5_AM)

## 5.2 Calculs indices ecologique par session/releve ----
mat_session_espece_AM = func_matrice_especes_par_session(df_spe_corr6_AM, 
                                                         ref_spe = cd_nom, 
                                                         ref_session = session_id,
                                                         ref_abond_spe = abond_spe,
                                                         only_60spe = T,
                                                         ref_list_florilege = taxon_liste_florilege,
                                                         method = "abondance")

df_indices_diversite = func_indices_div_taxo_mat(mat_session_espece_AM)

# 6. SORTIE FINALE ----
# Enleve les sessions sans aucune espece renseignee
df_spe_corr = df_spe_corr6_AM %>% 
  filter(abond_spe != 0) 
# Enleves les dataframes devenus inutiles
rm(cd_nom_florilege, df_spe_corr1, df_spe_corr2, df_spe_corr3, quadrat_cols, df_spe_corr4, df_spe_corr5_AM, df_spe_corr6_AM, df_taxref18, df_taxref18_red)

## 6.1 Alternative ----

# Choix de ne pas inclure certaines especes comme faisant partie de la liste Florileges (ex : Vicia sativa pas equivalent de Vicia segetalis).
if(F){
  df_spe_corr4_GS = df_spe_corr4 %>%
    mutate(cd_nom = case_when(
      str_detect(string = taxon, pattern = "Vicia sativa") ~ "129298",
      str_detect(string = taxon, pattern = "Vicia angustifolia") ~ "129109",
      str_detect(string = taxon, pattern = "Centaurea nigra") ~ "89653",
      TRUE ~ cd_nom
    ),
    taxon_liste_florilege = case_when(
      str_detect(string = taxon, pattern = "Vicia sativa") ~ 0,
      str_detect(string = taxon, pattern = "Vicia angustifolia") ~ 0,
      str_detect(string = taxon, pattern = "Centaurea nigra") ~ 0,
      TRUE ~ taxon_liste_florilege
    ),
    taxon_min = case_when(
      str_detect(string = taxon, pattern = "Vicia sativa") ~ "Vicia sativa",
      str_detect(string = taxon, pattern = "Vicia angustifolia") ~ "Vicia angustifolia",
      str_detect(string = taxon, pattern = "Centaurea nigra") ~ "Centaurea nigra",
      TRUE ~ taxon_min
    ))
  # Supprime les redondances introduite par changement de noms
  df_spe_corr5_GS = func_fusion_especes_redond(df_spe_corr4_GS)
  # Calcul de l'abondance totale de chaque espece par sessions
  df_spe_corr6_GS = func_abond_spe(df_spe_corr5_GS)
  # Calcul de la matrice d'abondance d'especes par session
  mat_session_espece_GS = func_matrice_especes_par_session(df_spe_corr6_GS,
                                                           ref_spe = cd_nom,
                                                           ref_session = session_id,
                                                           ref_abond_spe = abond_spe,
                                                           only_60spe = T,
                                                           ref_list_florilege = taxon_liste_florilege,
                                                           method = "abondance")
  # Calcul des indices ecologiques
  df_indices_diversite_GS = func_indices_div_taxo_mat(mat_session_espece_GS)
  # Enleve les sessions sans aucune especes renseignees
  df_spe_corr_GS = df_spe_corr6_GS %>%
    filter(abond_spe != 0)
  # Enleve les dataframe devenus inutiles
  rm(df_spe_corr4_GS, df_spe_corr5_GS, df_spe_corr6_GS)
}


