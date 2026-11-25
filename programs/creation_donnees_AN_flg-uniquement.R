try(dir.create(tempdir())) 

source(here::here("programs","libraries.R"))
source(here("programs/corrections_flore-V2.R"))
source(here("programs","filtres_gestion_NAper-V2.R")) 
source(here("programs/data_paysage.R")) 

#### 0. Correction base trait ####

df_spe_traits = read_excel(here("data/rdata/data_flore","SpeciesTrait2024.xlsx"))
# Absence de donnees pour une plante de la liste florileges
df_spe_traits = df_spe_traits %>% 
  mutate(flw_early = ifelse(CD_ESP == "Groupe1", 5, flw_early),
         flw_late = ifelse(CD_ESP == "Groupe1", 7, flw_late),
         flw_long = ifelse(CD_ESP == "Groupe1", 3, flw_long)) %>% 
  mutate(flw_early = ifelse(CD_ESP == "88489", 4, flw_early),
         flw_late = ifelse(CD_ESP == "88489", 7, flw_late),
         flw_long = ifelse(CD_ESP == "88489", 4, flw_long)) %>% 
  mutate(Rang = as.factor(Rang),
         ListeFlorilege = as.factor(ListeFlorilege),
         HABITAT = as.factor(ifelse(HABITAT == "NA", NA, HABITAT)),
         Nitrophilie = as.integer(ifelse(Nitrophilie == "NA", NA, Nitrophilie)),
         Vivace = as.factor(ifelse(Vivace == "NA", NA, Vivace)),
         BioticVector = as.factor(ifelse(BioticVector == "NA", NA, BioticVector)),
         flw_early = as.integer(ifelse(flw_early == "NA", NA, flw_early)),
         flw_late = as.integer(ifelse(flw_late == "NA", NA, flw_late)),
         flw_long = as.integer(ifelse(flw_long == "NA", NA, flw_long)),
         LRN = as.factor(LRN),
         PN = as.factor(ifelse(PN == "NA", NA, PN))) %>% 
  distinct(CD_ESP, .keep_all = T)

##### 0.2 Ajout des CSR ####
df_CSR_flg = read.csv2(here("data/rdata/data_flore/CSR-especes-florileges.csv")) %>% 
  dplyr::select(-spe_nom,-X)

df_spe_traits = df_spe_traits %>% 
  left_join(df_CSR_flg, by = c("CD_ESP" = "cd_ref"))

rm(df_CSR_flg)

#### 1. Florileges ####

##### 1.1 Transformation de départ #####
df_Flg_sessions = df_corr_final_restr %>% 
  filter(nbNA == 0) %>% # Enleve les NA
  mutate(session_id = as.character(session_id), # Transforme les identifiants en string
         site_id = as.character(site_id)) %>% 
  group_by(site_id) %>%  # Recupere le nombre de participation
  mutate(nb_year = n_distinct(year)) %>% 
  ungroup() %>% 
  dplyr::select(-session_date,-site_geometry,-surface,-frequentation,-pression_pat,-duree_pat,-ModeGestionP,-ModeGestion_restr)


##### 1.2 Changement variables de  gestion #####
df_Flg_sessions = df_Flg_sessions %>% 
  filter(!(fauche != "PF" & paturage_cat == "PAT")) %>% # Enleve les gestions mixtes fauche/paturage
  mutate(fauche_type = case_when( # Variable globale avec soit fauche, soit paturage soit pas de gestion
    paturage_cat == "PAT" ~ "PAT",
    fauche == "PF" ~ "PF",
    fauche == "FB" | fauche == "FC" ~ "F"
  ),
  fauche_nombre = frequence_fauches, # Rien a changer
  fauche_periode = case_when( # Garde uniquement la periode de la premiere fauche
    periodes_fauches == "PF" ~ "PF",
    periodes_fauches == "T" ~ "T",
    periodes_fauches == "E" | periodes_fauches == "ET" ~ "E",
    TRUE ~ "P"
  ), 
  fauche_residus = exportation_residus, # Rien a changer
  fauche_type_all = case_when( # Change les noms de certaines modalites
    paturage_cat == "PAT" ~ "PAT", # Avant PAT considere comme PF
    TRUE ~ fauche
  ))

df_Flg_sessions = df_Flg_sessions %>%  # Met tout en facteurs avec moins intense en reference
  mutate(fauche_type = factor(fauche_type, levels = c("PF","PAT","F")),
         fauche_periode = factor(fauche_periode, levels = c("PF","T","E","P")),
         fauche_nombre = factor(fauche_nombre, levels = c("PF","E1","E2","P2")),
         fauche_residus = factor(fauche_residus, levels = c("NEx","Ex","PF")),
         fauche_type_all = factor(fauche_type_all, levels = c("PF","PAT","FC","FB"))) %>% 
  dplyr::select(-frequence_fauches,-periodes_fauches,-exportation_residus,-fauche,-paturages,-paturage_cat,-nbNA)


##### 1.3 Calcul des ISG #####
df_Flg_sessions = df_Flg_sessions %>% 
  mutate(ISG = paste(fauche_type_all, fauche_nombre, fauche_periode, fauche_residus, sep = "_")) %>% 
  mutate(ISG = case_when(
    ISG == "PAT_PF_PF_PF" ~ "PAT",
    ISG == "PF_PF_PF_PF" ~ "PF",
    TRUE ~ ISG
  )) %>% 
  group_by(ISG) %>% 
  mutate(nb_ISG = n()) %>% 
  ungroup()

##### 1.4 Ajout des indices quantitatifs #####
df_Flg_sessions = df_Flg_sessions %>%
  left_join(df_indices_diversite_AM, by = "session_id")
 
##### 1.5 Ajout du paysage #####
df_Flg_sessions = df_Flg_sessions %>%
  left_join(df_lndscp_osoQGIS_wide_500m, by = "site_id")

##### 1.6 Calcul des traits ####
df_Flg_spe = df_spe_corr_AM %>% # Ne garde que les sessions non exlcues
  filter(session_id %in% df_Flg_sessions$session_id)

###### 1.6.1 Uniquement florileges ####

df_Flg_spe_traits = df_Flg_spe %>% 
  left_join(df_spe_traits %>% dplyr::select(-Rang,-ListeFlorilege), by = c("cd_nom" = "CD_ESP"))

df_CWM_60_Flg <- df_Flg_spe_traits %>% 
  filter(taxon_liste_florilege == 1  & abond_spe > 0)  %>%
  mutate(session_id = as.character(session_id)) %>% 
  mutate(
    type_prairie = case_when(
      HABITAT == "prairie" ~ 1,
      HABITAT %in% c("friche", "gazon") ~ 0,
      TRUE ~ NA_real_
    )
  ) %>%
  group_by(session_id) %>%
  summarise(
    total_abond = sum(abond_spe, na.rm = TRUE),
    
    # Abondance totale par CSR (hors NA car manque 5 sp Flg)
    abond_CSRR = sum(abond_spe[!is.na(CSR_R)], na.rm = TRUE),
    abond_CSRS= sum(abond_spe[!is.na(CSR_S)], na.rm = TRUE),
    abond_CSRC = sum(abond_spe[!is.na(CSR_C)], na.rm = TRUE),
    
    # Proportions pondérées (traits binaires)
    prop_ent_m = sum((as.numeric(BioticVector)-1) * abond_spe, na.rm = TRUE) / total_abond,
    prop_viv_m = sum((as.numeric(Vivace)-1) * abond_spe, na.rm = TRUE) / total_abond,
    prop_prai_m = sum(type_prairie * abond_spe, na.rm = TRUE) / total_abond,
    
    # Community Weighted Means (traits numériques)
    cwm_nitro_m   = sum(Nitrophilie * abond_spe, na.rm = TRUE) / total_abond,
    cwm_flwlong_m = sum(flw_long * abond_spe, na.rm = TRUE) / total_abond,
    cwm_flwearl_m = sum(flw_early * abond_spe, na.rm = TRUE) / total_abond,
    cwm_flwlate_m = sum(flw_late * abond_spe, na.rm = TRUE) / total_abond,
    cwm_CSR_R = sum(CSR_R * abond_spe, na.rm = TRUE) / abond_CSRR,
    cwm_CSR_S = sum(CSR_S * abond_spe, na.rm = TRUE) / abond_CSRS,
    cwm_CSR_C = sum(CSR_C * abond_spe, na.rm = TRUE) / abond_CSRC,
    
    # # Écarts-types (non pondérés ici, à adapter si nécessaire)
    # prop_ent_sd   = sd(as.numeric(BioticVector), na.rm = TRUE),
    # prop_viv_sd   = sd(as.numeric(Vivace), na.rm = TRUE),
    # prop_prai_sd  = sd(type_prairie, na.rm = TRUE),
    # cwm_nitro_sd  = sd(Nitrophilie, na.rm = TRUE),
    # cwm_flwlong_sd = sd(flw_long, na.rm = TRUE),
    # cwm_flwearl_sd = sd(flw_early, na.rm = TRUE),
    # cwm_flwlate_sd = sd(flw_late, na.rm = TRUE),
    
    # Comptes d'abondance des espèces 0 et 1
    abond_ent_0  = sum(abond_spe[as.numeric(BioticVector) == 1], na.rm = TRUE),  # 0 = as.numeric() - 1 = 0
    abond_ent_1  = sum(abond_spe[as.numeric(BioticVector) == 2], na.rm = TRUE),  # 1 = as.numeric() - 1 = 1
    
    abond_viv_0  = sum(abond_spe[as.numeric(Vivace) == 1], na.rm = TRUE),
    abond_viv_1  = sum(abond_spe[as.numeric(Vivace) == 2], na.rm = TRUE),
    
    abond_prai_0 = sum(abond_spe[type_prairie == 0], na.rm = TRUE),
    abond_prai_1 = sum(abond_spe[type_prairie == 1], na.rm = TRUE)
  )

###### 1.6.2 Toutes les especes ####

df_CWM_all_Flg <- df_Flg_spe_traits %>% 
  filter(rangminESP == "ES" & abond_spe > 0) %>%
  mutate(session_id = as.character(session_id)) %>% 
  mutate(
    type_prairie = case_when(
      HABITAT == "prairie" ~ 1,
      HABITAT %in% c("friche", "gazon") ~ 0,
      TRUE ~ NA_real_
    )
  ) %>%
  group_by(session_id) %>%
  summarise(
    # Abondance totale par trait (hors NA)
    abond_ent = sum(abond_spe[!is.na(BioticVector)], na.rm = TRUE),
    abond_viv = sum(abond_spe[!is.na(Vivace)], na.rm = TRUE),
    abond_prai = sum(abond_spe[!is.na(type_prairie)], na.rm = TRUE),
    abond_nitro = sum(abond_spe[!is.na(Nitrophilie)], na.rm = TRUE),
    abond_flwlong = sum(abond_spe[!is.na(flw_long)], na.rm = TRUE),
    abond_flwearl = sum(abond_spe[!is.na(flw_early)], na.rm = TRUE),
    abond_flwlate = sum(abond_spe[!is.na(flw_late)], na.rm = TRUE),
    
    # Abondance totale par CSR (hors NA car manque 5 sp Flg)
    abond_CSRR = sum(abond_spe[!is.na(CSR_R)], na.rm = TRUE),
    abond_CSRS= sum(abond_spe[!is.na(CSR_S)], na.rm = TRUE),
    abond_CSRC = sum(abond_spe[!is.na(CSR_C)], na.rm = TRUE),
    
    # Moyennes pondérées (excluant les NA)
    prop_ent_m = sum((as.numeric(BioticVector) - 1) * abond_spe, na.rm = TRUE) / abond_ent,
    prop_viv_m = sum((as.numeric(Vivace) - 1) * abond_spe, na.rm = TRUE) / abond_viv,
    prop_prai_m = sum(type_prairie * abond_spe, na.rm = TRUE) / abond_prai,
    
    cwm_nitro_m   = sum(Nitrophilie * abond_spe, na.rm = TRUE) / abond_nitro,
    cwm_flwlong_m = sum(flw_long * abond_spe, na.rm = TRUE) / abond_flwlong,
    cwm_flwearl_m = sum(flw_early * abond_spe, na.rm = TRUE) / abond_flwearl,
    cwm_flwlate_m = sum(flw_late * abond_spe, na.rm = TRUE) / abond_flwlate,
    
    cwm_CSR_R = sum(CSR_R * abond_spe, na.rm = TRUE) / abond_CSRR,
    cwm_CSR_S = sum(CSR_S * abond_spe, na.rm = TRUE) / abond_CSRS,
    cwm_CSR_C = sum(CSR_C * abond_spe, na.rm = TRUE) / abond_CSRC,
    # # Écarts-types non pondérés (comme indicateurs de variabilité brute)
    # prop_ent_sd   = sd(as.numeric(BioticVector), na.rm = TRUE),
    # prop_viv_sd   = sd(as.numeric(Vivace), na.rm = TRUE),
    # prop_prai_sd  = sd(type_prairie, na.rm = TRUE),
    # cwm_nitro_sd  = sd(Nitrophilie, na.rm = TRUE),
    # cwm_flwlong_sd = sd(flw_long, na.rm = TRUE),
    # cwm_flwearl_sd = sd(flw_early, na.rm = TRUE),
    # cwm_flwlate_sd = sd(flw_late, na.rm = TRUE),
    
    # Comptes d'abondance des espèces 0 et 1
    abond_ent_0  = sum(abond_spe[as.numeric(BioticVector) == 1], na.rm = TRUE),  # 0 = as.numeric() - 1 = 0
    abond_ent_1  = sum(abond_spe[as.numeric(BioticVector) == 2], na.rm = TRUE),  # 1 = as.numeric() - 1 = 1
    
    abond_viv_0  = sum(abond_spe[as.numeric(Vivace) == 1], na.rm = TRUE),
    abond_viv_1  = sum(abond_spe[as.numeric(Vivace) == 2], na.rm = TRUE),
    
    abond_prai_0 = sum(abond_spe[type_prairie == 0], na.rm = TRUE),
    abond_prai_1 = sum(abond_spe[type_prairie == 1], na.rm = TRUE)
  )


##### 1.7 Construction des df finaux ####

###### 1.7.1 Df indices + traits des 60 ####

df_Flg_AN_60 = df_Flg_sessions %>% 
  left_join(df_CWM_60_Flg, by = "session_id") %>% 
  mutate(programme = "Florileges")

###### 1.7.2 Df indices + traits de toutes ####

df_Flg_AN_All = df_Flg_sessions %>% 
  left_join(df_CWM_all_Flg, by = "session_id") %>% 
  mutate(programme = "Florileges")

###### 1.7.3 Matrice 60 especes par session ####

mat_Flg_60spe = as_tibble(mat_session_espece_AM,rownames = "session_id") %>% 
  filter(session_id %in% df_Flg_sessions$session_id)


#### 2. Creation des tables ####

# Si le dossier n'existe pas encore, le creer
if(!dir.exists("./data/rdata/data_analyse")) dir.create("./data/rdata/data_analyse")

# write_csv2(df_Flg_AN_60,here("data/rdata/data_analyse","df_analyse_Flg_60_traits.csv"))
# write_csv2(df_Flg_AN_All,here("data/rdata/data_analyse","df_analyse_Flg_all_traits.csv"))
# write_csv2(mat_Flg_60spe,here("data/rdata/data_analyse","matrice_spe_par_session_Flg.csv"))

rm(list = setdiff(ls(), c("df_Flg_AN_60","df_Flg_AN_All", "mat_Flg_60spe")))


