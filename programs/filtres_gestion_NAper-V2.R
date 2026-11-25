#### 0. IMPORTATION MODULES ET DONNEES ####
is.spatial = T # pour charger les packages qui gere les donnees spatiales
test_graph = exists("show_graph")
test_table = exists("show_tables")

source(here::here("programs","libraries.R"))
if(!exists("df_florilege_ssm")){source(here("programs","data_recovery.R"))} # recupere les donnees si elles n'ont pas deja ete extraites
source(here("programs","mise_en_forme-V3.R")) # pour mettre en forme les variables
source(here("functions","functions_positions_std_V1.1.R")) # pour partie 7 pour corriger les donnees de position
if(test_graph){source(here("functions","functions_graph.R"))} # uniquement si utilise test graphiques



# Donnees historiques pour corriger
df_historique = read_excel(here("data/rdata/data_florileges/SiteYearGestion20250330.xlsx"))
df_historique = df_historique %>%
  filter(Year >= 2014)


# PALETTES UTILISEEs
if(test_graph){
  source(here("programs","palettes_gestion-V2.R"))
}

# FORMATAGE DES DONNEES
df_gest <- mise_en_forme_variables(df_florilege_ssm)

#### 1. CORRECTION - EXPORT RESIDUS  ####
# RECUPERE INFOS EXPORT AUDREY
corr_export_res = df_historique %>% 
  dplyr::select(id_releve,ExportationResidus)

df_gest = df_gest %>% 
  left_join(corr_export_res, by = c("session_id"= "id_releve" ))
df_gest = df_gest %>% 
  mutate(diff_export = paste(exportation_residus,ExportationResidus, sep = "_"))

# DIFFERENCE JEU DE DONNEES MOZAIC ET HISTORIQUE
if(test_graph){
  barplot_var_temps(df_gest,var = diff_export,time = year,nom_x = "Annees",nom_fill = "" )
  plot_pie_1var(df_gest,diff_export)
}

# CAS OU INFOS SUPPLEMENTAIRES DANS JEU DE DONNEES D'AUDREY
if (test_table) {
  df_gest %>% 
    filter(diff_export == "NSP_Non" | diff_export == "NSP_Oui") %>%  View() # Rencontre 4 cas -> 1 avec que des NSP, autres cas pas entirement complet, a verifier avec Audrey
  df_gest %>% 
    filter(diff_export == "NEx_Oui" & year > 2019) %>%  View()  # verifie pas de cas apres 2019
}

# MODIFIE INFOS DANS NOTRE JEU DE DONNEES
df_gest_corrExp = df_gest %>%
  mutate(exportation_residus = case_when(
    diff_export == "NEx_Oui" ~ "Ex",
    TRUE ~ exportation_residus
  ))

df_gest_corrExp = df_gest_corrExp %>% 
  dplyr::select(-ExportationResidus,-diff_export)
df_gest_corrExp = df_gest_corrExp %>% 
  mutate(exportation_residus = factor(exportation_residus, levels = c("NEx","Ex","NSP")))

#### 2. FORMATAGE GESTION ####

##### 2.1 FAUCHE #####
table_filtre_faucheNAper <- read_excel(here("data/rdata/tables_filtres/","filtre_categoriel_fauche-ou-pas.xlsx"))

###### 2.1.1 Creation des categories F ou PF pour toutes les variables ######
df_gest2 = df_gest_corrExp %>% 
  mutate(TF_cat = case_when(
    fauche == "PF" ~ "PF",
    fauche == "FB" | fauche == "FC" ~ "F",
    fauche == "NSP" | is.na(fauche) ~ "NANSP",
    TRUE ~ "PRB"
  ),
  Per_cat = case_when(
    periodes_fauches == "NSP" | periodes_fauches == "PF"  ~ "NANSP",
    periodes_fauches %in% list("P","E","T","PE","PT","ET","PET") ~ "F",
    TRUE ~ "PRB"
  ),
  Freq_cat = case_when(
    frequence_fauches == "M1" ~ "PF",
    frequence_fauches == "NSP" | is.na(frequence_fauches) ~ "NANSP",
    frequence_fauches %in% list("E1","E2","P2") ~ "F",
    TRUE ~ "PRB"
  ),
  Exp_cat = case_when(
    exportation_residus == "NEx" ~ "NE",
    exportation_residus == "Ex" ~ "E",
    exportation_residus == "NSP" | is.na(exportation_residus) ~ "NANSP",
    TRUE ~ "PRB"
  ))

df_gest2 = df_gest2 %>% 
  mutate(
    TF_cat = factor(TF_cat, levels = c("PF","F","NANSP","PRB")),
    Per_cat = factor(Per_cat, levels = c("F","NANSP","PRB")),
    Freq_cat = factor(Freq_cat, levels = c("PF","F","NANSP","PRB")),
    Exp_cat = factor(Exp_cat, levels = c("NE","E","NANSP","PRB"))
  )

# Verification bien marche
if(test_table){
  summary(as.factor(df_gest2$TF_cat))
  summary(as.factor(df_gest$fauche))
  summary(as.factor(df_gest2$Freq_cat))
  summary(as.factor(df_gest$frequence_fauches))
  summary(as.factor(df_gest2$Per_cat))
  summary(as.factor(df_gest$periodes_fauches))
  summary(as.factor(df_gest2$Exp_cat))
  summary(as.factor(df_gest$exportation_residus))
}

# Regarde les donnees problematique (notamment -> periode NSP-P et NSP-T)
if(test_table){
  df_gest2 %>% 
    filter(Per_cat == "PRB") %>%  View()
}

# CORRECTION OU EXCLUSION DES DONNEES MAL RENSEIGNEES
if(FALSE) # Soit enleve les donnees bizarre
  {df_gest2 = df_gest2 %>%
    filter(Per_cat != "PRB")
  }else # Soit les corrige a la main 
      { df_gest2 = df_gest2 %>% 
        mutate(periodes_fauches = case_when(
          session_id == 26206 ~ 'P', # a la place NSPP
          TRUE ~ periodes_fauches),
          Per_cat = case_when(
            session_id == 26206 ~ 'F',
            TRUE ~ Per_cat)) 
      
      df_gest2 = df_gest2 %>% 
        mutate(periodes_fauches = case_when(
          session_id == 22944 ~ 'NSP', # a la place NSPT
          TRUE ~ periodes_fauches),
          Per_cat = case_when(
            session_id == 22944 ~ 'NANSP',
            TRUE ~ Per_cat)) 
}


###### 2.1.2 Application du filtre categoriel ######
df_gest2 = df_gest2 %>% 
  left_join(table_filtre_faucheNAper, by = c("TF_cat" = "typeF_cat", "Freq_cat" = "freq_cat", "Per_cat" = "per_cat", "Exp_cat" = "exp_cat"))

# Observe la distribution des differentes categories
if(test_graph){
  df_gest2 = df_gest2 %>% 
    mutate(num = as.factor(num))
  df_gest2 = df_gest2 %>% 
    mutate(numOK = paste0(num,OK))
  plot_pie_1var(df_gest2,var = OK,pct = T, vect_col = pal_compatibilite)
  plot_pie_1var(df_gest2,var = num,pct = T)
  plot_pie_1var(df_gest2,var = numOK,pct = T)
  
  cat("Nombre de categories :",length(unique(df_gest2$num)),"/",nrow(table_filtre_faucheNAper))
}

###### 2.1.3 Transformation des donnees frequence/periode si fauche averee######
df_gest2 = df_gest2 %>% 
  mutate(Freq_catinterne = case_when(
    (Fr_corr == "OK" & Per_corr == "OK") & frequence_fauches == "E1" ~ 1,
    (Fr_corr == "OK" & Per_corr == "OK") & frequence_fauches == "E2" ~ 2,
    (Fr_corr == "OK" & Per_corr == "OK") & frequence_fauches == "P2" ~ 3,
    TRUE ~ NA),
    Per_catinterne = case_when(
      (Fr_corr == "OK" & Per_corr == "OK") & periodes_fauches %in% list("P","E","T") ~ 1,
      (Fr_corr == "OK" & Per_corr == "OK") & periodes_fauches %in% list("PE","PT","ET") ~ 2,
      (Fr_corr == "OK" & Per_corr == "OK") & periodes_fauches == "PET" ~ 3,
      TRUE ~ NA
    )
  )

###### 2.1.4 Application du filtre sur la compatibilite frequence/periode ######      
df_gest2 = df_gest2 %>% 
  mutate(comp_PerFr = case_when(
    Freq_catinterne >= Per_catinterne ~ "Oui",
    Freq_catinterne < Per_catinterne ~ "Non",
    TRUE ~ NA_character_),
    comp_globale = paste(OK,comp_PerFr,sep= "_")
  )

# Visualisation des donnees de compatibilite periode/frequence
if(test_graph){
  plot_pie_1var(df_gest2,var = comp_PerFr,pct = T)
  plot_pie_1var(df_gest2,var = comp_globale,pct = T)
  plot_pie_1var(df_gest2,var = fauche ,pct = T) 
  plot_pie_1var(df_gest2 %>% filter(comp_globale == "Non_NA"),var = fauche ,pct = T) + labs(title = "Var fauche sur les donnees incompatibles") 
}
# Donnees incompatibles sur la frequence/periode
if(test_table){
  df_gest2 %>% filter(comp_globale == "Non_NA") %>%  View()
  df_gest2 %>% filter(comp_globale == "Oui_Non") %>%  View()
}

###### 2.1.5 Creation des nouvelles variables de fauche a utiliser ######
df_gest2 = df_gest2 %>% 
  mutate(fauche_corr = case_when(
    (OK == "Oui" | OK == "Bof") & comp_globale != "Oui_Non" & TF_corr == "OK" ~ fauche,
    (OK == "Oui" | OK == "Bof") & TF_corr == "NA" ~ NA,
    TRUE ~ "EXCLURE"
  ),
  frequence_fauches_corr = case_when(
    (OK == "Oui" | OK == "Bof") & comp_globale != "Oui_Non" & Fr_corr == "OK" ~ frequence_fauches,
    (OK == "Oui" | OK == "Bof") & Fr_corr == "PF" ~ "PF",
    (OK == "Oui" | OK == "Bof") & Fr_corr == "NA" ~ NA,
    TRUE ~ "EXCLURE"
  ),
  periodes_fauches_corr = case_when(
    (OK == "Oui" | OK == "Bof") & comp_globale != "Oui_Non" & Per_corr == "OK" ~ periodes_fauches,
    (OK == "Oui" | OK == "Bof") & Per_corr == "PF" ~ "PF",
    (OK == "Oui" | OK == "Bof") & Per_corr == "NA" ~ NA,
    TRUE ~ "EXCLURE"
  ),
  exportation_residus_corr = case_when(
    (OK == "Oui" | OK == "Bof") & comp_globale != "Oui_Non" & Exp_corr == "OK" ~ exportation_residus,
    (OK == "Oui" | OK == "Bof") & Exp_corr == "PF" ~ "PF",
    (OK == "Oui" | OK == "Bof") & Exp_corr == "NA" ~ NA,
    TRUE ~ "EXCLURE"
  ) 
  )

df_gest2 = df_gest2 %>% 
  mutate(fauche_corr = factor(fauche_corr, levels = c('PF',"FB","FC","EXCLURE")),
         periodes_fauches_corr = factor(periodes_fauches_corr, levels = 
                                          c("PF","P","E","T","PE","PT","ET","PET","EXCLURE")),
         frequence_fauches_corr = factor(frequence_fauches_corr, levels = c("PF","E1","E2","P2","EXCLURE")),
         exportation_residus_corr = factor(exportation_residus_corr, levels = c("PF","NEx","Ex","EXCLURE")))

# Verifie coherence avant/apres application du filtre
if(test_table){
  summary(as.factor(df_gest2$fauche))
  summary(as.factor(df_gest2$fauche_corr))
  
  summary(as.factor(df_gest2$periodes_fauches))
  summary(as.factor(df_gest2$periodes_fauches_corr))
  
  summary(as.factor(df_gest2$frequence_fauches))
  summary(as.factor(df_gest2$frequence_fauches_corr))
  
  summary(as.factor(df_gest2$exportation_residus))
  summary(as.factor(df_gest2$exportation_residus_corr))
}


###### 2.1.6 Variable recapitulative de la fauche ######

if(test_table){
  df_gest2 %>%
    group_by(num,OK,TF_cat,Freq_cat,Per_cat,Exp_cat) %>%
    summarise(nombre = n()) %>% View()
  
  df_gest2 %>%
    group_by(num,OK,TF_corr,Fr_corr,Per_corr,Exp_corr) %>%
    summarise(nombre = n()) %>% View()}

# Creation variable recapitulative ModeGestion (sans paturage)
df_gest2 = df_gest2 %>% 
  mutate(ModeGestion = paste(fauche_corr,frequence_fauches_corr,periodes_fauches_corr,exportation_residus_corr, sep = "_"))

df_gest2 = df_gest2 %>% 
  mutate(ModeGestion = ifelse(ModeGestion == "PF_PF_PF_PF", "PF", ModeGestion))

# Nombre de donnees de fauche manquantes 
df_gest2 = df_gest2 %>% 
  mutate(nbNA = rowSums(is.na(across(c(fauche_corr, frequence_fauches_corr, periodes_fauches_corr, exportation_residus_corr)))))

# Visualisation des tables selon le nombre de donnees manquantes
if(test_table){
  df_gest2 %>% 
    group_by(nbNA) %>%
    summarise(nombre = n()) %>% View()
  summary(as.factor(df_gest2$ModeGestion))
  
  df_gest2 %>% 
    group_by(ModeGestion) %>%
    summarise(nombre = n()) %>% View()
  
  df_gest2 %>% 
    group_by(ModeGestion) %>% 
    summarise(nombre = n()) %>% nrow()
  
  df_gest2 %>% 
    filter(nbNA <=1) %>% 
    group_by(ModeGestion) %>% 
    summarise(nombre = n()) %>% nrow()
  
  df_gest2 %>% 
    filter(nbNA ==0) %>% 
    group_by(ModeGestion) %>% 
    summarise(nombre = n()) %>% View() 
}

# Visualisation Mode de Gestion selon le nombre de donnees manquantes
if(test_graph){
  plot_pie_1var(df_gest2,ModeGestion,pct=T) + labs(title = "Mode de gestion sur l'ensemble de donnees")
  plot_pie_1var(df_gest2 %>%  filter(nbNA ==0) ,ModeGestion,pct=T) + labs(title = "Mode de gestion uniquement sur les donnees de fauche completes")
}

# Visualisation de variables avant correction
if(test_graph){
  g1 = plot_pie_1var(df_gest,fauche,pct=T,abs=T,vect_col = pal_fauche)
  g2 = plot_pie_1var(df_gest,periodes_fauches,pct=T,pal_periode_fauche)
  g3 = plot_pie_1var(df_gest,frequence_fauches,pct=T,vect_col = pal_frequence_fauche)
  g4 = plot_pie_1var(df_gest_corrExp,exportation_residus,pct=T,vect_col = pal_export_residus)
  plot_grid(g1,g2,g3,g4, nrow = 2)
}

# Visualisation de variables corrigees
if(test_graph){
  g1c = plot_pie_1var(df_gest2,fauche_corr,pct=T,abs=T,vect_col = pal_fauche_corr)
  g2c = plot_pie_1var(df_gest2,periodes_fauches_corr,pct=T,pal_periode_fauche_corr)
  g3c = plot_pie_1var(df_gest2,frequence_fauches_corr,pct=T,vect_col = pal_frequence_fauche_corr)
  g4c = plot_pie_1var(df_gest2,exportation_residus_corr,pct=T,vect_col = pal_export_residus_corr)
  plot_grid(g1c,g2c,g3c,g4c, nrow = 2)
}

# Visualisation de variables corrigees sans aucun NA
if(test_graph){
  g1cnoNA = plot_pie_1var(df_gest2 %>% filter(nbNA == 0),fauche_corr,pct=T,abs=T,vect_col = pal_fauche_corr)
  g2cnoNA = plot_pie_1var(df_gest2 %>% filter(nbNA == 0),periodes_fauches_corr,pct=T,pal_periode_fauche_corr)
  g3cnoNA = plot_pie_1var(df_gest2 %>% filter(nbNA == 0),frequence_fauches_corr,pct=T,vect_col = pal_frequence_fauche_corr)
  g4cnoNA = plot_pie_1var(df_gest2 %>% filter(nbNA == 0),exportation_residus_corr,pct=T,vect_col = pal_export_residus_corr)
  plot_grid(g1cnoNA,g2cnoNA,g3cnoNA,g4cnoNA, nrow = 2)
}


##### 2.2. PATURAGE #####
table_filtre_paturage <- read_excel(here("data/rdata/tables_filtres","filtre_categoriel_pat-ou-pas.xlsx"))
###### 2.2.1 Creation des categories NP/P/NA ######
df_gest3 = df_gest2 %>% 
  mutate(paturages_cat = case_when(
    paturages_cat == "NoPAT" ~ "NP",
    paturages_cat == "PAT" ~ "P",
    paturages_cat == "NSP" | is.na(paturages_cat) ~ "NANSP",
    TRUE ~ "PRB"
  ),
  duree_annuelle_paturage_catpat = case_when(
    is.na(duree_annuelle_paturage) ~ "NA",
    duree_annuelle_paturage == 0  ~ "NP",
    duree_annuelle_paturage > 0 ~ "P",
    TRUE ~ "PRB"
  ),
  pression_paturage_catpat = case_when(
    is.na(pression_paturage) ~ "NA",
    pression_paturage == 0 ~ "NP",
    pression_paturage > 0 ~ "P",
    TRUE ~ "PRB"
  )
  )

if ("PRB" %in% c(df_gest3$paturages_cat,df_gest3$duree_annuelle_paturage_catpat,df_gest3$pression_paturage_catpat)){
  warning("\nATTENTION VALEUR DE PATURAGE NON ATTENDU\n")
}

###### 2.2.2 Application du filtre categoriel ######
df_gest3 = df_gest3 %>% 
  left_join(table_filtre_paturage, by = c("paturages_cat" = "paturage_cat" , "duree_annuelle_paturage_catpat" = "duree_catpat" , "pression_paturage_catpat" = "pression_catpat")) %>% 
  rename(pression_catpat = "pression_paturage_catpat",
         duree_catpat="duree_annuelle_paturage_catpat")


# Observe la distribution des differentes categories de paturage
if(test_graph){
  df_gest3 = df_gest3 %>% 
    mutate(num_pat = as.factor(num_pat))
  df_gest3 = df_gest3 %>% 
    mutate(numOK_pat = paste0(num_pat,OK_pat))
  plot_pie_1var(df_gest3,var = OK_pat,pct = T, vect_col = pal_compatibilite)
  plot_pie_1var(df_gest3,var = num_pat,pct = T)
  plot_pie_1var(df_gest3,var = numOK_pat,pct = T)
  
  cat("Nombre de categories :",length(unique(df_gest3$num_pat)),"/",nrow(table_filtre_paturage))
}

# Regarde les donnees problematiques de paturage
if(test_table){
  df_gest3 %>%  
    filter(OK_pat == "Non") %>%  View()
  df_gest3 %>%
    group_by(num_pat,OK_pat,paturages_cat,duree_catpat,pression_catpat) %>%
    summarise(nombre = n()) %>% View()
  
  # print(df_gest3 %>%
  #         group_by(num_pat,OK_pat,paturages_cat,duree_catpat,pression_catpat) %>%
  #         summarise(nombre = n()), n =15)
  
  # Paturage avec donnees manquantes
  df_gest3 %>%
    filter(num_pat %in% list(7,9,3,10,4,5)) %>%  View()
  # Non pature avec donnees paturage pour duree ou pression
  df_gest3 %>%
    filter(num_pat %in% list(21,25)) %>% View()
}

###### 2.2.3 Creation des nouvelles variables de paturage ######
df_gest3 = df_gest3 %>% 
  mutate(paturages_corr = case_when(
    (OK_pat == "Oui") & pat_corr == "OK" ~ paturages,
    (OK_pat == "Oui" | OK_pat == "Bof") & pat_corr == "NP" ~ "NoPAT",
    (OK_pat == "Bof") & pat_corr == "NA" ~ NA,
    TRUE ~ "EXCLURE"
  ),
  paturage_cat_corr = case_when(
    (OK_pat == "Oui") & pat_corr == "OK" ~ "PAT",
    (OK_pat == "Oui" | OK_pat == "Bof") & pat_corr == "NP" ~ "NoPAT",
    (OK_pat == "Bof") & pat_corr == "NA" ~ NA,
    TRUE ~ "EXCLURE"
  ),
  duree_pat_corr = case_when(
    (OK_pat == "Oui" ) & duree_corr == "OK" ~ as.character(duree_annuelle_paturage),
    (OK_pat == "Oui" | OK_pat == "Bof") & duree_corr == "NP" ~ "NoPAT",
    (OK_pat == "Bof") & duree_corr == "NA" ~ NA,
    TRUE ~ "EXCLURE"
  ),
  pression_pat_corr = case_when(
    (OK_pat == "Oui" ) & pression_corr == "OK" ~ as.character(pression_paturage),
    (OK_pat == "Oui" | OK_pat == "Bof") & pression_corr == "NP" ~ "NoPAT",
    (OK_pat == "Bof") & pression_corr == "NA" ~ NA,
    TRUE ~ "EXCLURE"
  ) 
  )
# Visulalisation des donnees corrigees
if(test_graph){
  plot_pie_1var(df_gest3,var = paturages_cat)
  plot_pie_1var(df_gest3,var = paturage_cat_corr)
}
# Visulalisation des Modes de gestions des donnees sans infos de paturages
if(test_graph){
  plot_pie_1var(df_gest3 %>% filter(is.na(paturage_cat_corr)), var = ModeGestion)
  df_gest3 %>% filter(is.na(paturage_cat_corr)) %>%  distinct(ModeGestion) %>% nrow()
}

###### 2.2.4 Correction a la main du paturage ######
# Partie arbitraire, a discuter

# Sites consideres comme patûres malgre non ou bof : 9513,9776,10406,10285,9992,9673,9945,10126,9648,9466
liste_session_pat = list(9513,9776,10406,10285,9992,9673,9945,10126,9648,9466)
df_gest3 = df_gest3 %>%
  mutate(paturage_cat_corr = ifelse(session_id %in% liste_session_pat,"PAT",paturage_cat_corr))

# Sites consideres comme certainement patûres malgre non ou bof : 9958,9632,9939,9772
liste_session_problmnt_pat = list(9958,9632,9939,9772)
df_gest3 = df_gest3 %>%
  mutate(paturage_cat_corr = ifelse(session_id %in% liste_session_problmnt_pat,"PAT",paturage_cat_corr))

# Sites consideres comme non-patures malgre non ou bof : 23043,25964,23238
liste_session_no_pat = list(23043,25964,23238)
df_gest3 = df_gest3 %>%
  mutate(paturage_cat_corr = ifelse(session_id %in% liste_session_no_pat,"NoPAT",paturage_cat_corr))

# Corrige aussi les autres infos (discutable pour pression et duree)
df_gest3 = df_gest3 %>%
  mutate(paturages_corr = case_when(
    session_id %in% c(10126,9648,9466) ~ "Pe", # donnees a NA dans paturages, mais presente dans paturages_autre
    session_id %in% c(liste_session_pat,liste_session_problmnt_pat) ~ paturages,
    session_id %in% liste_session_no_pat ~ "NoPAT",
    TRUE ~ paturages_corr))
# Pourrait aussi mettre infos de pression et durre a NA quand valeur vaut 0 plutôt que garder 0
df_gest3 = df_gest3 %>% 
  mutate(
    duree_pat_corr = case_when(
      session_id %in% c(liste_session_pat,liste_session_problmnt_pat) & duree_annuelle_paturage != 0 ~ as.character(duree_annuelle_paturage),
      session_id %in% c(liste_session_pat,liste_session_problmnt_pat) ~ "0", # pourrait mettre NA
      session_id %in% liste_session_no_pat ~ "NoPAT",
      TRUE ~ duree_pat_corr),
    pression_pat_corr =  case_when(
      session_id %in% c(liste_session_pat,liste_session_problmnt_pat) & pression_paturage != 0 ~ as.character(pression_paturage),
      session_id %in% c(liste_session_pat,liste_session_problmnt_pat) ~ "0", # pourrait mettre NA
      session_id %in% liste_session_no_pat ~ "NoPAT",
      TRUE ~ pression_pat_corr)
    )

# Reformate bien les donnees
# HYPOTHESE FORTE : si pas infos de paturage, alors decide que il n'y a pas de paturage, sinon exclus trop de donnees
df_gest3 = df_gest3 %>%
  mutate(paturage_cat_corr = ifelse(is.na(paturage_cat_corr),"NoPAT",paturage_cat_corr),
         paturages_corr = ifelse(is.na(paturages_corr),"NoPAT",paturages_corr))
df_gest3 = df_gest3 %>%
  mutate(paturage_cat_corr = factor(paturage_cat_corr,levels = c("PAT","NoPAT","EXCLURE")),
         paturages_corr = droplevels(factor(paturages_corr, levels = c(combi_tri(c("NoPAT","Pb","Pc","Pe", "Po","Pautre"), separateur = "-"), c("EXCLURE")) ))
         )


# Visualisation des donnees corrigees a la main 
if(test_graph){
  plot_pie_1var(df_gest3,var = paturage_cat_corr, vect_col = pal_paturages_cat_corr )
  plot_pie_1var(df_gest3,var = paturages_corr,vect_col = pal_paturages_corr)
  plot_pie_1var(df_gest3 %>% filter(paturage_cat_corr == "PAT"),var = paturages_corr,vect_col = pal_paturages_corr)
}

###### 2.2.5 Ajustement du mode de gestion avec le paturage ######
df_gest3 = df_gest3 %>% 
  mutate(ModeGestionP = ifelse(paturage_cat_corr == "NoPAT", ModeGestion, paste(ModeGestion,paturage_cat_corr,sep = "_")))

df_gest3 = df_gest3 %>%
  mutate(ModeGestion_restr = case_when(
    fauche_corr == "EXCLURE" | paturage_cat_corr == "EXCLURE" ~ "Incoherent",
    nbNA >0 ~ "Incomplet",
    TRUE ~ ModeGestionP
  ))

if(test_graph){
  cat("Nombre total de modes de gestion complets sans compter le paturage :",df_gest3 %>% filter(nbNA ==0) %>% distinct(ModeGestion) %>% nrow())
  cat("Nombre total de modes de gestion complets en comptant le paturage :", df_gest3 %>% filter(nbNA ==0) %>% distinct(ModeGestionP) %>% nrow())
  
  plot_pie_1var(df_gest3 %>% filter(paturage_cat_corr=="PAT"), var = ModeGestion_restr, pct = T) + labs(title = "Association du paturage avec\nles modes de fauche")
  plot_pie_1var(df_gest3 %>% filter(paturage_cat_corr=="PAT" & ModeGestion_restr == "Incomplet"), var = ModeGestionP, pct = T) + labs(title="Association du paturage avec\ndes modes de fauche incomplets")
  
  plot_pie_1var(df_gest3, var = ModeGestion_restr, pct = T) + labs("Ensemble des modes de gestion")
} 

# Retire les variables desormais inutiles du jeu de donnee
df_gest4 = df_gest3 %>%  
  dplyr::select(-c(duree_catpat,pression_catpat,TF_cat,Per_cat,Freq_cat,Exp_cat,TF_corr,Fr_corr,Per_corr,Exp_corr,OK,num,Freq_catinterne,Per_catinterne,comp_PerFr,pat_corr,duree_corr,pression_corr,num_pat))
# Retire les objets inutiles
rm(df_gest,df_gest2,df_gest_corrExp,corr_export_res,liste_session_no_pat,liste_session_pat,liste_session_problmnt_pat,table_filtre_paturage,table_filtre_faucheNAper)

#### 3. FUSION SITES IDENTIQUES ####
##### 3.1 Ajout du nouvel identifant de site #####
# Recupere la table des sites identiques
table_sites_identiques = read.csv2(here("data/rdata/tables_filtres", "sites_indentiques_sur_et_certain.csv"))
# Enleve les colonnes inutiles
table_sites_identiques <- table_sites_identiques %>% 
  dplyr::select(-Justification)
# Joint les id corriges au df principal
df_gest4 <- df_gest4 %>% 
  left_join(table_sites_identiques,by = c("site_id" = "Site_avant")) 
# Creer une variable avec les nouveaux site_id 
df_gest4 <- df_gest4 %>% 
  mutate(site_id_corr = ifelse(is.na(Site_maintenant),site_id,Site_maintenant)) %>% 
  dplyr::select(-Site_maintenant)

# Erreur de saisie, est precise dans le commentaire du releve
df_gest4 <- df_gest4 %>% 
  mutate(site_id_corr = ifelse(session_id == 20689,739,site_id_corr))


##### 3.2 Ajout des nouvelles valeurs de position #####
# Ne modifie que la geometrie, car c'est cette info qui nous a permis de dire que les sites sont identiques, en revanche les autres infos (qui peuvent elles aussi changer pour un meme site au cours des releves) sont laissees telles quelles.

# Recupere toutes les association site_id/donnees de position
infos_geom_site = df_gest4 %>% 
  dplyr::select(site_id,site_geometry,site_latitude,site_longitude) %>% 
  rename(site_geometry_corr = "site_geometry",
         site_longitude_corr = "site_longitude",
         site_latitude_corr = "site_latitude") %>% 
  distinct(site_id,.keep_all = T)
# Joint les infos uniquement pour les sites corriges. Cela permet d'associer à chaque site corrigé (site_id_corr) les coordonnées initialement associées au bon site_id.
df_gest4 <- df_gest4 %>% 
  left_join(infos_geom_site,by = c("site_id_corr" = "site_id"))
  

# J'ai essaye d'associer toutes les valeurs du nouveau site, mais un meme id de site peut avoir des donnees differentes au cours du temps (nom, occupation, surface, etc.) -> ne peut pas l'automatiser et n'a pas de sens.


#### 4. FILTRAGE RELEVES REDONDANTS ####

# Une gestion a  modifie a la main (plus d'infos de flore dans 23118 que 26234 mais aucune infos gestion precisees)
if(26234 %in% df_gest4$session_id ){
  cols_a_modifer = c("fauche","periodes_fauches","frequence_fauches","exportation_residus","paturages","paturages_cat","fauche_corr","periodes_fauches_corr","frequence_fauches_corr","exportation_residus_corr","paturages_corr","paturage_cat_corr","pression_pat_corr","duree_pat_corr","ModeGestion","ModeGestionP","ModeGestion_restr","comp_globale","OK_pat")
  gestion_a_recup <- df_gest4 %>% 
    filter(session_id == 26234) %>% 
    dplyr::select(all_of(cols_a_modifer))
  df_gest4 <- df_gest4 %>% 
    mutate(across(all_of(cols_a_modifer),
                ~if_else(session_id == 23118, gestion_a_recup[[cur_column()]], .)))}


table_releve_redondant_a_conserver = read_excel(here("data/rdata/tables_filtres", "table_filtre-releves-redondants.xlsx")) 
# Ne garde que les variables utiles
table_releve_redondant_a_conserver = table_releve_redondant_a_conserver %>% 
  dplyr::select(session_id,statut_redond) 
# Rassemble dans la table principale
df_gest5 <- df_gest4 %>% 
  left_join(table_releve_redondant_a_conserver, by = "session_id")
# Uniformise la colonne sur les releves redondants a conserver
df_gest5 <- df_gest5 %>% 
  mutate(statut_redond = case_when(
    statut_redond == "remove" ~  "remove",
    TRUE ~ "keep"
  ))


#### 5. FILTRAGE DONNEES FLORISTIQUES  ####  

##### 5.1 Releves avec plus de 2 quadrats nuls #####
# Somme par session_id pour chaque quadrat
quad_sum <- df_florilege_spe %>% 
  group_by(session_id) %>%
  summarise(across(starts_with("taxon_count_Q"), sum))
# Compte le nombre de quadrats vides
quad_sum <- quad_sum %>%
  rowwise() %>%
  mutate(nb_quadrats_vides = sum(c_across(starts_with("taxon_count_Q")) == 0)) %>%
  ungroup()
nb_qdrt_vide <- quad_sum %>% 
  dplyr::select(session_id,nb_quadrats_vides)
# Ajouter infos nombre de quadrats vides dans df de travail
df_gest5 = df_gest5 %>% 
  left_join(nb_qdrt_vide,by = "session_id")
# Condition pour garder ou non releve 
df_gest5 = df_gest5 %>% 
  mutate(statut_quadrat_vide = ifelse(nb_quadrats_vides>=3, "remove","keep")) 
if(test_table){
 cat("Nombre de releves avec au moins 3 quadrats vides :",df_gest5 %>% filter(statut_quadrat_vide == "remove") %>% nrow) 
}
if(test_graph){
  hist(df_gest5$nb_quadrats_vides, main = "Distribution du nombre de quadrat vides", xlab = "Nombre de quadrats vides", ylab = "Nombre de releves")
  hist((df_gest5 %>% filter(nb_quadrats_vides != 0))$nb_quadrats_vides, main = "Distribution du nombre de quadrat vides", xlab = "Nombre de quadrats vides", ylab = "Nombre de releves")
}

##### 5.2 Releves sans donnees tiges ligneuses #####
# Calcule le nombre total de tiges par site
tiges_sum = df_gest5 %>% 
  group_by(session_id) %>%
  summarise(across(starts_with("tiges_ligneuses_nombre_Q"), sum)) %>% 
  rowwise() %>% 
  mutate(nb_tiges = sum(across(starts_with("tiges_ligneuses_nombre_Q")))) %>%
  ungroup()
# Ajoute le filtre sur absence/presence de donnees
tiges_sum = tiges_sum %>% 
  mutate(statut_ligneux = ifelse(is.na(nb_tiges),"remove","keep"))
## Retire releve avec nombre de tige ligneuses negatif
tiges_sum = tiges_sum %>% 
  mutate(statut_ligneux = ifelse(session_id == 9983 ,"remove",statut_ligneux))
# Ajoute categorie sur nombre de tiges ligneuses
tiges_sum = tiges_sum %>% 
  mutate(nb_tiges_cat = case_when(
    nb_tiges < 0 ~ "PRB", 
    nb_tiges == 0 ~ "None",
    nb_tiges <= 5 ~ "Less5",
    nb_tiges <=20 ~ "Less20",
    nb_tiges <=50 ~ "Less50",
    nb_tiges >50 ~ "More50",
    is.na(nb_tiges) ~ NA
  ))
tiges_sum = tiges_sum %>% 
  mutate(nb_tiges_cat = factor(nb_tiges_cat, levels = c("None","Less5","Less20","Less50","More50", "PRB"))) %>% 
  dplyr::select(-all_of(starts_with("tiges_ligneuses_nombre_Q"))) %>% 
  rename(nb_total_tiges = "nb_tiges")

# Joint les dataframes
df_gest5 = df_gest5 %>% 
  left_join(tiges_sum,by = "session_id")
#Graphs
if(test_graph){
  hist(tiges_sum$nb_tiges, main = "Histogramme de la distribution du nombre\ntotal de tiges ligneuses par releve", xlab = "Nombre de tiges ligneuses", ylab = "Nombre de releves") 
  plot_pie_1var(tiges_sum,var = nb_tiges_cat,pct=T) + labs(title = "Repartition en categorie du nombre de tige ligneuses (releves)")
  plot_hist_1var(tiges_sum,var = nb_tiges_cat)
}

#### 6. FILTRAGE DATE DE RELEVES ####
# Dates choisies : du 15 mai au 31 juillet
df_gest5 <- df_gest5 %>% 
  mutate(in_season = ifelse(
    !is.na(session_date) & format(session_date, "%m-%d") >= "05-15" & 
      format(session_date, "%m-%d") <= "07-31", TRUE, FALSE
  ))

if(test_graph){
  hist(df_gest5$month, breaks = seq(1,12), main = "Distribution des releves au cours des mois de l'annee",xlab = "Mois de l'annee", ylab = "Nombre de releves")
  plot_pie_1var(df_gest6,in_season,pct=T)
  date_may <- df_gest5 %>% 
    filter(month == 5) %>% 
    dplyr::select(session_id,session_date,day)
  hist(date_may$day,main = "Distribution des releves fait au cours du mois de mai", xlab = "Jour du mois",ylab = "Nombre de releves",breaks = seq(1,31,5))
  rm(date_may)
}
if(test_table){
  df_gest5 %>% 
    group_by(month) %>% 
    summarise(count = n()) %>% 
    print(n=12)
  date_may <- df_gest5 %>% 
    filter(month == 5) %>% 
    dplyr::select(session_id,session_date,day)
  date_may %>% 
    group_by(day) %>% 
    summarise(count = n()) %>% print(n=31)
  rm(date_may)
}


#### 7. FILTRAGE GEOGRAPHIQUE ####

##### 7.1 Correction de la geometrie #####
if(test_table){
  cat("Nombre de releves sans geometrie :",  df_gest5 %>% 
        filter(is.na(site_geometry_corr)) %>% nrow
  )
  cat("Nombre de releves sans infos de lattitude ni de longitude :",df_gest5 %>% 
    filter(is.na(site_latitude_corr)) %>% nrow)
  cat("Nombre de releves avec une geometrie mais sans infos de latitude/longitude (geometrie a corriger) :",  df_gest5 %>% 
        filter(is.na(site_latitude_corr | is.na(site_geometry_corr))) %>% 
        nrow() )
  
  df_gest5 %>% 
    filter(is.na(site_latitude_corr | is.na(site_geometry_corr))) %>% 
    View()
}

# recupere releves avec geometrie a probleme (ie qui ont une geometrie mais pas de latitude/longitude), ne veut pas corriger les autres
releves_prb_geometry = df_gest5 %>% 
  filter(is.na(site_latitude_corr | is.na(site_geometry_corr))) %>% 
  dplyr::select(session_id,site_geometry_corr)
# transforme dans le bon format (sf)
releves_prb_geometry = recuperation_position(df_sites = releves_prb_geometry,
                                             sites_exclus = c(),
                                             var_site_id = session_id,
                                             var_site_coord = site_geometry_corr)
releves_prb_geometry = correction_position(releves_prb_geometry)
# calcul des barycentres
releves_prb_geometry <- releves_prb_geometry %>% 
  mutate(centroid = sf::st_centroid(releves_prb_geometry)$geometry) %>% 
  mutate(site_latitude_corr2 = st_coordinates(centroid)[,2],
         site_longitude_corr2 = st_coordinates(centroid)[,1],)
# retransforme en df avant le join 
releves_prb_geometry <- releves_prb_geometry %>%
  mutate (site_geometry_corr2 = st_as_text(geometry))%>% 
  st_drop_geometry() %>% 
  dplyr::select(nom,site_geometry_corr2,site_latitude_corr2,site_longitude_corr2)
# ajout des nouvelles longitude/lattitude dans df principal
df_gest6 <- df_gest5 %>% 
  left_join(releves_prb_geometry,by = c("session_id"="nom"))
df_gest6 <- df_gest6 %>% 
  mutate(site_geometry_corr2 = ifelse(!is.na(site_geometry_corr2),site_geometry_corr2,site_geometry_corr),
         site_latitude_corr2 = ifelse(!is.na(site_latitude_corr),site_latitude_corr,site_latitude_corr2),
         site_longitude_corr2 = ifelse(!is.na(site_longitude_corr),site_longitude_corr,site_longitude_corr2)
         )
  
##### 7.2 Filtre des sites avec coordonnees ##### 
df_gest6 <- df_gest6 %>% 
  mutate(statut_geom = ifelse(!is.na(site_geometry_corr2),"keep","remove"))
# Site avec geometrie aberrante (polygone taille IDF)
df_gest6 <- df_gest6 %>% 
  mutate(statut_geom = if_else(site_id_corr == 1632, "remove", statut_geom))

if(test_graph){
  plot_pie_1var(df_gest6, statut_geom,pct = T) + labs(title = "Repartition des releves ayant une information de position")
}

##### 7.3 Ajout biogeoregion #####
# Carte biogeoregion en France
biogeo <- st_read(here("data/rdata/cartes-shapefile/carte_biogeoregion-2016-France/", "BiogeoRegion2016France.shp"))
# Extrait site et leur coordonnees (uniquement ceux qui en ont)
sites_df = df_gest6 %>%
  distinct(site_id_corr,.keep_all = T) %>% 
  filter(statut_geom == "keep") %>% 
  dplyr::select(site_id_corr,site_longitude_corr2,site_latitude_corr2)
# Transforme en sf
sites_sf = st_as_sf(sites_df, coords = c("site_longitude_corr2","site_latitude_corr2"),crs=4326)
# Adapte la projection au besoin pour que les deux jeux de donnees soient dans la mme
sites_sf <- st_transform(sites_sf, crs = st_crs(biogeo))
# Jointure spatiale : chaque site recupere sa bioregion
sites_with_biogeo <- st_join(sites_sf, biogeo, join = st_within)
# Ne garde que infos de biogeoregion
sites_final <- sites_with_biogeo %>%
  st_drop_geometry() %>% 
  dplyr::select(site_id_corr,code)
# Joint au df 
df_gest6 <- df_gest6 %>% 
  left_join(sites_final,by = "site_id_corr")
df_gest6 = df_gest6 %>% 
  rename(biogeoregion = "code")
if(test_table){
  cat("Repartion de sites dans les differentes biogeoregions")
  summary(as.factor((df_gest6 %>% distinct(site_id_corr, .keep_all = T))$biogeoregion))
  cat("Repartion de releves dans les differentes biogeoregions")
  summary(as.factor(df_gest6$biogeoregion))
}
if(test_graph){
  biogeo_palette <- c(
    "Alpine" = "#934B00",
    "Atlantic" = "#4381C1",
    "Continental" = "#4A5D23",
    "Mediterranean" = "#F4E04D",
    "NA" = "grey"  # pour les valeurs manquantes
  )
  
  plot_pie_1var(df_gest6, var=biogeoregion, pct = T, vect_col = biogeo_palette) + labs(title= "")
  
  ggplot() +
    geom_sf(data = biogeo, fill = "lightgreen", color = "darkgreen", alpha = 0.4) +
    geom_sf(data = sites_sf, color = "red", size = 1.5, alpha =0.5) +
    theme_minimal() +
    labs(title = "Sites sur les biogeoregions",
         caption = "Sources : AEE & donnees personnelles") +
    theme(plot.title = element_text(hjust = 0.5))
  
  ggplot() +
    geom_sf(data = biogeo, aes(fill = code), color = "white", size = 0.2) +
    geom_sf(data = sites_sf, color = "black", size = 1.5, alpha =0.5) +
    scale_fill_manual(values = biogeo_palette, na.value = "grey") +
    theme_minimal() +
    labs(title = "Sites sur les biogeoregions",
         caption = "Sources : AEE & donnees personnelles") +
    theme(plot.title = element_text(hjust = 0.5))
}

##### 7.4 Ajout grandes regions ecologique GRECO #####

# Carte grandes regions ecologiques
greco <- st_read(here("data/rdata/cartes-shapefile/carte_greco", "couche_greco.shp"))
# Adapte la projection au besoin pour que les deux jeux de donnees aient la meme 
sites_sf <- st_transform(sites_sf, crs = st_crs(greco))
# Jointure spatiale : chaque site recupere sa grande region ecologique
sites_with_greco <- st_join(sites_sf, greco, join = st_within) %>%
  st_drop_geometry()
# Joint au df 
df_gest6 <- df_gest6 %>% 
  left_join(sites_with_greco,by = "site_id_corr")
df_gest6 = df_gest6 %>% 
  rename(greco_code = "GRECO",
         greco_nom = "GRECO_nom")

# Site 1584 a cote de Saint-Malo pas dans la carte des GRECO, doit l'ajouter GRECO a la main
df_gest6 = df_gest6 %>% 
  mutate(greco_code = ifelse(site_id_corr == 1584, "A",greco_code),
         greco_nom = ifelse(site_id_corr == 1584, "Grand Ouest cristallin et oceanique", greco_nom))

if(test_table){
  cat("Repartion de sites dans les differentes grandes regions ecologgiques")
  summary(as.factor((df_gest6 %>% distinct(site_id_corr, .keep_all = T))$greco_nom))
  cat("Repartion de releves dans les differentes grandes regions ecologgiques")
  summary(as.factor(df_gest6$greco_nom))
}

if(test_graph){
  palette_greco_double <- c(
    "A" = "#1f78b4",
    "Grand Ouest cristallin et oceanique" = "#1f78b4",
    "B" = "#6baed6",
    "Centre Nord semi-oceanique" = "#6baed6",
    "C" = "#33a02c",
    "Grand Est semi-continental" = "#33a02c",
    "D" = "#b2df8a",
    "Vosges" = "#b2df8a",
    "E" = "#ffdf00",
    "Jura" = "#ffdf00",
    "F" = "#ff7f00",
    "Sud-Ouest oceanique" = "#ff7f00",
    "G" = "#e31a1c",
    "Massif central" = "#e31a1c",
    "H" = "#fb9a99",
    "Alpes" = "#fb9a99",
    "I" = "#cab2d6",
    "Pyrenees" = "#cab2d6",
    "J" = "#6a3d9a",
    "Mediterranee" = "#6a3d9a",
    "K" = "#8c6d31",
    "Corse" = "#8c6d31",
    "-" = "white",
    "Inconnue" = "White",
    "NA" = "grey"
  )
  
  
  plot_pie_1var(df_gest6, var=greco_nom, pct = T, vect_col = palette_greco_double) + labs(title= "Releves par GRECO")
  
  ggplot() +
    geom_sf(data = greco, fill = "lightgreen", color = "darkgreen", alpha = 0.4) +
    geom_sf(data = sites_sf, color = "red", size = 1.5, alpha =0.5) +
    theme_minimal() +
    labs(title = "Sites sur les greco",
         caption = "Sources : AEE & donnees personnelles") +
    theme(plot.title = element_text(hjust = 0.5))
  
  ggplot() +
    geom_sf(data = greco, aes(fill = GRECO), color = "white", size = 0.2) +
    geom_sf(data = sites_sf, color = "black", size = 1.5, alpha =0.5) +
    scale_fill_manual(values = palette_greco_double, na.value = "grey") +
    theme_minimal() +
    labs(title = "Sites sur les greco",
         caption = "Sources : AEE & donnees personnelles") +
    theme(plot.title = element_text(hjust = 0.5))
  # Site en dehors de la carte (1584)
  ggplot() +
    geom_sf(data = greco %>% filter(GRECO == "A"), aes(fill = GRECO, color = GRECO), size = 0.1) +
    geom_sf(data = sites_sf %>% filter(site_id_corr == 1584), color = "black", size = 3.5, alpha =0.3) +
    scale_fill_manual(values = palette_greco_double, na.value = "grey") +
    scale_color_manual(values = palette_greco_double, na.value = "grey") +
    theme_minimal() +
    labs(title = "Site 1584",
         caption = "Sources : AEE & donnees personnelles") +
    theme(plot.title = element_text(hjust = 0.5))
  # Supperposition GRECO et biogeoregion
  ggplot() +
    geom_sf(data = greco, aes(fill = GRECO), color = "white", size = 0.1) + 
    geom_sf(data = biogeo, aes(color = code), color = "black", fill = NA, size = 1.7) +
    geom_sf(data = sites_sf, color = "black", size = 1.5, alpha = 0.5) +
    scale_fill_manual(values = palette_greco_double, na.value = "grey") +
    theme_minimal() +
    labs(
      title = "Superposition Biogéorégions et GRECO",
      caption = "Sources : AEE & données personnelles"
    ) +
    theme(plot.title = element_text(hjust = 0.5))
}

##### 7.5 Verification et correction des departements #####
sf_departements <- st_read(here("data/rdata/cartes-shapefile/carte_departements", "couche_departement.shp"))
# Adapte la projection au besoin pour que les deux jeux de donnees aient la meme 
sites_sf <- st_transform(sites_sf, crs = st_crs(sf_departements))
# Jointure spatiale : chaque site recupere son departement
sites_with_depart <- st_join(sites_sf, sf_departements, join = st_within) %>%
  st_drop_geometry()
# Joint au df 
df_gest6 <- df_gest6 %>% 
  left_join(sites_with_depart,by = "site_id_corr") %>% 
  mutate(deptest = as.numeric(site_departement) == as.numeric(code))
  
if(test_table){
  df_gest6 %>%  
    dplyr::select(site_id_corr, site_departement,code, deptest) %>% 
    distinct(site_id_corr, .keep_all = T) %>%  View()
  # Quelques diff entre departement rentre par utilisateur-ice et celui trouve par position GPS : 
  # 1297, 77 renseigne mais se localise dans le 67, or nom du site avec Rhin et user nom comprend "Strasbourg", donc doit changer site_departement
  # 1219 et 1225, 94 renseigne mais se localisent dans le 75, jardin dans bois de Vincennes, dans paris mais touche le Val de Marne, donc ok de grader l'un ou l'autre, en plus meme region administrative
}
# Corrige directement le departement du site
df_gest6 = df_gest6 %>% 
  mutate(site_departement = case_when(
    site_id_corr == 1219 | site_id_corr == 1225 | site_id_corr == 1297 ~ as.integer(code), # sites identifies plus haut
    is.na(site_departement) ~ as.integer(code), # sites sans departement renseigne
    TRUE ~ site_departement
  ),deptest = as.numeric(site_departement) == as.numeric(code) # Met a jour
  ) %>% 
  dplyr::select(-code,-nom)

# Message avertissement si un nouveau site renseigne est dans un mauvais departement
if(all(!(df_gest6$deptest), na.rm = T)
   ){warning("\n ATTENTION  Departement mal renseigne par rapport a la localisation donnee \n")}

df_gest6 = df_gest6 %>% 
  dplyr::select(-deptest)

##### 7.6 Ajout regions administratives #####
df_regions = read.csv(here("data/rdata/table_association-departements-regions.csv"))
df_regions = df_regions %>% 
  dplyr::select(-nom_departement)

df_gest6 = df_gest6 %>% 
  mutate(site_departement = as.character(site_departement)) %>% 
  left_join(df_regions,by = c("site_departement" = "code_departement")) %>% 
  rename(site_region_code ="code_region",
         site_region_nom = "nom_region")


#### 8. APPLICATION DE TOUS LES FILTRES ####
# Enleves les objets devenus inutiles
rm(df_gest3,df_gest4,df_gest5,nb_qdrt_vide,quad_sum,releves_prb_geometry,table_releve_redondant_a_conserver,table_sites_identiques,infos_geom_site,cols_a_modifer,gestion_a_recup,sites_df,sites_final,sites_sf,sites_with_biogeo,biogeo,tiges_sum,df_regions,sf_departements,greco,sites_with_depart,sites_with_greco,test_graph,test_table, df_historique)

# Application des filtres
df_corr_final <- df_gest6 %>% 
  filter(ModeGestion_restr != "Incoherent") %>%  # Enleve gestion incoherente
  filter(statut_redond == "keep") %>% # Enleve releves redondants
  filter(statut_quadrat_vide == 'keep') %>% # Enleve releves avec quadrats vides
  filter(statut_geom == 'keep') %>%   # Enleve releves sans positon
  filter(in_season) %>% # Enleve les releves fait a une mauvaise periode
  filter(year > 2014) %>% # Enleve annee 2014
  filter(biogeoregion != "Mediterranean")
  

# Selection des variables
df_corr_final <- df_corr_final %>% 
  dplyr::select(session_id,structure_id,structure_nom,user_id,site_id,site,site_geometry,site_departement,surface,objectifs,objectifs_autre,frequentation,occupations_sol_anterieures,occupations_sol_anterieures_autre,site_creation,amendements,amendements_autre,session_date,session_starting_time,session_ending_time,hauteur_vegetation,milieux,milieux_autre,semis_sursemis,fauche_corr,periodes_fauches_corr,frequence_fauches_corr,exportation_residus_corr,paturages_corr,paturage_cat_corr,pression_pat_corr,duree_pat_corr,ModeGestionP,ModeGestion_restr,traitements_phyto,traitements_phyto_autre,pressions,pressions_autre,commentaire,year,month,day,nbNA,site_id_corr,site_geometry_corr2,site_longitude,site_longitude_corr2,site_latitude,site_latitude_corr2,biogeoregion,nb_total_tiges,nb_tiges_cat,site_region_code,site_region_nom,greco_code,greco_nom)

# Renommage des variables 
df_corr_final = df_corr_final %>%
  rename(site_id_old = "site_id",
         site_geometry_old = "site_geometry",
         site_longitude_old = "site_longitude",
         site_latitude_old = "site_latitude") %>% 
  rename(site_id = "site_id_corr",
         site_geometry = "site_geometry_corr2",
         fauche = "fauche_corr",
         periodes_fauches = "periodes_fauches_corr",
         frequence_fauches = "frequence_fauches_corr",
         exportation_residus = "exportation_residus_corr",
         paturages = "paturages_corr",
         paturage_cat = "paturage_cat_corr",
         pression_pat = "pression_pat_corr",
         duree_pat = "duree_pat_corr",
         site_longitude = "site_longitude_corr2",
         site_latitude = "site_latitude_corr2")

# Uniquement avec variables interessantes 
df_corr_final_restr <- df_corr_final %>% 
  dplyr::select(session_id,structure_id,user_id,site_id,site_geometry,site_departement,surface,frequentation,session_date,hauteur_vegetation,fauche,periodes_fauches,frequence_fauches,exportation_residus,paturages,paturage_cat,pression_pat,duree_pat,ModeGestionP,ModeGestion_restr,commentaire,year,month,day,nbNA,site_longitude,site_latitude,biogeoregion,nb_total_tiges,site_region_code,site_region_nom,greco_code,greco_nom)
# Garde autres variables dans df au cas ou
df_corr_final_add_infos <- df_corr_final %>% 
  dplyr::select(-c(structure_id,user_id,site_id,site_geometry,site_departement,surface,frequentation,session_date,hauteur_vegetation,fauche,periodes_fauches,frequence_fauches,exportation_residus,paturages,paturage_cat,pression_pat,duree_pat,ModeGestionP,ModeGestion_restr,commentaire,year,month,day,nbNA,site_longitude,site_latitude,biogeoregion,nb_total_tiges,site_region_code,site_region_nom,greco_code,greco_nom))

rm(df_corr_final)

