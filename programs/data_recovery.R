source(here::here("programs","libraries.R"))

# DATA FLORILEGES
#df_florilege  = read.csv2(here("data/data-florileges/df_florileges_bas_rhin.csv")) %>% # Bas Rhin uniquement
df_florilege = read.csv2(here("data/rdata/data_florileges/export_florileges_2026-11-02.csv")) %>% # Tout
#df_florilege = read.csv2(here("data/rdata/data_florileges/export_florileges_std_2025-03-18.csv")) %>% # Tout
  mutate(session_date = as.Date(session_date),
         year = as.numeric(strftime(as.Date(session_date, "%Y-%m-%d"), "%Y")),
         month = as.numeric(strftime(as.Date(session_date, "%Y-%m-%d"), "%m")),
         day = as.numeric(strftime(as.Date(session_date, "%Y-%m-%d"), "%d"))) %>% 
  filter(year >= 2014)

# DATA ON SITES, STRUCTURES AND MANAGEMENT 
df_florilege_ssm <- df_florilege %>% 
  dplyr::select(-all_of(starts_with("taxon")),-observation_id,-cd_nom) %>% 
  distinct()

# DATA ON SPECIES
df_florilege_spe =  df_florilege %>% 
  dplyr::select(observation_id,session_id,cd_nom, all_of(starts_with("taxon"))) # ne garde pas les sites_id car ne sont pas corriges 

