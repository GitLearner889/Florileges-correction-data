source(here::here("programs","libraries.R"))
#### 4. Donnees OSO QGIS ####
test_verif = F

df_osoQGIS_raw = read.csv(here("data/rdata/data_paysage/raw_data/osoFlg_extractionQGIS-V2.csv"))
df_osoQGIS =  df_osoQGIS_raw %>% 
  dplyr::select(site_id,mrb_dist,Classe,Aire,) %>% 
  rename(code_OSO = Classe,
         buffer = mrb_dist,
         area = Aire)

##### 4.1 Creation des categories de paysage ####
df_lndscp_osoQGIS = df_osoQGIS %>% 
  mutate (cat_paysage = case_when(
    code_OSO <= 4  ~ "urbain",
    code_OSO == 13 ~ "prairie", # a enlver ou garder
    code_OSO != 13 & code_OSO <= 15 | code_OSO == 24 ~ "agricole",
    code_OSO <= 22 ~ "semi_nat",
    code_OSO == 23 ~ "eau"
  ))


##### 4.2 Calcul des surfaces et proportions des catégories de paysages ####
df_lndscp_osoQGIS = df_lndscp_osoQGIS %>%
  group_by(cat_paysage,site_id,buffer) %>% # Somme des surfaces par categorie 
  mutate(paysage_area_ha = sum(area)) %>% 
  ungroup() %>% 
  group_by(site_id,buffer) %>% # Calcul de la proportion par categorie
  mutate(site_tot_area = sum(area),
         paysage_prop = round(paysage_area_ha/site_tot_area,4)) %>% 
  ungroup() %>% 
  dplyr::select(site_id,buffer,cat_paysage,paysage_prop) %>% 
  distinct()

# Verification que tout est bon : proportion totale somme a 1
if(test_verif){
  df_lndscp_osoQGIS %>% 
    group_by(site_id,buffer) %>% 
    summarise(prop_tot = sum(paysage_prop)) %>% 
    group_by(as.factor(prop_tot)) %>% 
    summarise(n = n()) 
}

##### 4.3 Formatage en tableau large #####
df_lndscp_osoQGIS_wide = df_lndscp_osoQGIS %>% 
  tidyr::pivot_wider(names_from = cat_paysage,values_from = paysage_prop, values_fill = 0) %>% 
  mutate(semi_nat_all = prairie+semi_nat)

df_lndscp_osoQGIS_wide_500m = df_lndscp_osoQGIS_wide %>% 
  filter(buffer == "500")

##### 4.4 Verification que tout est en ordre ####
# Verification que tout est bon : tous les sites ont un buffer
if(test_verif){
  df_lndscp_osoQGIS_wide %>%
    group_by(site_id) %>% 
    summarise(nb_buffer = n()) %>% 
    group_by(nb_buffer) %>% 
    summarise(nb_site = n())
  sites_manque_buffer = df_lndscp_osoQGIS_wide %>%
    group_by(site_id) %>% 
    summarise(nb_buffer = n()) %>% 
    filter(nb_buffer<10)
  sites_manque_buffer
}

if(test_verif){
  # Surface totale des buffers pour chaque site
  dff = df_osoQGIS %>%
    group_by(site_id,buffer) %>% 
    summarise(tot_area = sum(area))
  dff <- dff %>%
    mutate(buffer_num = as.numeric(str_extract(buffer, "\\d+")))
  dff <- dff %>%
    mutate(buffer = factor(buffer, levels = unique(buffer[order(buffer_num)])))
  # Calcul de la surface theorique totale de chacun des buffers
  dff_hline = data.frame(buffer_num = sort(as.numeric(unique(dff$buffer_num))), hline = seq(50,500,50)**2*pi) %>%  arrange(buffer_num)
  # Graph repartition des surfaces des sites pour chaque buffer
  ggplot(dff, aes(x = tot_area)) +
    geom_histogram() +
    facet_wrap(~buffer_num, scales = "free") +
    geom_vline(data = dff_hline, aes(xintercept = hline), color = "red")
  print(seq(50,500,50)**2*pi)
  
  # Calcul ration entre surface totale theorique et observee
  dff = dff %>% 
    mutate(prop_diff = tot_area/(buffer_num**2*pi))
  # Histogramme ratio pour chaque site pour chaque buffer
  dff %>% ggplot(aes(x=prop_diff)) +
    geom_histogram()
  # Detail histogramme pour site avec ratio significativement anormale
  dff %>% filter(prop_diff < 0.95 | prop_diff > 1.05 ) %>% 
    ggplot(aes(x=prop_diff)) +
    geom_histogram()
  
  # Recupere sites trop petits (ou trop grands, mais aucun trop grands)
  sites_trop_petits = dff %>% 
    filter(tot_area > buffer_num**2*pi*1.1 | tot_area < buffer_num**2*pi*0.9) %>% 
    mutate(prop_diff = tot_area/(buffer_num**2*pi))
  # Liste des sites
  sites_trop_petits %>% 
    distinct(site_id) %>% print(n = 55)
  # Detail des buffers trop petits pour sites problematiques 
  sites_trop_petits %>% 
    ggplot(aes(x=buffer, y = site_id, colour = site_id)) +
    geom_point()
  
  
  
  library(sf)
  df_temp = df_osoQGIS_raw %>% dplyr::select(site_id,site_longi,site_latit) %>% 
    filter(!is.na(site_longi) & !is.na(site_latit)) %>% 
    distinct()
  sf_sites = st_as_sf(df_temp, 
                      coords = c("site_longi","site_latit"),
                      crs = 4326)
  tmap_mode("view")  # Activer le mode interactif
  # Carte des sites trop petits
  tm_shape(sf_sites %>%  filter(site_id %in% sites_trop_petits$site_id)) + 
    tm_dots(col = "red", size = 0.5)
  
  # Carte du site ou manque buffer
  tm_shape(sf_sites %>%  filter(site_id %in% sites_manque_buffer$site_id)) + 
    tm_dots(col = "orange", size = 0.5)
  
  
}

##### 4.5 Ecriture du dataframe de paysage ####

# base::summary(df_lndscp_osoQGIS_wide)
# name_path = file.path(here("data/data_paysage/an_data/"),"paysage_oso_50-500.csv")
# write_csv2(df_lndscp_osoQGIS_wide, name_path)













