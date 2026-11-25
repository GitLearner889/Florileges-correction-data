#### FONCTIONS DE RECUPERATION ET TRAITEMENT DES DONNEES SPATIALES ####

recuperation_position <- function(df_sites, sites_exclus = c(), var_site_id, var_site_coord, crs_utilise = 4326){
  var_site_id_str <- as_string(ensym(var_site_id))
  var_site_coord_str <- as_string(ensym(var_site_coord)) 
  
  # Recuperation des infos de position
  coord = as_vector((df_sites %>% 
                           filter(!({{var_site_id}} %in% sites_exclus)) %>% # coordonnes problematiques
                           filter(!(is.na({{var_site_coord}}))))[var_site_coord_str]) # garde que les sites qui ont bien des coordonnées
  # Recuperation des infos d'identification des sites
  coord_names = as_vector((df_sites %>%
                                 filter(!({{var_site_id}} %in% sites_exclus)) %>% # coordonnes problematiques
                                 filter(!(is.na({{var_site_coord}}))))[var_site_id_str])
  # Transformation des infos de position en objet sf
  sf_coord= st_as_sfc(coord,crs = crs_utilise)
  sf_coord = st_sf(nom = coord_names, geometry = sf_coord)  
  
  return(sf_coord)
}
 


## FUNCTION correction_position
# Prend un dataframe avec toutes les coordonnées de position en format sf et deux booleens pour savoir si on affiche graphiquement les sites problématiques et si on print leur coordonnées
# Renvoie un dataframe avec toutes les coordonnées de position corrigées (si cela a été necessaire) en format sf
correction_position <- function(coordonnes_sf,GRAPH = FALSE, INFOS = FALSE){
  
  ## VERIFICATION DES DONNEES : Regarde si les données de postions ont des problèmes (intersection, plusieurs fois le même sommet, etc.)
  if(all(st_is_valid(coordonnes_sf))){
    warning("Les données ne présentent aucun problème.")
    return(coordonnes_sf)
  }
  
  ## CORRECTION AUTOMATIQUE (avec le package sf)
  coordonnes_sf_corr <- st_make_valid(coordonnes_sf)
  
  ## VERIFICATION
  if(all(st_is_valid(coordonnes_sf_corr))){
    warning("Les données ont été corrigées à l'aide de la fonction 'st_make_valid' du package sf.")
    return(coordonnes_sf_corr)
  }
  
  ## AFFICHAGE DES COORDONNEES REBELLES (optionnel)
  # Voir s'il reste des géométrie invalides
  invalid_geom <- !st_is_valid(coordonnes_sf_corr)
  polygones_invalides <- coordonnes_sf_corr[invalid_geom, ]
  
  # Affichage des coordonnées concernées
  if(INFOS){
    print(st_bbox(polygones_invalides))  # Voir l'étendue des coordonnées
    print(st_coordinates(polygones_invalides))  # Vérifier les points
  }
  # Affichage des géometries concernées
  if(GRAPH){
    par(mfrow = c(2, 2))  # Affiche 4 graphiques par page (ajuste selon le nombre de polygones)
    
    for (i in seq_len(nrow(polygones_invalides))) {
      plot(st_geometry(polygones_invalides[i, ]), col = "red", border = "black", main = paste("Polygone", i))
    }
  }

  ## CORRECTION MANUELLE (Option : corriger en LINESTRING)
  # Transformer en LINESTRING sans affectation directe
  linestrings <- st_cast(coordonnes_sf_corr[invalid_geom, ], "LINESTRING")
  linestrings = st_as_sfc(linestrings, crs = st_crs(coordonnes_sf_corr))
  # Remettre dans un nouvel objet sf avec les mêmes colonnes
  coordonnes_sf_corr2 <- coordonnes_sf_corr
  coordonnes_sf_corr2$geometry[invalid_geom] <- st_sfc(linestrings, crs = st_crs(coordonnes_sf))
  
  if(all(st_is_valid(coordonnes_sf_corr2))){
    warning("Les données ont été corrigées à l'aide de la fonction 'st_make_valid' et manuellement.")
    return(coordonnes_sf_corr2)
  }else{
  warning("Vos données ont un problème qui ne peut pas être corrigé par cette fonction.")
}
}






#### FONCTIONS DE DISTANCE ####

# Prend un dataframe avec les coordonnées en sf et les noms de chaque site
# Renvoie un matrix de distance entre chaque

distance_matrix <- function(df_coord_sf){
  dist_matrix <- st_distance(df_coord_sf)
  rownames(dist_matrix) <- df_coord_sf$nom
  colnames(dist_matrix) <- df_coord_sf$nom
  
  return(dist_matrix)
}


## Fonction pairwise_distance
# Prend une matrice de distance 
# Renvoie un dataframe avec toutes les distances entre tous les sites (3 colonnes : site1, site2, et distance en mètre entre site1 et site2). Ne considere que les paires de sites avec une distance inferieure ou egale a max_value.

pairwise_distance <- function(dist_matrix,max_value = NULL){
  
  # Convertir la matrice en data.frame pour manipuler les distances
  dist_df <- as.data.frame(as.table(dist_matrix))
  # Renommer les colonnes pour plus de clarté
  colnames(dist_df) <- c("site1", "site2", "distance")
  dist_df$distance = as.numeric(dist_df$distance)
  # Supprimer les paires identiques 
  dist_df <- dist_df %>% 
    filter(site1 != site2)
  # Pour augmenter la vitesse de calcul
  if(!is.null(max_value)){
    dist_df <- dist_df %>% 
      filter(distance<= max_value)
  }
  # Supprimer les doublons (ex: éviter d'avoir A-B et B-A)
  dist_df <- dist_df %>%
    rowwise() %>%
    mutate(pair = paste0(sort(c(site1, site2)), collapse = "-")) %>%
    distinct(pair, .keep_all = TRUE) %>%
    dplyr::select(-pair)
  
  return(dist_df)
} 


## Fonction group_of_distance
# Prend un df de 3 colonnes : site1, site2, distance entre site1 et site2 en mètre, prend une borne inférieure de distance et une borne supérieure pour constituer le groupe. Si on veut une distance unique et pas un intervalle, il suffit que les deux bornes aient la même valeur.
# Renvoie un dataframe avec le nom du groupe et une chaine de caractères composée de tous les sites appartenant au groupe

group_of_distance <- function(df_dist,born_inf,born_sup){
  # Sélectionner uniquement les sites compris dans l'intervalle de distance 
  if(born_inf == born_sup){
    sub_dist_df <- df_dist %>% filter(distance == born_sup ) %>% 
      dplyr::select(site1, site2)
  }else{
    sub_dist_df <- df_dist %>% filter(distance > born_inf & distance <= born_sup ) %>% 
      dplyr::select(site1, site2)
  }
  # Construire un graphe où les sites sont reliés
  graph <- graph_from_data_frame(sub_dist_df, directed = FALSE)
  # Trouver les composantes connexes (groupes de sites reliés)
  components <- components(graph)
  # Extraire les groupes sous forme de liste
  groupes <- split(names(components$membership), components$membership)
  # Convertir en un dataframe lisible
  groupes_df <- data.frame(group = seq_along(groupes), sites = sapply(groupes, paste, collapse = ","))
  groupes_df$group = paste(groupes_df$group,groupes_df$sites,sep = "_")
  
  return(groupes_df)
  }



recap_group_distance <- function(df_florilege, df_groupe_dist, var_site_id, vars, var_group, sep = ";") {
  var_site_id_sym <- ensym(var_site_id)  # Transformer en symbole
  var_site_id_str <- as_string(var_site_id_sym)  # Transformer en chaîne pour join
  var_non_group <- setdiff(vars, var_group)  # Identifier les variables hors groupe
  
  # Préparer la correspondance des groupes
  group_map <- df_groupe_dist %>%
    mutate(sites = strsplit(sites, ",")) %>%  # Séparer les sites en liste
    unnest_longer(sites) %>%  # Transformer la liste en lignes
    mutate(!!var_site_id_sym := as.integer(sites)) %>%  # Créer une nouvelle colonne avec les ID des sites
    dplyr::select(group, !!var_site_id_sym)  # Garder les colonnes utiles
  
  # Associer les groupes aux données
  df_complet_groupe <- df_florilege %>%
    filter(!!var_site_id_sym %in% pull(group_map, !!var_site_id_sym)) %>%  # Vérifier présence dans group_map
    left_join(group_map, by = var_site_id_str) %>%  # Associer chaque site à son groupe
    dplyr::select(all_of(vars), group) %>%  # Sélectionner les variables d'intérêt
    distinct() %>%
    group_by(across(all_of(var_group)), group) %>%  # Grouper par les groupes et var_group
    summarise(across(all_of(var_non_group), ~paste(unique(.), collapse = sep)), .groups = "drop")
  
  return(df_complet_groupe)
}



graphs_group_distance <- function(df_complet_group, var_site_nom, var_site_id, var_site_coord, crs_utilise = 4326, SAVE = FALSE,PRINT = FALSE){
  
  # Convertir les coordonnées en objets sf (géométries)
  df_complet_group <- df_complet_group %>%
    mutate(geometry = st_as_sfc({{var_site_coord}}, crs = crs_utilise))
  
  # Boucle sur chaque groupe pour générer un plot
  list_graphs <- df_complet_group %>%
    group_split(group) %>%  # Diviser par groupe
    setNames(unique(df_complet_group$group)) %>%  # Nommer chaque élément de la liste par son groupe
    map(~ {
      group_name <- unique(.x$group)  # Nom du groupe
      
      p <- ggplot() +
        geom_sf(data = .x, aes(geometry = geometry), color = "red", size = 3, alpha = 0.5) +
        geom_sf_text(data = .x, aes(geometry = geometry, label = paste({{var_site_id}}," - ", {{var_site_nom}})), size = 3, color = "blue") +
        ggtitle(paste("Sites du groupe :", group_name)) +
        theme_minimal()
      
      if(PRINT){print(p)}  # Afficher le graphique
      
      if(SAVE){
      ggsave(filename = paste0("graph_", group_name, ".png"), plot = p, width = 8, height = 6, dpi = 300)
      } # Sauvegarde en PNG
      
      return(p) # Recupere le graphique dans la liste
    })
  return(list_graphs)
}

