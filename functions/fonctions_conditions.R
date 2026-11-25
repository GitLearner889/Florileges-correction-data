tibble_to_list <- function (df,site,time){result <- df %>%
  group_by({{site}}) %>%
  summarise(years = paste({{time}}, collapse = ","), .groups = "drop") %>%
  mutate(output = paste0({{site}}, " : ", years)) %>%
  pull(output)
return(result)
}



analyser_polygones <- function(df_sf,identifiant) {
  # Vérifier si df_sf contient des LINESTRING
  lines_sf <- df_sf %>% filter(st_geometry_type(geometry) == "LINESTRING")
  
  if (nrow(lines_sf) > 0) {
    cat("Conversion des LINESTRING en POLYGON...\n")
    # Convertir chaque LINESTRING en POLYGON en fermant la ligne
    polygons_from_lines <- lines_sf %>%
      mutate(geometry = st_polygonize(geometry)) %>%  # Transformer en POLYGON
      filter(!st_is_empty(geometry))  # Supprimer les cas où la conversion échoue
    
    # Ajouter les nouveaux POLYGON à df_sf
    df_sf <- bind_rows(df_sf, polygons_from_lines)
  }
  
  # Filtrer uniquement les polygones
  polygons_sf <- df_sf %>% filter(st_geometry_type(geometry) %in% c("POLYGON", "MULTIPOLYGON"))
  
  # Vérifier s'il y a au moins deux polygones
  if (nrow(polygons_sf) < 2) {
    cat("Pas assez de polygones pour effectuer l'analyse.\n")
    return(NULL)
  }
  # Récupérer les noms des sites
  sites <- as.character(polygons_sf[[as_string(ensym(identifiant))]])
  n_sites <- length(sites)
  # Calculer la surface de chaque polygone
  areas <- setNames(as.numeric(st_area(polygons_sf$geometry)), sites)
  # Initialiser les matrices
  size_ratio_matrix <- matrix(NA, nrow = n_sites, ncol = n_sites, dimnames = list(sites, sites))
  overlap_matrix <- matrix(NA, nrow = n_sites, ncol = n_sites, dimnames = list(sites, sites))
  # Remplir les matrices
  for (i in 1:n_sites) {
    for (j in 1:n_sites) {
      if (i != j) {  # Éviter les comparaisons d'un site avec lui-même
        # Ratio de taille
        size_ratio_matrix[i, j] <- areas[sites[i]] / areas[sites[j]]
        # Recouvrement mutuel
        inter_area <- as.numeric(st_area(st_intersection(polygons_sf$geometry[i], polygons_sf$geometry[j])))
        if(length(inter_area)== 0){ # si pas d'intersection entre les 2 polygones (ie inter_area = numeric(0))
          inter_area <- 0
        }
        overlap_matrix[i, j] <- (inter_area / areas[sites[i]]) * 100
      }
    }
  }
  # Retourner les matrices sous forme de liste
  return(list(
    size_ratio = size_ratio_matrix,
    overlap = overlap_matrix
  ))
}


