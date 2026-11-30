# Correction des données Florilèges

## Organisation du projet

Ce projet est organisé en 5 dossiers principaux, eux-mêmes divisés en sous-dossier. Ces 5 dossiers principaux sont les suivants :

- **Data** : toutes les données utilisées dans le projet (données brutes florilèges, données TaxRef, données de traits, données de paysage, etc.).

- **Functions** : bibliothèques de fonctions écrites à la main qui peuvent être mobilisées dans plusieurs codes différents.

- **Output** : tables, figures, etc. qui ont été générées par les scripts de ce projet.

- **Programs** : tous les codes de support, i.e. qui ne servent pas à répondre à une question scientifique et/ou exploratoire. En particulier les codes qui servent à formater les données.

- **Scripts**: tous les codes qui ont une finalité propre : analyses, explorations, graphiques, etc.

## Programs 

- *libraries* : rassemble tous les packages nécessaires pour faire fonctionner l'ensemble du projet **(actif, complet)**

- *data_recovery* : récupère et scinde le jeu de données en deux tables, une rassemblant les observations de plantes (une ligne = une observation), une rassemblant les informations relatives aux sessions et aux sites (une ligne = une session).

- *correction_flore-V2* : enlève les données superflues, harmonise les noms d’espèces, fusionne les données redondantes et calcule les indices écologiques des relevés.

- *filtre_gestion_NAper-V2* : harmonise et corrige les données de gestion, fusionne les sites identiques, crée des filtres sur la période des relevés, la position des sites et ajoute des données relatives aux régions écologiques et administratives.

- *data_paysage* : extrait et calcule les données de paysages OSO.

- *creation_donnees_AN* : crée un jeu de données prêt pour l’analyse en fusionnant toutes les données précédemment récupérées, formatées et corrigées, en y ajoutant les valeurs de traits par relevés, et en filtrant les gestions a priori non intéressantes (fauche & pâturage, gestion incomplète).

- *palettes_gestions-V2* : ensemble de palettes codées pour être utilisées dans des graphiques (sur la compatibilité des gestions & les pratiques de gestions).

## Functions

- *function_operation_flore* : librairie de fonctions pour : fusionner les observations redondantes ; calculer l'abondance totale par espèce par relevé ; créer une matrice session/espèces ; calculer les indices de diversité écologique.

- *function_conditions* : librairie de fonctions pour :

- *mise_en_forme-V3* : librairie de fonctions pour uniformiser et clarifier les valeurs de toutes les données de gestion et de travail du site.

- *functions_positions_std_V1.1* : librairie de fonctions pour récupérer, traiter et corriger les données géographiques. Ainsi que des fonctions pour calculer des matrices de distances et faire des clusters de distances.

## Data

Le dossier **data** rassemble plusieurs sous-sous-dossiers eux-mêmes inclus dans le sous-dossier rdata.

- *cartes-shapefile* : ensemble des dossiers shapefile sur les biogéorégions, les grandes régions écologiques, les départements français et les régions françaises

- *data_analyse* : jeux de données Florilèges possibles d'être utilisés directement pour l'analyse.

- *data_flore* : données relatives à la flore, c'est-à-dire, table de correspondances TaxRef & tables de traits.

- *data_florileges* : données du jeu de données Florilèges, avec dernière extraction effectuée et jeu de données historique pour corriger les données d'exportations des résidus de fauche.

- *data_paysage* : données OSO 2021.

- *tables_filtres* : tables pour effectuer les filtres des données, c'est-à-dire, deux tables pour tester la compatibilité de la fauche et du pâturage, une table sur les relevés redondants et une table sur les sites identiques.
