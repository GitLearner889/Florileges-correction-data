library(here)
# Recup data
library(readxl)
# Graph
library(ggplot2)
library(patchwork)
library(cowplot)
library(ggvenn)
library(scales)
library(Polychrome)
library(ggpubr)
# Manipulation data
library(dplyr)
library(tidyr)
library(tidyverse)

library(stringr)
library(stringi)
library(rlang)
library(purrr)
library(reshape2)
library(units)
# Fancy
library(shiny)
# Data spatial
if (exists("is.spatial")) {
  library(igraph)
  library(tmap)
  library(sf)
  library(leaflet)
}
# Analysis
library(vegan)
if(exists("do.analysis")){
  library(lme4)
  library(ape)
  library(car)
  library(MASS)
  library(DHARMa)
  library(multcomp)
  library(emmeans)
  library(glmmTMB)
  library(performance)
}

