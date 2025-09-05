# Libraries --------------------------------------------------------------------

# Paths ----
# local project location
path <- "enter path"
# remote drive project location
HPCpath <- "enter alternative path"

# Packages ----
library(tidyverse)
library(data.table)
library(broom)
library(survey)       # CRAN
library(malariaAtlas) # CRAN
library(rdhs)         # remotes::install_github("ropensci/rdhs")
library(sf)
library(geodata)
library(terra)
library(raster)
library(gstat)
library(ggrepel)      # devtools::install_version("ggrepel", "0.9.2")
library(ggtext)
library(beepr)
library(scales)

# INLA
library(INLA)
# install.packages("INLA",
#                   repos = c(getOption("repos"),
#                           INLA = "https://inla.r-inla-download.org/R/stable"),
#                   dep = TRUE)
library(ggregplot) # devtools::install_github("https://github.com/gfalbery/ggregplot")
library(inlabru)   # for INLA maps
library(hipercow)  # for computer cluster: https://mrc-ide.github.io/hipercow/articles/hipercow.html


# Plotting
library(patchwork)
library(LaCroixColoR) # devtools::install_github('johannesbjork/LaCroixColoR')
library(MetBrewer)    # devtools::install_github('BlakeRMills/MetBrewer')

# print session info
devtools::session_info()
writeLines(capture.output(devtools::session_info()), "sessionInfo.txt")
