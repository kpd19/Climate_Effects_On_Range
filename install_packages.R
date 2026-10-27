################################################
## Install packages for the analysis 
################################################

## Install multiple packages
install.packages(c("tidyverse",
                   "raster","sp",'sf', 
                   "geosphere", "geodata", 'geonames',
                   'randomForest',
                   "foreach",  "doMPI", "doRNG",
                   "MESS", "pROC", "zoo", "deldir", "scale",
                   "scico", "cowplot", "gridExtra", , "RColorBrewer"),
                   dependencies = T)