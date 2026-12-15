

pacman::p_load(
  tidyverse, patchwork, scales, cli, lubridate, reprex,
  geosphere, reshape2, moderndive, skimr, ggridges, GGally, psych,
  raster, terra, sf, PBSmapping,
  knitr, kableExtra, grid, gridExtra, cowplot,
  DT, dygraphs, leaflet, plotly, rmapshaper,
  mapproj, maps, rnaturalearth, rnaturalearthdata, geodata,
  oce, pander, devtools,
  coin, mgcv, writexl, perm, ncdf4, dplyr, broom,lme4
)

# Set the directory
setwd("C:/Users/herri/OneDrive/Documents/GitHub/HerringScience.github.io/DFO Scripts/LengthWeight")

# Load the length-weight model
mod <- readRDS("L_WT_model.rds")

# Identify records missing coefficient a
newdat <- M %>% ## for missing data
  filter(is.na(a))

# Extract random effects
re <- ranef(mod)

# Predict log10 weight
newdat$log10_WT_pred <- predict(mod, newdata = newdat, re.form = NULL, allow.new.levels = TRUE) ## fills if available

# Extract fixed slope
b <- fixef(mod)["log10(LEN)"] # Fixed slope
# Calculate conditional intercept
newdat$conditional_intercept <- newdat$log10_WT_pred - b * log10(newdat$LEN) 
# Calculate coefficient a
newdat$a <- 10^newdat$conditional_intercept
# Assign coefficient b
newdat$b <- rep(b, length(newdat$SEASON))
# Assign correction factor
newdat$CF <- rep(1.001941, length(newdat$SEASON))
# Remove temporary prediction columns
newdat <- newdat %>% dplyr::select(-log10_WT_pred, -conditional_intercept)

