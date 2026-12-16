

## shoot off from .ncExtract for the sound speed sensitivity project


pacman::p_load(
  tidyverse, patchwork, scales, cli, lubridate, reprex,
  geosphere, reshape2, moderndive, skimr, ggridges, GGally, psych,
  raster, terra, sf, PBSmapping,
  knitr, kableExtra, grid, gridExtra, cowplot,
  DT, dygraphs, leaflet, plotly, rmapshaper,
  mapproj, maps, rnaturalearth, rnaturalearthdata, geodata,
  oce, pander, devtools, gsw, ggplot2,
  coin, mgcv, writexl, perm, ncdf4, dplyr, broom
)


# lets QC CTD_raw for duplicates:

setwd("C:/Users/herri/OneDrive/Documents/GitHub/HerringScience.github.io/Source Data")
# Load CSV file
CTD_raw <- read.csv("CTD_raw.csv")


setwd("C:/Users/herri/OneDrive/Documents/GitHub/HerringScience.github.io/Source Data/CTD/.nc")
# load search polys for boxes in plot:
search_polys <- readRDS("search_polys_allData.rds")


            # Extract all exact duplicate rows, including originals
            duplicates <- CTD_raw %>%
              group_by(across(everything())) %>%
              filter(n() > 1) %>%
              ungroup()
            
                          # Export to CSV
                          write.csv(duplicates, "CTD_duplicates.csv", row.names = FALSE)

# good no duplicates.

# Load data points:
                          
                          hsc_df <- readRDS("hsc_df.rds")
                          lurcher_df <- readRDS("lurcher_df.rds")
                          scots_df <- readRDS("scots_df.rds")
                          
# Plot map with cast locations
# Get land/coastline
land <- ne_countries(
  scale = "medium",
  returnclass = "sf"
)

# Combined map
ggplot() +
  
  # -------------------------
# Search polygons
# -------------------------
geom_sf(
  data = search_polys,
  aes(fill = area_poly),
  alpha = 0.25,
  colour = "black",
  linewidth = 0.8
) +
  
  # -------------------------
# Land
# -------------------------
geom_sf(
  data = land,
  fill = "grey90",
  colour = "grey60",
  linewidth = 0.3
) +
  
  # -------------------------
# Cast locations
# -------------------------
geom_point(
  data = hsc_df,
  aes(
    longitude, latitude,
    colour = Source,
    shape = Source
  ),
  alpha = 0.6,
  size = 2
) +
  
  geom_point(
    data = lurcher_df,
    aes(
      longitude, latitude,
      colour = Source,
      shape = Source
    ),
    size = 3
  ) +
  
  geom_point(
    data = scots_df,
    aes(
      longitude, latitude,
      colour = Source,
      shape = Source
    ),
    size = 2.5
  ) +
  
  # -------------------------
# Cast colours
# -------------------------
scale_colour_manual(
  values = c(
    "German Bank" = "#D55E00",
    "HSC" = "#0072B2",
    "Scots Bay" = "#CC79A7"
  )
) +
  
  # -------------------------
# Cast shapes
# -------------------------
scale_shape_manual(
  values = c(
    "German Bank" = 16,
    "HSC" = 17,
    "Scots Bay" = 18
  )
) +
  
  # -------------------------
# Polygon fill colours
# -------------------------
scale_fill_manual(
  values = c(
    "German Bank" = "#E69F00",
    "Scots Bay" = "#CC79A7"
  ),
  name = "Search Area"
) +
  
  # -------------------------
# Labels
# -------------------------
geom_text(
  data = data.frame(
    longitude = c(-66.4, -65.2),
    latitude = c(43.8, 45.5),
    label = c(
      "German Bank",
      "Scots Bay"
    )
  ),
  aes(
    longitude,
    latitude,
    label = label
  ),
  fontface = "bold",
  size = 4,
  colour = "black"
) +
  
  # -------------------------
# Map extent
# -------------------------
coord_sf(
  xlim = c(-67.5, -63),
  ylim = c(43, 46),
  expand = FALSE
) +
  
  labs(
    x = "Longitude (°W)",
    y = "Latitude (°N)",
    colour = NULL,
    shape = NULL,
    fill = "Search Area"
  ) +
  
  ggtitle("Cast Locations") +
  
  theme_bw(base_size = 11) +
  
  theme(
    panel.grid.major = element_line(
      colour = "grey85",
      linewidth = 0.2
    ),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(
      colour = "black",
      linewidth = 0.6
    ),
    axis.text = element_text(size = 8),
    axis.title = element_text(size = 10),
    
    legend.position = c(0.82, 0.22),
    legend.background = element_rect(
      fill = "white",
      colour = "grey70"
    ),
    legend.text = element_text(size = 8)
  )



## load data:

# Load RDS file
all_casts <- readRDS("all_casts.rds")
unique(all_casts$Year)


    # Remove Prince 5 observations
        all_casts <- all_casts %>%
          filter(is_prince5 == FALSE)


# we need to calculate sound speed. This involves converting depth to pressure, converting practical salinity to absolute salinity and temeperature to conservative temperature
        # References: (IOC et al., 2010; Roquet et al., 2015)
all_casts <- all_casts %>%
  mutate(
          # Convert depth (m) to pressure (dbar)
          # Depth and pressure are related but not identical. Depth is in meters and pressure is in decibars. Relationship depends on latitude as gravitational accelaration varies geographically. Negative sign neccesary as TEOS-10 defines underwater as negative.
    
          pressure = gsw_p_from_z(-depth, latitude),
     
          # now conversions for the measurements:     
                    # Convert Practical Salinity to Absolute Salinity
                    SA = gsw_SA_from_SP(
                      salinity,
                      pressure,
                      longitude,
                      latitude
                    ),
    
                    # Convert in-situ temperature to Conservative Temperature
                    CT = gsw_CT_from_t(
                      SA,
                      temperature,
                      pressure
                    ),
    
                              # Calculate sound speed (m/s)
                              sound_speed = gsw_sound_speed(
                                SA,
                                CT,
                                pressure
                              )
                            )

# step 2 - calculate average

sound_speed_29_30 <- all_casts %>%
  filter(
    depth >= 29,
    depth <= 30,
    !is.na(sound_speed)
  ) %>%
  group_by(cast, date, Year, area) %>%
  summarise(
    mean_sound_speed = mean(sound_speed),
    sd_sound_speed = sd(sound_speed),
    min_sound_speed = min(sound_speed),
    max_sound_speed = max(sound_speed),
    n = n(),
    .groups = "drop"
  )


# Export to CSV
setwd("C:/Users/herri/OneDrive/Documents/GitHub/HerringScience.github.io/Source Data/CTD/soundSpeed_Project")
write.csv(sound_speed_29_30, "soundSpeed.csv", row.names = FALSE)


# QC n - duplicates///
all_casts %>%
  filter(
    Year == 2026,
    depth >= 29,
    depth <= 30
  ) %>%
  select(
    cast,
    date,
    area,
    depth,
    temperature,
    salinity,
    sound_speed
  ) %>%
  arrange(cast, depth) %>%
  View()

# Identify repeated measurements
duplicates <- all_casts %>%
  filter(
    Year == 2026,
    depth >= 29,
    depth <= 30
  ) %>%
  count(
    cast,
    date,
    depth,
    temperature,
    salinity,
    sound_speed
  ) %>%
  filter(n > 1) %>%
  arrange(desc(n))

View(duplicates)




setwd("C:/Users/herri/OneDrive/Documents/GitHub/HerringScience.github.io/Source Data/CTD/soundSpeed_Project")

write.csv(sound_speed_29_30, "sound_speed_29_30.csv", row.names = FALSE)


### visual:

# Prepare data
sound_speed_plot <- sound_speed_29_30 %>%
  mutate(
    Month = factor(
      month(date, label = TRUE, abbr = TRUE),
      levels = month.abb
    ),
    Year = factor(Year)
  )

# Plot individual cast sound speeds
ggplot(
  sound_speed_plot,
  aes(
    x = date,
    y = mean_sound_speed,
    colour = area
  )
) +
  geom_point(
    size = 3,
    alpha = 0.8
  ) +
  
  # Separate panels by year
  facet_wrap(
    ~ Year,
    scales = "free_x"
  ) +
  
  # Ground colours
  scale_colour_manual(
    values = c(
      "German Bank" = "#D55E00",
      "Scots Bay" = "#0072B2"
    )
  ) +
  
  labs(
    title = "Sound Speed at 29–30 m by Cast",
    x = "Cast Date",
    y = "Mean Sound Speed (m/s)",
    colour = "Ground"
  ) +
  
  theme_bw(base_size = 12) +
  
  theme(
    strip.text = element_text(
      face = "bold",
      size = 11
    ),
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    ),
    legend.position = "right",
    panel.grid.minor = element_blank()
  )


### References

## IOC, SCOR and IAPSO, 2010: The international thermodynamic equation of
#seawater - 2010: Calculation and use of thermodynamic properties.
#Intergovernmental Oceanographic Commission, Manuals and Guides No. 56,
#UNESCO (English), 196 pp.  Available from the TEOS-10 web site.

### Roquet, F., G. Madec, T.J. McDougall, P.M. Barker, 2015: Accurate
#polynomial expressions for the density and specifc volume of seawater
#using the TEOS-10 standard. Ocean Modelling.
