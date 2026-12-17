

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
# Extract all exact duplicate rows, including originals
duplicates <- CTD_raw %>%
  group_by(across(everything())) %>%
  filter(n() > 1) %>%
  ungroup()

# Export to CSV
write.csv(duplicates, "CTD_duplicates.csv", row.names = FALSE)

## make sure no '
# Check for cells starting with '
which(
  sapply(CTD_raw, function(x) grepl("^'", as.character(x))),
  arr.ind = TRUE
)



########################################

setwd("C:/Users/herri/OneDrive/Documents/GitHub/HerringScience.github.io/Source Data/CTD/savedDFs")
# load search polys for boxes in plot:
search_polys <- readRDS("search_polys_allData.rds")


           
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


### look at casts counts:

# per month and ground
sound_speed_29_30 %>%
  mutate(Month = month(date, label = TRUE, abbr = TRUE)) %>%
  distinct(cast, area, Month) %>%
  ggplot(aes(x = Month, fill = area)) +
  geom_bar(position = "dodge", colour = "black") +
  labs(
    title = "Number of CTD Casts per Month by Ground",
    x = "Month",
    y = "Number of Casts",
    fill = "Ground"
  ) +
  theme_minimal(base_size = 14)

# per month, year, ground
cast_counts <- sound_speed_29_30 %>%
  mutate(
    Year = year(date),
    Month = month(date, label = TRUE, abbr = TRUE)
  ) %>%
  distinct(cast, Year, Month, area) %>%
  count(Year, Month, area, name = "n_casts") %>%
  arrange(area, Year, Month)

ggplot(cast_counts, aes(x = Month, y = n_casts, fill = area)) +
  geom_col(position = "dodge") +
  facet_grid(area ~ Year) +
  scale_y_continuous(breaks = scales::breaks_width(1)) +
  labs(
    title = "Number of CTD Casts by Month, Year and Ground",
    x = "Month",
    y = "Number of Casts"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(size = 5, angle = 90, hjust = 1),
    axis.text.y = element_text(size = 7),
    axis.title = element_text(size = 10),
    strip.text = element_text(size = 8),
    plot.title = element_text(size = 12)
  )


## look at sound speeds per month
sound_speed_29_30 %>%
  mutate(Month = month(date, label = TRUE, abbr = TRUE)) %>%
  ggplot(aes(x = Month, y = mean_sound_speed, fill = area)) +
  geom_boxplot(alpha = 0.5, outlier.shape = NA) +
  geom_jitter(
    aes(colour = area),
    width = 0.15,
    size = 1.5,
    alpha = 0.7
  ) +
  geom_hline(
    yintercept = 1500,
    linetype = "dashed",
    colour = "red"
  ) +
  facet_wrap(~area, ncol = 1) +
  labs(
    title = "Monthly Variation in Sound Speed by Ground",
    subtitle = "CTD measurements at 29–30 m depth",
    x = "Month",
    y = "Sound Speed (m/s)",
    fill = "Ground",
    colour = "Ground"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(size = 9, angle = 45, hjust = 1),
    axis.text.y = element_text(size = 9),
    axis.title = element_text(size = 11),
    strip.text = element_text(size = 11),
    legend.position = "none"
  )

### Look at months between grounds

sound_speed_29_30 %>%
  mutate(Month = month(date, label = TRUE, abbr = TRUE)) %>%
  ggplot(aes(x = Month, y = mean_sound_speed, fill = area)) +
  geom_boxplot(
    position = position_dodge(width = 0.8),
    alpha = 0.5,
    outlier.shape = NA
  ) +
  geom_point(
    aes(colour = area),
    position = position_jitterdodge(
      jitter.width = 0.15,
      dodge.width = 0.8
    ),
    size = 1.5,
    alpha = 0.7
  ) +
  geom_hline(
    yintercept = 1500,
    linetype = "dashed",
    colour = "red"
  ) +
  labs(
    title = "Monthly Sound Speed by Ground",
    subtitle = "CTD measurements at 29–30 m",
    x = "Month",
    y = "Sound Speed (m/s)",
    fill = "Ground",
    colour = "Ground"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(size = 9, angle = 45, hjust = 1),
    axis.text.y = element_text(size = 9),
    axis.title = element_text(size = 11),
    legend.position = "top"
  )



### look at range per ground


ggplot(sound_speed_29_30, aes(x = mean_sound_speed)) +
  geom_histogram(
    binwidth = 0.5,
    fill = "steelblue",
    color = "black",
    alpha = 0.8
  ) +
  geom_vline(
    xintercept = 1500,
    linetype = "dashed",
    color = "red",
    linewidth = 1
  ) +
  facet_wrap(~ area, scales = "fixed") +
  labs(
    title = "Distribution of Sound Speeds by Ground",
    subtitle = "Red dashed line = standard sound speed (1500 m/s)",
    x = "Mean Sound Speed (m/s)",
    y = "Number of Casts"
  ) +
  theme_bw() +
  theme(
    strip.text = element_text(size = 12, face = "bold"),
    plot.title = element_text(hjust = 0.5)
  )



### alternate
ggplot(sound_speed_29_30,
       aes(x = area, y = mean_sound_speed, fill = area)) +
  geom_boxplot(alpha = 0.6) +
  geom_jitter(
    width = 0.15,
    alpha = 0.4,
    size = 1.5
  ) +
  geom_hline(
    yintercept = 1500,
    linetype = "dashed",
    color = "red",
    linewidth = 1
  ) +
  labs(
    title = "Sound Speed Variability by Ground",
    subtitle = "Red dashed line = standard sound speed (1500 m/s)",
    x = "Ground",
    y = "Mean Sound Speed (m/s)"
  ) +
  theme_bw() +
  theme(legend.position = "none")



### how has sound speed changed over time?


ggplot(sound_speed_29_30,
       aes(x = Year, y = mean_sound_speed)) +
  
  geom_point(
    aes(color = area),
    alpha = 0.5,
    size = 2
  ) +
  
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "black",
    linewidth = 1
  ) +
  
  geom_hline(
    yintercept = 1500,
    linetype = "dashed",
    color = "red"
  ) +
  
  facet_wrap(~ area) +
  
  scale_x_continuous(
    breaks = seq(
      min(sound_speed_29_30$Year, na.rm = TRUE),
      max(sound_speed_29_30$Year, na.rm = TRUE),
      by = 1
    )
  ) +
  
  labs(
    title = "Temporal Trends in Sound Speed by Ground",
    subtitle = "Calculated sound speeds at 29-30 m depth",
    x = "Year",
    y = "Mean Sound Speed (m/s)"
  ) +
  
  theme_bw() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1)
  )


## annual variability:

ggplot(sound_speed_29_30,
       aes(x = factor(Year),
           y = mean_sound_speed,
           fill = area)) +
  
  geom_boxplot(alpha = 0.7) +
  
  geom_hline(
    yintercept = 1500,
    linetype = "dashed",
    color = "red"
  ) +
  
  facet_wrap(~ area) +
  
  labs(
    title = "Annual Variability in Sound Speed by Ground",
    x = "Year",
    y = "Mean Sound Speed (m/s)"
  ) +
  
  theme_bw() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1)
  )


################################ Let's do some stats!


sound_speed_29_30 %>%
  group_by(area, Year) %>%
  summarise(
    n_casts = n(),
    mean_speed = mean(mean_sound_speed, na.rm = TRUE),
    sd_speed = sd(mean_sound_speed, na.rm = TRUE),
    min_speed = min(mean_sound_speed, na.rm = TRUE),
    max_speed = max(mean_sound_speed, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  print(n = Inf)

sound_speed_29_30 %>%
  count(area, Year, n) %>%
  print(n = Inf)


### Data prep
sound_stats <- sound_speed_29_30 %>%
  mutate(
    area = factor(area),
    Year = factor(Year),
    Month = factor(month(date))
  ) %>%
  filter(
    !is.na(mean_sound_speed),
    !is.na(area),
    !is.na(Year),
    !is.na(Month)
  )

## Model fitting
# Are there significant differences in sound speed between grounds and years after accounting for the month of sampling?
#Importantly, year is treated as a categorical variable, so you are testing differences between individual years rather than assuming a linear trend.
model1 <- lm(
  mean_sound_speed ~ area + Year + Month,
  data = sound_stats
)

summary(model1)

library(car)

Anova(model1, type = 2)

## Determine WHICH grounds and years differ

library(emmeans)
# Compare grounds
emmeans(model1, pairwise ~ area, adjust = "tukey")
# Compare years
emmeans(model1, pairwise ~ Year, adjust = "tukey")



# Test whether changes over time differ between grounds
# Caution: Only use this interaction model if you have adequate observations across the ground-year combinations. Missing combinations or very sparse sampling can make some comparisons impossible or unreliable.

model2 <- lm(
  mean_sound_speed ~ area * Year + Month,
  data = sound_stats
)

Anova(model2, type = 2)

emmeans(
  model2,
  pairwise ~ Year | area,
  adjust = "tukey"
)


# visualize model results:

model_results <- as.data.frame(
  emmeans(model2, ~ Year | area)
)

ggplot(
  model_results,
  aes(
    x = Year,
    y = emmean,
    group = area,
    color = area
  )
) +
  geom_point(size = 2.5) +
  geom_line(linewidth = 0.8) +
  geom_errorbar(
    aes(
      ymin = lower.CL,
      ymax = upper.CL
    ),
    width = 0.2
  ) +
  geom_hline(
    yintercept = 1500,
    linetype = "dashed",
    color = "red"
  ) +
  facet_wrap(~ area) +
  labs(
    title = "Sound Speed Differences Between Years and Grounds",
    subtitle = "Model-adjusted means with 95% confidence intervals",
    x = "Year",
    y = "Estimated Sound Speed (m/s)"
  ) +
  theme_bw() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1)
  )


### check model assumptions:Before interpreting the p-values, examine the residuals.

par(mfrow = c(2, 2))

plot(model1)

par(mfrow = c(1, 1))


##Sensitivity analysis: Does the number of measurements matter? Since some cast averages are based on only one measurement, I would repeat the analysis using only casts with at least two measurements.

sound_stats_2plus <- sound_stats %>%
  filter(n >= 2)

model_sensitivity <- lm(
  mean_sound_speed ~ area + Year + Month,
  data = sound_stats_2plus
)

car::Anova(model_sensitivity, type = 2)

##Compare these results with your original model. If the conclusions remain similar, that provides some reassurance that casts with only one measurement are not driving the findings. This is a sensitivity check, not a reason to automatically exclude single-measurement casts.


### How many casts do you have per ground, per year, and per month?
sound_speed_29_30 %>%
  mutate(Month = lubridate::month(date)) %>%
  count(area, Year, Month) %>%
  arrange(area, Year, Month) %>%
  print(n = Inf)










############################# 2nd round:

# Test whether sound speeds differ from 1500 m/s

sound_speed_29_30 %>%
  group_by(area) %>%
  group_modify(~ broom::tidy(
    t.test(.x$mean_sound_speed, mu = 1500)
  ))


#There is very strong statistical evidence that the mean calculated sound speed at 29–30 m differs from the standard 1500 m/s on both grounds.
#However, this doesn't yet establish whether that difference meaningfully affects acoustic biomass estimates.


# Do sound speeds differ between grounds?
# welch two sample t-test:
t.test(
  mean_sound_speed ~ area,
  data = sound_speed_29_30,
  var.equal = FALSE
)

# There is no statistically significant difference in mean sound speed between German Bank and Scots Bay.




# Do sound speeds differ between years?
library(car)

sound_stats <- sound_speed_29_30 %>%
  mutate(
    Year = factor(Year),
    area = factor(area)
  )

model_year <- lm(
  mean_sound_speed ~ area + Year,
  data = sound_stats
)

car::Anova(model_year, type = 2)



# Which years differ significantly?
# Tukey-adjusted pairwise comparison to identify which years differ

library(emmeans)

year_comparisons <- emmeans(model_year, pairwise ~ Year, adjust = "tukey")

summary(year_comparisons$contrasts)

#2022 different from 2017 and 2019




# Is there a long-term trend in sound speed?
sound_trend <- sound_speed_29_30 %>%
  mutate(
    Year = as.numeric(Year),
    area = factor(area)
  )

trend_model <- lm(
  mean_sound_speed ~ Year + area,
  data = sound_trend
)

summary(trend_model)

## sound speed is increasing very slightly over time.




## Do the grounds have different temporal trends?
# This is worth checking because German Bank and Scots Bay might have different rates of change.

trend_interaction <- lm(
  mean_sound_speed ~ Year * area,
  data = sound_trend
)

summary(trend_interaction)



### Check the model assumptions
## Before drawing conclusions from these statistical tests, let's check whether the residuals meet the assumptions of linear regression.

par(mfrow = c(2, 2))

plot(trend_interaction)

par(mfrow = c(1, 1))



## investigate unusual observations:

sound_trend %>%
  mutate(
    observation = row_number()
  ) %>%
  filter(observation %in% c(54, 96, 110)) %>%
  select(
    observation,
    cast,
    date,
    Year,
    area,
    mean_sound_speed,
    min_sound_speed,
    max_sound_speed,
    n
  )

### all the unusual values are in June in Scots Bay... makes sense colder.

## Check how many measurements contributed to these means
sound_trend %>%
  mutate(observation = row_number()) %>%
  filter(observation %in% c(54, 96, 110)) %>%
  select(
    observation,
    date,
    mean_sound_speed,
    sd_sound_speed,
    min_sound_speed,
    max_sound_speed,
    n
  ) %>%
  print(width = Inf)

## these do not appear to be outliers - true results.



## Check whether these observations influence the temporal trend
# Original model
summary(trend_model)

# Sensitivity model excluding observations 54, 96 and 110
trend_sensitivity <- lm(
  mean_sound_speed ~ Year + area,
  data = sound_trend[-c(54, 96, 110), ]
)

summary(trend_sensitivity)

# Results: Do the unusually low values influence the trend?
# Interestingly, removing those three observations makes the increasing trend stronger, not weaker.
# The increasing trend isn't being driven by those three unusually low sound speeds.




# is the trend is affected by the uneven number of casts collected each year?
# sensitivity Check the trend using annual averages

annual_means <- sound_speed_29_30 %>%
  group_by(area, Year) %>%
  summarise(
    mean_speed = mean(mean_sound_speed, na.rm = TRUE),
    n_casts = sum(!is.na(mean_sound_speed)),
    .groups = "drop"
  )

annual_model <- lm(
  mean_speed ~ Year + area,
  data = annual_means
)

summary(annual_model)

# Results: Does the increasing trend persist when years are weighted equally?
#The estimated trend is still positive, but it is no longer statistically significant.

#Both models suggest increasing sound speeds over time.
#The estimated increases are similar, approximately 0.3–0.36 m/s per year.
#However, the statistical evidence is weaker when each ground-year contributes equally.
#The annual model also has fewer observations (20 versus 151), which reduces statistical power.
#My interpretation: There is some evidence of increasing sound speeds between 2017 and 2026, but the trend is not robustly statistically significant across analytical approaches.
#For your main research question, the more compelling finding remains that calculated sound speeds are consistently lower than the assumed 1500 m/s.

## another factor is that surveys are getting consistently earlier in Scots Bay so are offsetting any warming trend.


##How much do sound speeds vary within each ground?
sound_speed_29_30 %>%
  group_by(area) %>%
  summarise(
    n_casts = n(),
    mean_speed = mean(mean_sound_speed, na.rm = TRUE),
    sd_speed = sd(mean_sound_speed, na.rm = TRUE),
    min_speed = min(mean_sound_speed, na.rm = TRUE),
    max_speed = max(mean_sound_speed, na.rm = TRUE),
    mean_deviation_1500 = mean(mean_sound_speed - 1500, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  print(width = Inf)

# GB and SB on average similar, but SB has greater range 




# Is variability significantly different between grounds?
# Let's test whether Scots Bay has significantly greater sound speed variability than German Bank.
# I recommend a Levene's test, which is less sensitive to departures from normality than a traditional F-test.

leveneTest(
  mean_sound_speed ~ area,
  data = sound_speed_29_30,
  center = median
)

# Yes, SB has greater variability - makes sense with the greater seasonal range.




### Does variability differ between years?

sound_stats <- sound_speed_29_30 %>%
  mutate(
    Year = factor(Year),
    area = factor(area)
  )

leveneTest(
  mean_sound_speed ~ interaction(area, Year),
  data = sound_stats,
  center = median
)
















### References

## IOC, SCOR and IAPSO, 2010: The international thermodynamic equation of
#seawater - 2010: Calculation and use of thermodynamic properties.
#Intergovernmental Oceanographic Commission, Manuals and Guides No. 56,
#UNESCO (English), 196 pp.  Available from the TEOS-10 web site.

### Roquet, F., G. Madec, T.J. McDougall, P.M. Barker, 2015: Accurate
#polynomial expressions for the density and specifc volume of seawater
#using the TEOS-10 standard. Ocean Modelling.
