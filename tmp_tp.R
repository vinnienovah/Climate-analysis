
# Setting working directory -----------------------------------------------

# setwd("C:/Users/Administrator/Desktop/CEMA Internship June 2025/Malnutition with Climate Project") #for my laptop
setwd("~/Desktop/Malnutition with Climate Project") # for iMac

###########################################################################
# Loading the necessary packages ------------------------------------------
###########################################################################

library(pacman)
p_load(readr,
       readxl,
       stringr, 
       lubridate,
       bulkreadr,
       dplyr,
       tidyr,
       janitor,
       tidyverse,
       ggplot2,
       patchwork,
       sf,
       naniar,
       flextable,
       rnaturalearth,
       rnaturalearthdata,
       corrplot,
       reshape2,
       forcats,
       gridExtra,
       scales,
       patchwork,
       zoo,
       gam,
       mgcv,
       KFAS,
       forecast,
       knitr,
       kableExtra,
       extRemes,
       broom
)


# Reading in the dataset --------------------------------------------------

df <-read_csv("temp_precip.csv")

View(df)



##############################################################################
# Add season column matching your analysis needs
df <- df %>%
  mutate(season = case_when(
    month %in% c(3, 4, 5)        ~ "MAM",      # Long Rains
    month %in% c(6, 7, 8, 9)     ~ "CoolDry",  # Cool Dry Season  
    month %in% c(10, 11, 12)     ~ "OND",      # Short Rains
    month %in% c(1, 2)           ~ "WarmDry",  # Warm Dry Season
    TRUE                         ~ NA_character_
  ))

# Verify
table(df$season, df$month)
###################################



# ============================================================================
# PART 1: Monthly Rainfall Analysis
# ============================================================================

# --- Prepare monthly summary with error bars ---
monthly_avg <- df %>%
  group_by(month_name) %>%
  summarise(
    mean_precip = mean(total_precip, na.rm = TRUE),
    sd_precip   = sd(total_precip, na.rm = TRUE),
    n           = n(),
    .groups = "drop"
  ) %>%
  mutate(se_precip = sd_precip / sqrt(n))  # standard error

# --- Long-term mean (horizontal line) ---
long_term_mean <- mean(df$total_precip, na.rm = TRUE)

# --- Reorder month_name to make sure it starts from Jan to Dec ---
monthly_avg$month_name <- factor(monthly_avg$month_name,
                                 levels = c("Jan", "Feb", "Mar", "Apr", "May", 
                                            "Jun", "Jul", "Aug", "Sep", "Oct", 
                                            "Nov", "Dec"))

# --- Plot with error bars and horizontal mean line ---
ggplot(monthly_avg, aes(x = month_name, y = mean_precip)) +
  geom_col(fill = "salmon") +
  geom_errorbar(aes(ymin = mean_precip - se_precip,
                    ymax = mean_precip + se_precip),
                width = 0.2, color = "black") +
  geom_line(aes(group = 1), color = "magenta", linewidth = 1.2) +
  geom_point(color = "magenta") +
  geom_hline(yintercept = long_term_mean,
             linetype = "dashed", color = "black", linewidth = 1) +
  labs(
    title = "Kenya Mean Monthly Rainfall (1950–2024)",
    y = "Mean monthly rainfall (mm)", x = "Month"
  ) +
  theme_minimal(base_family = "Arial") +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 13)
  )


# ============================================================================
# PART 2: Monthly Rainfall by County
# ============================================================================

# --- Prepare monthly summary with error bars for each county ---
monthly_avg_county <- df %>%
  group_by(county, month_name) %>%
  summarise(
    mean_precip = mean(total_precip, na.rm = TRUE),
    sd_precip   = sd(total_precip, na.rm = TRUE),
    n           = n(),
    .groups = "drop"
  ) %>%
  mutate(se_precip = sd_precip / sqrt(n))  # standard error

# --- Long-term mean (horizontal line) ---
long_term_mean <- mean(df$total_precip, na.rm = TRUE)

# --- Reorder month_name to make sure it starts from Jan to Dec ---
monthly_avg_county$month_name <- factor(
  monthly_avg_county$month_name,
  levels = c(
    "Jan",
    "Feb",
    "Mar",
    "Apr",
    "May",
    "Jun",
    "Jul",
    "Aug",
    "Sep",
    "Oct",
    "Nov",
    "Dec"
  )
)

# Create the plot
p_rainfall_county <- ggplot(monthly_avg_county, aes(x = month_name, y = mean_precip)) +
  geom_col(fill = "salmon") +
  geom_errorbar(aes(ymin = mean_precip - se_precip,
                    ymax = mean_precip + se_precip),
                width = 0.2, color = "black") +
  geom_line(aes(group = 1), color = "magenta", linewidth = 1.2) +
  geom_point(color = "magenta") +
  geom_hline(yintercept = long_term_mean,
             linetype = "dashed", color = "black", linewidth = 1) +
  facet_wrap(~ county, scales = "free_y") +
  labs(
    title = "Mean Monthly Rainfall by County (1950–2024)",
    y = "Mean monthly rainfall (mm)", x = "Month"
  ) +
  theme_classic(base_family = "Arial") +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    axis.text = element_text(size = 7),
    axis.title = element_text(size = 13),
    strip.text = element_text(size = 8, face = "bold")
  )

# Save the plot
ggsave("Outputs/rainfall_monthly_by_county.png", p_rainfall_county, 
       width = 18, height = 12, dpi = 300, bg = "white")



# ============================================================================
# PART 3: Selected Counties Analysis
# ============================================================================

# Define the groups of counties
arid_asal <- c("Mandera", "Wajir", "Isiolo", "Tana River", "Garissa",
               "Turkana", "Marsabit", "Samburu", "Baringo")

semi_arid_asal <- c("Tharaka Nithi", "Embu", "Kajiado", "Kilifi", "Kitui", "Kwale",
                    "Laikipia", "Lamu", "Makueni", "Meru", "Narok", "Nyeri",
                    "Taita Taveta", "West Pokot")

urban <- c("Nairobi", "Mombasa", "Kisumu")

# Combine into one variable
selected_counties <- c(arid_asal, semi_arid_asal, urban)


# --- Filter data for these counties
df_filtered <- df %>%
  filter(county %in% c(arid_asal, semi_arid_asal, urban))

# --- Prepare monthly summary with error bars for the filtered counties
monthly_avg_filtered <- df_filtered %>%
  group_by(county, month_name) %>%
  summarise(
    mean_precip = mean(total_precip, na.rm = TRUE),
    sd_precip   = sd(total_precip, na.rm = TRUE),
    n           = n(),
    .groups = "drop"
  ) %>%
  mutate(se_precip = sd_precip / sqrt(n))  # standard error

# --- Long-term mean (horizontal line) ---
long_term_mean <- mean(df$total_precip, na.rm = TRUE)

# --- Reorder month_name to make sure it starts from Jan to Dec
monthly_avg_filtered$month_name <- factor(
  monthly_avg_filtered$month_name,
  levels = c(
    "Jan",
    "Feb",
    "Mar",
    "Apr",
    "May",
    "Jun",
    "Jul",
    "Aug",
    "Sep",
    "Oct",
    "Nov",
    "Dec"
  )
)

# Create the plot
p_rainfall_groups <- ggplot(monthly_avg_filtered, aes(x = month_name, y = mean_precip)) +
  geom_col(fill = "salmon") +
  geom_errorbar(aes(ymin = mean_precip - se_precip,
                    ymax = mean_precip + se_precip),
                width = 0.2, color = "black") +
  geom_line(aes(group = 1), color = "magenta", linewidth = 1.2) +
  geom_point(color = "magenta") +
  geom_hline(yintercept = long_term_mean,
             linetype = "dashed", color = "black", linewidth = 1) +
  facet_wrap(~ county, scales = "free_y") +
  labs(
    title = "Mean Monthly Rainfall for Selected Counties in Kenya (1950–2024)",
    y = "Mean monthly rainfall (mm)", x = "Month"
  ) +
  theme_classic(base_family = "Arial") +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    axis.text = element_text(size = 7),
    axis.title = element_text(size = 10),
    strip.text = element_text(size = 10, face = "bold")
  )

# Save the plot
ggsave("Outputs/rainfall_monthly_selected_counties.png", p_rainfall_groups, 
       width = 18, height = 12, dpi = 300, bg = "white")

# ============================================================================
# PART 4: Seasonal Rainfall Trends (Kenya-wide)
# ============================================================================

# --- Define wet and dry seasons ---
df_seasonal <- df %>%
  mutate(season = case_when(
    month %in% c(3,4,5,10,11,12) ~ "Wet",   # MAM + OND
    TRUE ~ "Dry"                            # JJAS + JF
  )) %>%
  group_by(county, year, season) %>%
  summarise(
    seasonal_precip = sum(total_precip, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(names_from = season, values_from = seasonal_precip)

# --- Compute moving averages (national mean as example) ---
annual_seasonal <- df_seasonal %>%
  group_by(year) %>%
  summarise(
    wet = mean(Wet, na.rm = TRUE),
    dry = mean(Dry, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    wet_ma3 = rollmean(wet, 3, fill = NA, align = "right"),
    dry_ma3 = rollmean(dry, 3, fill = NA, align = "right")
  )

# --- Plot (SAS-style needle + spline) ---
# Create the plot
p_seasonal_trends <- ggplot(annual_seasonal, aes(x = year)) +
  # Needle plots
  geom_linerange(aes(ymin = 1, ymax = wet/mean(wet, na.rm = TRUE), color = "Wet"),
                 linewidth = 0.4) +
  geom_linerange(aes(ymin = 1, ymax = dry/mean(dry, na.rm = TRUE), color = "Dry"),
                 linewidth = 0.4, linetype = "dashed") +
  # Moving average lines
  geom_line(aes(y = wet_ma3/mean(wet, na.rm = TRUE), color = "Wet"),
            linewidth = 1.2) +
  geom_line(aes(y = dry_ma3/mean(dry, na.rm = TRUE), color = "Dry"),
            linewidth = 1.2) +
  labs(
    title = "Trend in Wet and Dry Season Rainfall (Kenya)",
    x = "Year",
    y = "Rainfall (normalized by mean)",
    color = "Season"
  ) +
  scale_color_manual(values = c("Dry" = "red", "Wet" = "blue")) +
  theme_minimal(base_family = "Arial") +
  theme(
    plot.title = element_text(size = 14, hjust = 0.5, face = "bold"),
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 13),
    legend.position = "bottom",
    strip.text = element_text(size = 10, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# Save the plot
ggsave("Outputs/rainfall_seasonal_trends.png", p_seasonal_trends, 
       width = 12, height = 7, dpi = 300, bg = "white")

# ============================================================================
# ============================================================================

# --- Define wet and dry seasons ---
df_seasonal <- df %>%
  mutate(season = case_when(
    month %in% c(3,4,5,10,11,12) ~ "Wet",   # MAM + OND
    TRUE ~ "Dry"                            # JJAS + JF
  )) %>%
  group_by(county, year, season) %>%
  summarise(
    seasonal_precip = sum(total_precip, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(names_from = season, values_from = seasonal_precip)

# --- Compute moving averages (national mean) ---
annual_seasonal <- df_seasonal %>%
  group_by(year) %>%
  summarise(
    wet = mean(Wet, na.rm = TRUE),
    dry = mean(Dry, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    wet_ma3 = rollmean(wet, 3, fill = NA, align = "right"),
    dry_ma3 = rollmean(dry, 3, fill = NA, align = "right")
  )

# --- Create National-level Projections ---
create_national_projections <- function(data, projection_years = 25) {
  
  max_year <- max(data$year)
  future_years <- (max_year + 1):(max_year + projection_years)
  
  # --- WET SEASON MODELS ---
  gam_wet <- gam(wet ~ s(year, k = 10), data = data)
  ts_wet <- ts(data$wet, start = min(data$year))
  arima_wet <- auto.arima(ts_wet, seasonal = FALSE)
  forecast_wet <- forecast(arima_wet, h = projection_years)
  poly_wet <- lm(wet ~ poly(year, 3), data = data)
  
  # --- DRY SEASON MODELS ---
  gam_dry <- gam(dry ~ s(year, k = 10), data = data)
  ts_dry <- ts(data$dry, start = min(data$year))
  arima_dry <- auto.arima(ts_dry, seasonal = FALSE)
  forecast_dry <- forecast(arima_dry, h = projection_years)
  poly_dry <- lm(dry ~ poly(year, 3), data = data)
  
  # --- CREATE PREDICTIONS ---
  future_df <- data.frame(year = future_years)
  
  # GAM predictions
  gam_wet_pred <- predict(gam_wet, newdata = future_df, se.fit = TRUE)
  gam_dry_pred <- predict(gam_dry, newdata = future_df, se.fit = TRUE)
  
  # Polynomial predictions
  poly_wet_pred <- predict(poly_wet, newdata = future_df, interval = "confidence")
  poly_dry_pred <- predict(poly_dry, newdata = future_df, interval = "confidence")
  
  # ARIMA predictions
  arima_wet_mean <- as.numeric(forecast_wet$mean)
  arima_wet_lwr <- as.numeric(forecast_wet$lower[, 2])
  arima_wet_upr <- as.numeric(forecast_wet$upper[, 2])
  
  arima_dry_mean <- as.numeric(forecast_dry$mean)
  arima_dry_lwr <- as.numeric(forecast_dry$lower[, 2])
  arima_dry_upr <- as.numeric(forecast_dry$upper[, 2])
  
  # --- ENSEMBLE ---
  projections <- tibble(
    year = future_years,
    wet_pred = (gam_wet_pred$fit + poly_wet_pred[, "fit"] + arima_wet_mean) / 3,
    wet_lwr = pmin(
      gam_wet_pred$fit - 1.96 * gam_wet_pred$se.fit,
      poly_wet_pred[, "lwr"],
      arima_wet_lwr
    ),
    wet_upr = pmax(
      gam_wet_pred$fit + 1.96 * gam_wet_pred$se.fit,
      poly_wet_pred[, "upr"],
      arima_wet_upr
    ),
    dry_pred = (gam_dry_pred$fit + poly_dry_pred[, "fit"] + arima_dry_mean) / 3,
    dry_lwr = pmin(
      gam_dry_pred$fit - 1.96 * gam_dry_pred$se.fit,
      poly_dry_pred[, "lwr"],
      arima_dry_lwr
    ),
    dry_upr = pmax(
      gam_dry_pred$fit + 1.96 * gam_dry_pred$se.fit,
      poly_dry_pred[, "upr"],
      arima_dry_upr
    )
  )
  
  return(projections)
}

# --- Generate projections ---
cat("Computing national rainfall projections...\n")
national_projections <- create_national_projections(annual_seasonal, projection_years = 25)

# --- Plot with historical + projections ---
p_national_with_projection <- ggplot() +
  # ========== HISTORICAL (ORIGINAL STYLE) ==========
# Needle plots
geom_linerange(data = annual_seasonal,
               aes(x = year, ymin = 1, ymax = wet/mean(wet, na.rm = TRUE), color = "Wet"),
               linewidth = 0.4) +
  geom_linerange(data = annual_seasonal,
                 aes(x = year, ymin = 1, ymax = dry/mean(dry, na.rm = TRUE), color = "Dry"),
                 linewidth = 0.4, linetype = "dashed") +
  
  # Moving average lines
  geom_line(data = annual_seasonal,
            aes(x = year, y = wet_ma3/mean(wet, na.rm = TRUE), color = "Wet"),
            linewidth = 1.2) +
  geom_line(data = annual_seasonal,
            aes(x = year, y = dry_ma3/mean(dry, na.rm = TRUE), color = "Dry"),
            linewidth = 1.2) +
  
  # ========== PROJECTIONS (ADVANCED MODELS) ==========
# Confidence intervals
geom_ribbon(data = national_projections,
            aes(x = year, 
                ymin = wet_lwr/mean(annual_seasonal$wet, na.rm = TRUE), 
                ymax = wet_upr/mean(annual_seasonal$wet, na.rm = TRUE)),
            fill = "blue", alpha = 0.2) +
  geom_ribbon(data = national_projections,
              aes(x = year, 
                  ymin = dry_lwr/mean(annual_seasonal$dry, na.rm = TRUE), 
                  ymax = dry_upr/mean(annual_seasonal$dry, na.rm = TRUE)),
              fill = "red", alpha = 0.2) +
  
  # Projection lines (dashed)
  geom_line(data = national_projections,
            aes(x = year, y = wet_pred/mean(annual_seasonal$wet, na.rm = TRUE), 
                color = "Wet"),
            linewidth = 1.2, linetype = "dashed") +
  geom_line(data = national_projections,
            aes(x = year, y = dry_pred/mean(annual_seasonal$dry, na.rm = TRUE), 
                color = "Dry"),
            linewidth = 1.2, linetype = "dashed") +
  
  # Vertical separator
  geom_vline(xintercept = max(annual_seasonal$year) + 0.5,
             linetype = "dotted", color = "gray40", linewidth = 0.7) +
  
  # Annotation
  annotate("text", 
           x = max(annual_seasonal$year) + 2, 
           y = 1.3, 
           label = "Projected →", 
           hjust = 0, 
           color = "gray40", 
           size = 4, 
           fontface = "italic") +
  
  labs(
    title = "Trend in Wet and Dry Season Rainfall (Kenya)",
    subtitle = paste0("Historical (1950-", max(annual_seasonal$year), 
                      ") with 25-year projection (", min(national_projections$year), 
                      "-", max(national_projections$year), ")"),
    x = "Year",
    y = "Rainfall (normalized by mean)",
    color = "Season",
    caption = "Historical: Moving averages | Projections: Ensemble forecast (GAM + ARIMA + Polynomial)"
  ) +
  scale_color_manual(values = c("Dry" = "red", "Wet" = "blue")) +
  theme_minimal(base_family = "Arial") +
  theme(
    plot.title = element_text(size = 14, hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(size = 11, hjust = 0.5, color = "grey40"),
    plot.caption = element_text(size = 9, hjust = 1, color = "grey60"),
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 13),
    legend.position = "bottom",
    strip.text = element_text(size = 10, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# Display
p_national_with_projection

# Save
ggsave("Outputs/rainfall_national_seasonal_with_projection.png", 
       p_national_with_projection, 
       width = 12, height = 7, dpi = 300, bg = "white")

# --- Create projection summary ---
projection_change <- national_projections %>%
  summarise(
    `Period` = paste0(first(year), "-", last(year)),
    `Wet Season Start (mm)` = round(first(wet_pred), 1),
    `Wet Season End (mm)` = round(last(wet_pred), 1),
    `Wet Change (%)` = round(((last(wet_pred) - first(wet_pred)) / first(wet_pred)) * 100, 1),
    `Dry Season Start (mm)` = round(first(dry_pred), 1),
    `Dry Season End (mm)` = round(last(dry_pred), 1),
    `Dry Change (%)` = round(((last(dry_pred) - first(dry_pred)) / first(dry_pred)) * 100, 1),
    `Overall Trend` = case_when(
      `Wet Change (%)` > 0 & `Dry Change (%)` > 0 ~ "Both seasons increasing ↑",
      `Wet Change (%)` < 0 & `Dry Change (%)` < 0 ~ "Both seasons decreasing ↓",
      `Wet Change (%)` > 0 & `Dry Change (%)` < 0 ~ "Wet ↑, Dry ↓",
      TRUE ~ "Wet ↓, Dry ↑"
    )
  )

# Display summary
library(gt)

summary_table_national <- projection_change %>%
  gt() %>%
  tab_header(
    title = md("**National Rainfall Projections (Kenya)**"),
    subtitle = "25-year forecast based on ensemble modeling"
  ) %>%
  tab_spanner(
    label = "Wet Season",
    columns = c(`Wet Season Start (mm)`, `Wet Season End (mm)`, `Wet Change (%)`)
  ) %>%
  tab_spanner(
    label = "Dry Season",
    columns = c(`Dry Season Start (mm)`, `Dry Season End (mm)`, `Dry Change (%)`)
  ) %>%
  data_color(
    columns = c(`Wet Change (%)`, `Dry Change (%)`),
    colors = scales::col_numeric(
      palette = c("#DC2626", "white", "#2563EB"),
      domain = c(-20, 20)
    )
  ) %>%
  tab_style(
    style = cell_text(weight = "bold", size = px(13)),
    locations = cells_body(columns = `Overall Trend`)
  ) %>%
  fmt_number(
    columns = ends_with("(%)"),
    decimals = 1
  ) %>%
  tab_options(
    table.font.size = 12
  ) %>%
  tab_footnote(
    footnote = "Projections combine GAM, ARIMA, and Polynomial regression models",
    locations = cells_title(groups = "subtitle")
  )

summary_table_national

# Save summary table
gtsave(summary_table_national, "Outputs/rainfall_national_projection_summary.png", 
       vwidth = 800)




# ============================================================================
# PART 5: Seasonal Rainfall by County
# ============================================================================

# --- Filter the data for the selected counties ---
df_seasonal_counties <- df %>%
  filter(county %in% selected_counties) %>%
  mutate(season = case_when(
    month %in% c(3, 4, 5, 10, 11, 12) ~ "Wet",   # MAM + OND
    TRUE ~ "Dry"                            # JJAS + JF
  )) %>%
  group_by(county, year, season) %>%
  summarise(
    seasonal_precip = sum(total_precip, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(names_from = season, values_from = seasonal_precip)

# --- Compute moving averages for each county ---
annual_seasonal_counties <- df_seasonal_counties %>%
  group_by(county, year) %>%
  summarise(
    wet = mean(Wet, na.rm = TRUE),
    dry = mean(Dry, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    wet_ma3 = rollmean(wet, 3, fill = NA, align = "right"),
    dry_ma3 = rollmean(dry, 3, fill = NA, align = "right")
  )

# Create the plot
p_seasonal_counties <- ggplot(annual_seasonal_counties, aes(x = year)) +
  # Needle plots
  geom_linerange(aes(ymin = 1, ymax = wet / mean(wet, na.rm = TRUE), color = "Wet"),
                 linewidth = 0.4) +
  geom_linerange(aes(ymin = 1, ymax = dry / mean(dry, na.rm = TRUE), color = "Dry"),
                 linewidth = 0.4, linetype = "dashed") +
  # Moving average lines
  geom_line(aes(y = wet_ma3 / mean(wet, na.rm = TRUE), color = "Wet"),
            linewidth = 1.2) +
  geom_line(aes(y = dry_ma3 / mean(dry, na.rm = TRUE), color = "Dry"),
            linewidth = 1.2) +
  labs(
    title = "Trend in Wet and Dry Season Rainfall by County (Kenya)",
    x = "Year",
    y = "Rainfall (normalized by mean)",
    color = "Season"
  ) +
  scale_color_manual(values = c("Dry" = "red", "Wet" = "blue")) +
  facet_wrap(~county, scales = "free_y") +
  theme_minimal(base_family = "Arial") +
  theme(
    plot.title = element_text(size = 14, hjust = 0.5, face = "bold"),
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 13),
    legend.position = "bottom",
    strip.text = element_text(size = 10, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# Save the plot
ggsave("Outputs/rainfall_seasonal_trends_by_county.png", p_seasonal_counties, 
       width = 18, height = 14, dpi = 300, bg = "white")


# ============================================================================
# SEASONAL RAINFALL TRENDS - SELECTED COUNTIES
# ============================================================================

# --- Define wet and dry seasons for selected counties only ---
df_seasonal <- df %>%
  filter(county %in% selected_counties) %>%  # Filter for selected counties
  mutate(season = case_when(
    month %in% c(3,4,5,10,11,12) ~ "Wet",   # MAM + OND
    TRUE ~ "Dry"                            # JJAS + JF
  )) %>%
  group_by(county, year, season) %>%
  summarise(
    seasonal_precip = sum(total_precip, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(names_from = season, values_from = seasonal_precip)

# --- Compute moving averages per county ---
annual_seasonal_county <- df_seasonal %>%
  group_by(county, year) %>%
  summarise(
    wet = sum(Wet, na.rm = TRUE),
    dry = sum(Dry, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(county) %>%
  mutate(
    wet_ma3 = rollmean(wet, 3, fill = NA, align = "right"),
    dry_ma3 = rollmean(dry, 3, fill = NA, align = "right"),
    wet_mean = mean(wet, na.rm = TRUE),  # County-specific mean
    dry_mean = mean(dry, na.rm = TRUE)   # County-specific mean
  ) %>%
  ungroup()

# --- Plot with facets for each county ---
# Create the plot
p_seasonal_asal <- ggplot(annual_seasonal_county, aes(x = year)) +
  # Needle plots
  geom_linerange(aes(ymin = 1, ymax = wet/wet_mean, color = "Wet"),
                 linewidth = 0.4) +
  geom_linerange(aes(ymin = 1, ymax = dry/dry_mean, color = "Dry"),
                 linewidth = 0.4, linetype = "dashed") +
  # Moving average lines
  geom_line(aes(y = wet_ma3/wet_mean, color = "Wet"),
            linewidth = 1.2) +
  geom_line(aes(y = dry_ma3/dry_mean, color = "Dry"),
            linewidth = 1.2) +
  facet_wrap(~ county, scales = "free_y", ncol = 4) +
  labs(
    title = "Trend in Wet and Dry Season Rainfall - ASAL Counties (Kenya)",
    x = "Year",
    y = "Rainfall (normalized by mean)",
    color = "Season"
  ) +
  scale_color_manual(values = c("Dry" = "red", "Wet" = "blue")) +
  theme_minimal(base_family = "Arial") +
  theme(
    plot.title = element_text(size = 14, hjust = 0.5, face = "bold"),
    axis.text = element_text(size = 8),
    axis.title = element_text(size = 11),
    legend.position = "bottom",
    strip.text = element_text(size = 9, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# Save the plot
ggsave("Outputs/rainfall_seasonal_asal_counties.png", p_seasonal_asal, 
       width = 18, height = 12, dpi = 300, bg = "white")




# Rainfall trend by count type --------------------------------------------

# --- Add county type classification ---
annual_seasonal_county <- annual_seasonal_county %>%
  mutate(county_type = case_when(
    county %in% arid_asal ~ "Arid ASAL",
    county %in% semi_arid_asal ~ "Semi-Arid ASAL",
    county %in% urban ~ "Urban",
    TRUE ~ "Other"
  ))

# --- Function to plot by county type ---
plot_county_type <- function(data, county_type_name, ncol = 3) {
  data_filtered <- data %>% filter(county_type == county_type_name)
  
  ggplot(data_filtered, aes(x = year)) +
    geom_linerange(aes(ymin = 1, ymax = wet/wet_mean, color = "Wet"),
                   linewidth = 0.4) +
    geom_linerange(aes(ymin = 1, ymax = dry/dry_mean, color = "Dry"),
                   linewidth = 0.4, linetype = "dashed") +
    geom_line(aes(y = wet_ma3/wet_mean, color = "Wet"),
              linewidth = 1.2) +
    geom_line(aes(y = dry_ma3/dry_mean, color = "Dry"),
              linewidth = 1.2) +
    facet_wrap(~ county, scales = "free_y", ncol = ncol) +
    labs(
      title = paste0("Wet and Dry Season Rainfall - ", county_type_name, " Counties"),
      x = "Year",
      y = "Rainfall (normalized by mean)",
      color = "Season"
    ) +
    scale_color_manual(values = c("Dry" = "red", "Wet" = "blue")) +
    theme_minimal(base_family = "Arial") +
    theme(
      plot.title = element_text(size = 14, hjust = 0.5, face = "bold"),
      axis.text = element_text(size = 9),
      axis.title = element_text(size = 11),
      legend.position = "bottom",
      strip.text = element_text(size = 10, face = "bold"),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
}

# --- Generate plots for each county type ---
p_arid <- plot_county_type(annual_seasonal_county, "Arid ASAL", ncol = 3)
p_semi_arid <- plot_county_type(annual_seasonal_county, "Semi-Arid ASAL", ncol = 4)
p_urban <- plot_county_type(annual_seasonal_county, "Urban", ncol = 1)

# Display plots
print(p_arid)
print(p_semi_arid)
print(p_urban)

# Save Arid ASAL counties plot
ggsave("Outputs/rainfall_seasonal_arid_asal.png", p_arid, 
       width = 14, height = 10, dpi = 300, bg = "white")

# Save Semi-Arid ASAL counties plot
ggsave("Outputs/rainfall_seasonal_semi_arid_asal.png", p_semi_arid, 
       width = 16, height = 12, dpi = 300, bg = "white")

# Save Urban counties plot
ggsave("Outputs/rainfall_seasonal_urban.png", p_urban, 
       width = 8, height = 10, dpi = 300, bg = "white")



# =========================================================================
# --- Function to fit model and create projections ---
# =========================================================================
create_projections <- function(data, projection_years = 25) {
  
  # Get historical data range
  max_year <- max(data$year)
  future_years <- (max_year + 1):(max_year + projection_years)
  
  # Fit models for each county and season
  projections <- data %>%
    group_by(county, county_type) %>%
    summarise(
      # Fit models
      wet_model = list(lm(wet ~ year, data = cur_data())),
      dry_model = list(lm(dry ~ year, data = cur_data())),
      wet_mean = mean(wet, na.rm = TRUE),
      dry_mean = mean(dry, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    # Create predictions
    rowwise() %>%
    mutate(
      future_data = list({
        tibble(
          year = future_years,
          wet_pred = predict(wet_model, newdata = data.frame(year = future_years)),
          dry_pred = predict(dry_model, newdata = data.frame(year = future_years)),
          # Add confidence intervals
          wet_lwr = predict(wet_model, newdata = data.frame(year = future_years), 
                            interval = "confidence", level = 0.95)[, "lwr"],
          wet_upr = predict(wet_model, newdata = data.frame(year = future_years), 
                            interval = "confidence", level = 0.95)[, "upr"],
          dry_lwr = predict(dry_model, newdata = data.frame(year = future_years), 
                            interval = "confidence", level = 0.95)[, "lwr"],
          dry_upr = predict(dry_model, newdata = data.frame(year = future_years), 
                            interval = "confidence", level = 0.95)[, "upr"]
        )
      })
    ) %>%
    dplyr::select(county, county_type, wet_mean, dry_mean, future_data) %>%
    unnest(future_data)
  
  return(projections)
}

# --- Create projections ---
rainfall_projections <- create_projections(annual_seasonal_county, projection_years = 25)

# --- Updated plotting function with projections ---
plot_county_type_with_projection <- function(historical_data, projection_data, 
                                             county_type_name, ncol = 3) {
  
  # Filter data by county type
  hist_filtered <- historical_data %>% filter(county_type == county_type_name)
  proj_filtered <- projection_data %>% filter(county_type == county_type_name)
  
  ggplot() +
    # Historical data - needle plots
    geom_linerange(data = hist_filtered,
                   aes(x = year, ymin = 1, ymax = wet/wet_mean, color = "Wet"),
                   linewidth = 0.4) +
    geom_linerange(data = hist_filtered,
                   aes(x = year, ymin = 1, ymax = dry/dry_mean, color = "Dry"),
                   linewidth = 0.4, linetype = "dashed") +
    # Historical moving average lines
    geom_line(data = hist_filtered,
              aes(x = year, y = wet_ma3/wet_mean, color = "Wet"),
              linewidth = 1.2) +
    geom_line(data = hist_filtered,
              aes(x = year, y = dry_ma3/dry_mean, color = "Dry"),
              linewidth = 1.2) +
    
    # Projection confidence intervals
    geom_ribbon(data = proj_filtered,
                aes(x = year, ymin = wet_lwr/wet_mean, ymax = wet_upr/wet_mean),
                fill = "blue", alpha = 0.15) +
    geom_ribbon(data = proj_filtered,
                aes(x = year, ymin = dry_lwr/dry_mean, ymax = dry_upr/dry_mean),
                fill = "red", alpha = 0.15) +
    
    # Projection trend lines
    geom_line(data = proj_filtered,
              aes(x = year, y = wet_pred/wet_mean, color = "Wet"),
              linewidth = 1.2, linetype = "dashed", alpha = 0.8) +
    geom_line(data = proj_filtered,
              aes(x = year, y = dry_pred/dry_mean, color = "Dry"),
              linewidth = 1.2, linetype = "dashed", alpha = 0.8) +
    
    # Vertical line separating historical and projected
    geom_vline(xintercept = max(hist_filtered$year) + 0.5,
               linetype = "dotted", color = "gray30", linewidth = 0.8) +
    
    facet_wrap(~ county, scales = "free_y", ncol = ncol) +
    labs(
      title = paste0("Wet and Dry Season Rainfall - ", county_type_name, " Counties"),
      subtitle = paste0("Historical (1950-", max(hist_filtered$year), 
                        ") and Projected (", min(proj_filtered$year), "-", 
                        max(proj_filtered$year), ")"),
      x = "Year",
      y = "Rainfall (normalized by mean)",
      color = "Season"
    ) +
    scale_color_manual(values = c("Dry" = "red", "Wet" = "blue")) +
    theme_minimal(base_family = "Arial") +
    theme(
      plot.title = element_text(size = 14, hjust = 0.5, face = "bold"),
      plot.subtitle = element_text(size = 11, hjust = 0.5, color = "grey40"),
      axis.text = element_text(size = 9),
      axis.title = element_text(size = 11),
      legend.position = "bottom",
      strip.text = element_text(size = 10, face = "bold"),
      axis.text.x = element_text(angle = 45, hjust = 1)
    ) +
    annotate("text", x = max(hist_filtered$year) + 2, y = Inf, 
             label = "Projected →", vjust = 1.5, hjust = 0, 
             color = "gray40", size = 3, fontface = "italic")
}

# --- Generate plots with projections ---
p_arid_proj <- plot_county_type_with_projection(
  annual_seasonal_county, rainfall_projections, "Arid ASAL", ncol = 3
)

p_semi_arid_proj <- plot_county_type_with_projection(
  annual_seasonal_county, rainfall_projections, "Semi-Arid ASAL", ncol = 4
)

p_urban_proj <- plot_county_type_with_projection(
  annual_seasonal_county, rainfall_projections, "Urban", ncol = 1
)

# --- Save plots with projections ---
ggsave("Outputs/rainfall_seasonal_arid_asal_projected.png", p_arid_proj, 
       width = 16, height = 10, dpi = 300, bg = "white")

ggsave("Outputs/rainfall_seasonal_semi_arid_asal_projected.png", p_semi_arid_proj, 
       width = 18, height = 14, dpi = 300, bg = "white")

ggsave("Outputs/rainfall_seasonal_urban_projected.png", p_urban_proj, 
       width = 10, height = 10, dpi = 300, bg = "white")

cat("\n=== Plots with 25-year projections saved ===\n")
cat("1. Outputs/rainfall_seasonal_arid_asal_projected.png\n")
cat("2. Outputs/rainfall_seasonal_semi_arid_asal_projected.png\n")
cat("3. Outputs/rainfall_seasonal_urban_projected.png\n")
cat("\nProjections based on linear trends from historical data (1950-2024)\n")
cat("Shaded areas represent 95% confidence intervals\n")

# Create summary table of projected trends ---
projection_summary <- rainfall_projections %>%
  group_by(county, county_type) %>%
  summarise(
    `Wet Season Change (%)` = round(((last(wet_pred) - first(wet_pred)) / first(wet_pred)) * 100, 1),
    `Dry Season Change (%)` = round(((last(dry_pred) - first(dry_pred)) / first(dry_pred)) * 100, 1),
    `Wet Trend` = ifelse(`Wet Season Change (%)` > 0, "Increasing ↑", "Decreasing ↓"),
    `Dry Trend` = ifelse(`Dry Season Change (%)` > 0, "Increasing ↑", "Decreasing ↓"),
    .groups = "drop"
  ) %>%
  arrange(county_type, desc(`Wet Season Change (%)`))

# Display summary
library(gt)
projection_summary %>%
  gt() %>%
  tab_header(
    title = "Projected Rainfall Changes (2025-2050)",
    subtitle = "25-year projections by county"
  ) %>%
  data_color(
    columns = `Wet Season Change (%)`,
    colors = scales::col_numeric(
      palette = c("red", "white", "blue"),
      domain = c(-50, 50)
    )
  ) %>%
  data_color(
    columns = `Dry Season Change (%)`,
    colors = scales::col_numeric(
      palette = c("red", "white", "blue"),
      domain = c(-50, 50)
    )
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_body(columns = c(`Wet Trend`, `Dry Trend`))
  ) %>%
  fmt_number(
    columns = c(`Wet Season Change (%)`, `Dry Season Change (%)`),
    decimals = 1
  )



# =========================================================================
# --- Advanced projection function using multiple models ---
# =========================================================================
create_advanced_projections <- function(data, projection_years = 25) {
  
  max_year <- max(data$year)
  future_years <- (max_year + 1):(max_year + projection_years)
  
  projections <- data %>%
    group_by(county, county_type) %>%
    do({
      county_data <- .
      
      # --- WET SEASON MODELS ---
      # 1. GAM with smooth spline
      gam_wet <- gam(wet ~ s(year, k = 10), data = county_data)
      
      # 2. ARIMA (handles autocorrelation)
      ts_wet <- ts(county_data$wet, start = min(county_data$year))
      arima_wet <- auto.arima(ts_wet, seasonal = FALSE)
      forecast_wet <- forecast(arima_wet, h = projection_years)
      
      # 3. Polynomial (captures non-linear trends)
      poly_wet <- lm(wet ~ poly(year, 3), data = county_data)
      
      # --- DRY SEASON MODELS ---
      gam_dry <- gam(dry ~ s(year, k = 10), data = county_data)
      
      ts_dry <- ts(county_data$dry, start = min(county_data$year))
      arima_dry <- auto.arima(ts_dry, seasonal = FALSE)
      forecast_dry <- forecast(arima_dry, h = projection_years)
      
      poly_dry <- lm(dry ~ poly(year, 3), data = county_data)
      
      # --- CREATE PREDICTIONS ---
      future_df <- data.frame(year = future_years)
      
      # GAM predictions
      gam_wet_pred <- predict(gam_wet, newdata = future_df, se.fit = TRUE)
      gam_dry_pred <- predict(gam_dry, newdata = future_df, se.fit = TRUE)
      
      # Polynomial predictions
      poly_wet_pred <- predict(poly_wet, newdata = future_df, interval = "confidence")
      poly_dry_pred <- predict(poly_dry, newdata = future_df, interval = "confidence")
      
      # ARIMA predictions (already have from forecast)
      arima_wet_mean <- as.numeric(forecast_wet$mean)
      arima_wet_lwr <- as.numeric(forecast_wet$lower[, 2])  # 95% CI
      arima_wet_upr <- as.numeric(forecast_wet$upper[, 2])
      
      arima_dry_mean <- as.numeric(forecast_dry$mean)
      arima_dry_lwr <- as.numeric(forecast_dry$lower[, 2])
      arima_dry_upr <- as.numeric(forecast_dry$upper[, 2])
      
      # --- ENSEMBLE: Average of all three models ---
      tibble(
        year = future_years,
        
        # Wet season ensemble
        wet_gam = gam_wet_pred$fit,
        wet_poly = poly_wet_pred[, "fit"],
        wet_arima = arima_wet_mean,
        wet_pred = (wet_gam + wet_poly + wet_arima) / 3,  # Ensemble mean
        
        wet_lwr = pmin(
          gam_wet_pred$fit - 1.96 * gam_wet_pred$se.fit,
          poly_wet_pred[, "lwr"],
          arima_wet_lwr
        ),
        wet_upr = pmax(
          gam_wet_pred$fit + 1.96 * gam_wet_pred$se.fit,
          poly_wet_pred[, "upr"],
          arima_wet_upr
        ),
        
        # Dry season ensemble
        dry_gam = gam_dry_pred$fit,
        dry_poly = poly_dry_pred[, "fit"],
        dry_arima = arima_dry_mean,
        dry_pred = (dry_gam + dry_poly + dry_arima) / 3,  # Ensemble mean
        
        dry_lwr = pmin(
          gam_dry_pred$fit - 1.96 * gam_dry_pred$se.fit,
          poly_dry_pred[, "lwr"],
          arima_dry_lwr
        ),
        dry_upr = pmax(
          gam_dry_pred$fit + 1.96 * gam_dry_pred$se.fit,
          poly_dry_pred[, "upr"],
          arima_dry_upr
        ),
        
        # Add means for normalization
        wet_mean = mean(county_data$wet, na.rm = TRUE),
        dry_mean = mean(county_data$dry, na.rm = TRUE)
      )
    }) %>%
    ungroup()
  
  return(projections)
}

# --- Create sophisticated projections ---
cat("Computing advanced projections (this may take a minute)...\n")
rainfall_projections_advanced <- create_advanced_projections(
  annual_seasonal_county, 
  projection_years = 25
)

# --- Enhanced plotting function ---
plot_county_type_with_advanced_projection <- function(historical_data, projection_data, 
                                                      county_type_name, ncol = 3) {
  
  hist_filtered <- historical_data %>% filter(county_type == county_type_name)
  proj_filtered <- projection_data %>% filter(county_type == county_type_name)
  
  # Calculate historical fitted values using GAM for smooth line
  hist_fitted <- hist_filtered %>%
    group_by(county) %>%
    do({
      gam_wet <- gam(wet ~ s(year, k = 10), data = .)
      gam_dry <- gam(dry ~ s(year, k = 10), data = .)
      
      mutate(.,
             wet_fitted = predict(gam_wet),
             dry_fitted = predict(gam_dry))
    }) %>%
    ungroup()
  
  ggplot() +
    # Historical data - points and smoothed trend
    geom_point(data = hist_filtered,
               aes(x = year, y = wet/wet_mean, color = "Wet"),
               size = 0.8, alpha = 0.5) +
    geom_point(data = hist_filtered,
               aes(x = year, y = dry/dry_mean, color = "Dry"),
               size = 0.8, alpha = 0.5) +
    
    # Historical smooth trend (GAM)
    geom_line(data = hist_fitted,
              aes(x = year, y = wet_fitted/wet_mean, color = "Wet"),
              linewidth = 1.2) +
    geom_line(data = hist_fitted,
              aes(x = year, y = dry_fitted/dry_mean, color = "Dry"),
              linewidth = 1.2) +
    
    # Projection uncertainty (wider bands for longer-term uncertainty)
    geom_ribbon(data = proj_filtered,
                aes(x = year, ymin = wet_lwr/wet_mean, ymax = wet_upr/wet_mean),
                fill = "blue", alpha = 0.2) +
    geom_ribbon(data = proj_filtered,
                aes(x = year, ymin = dry_lwr/dry_mean, ymax = dry_upr/dry_mean),
                fill = "red", alpha = 0.2) +
    
    # Projection ensemble mean
    geom_line(data = proj_filtered,
              aes(x = year, y = wet_pred/wet_mean, color = "Wet"),
              linewidth = 1.3, linetype = "dashed") +
    geom_line(data = proj_filtered,
              aes(x = year, y = dry_pred/dry_mean, color = "Dry"),
              linewidth = 1.3, linetype = "dashed") +
    
    # Show individual model projections (lighter, thinner lines)
    geom_line(data = proj_filtered,
              aes(x = year, y = wet_gam/wet_mean),
              color = "blue", linewidth = 0.3, alpha = 0.3, linetype = "dotted") +
    geom_line(data = proj_filtered,
              aes(x = year, y = wet_arima/wet_mean),
              color = "blue", linewidth = 0.3, alpha = 0.3, linetype = "dotted") +
    geom_line(data = proj_filtered,
              aes(x = year, y = dry_gam/dry_mean),
              color = "red", linewidth = 0.3, alpha = 0.3, linetype = "dotted") +
    geom_line(data = proj_filtered,
              aes(x = year, y = dry_arima/dry_mean),
              color = "red", linewidth = 0.3, alpha = 0.3, linetype = "dotted") +
    
    # Vertical line at projection start
    geom_vline(xintercept = max(hist_filtered$year) + 0.5,
               linetype = "dotted", color = "gray30", linewidth = 0.8) +
    
    facet_wrap(~ county, scales = "free_y", ncol = ncol) +
    labs(
      title = paste0("Rainfall Projections - ", county_type_name, " Counties"),
      subtitle = paste0("Ensemble forecast (GAM + ARIMA + Polynomial) | Historical: 1950-", 
                        max(hist_filtered$year), " | Projected: ", 
                        min(proj_filtered$year), "-", max(proj_filtered$year)),
      x = "Year",
      y = "Rainfall (normalized by mean)",
      color = "Season"
    ) +
    scale_color_manual(values = c("Dry" = "red", "Wet" = "blue")) +
    theme_minimal(base_family = "Arial") +
    theme(
      plot.title = element_text(size = 13, hjust = 0.5, face = "bold"),
      plot.subtitle = element_text(size = 9, hjust = 0.5, color = "grey40"),
      axis.text = element_text(size = 8),
      axis.title = element_text(size = 10),
      legend.position = "bottom",
      strip.text = element_text(size = 9, face = "bold"),
      axis.text.x = element_text(angle = 45, hjust = 1)
    ) +
    annotate("text", x = max(hist_filtered$year) + 3, y = Inf, 
             label = "Projected →", vjust = 1.5, hjust = 0, 
             color = "gray40", size = 2.8, fontface = "italic")
}

# --- Generate advanced projection plots ---
p_arid_adv <- plot_county_type_with_advanced_projection(
  annual_seasonal_county, rainfall_projections_advanced, "Arid ASAL", ncol = 3
)

p_semi_arid_adv <- plot_county_type_with_advanced_projection(
  annual_seasonal_county, rainfall_projections_advanced, "Semi-Arid ASAL", ncol = 4
)

p_urban_adv <- plot_county_type_with_advanced_projection(
  annual_seasonal_county, rainfall_projections_advanced, "Urban", ncol = 1
)

# --- Save advanced projection plots ---
ggsave("Outputs/rainfall_seasonal_arid_asal_advanced_projection.png", p_arid_adv, 
       width = 16, height = 10, dpi = 300, bg = "white")

ggsave("Outputs/rainfall_seasonal_semi_arid_asal_advanced_projection.png", p_semi_arid_adv, 
       width = 18, height = 14, dpi = 300, bg = "white")

ggsave("Outputs/rainfall_seasonal_urban_advanced_projection.png", p_urban_adv, 
       width = 10, height = 10, dpi = 300, bg = "white")

cat("\n=== Advanced Projection Plots Saved ===\n")
cat("Models used:\n")
cat("  1. GAM (Generalized Additive Model) - captures non-linear trends\n")
cat("  2. ARIMA - handles temporal autocorrelation\n")
cat("  3. Polynomial (degree 3) - flexible trend fitting\n")
cat("  → Ensemble mean combines all three methods\n")
cat("\nShaded areas show uncertainty ranges across all models\n")

# --- Create detailed projection summary ---
projection_summary_advanced <- rainfall_projections_advanced %>%
  group_by(county, county_type) %>%
  summarise(
    `2025 Wet (mm)` = round(first(wet_pred), 1),
    `2050 Wet (mm)` = round(last(wet_pred), 1),
    `Wet Change (%)` = round(((last(wet_pred) - first(wet_pred)) / first(wet_pred)) * 100, 1),
    `2025 Dry (mm)` = round(first(dry_pred), 1),
    `2050 Dry (mm)` = round(last(dry_pred), 1),
    `Dry Change (%)` = round(((last(dry_pred) - first(dry_pred)) / first(dry_pred)) * 100, 1),
    `Wet Uncertainty (±mm)` = round(mean(wet_upr - wet_lwr), 1),
    `Dry Uncertainty (±mm)` = round(mean(dry_upr - dry_lwr), 1),
    .groups = "drop"
  ) %>%
  arrange(county_type, desc(`Wet Change (%)`))

# Nice table
library(gt)

projection_table <- projection_summary_advanced %>%
  gt() %>%
  tab_header(
    title = md("**25-Year Rainfall Projections (2025-2050)**"),
    subtitle = "Ensemble forecast combining GAM, ARIMA, and Polynomial models"
  ) %>%
  tab_spanner(
    label = "Wet Season",
    columns = c(`2025 Wet (mm)`, `2050 Wet (mm)`, `Wet Change (%)`, `Wet Uncertainty (±mm)`)
  ) %>%
  tab_spanner(
    label = "Dry Season",
    columns = c(`2025 Dry (mm)`, `2050 Dry (mm)`, `Dry Change (%)`, `Dry Uncertainty (±mm)`)
  ) %>%
  data_color(
    columns = `Wet Change (%)`,
    colors = scales::col_numeric(
      palette = c("#DC2626", "white", "#2563EB"),
      domain = c(-30, 30)
    )
  ) %>%
  data_color(
    columns = `Dry Change (%)`,
    colors = scales::col_numeric(
      palette = c("#DC2626", "white", "#2563EB"),
      domain = c(-30, 30)
    )
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_row_groups()
  ) %>%
  fmt_number(
    columns = ends_with("(%)"),
    decimals = 1,
    pattern = "{x}%"
  ) %>%
  tab_options(
    table.font.size = 11
  ) %>%
  tab_footnote(
    footnote = "Negative values indicate projected decrease; positive indicate increase",
    locations = cells_column_labels(columns = contains("Change"))
  )

projection_table

# Save table
gtsave(projection_table, "Outputs/rainfall_projections_summary_table.png", vwidth = 900)

# ============================================================================
# ============================================================================

# --- Advanced projection function (same as before) ---
create_advanced_projections <- function(data, projection_years = 25) {
  
  max_year <- max(data$year)
  future_years <- (max_year + 1):(max_year + projection_years)
  
  projections <- data %>%
    group_by(county, county_type) %>%
    do({
      county_data <- .
      
      # --- WET SEASON MODELS ---
      gam_wet <- gam(wet ~ s(year, k = 10), data = county_data)
      ts_wet <- ts(county_data$wet, start = min(county_data$year))
      arima_wet <- auto.arima(ts_wet, seasonal = FALSE)
      forecast_wet <- forecast(arima_wet, h = projection_years)
      poly_wet <- lm(wet ~ poly(year, 3), data = county_data)
      
      # --- DRY SEASON MODELS ---
      gam_dry <- gam(dry ~ s(year, k = 10), data = county_data)
      ts_dry <- ts(county_data$dry, start = min(county_data$year))
      arima_dry <- auto.arima(ts_dry, seasonal = FALSE)
      forecast_dry <- forecast(arima_dry, h = projection_years)
      poly_dry <- lm(dry ~ poly(year, 3), data = county_data)
      
      # --- CREATE PREDICTIONS ---
      future_df <- data.frame(year = future_years)
      
      # GAM predictions
      gam_wet_pred <- predict(gam_wet, newdata = future_df, se.fit = TRUE)
      gam_dry_pred <- predict(gam_dry, newdata = future_df, se.fit = TRUE)
      
      # Polynomial predictions
      poly_wet_pred <- predict(poly_wet, newdata = future_df, interval = "confidence")
      poly_dry_pred <- predict(poly_dry, newdata = future_df, interval = "confidence")
      
      # ARIMA predictions
      arima_wet_mean <- as.numeric(forecast_wet$mean)
      arima_wet_lwr <- as.numeric(forecast_wet$lower[, 2])
      arima_wet_upr <- as.numeric(forecast_wet$upper[, 2])
      
      arima_dry_mean <- as.numeric(forecast_dry$mean)
      arima_dry_lwr <- as.numeric(forecast_dry$lower[, 2])
      arima_dry_upr <- as.numeric(forecast_dry$upper[, 2])
      
      # --- ENSEMBLE ---
      tibble(
        year = future_years,
        wet_pred = (gam_wet_pred$fit + poly_wet_pred[, "fit"] + arima_wet_mean) / 3,
        wet_lwr = pmin(
          gam_wet_pred$fit - 1.96 * gam_wet_pred$se.fit,
          poly_wet_pred[, "lwr"],
          arima_wet_lwr
        ),
        wet_upr = pmax(
          gam_wet_pred$fit + 1.96 * gam_wet_pred$se.fit,
          poly_wet_pred[, "upr"],
          arima_wet_upr
        ),
        dry_pred = (gam_dry_pred$fit + poly_dry_pred[, "fit"] + arima_dry_mean) / 3,
        dry_lwr = pmin(
          gam_dry_pred$fit - 1.96 * gam_dry_pred$se.fit,
          poly_dry_pred[, "lwr"],
          arima_dry_lwr
        ),
        dry_upr = pmax(
          gam_dry_pred$fit + 1.96 * gam_dry_pred$se.fit,
          poly_dry_pred[, "upr"],
          arima_dry_upr
        ),
        wet_mean = mean(county_data$wet, na.rm = TRUE),
        dry_mean = mean(county_data$dry, na.rm = TRUE)
      )
    }) %>%
    ungroup()
  
  return(projections)
}

# --- Create projections ---
cat("Computing advanced projections (this may take a minute)...\n")
rainfall_projections_advanced <- create_advanced_projections(
  annual_seasonal_county, 
  projection_years = 25
)

# --- Updated plotting function: KEEP ORIGINAL HISTORICAL + ADD PROJECTIONS ---
plot_county_type_with_projection <- function(historical_data, projection_data, 
                                             county_type_name, ncol = 3) {
  
  # Filter data by county type
  hist_filtered <- historical_data %>% filter(county_type == county_type_name)
  proj_filtered <- projection_data %>% filter(county_type == county_type_name)
  
  ggplot() +
    # ========== HISTORICAL DATA (ORIGINAL STYLE) ==========
  # Needle plots (original)
  geom_linerange(data = hist_filtered,
                 aes(x = year, ymin = 1, ymax = wet/wet_mean, color = "Wet"),
                 linewidth = 0.4) +
    geom_linerange(data = hist_filtered,
                   aes(x = year, ymin = 1, ymax = dry/dry_mean, color = "Dry"),
                   linewidth = 0.4, linetype = "dashed") +
    
    # Moving average lines (original)
    geom_line(data = hist_filtered,
              aes(x = year, y = wet_ma3/wet_mean, color = "Wet"),
              linewidth = 1.2) +
    geom_line(data = hist_filtered,
              aes(x = year, y = dry_ma3/dry_mean, color = "Dry"),
              linewidth = 1.2) +
    
    # ========== PROJECTIONS (NEW ADVANCED MODELS) ==========
  # Projection confidence intervals
  geom_ribbon(data = proj_filtered,
              aes(x = year, ymin = wet_lwr/wet_mean, ymax = wet_upr/wet_mean),
              fill = "blue", alpha = 0.2) +
    geom_ribbon(data = proj_filtered,
                aes(x = year, ymin = dry_lwr/dry_mean, ymax = dry_upr/dry_mean),
                fill = "red", alpha = 0.2) +
    
    # Projection trend lines (dashed to distinguish from historical)
    geom_line(data = proj_filtered,
              aes(x = year, y = wet_pred/wet_mean, color = "Wet"),
              linewidth = 1.2, linetype = "dashed") +
    geom_line(data = proj_filtered,
              aes(x = year, y = dry_pred/dry_mean, color = "Dry"),
              linewidth = 1.2, linetype = "dashed") +
    
    # Vertical line separating historical and projected
    geom_vline(xintercept = max(hist_filtered$year) + 0.5,
               linetype = "dotted", color = "gray40", linewidth = 0.7) +
    
    facet_wrap(~ county, scales = "free_y", ncol = ncol) +
    labs(
      title = paste0("Rainfall Trends & Projections - ", county_type_name, " Counties"),
      subtitle = paste0("Historical (1950-", max(hist_filtered$year), 
                        "): Moving averages | Projected (", min(proj_filtered$year), "-", 
                        max(proj_filtered$year), "): Ensemble forecast (GAM + ARIMA + Polynomial)"),
      x = "Year",
      y = "Rainfall (normalized by mean)",
      color = "Season"
    ) +
    scale_color_manual(values = c("Dry" = "red", "Wet" = "blue")) +
    theme_minimal(base_family = "Arial") +
    theme(
      plot.title = element_text(size = 13, hjust = 0.5, face = "bold"),
      plot.subtitle = element_text(size = 9, hjust = 0.5, color = "grey40"),
      axis.text = element_text(size = 8),
      axis.title = element_text(size = 10),
      legend.position = "bottom",
      strip.text = element_text(size = 9, face = "bold"),
      axis.text.x = element_text(angle = 45, hjust = 1)
    ) +
    annotate("text", x = max(hist_filtered$year) + 2, y = Inf, 
             label = "Projected →", vjust = 1.2, hjust = 0, 
             color = "gray40", size = 3, fontface = "italic")
}

# --- Generate plots ---
p_arid_proj <- plot_county_type_with_projection(
  annual_seasonal_county, rainfall_projections_advanced, "Arid ASAL", ncol = 3
)

p_semi_arid_proj <- plot_county_type_with_projection(
  annual_seasonal_county, rainfall_projections_advanced, "Semi-Arid ASAL", ncol = 4
)

p_urban_proj <- plot_county_type_with_projection(
  annual_seasonal_county, rainfall_projections_advanced, "Urban", ncol = 1
)

# --- Save plots ---
ggsave("Outputs/rainfall_seasonal_arid_asal_with_projection.png", p_arid_proj, 
       width = 16, height = 10, dpi = 300, bg = "white")

ggsave("Outputs/rainfall_seasonal_semi_arid_asal_with_projection.png", p_semi_arid_proj, 
       width = 18, height = 14, dpi = 300, bg = "white")

ggsave("Outputs/rainfall_seasonal_urban_with_projection.png", p_urban_proj, 
       width = 10, height = 10, dpi = 300, bg = "white")

cat("\n=== Plots with Historical + Projections Saved ===\n")
cat("Historical visualization: Original needle plots + moving averages\n")
cat("Projections: Ensemble of GAM, ARIMA, and Polynomial models\n")
cat("\nFiles saved:\n")
cat("  1. Outputs/rainfall_seasonal_arid_asal_with_projection.png\n")
cat("  2. Outputs/rainfall_seasonal_semi_arid_asal_with_projection.png\n")
cat("  3. Outputs/rainfall_seasonal_urban_with_projection.png\n")

# --- Summary table ---
projection_summary <- rainfall_projections_advanced %>%
  group_by(county, county_type) %>%
  summarise(
    `Current (2024)` = round(first(wet_pred), 1),
    `Projected (2050)` = round(last(wet_pred), 1),
    `Wet Season Change (%)` = round(((last(wet_pred) - first(wet_pred)) / first(wet_pred)) * 100, 1),
    `Dry Season Change (%)` = round(((last(dry_pred) - first(dry_pred)) / first(dry_pred)) * 100, 1),
    `Wet Trend` = case_when(
      `Wet Season Change (%)` > 5 ~ "Increasing ↑↑",
      `Wet Season Change (%)` > 0 ~ "Slight increase ↑",
      `Wet Season Change (%)` < -5 ~ "Decreasing ↓↓",
      TRUE ~ "Slight decrease ↓"
    ),
    `Dry Trend` = case_when(
      `Dry Season Change (%)` > 5 ~ "Increasing ↑↑",
      `Dry Season Change (%)` > 0 ~ "Slight increase ↑",
      `Dry Season Change (%)` < -5 ~ "Decreasing ↓↓",
      TRUE ~ "Slight decrease ↓"
    ),
    .groups = "drop"
  ) %>%
  arrange(county_type, desc(`Wet Season Change (%)`))

# Display summary
summary_table <- projection_summary %>%
  gt() %>%
  tab_header(
    title = md("**25-Year Rainfall Projections (2025-2050)**"),
    subtitle = "Based on ensemble forecasting (GAM + ARIMA + Polynomial)"
  ) %>%
  tab_spanner(
    label = "Wet Season",
    columns = c(`Wet Season Change (%)`, `Wet Trend`)
  ) %>%
  tab_spanner(
    label = "Dry Season",
    columns = c(`Dry Season Change (%)`, `Dry Trend`)
  ) %>%
  data_color(
    columns = `Wet Season Change (%)`,
    colors = scales::col_numeric(
      palette = c("#DC2626", "white", "#2563EB"),
      domain = c(-30, 30)
    )
  ) %>%
  data_color(
    columns = `Dry Season Change (%)`,
    colors = scales::col_numeric(
      palette = c("#DC2626", "white", "#2563EB"),
      domain = c(-30, 30)
    )
  ) %>%
  tab_style(
    style = cell_fill(color = "#F3F4F6"),
    locations = cells_row_groups()
  ) %>%
  cols_label(
    county = "County",
    county_type = "Type"
  ) %>%
  fmt_number(
    columns = ends_with("(%)"),
    decimals = 1
  ) %>%
  tab_options(
    table.font.size = 10,
    row_group.font.weight = "bold"
  )

summary_table

# Save table
gtsave(summary_table, "Outputs/rainfall_projections_summary.png", vwidth = 800)




# ============================================================================
#  PART 6: Temperature Analysis (Seasonal)
# ============================================================================

# Detach gam package if it's loaded
if ("package:gam" %in% search()) {
  detach("package:gam", unload = TRUE)
}


# --- Define wet vs dry groupings based on your season column ---
wet_seasons <- c("MAM", "OND")
dry_seasons <- c("WarmDry", "CoolDry")

# --- Aggregate to Kenya-wide seasonal averages ---
df_seasonal <- df %>%
  mutate(season_group = case_when(
    season %in% wet_seasons ~ "Wet",
    season %in% dry_seasons ~ "Dry",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(season_group)) %>%
  group_by(year, season_group) %>%
  summarise(temp = mean(mean_temp, na.rm = TRUE), .groups = "drop") %>%
  mutate(t = as.numeric(year))

# --- Helper function: fit GAM spline + predict with CI ---
fit_and_predict <- function(d) {
  k_use <- max(5, min(30, floor(nrow(d) / 5))) # smoother complexity
  m <- gam(temp ~ s(t, bs = "ps", k = k_use), data = d, method = "REML")
  p <- predict(m, newdata = d, se.fit = TRUE)
  d %>%
    mutate(
      fit = as.numeric(p$fit),
      se  = as.numeric(p$se.fit),
      lwr = fit - 1.96 * se,
      upr = fit + 1.96 * se
    )
}

# --- Apply model per season (Wet vs Dry) ---
pred <- df_seasonal %>%
  group_by(season_group) %>%
  group_modify(~ fit_and_predict(.x)) %>%
  ungroup()

# Create the plot
p_temp_seasonal <- ggplot(pred, aes(x = year, y = temp)) +
  geom_ribbon(aes(ymin = lwr, ymax = upr),
              fill = "goldenrod", alpha = 0.25) +
  geom_line(aes(y = fit), color = "red", linewidth = 1) +
  geom_point(color = "cadetblue3", size = 1.5) +
  facet_wrap(~ season_group, nrow = 1, scales = "fixed") +
  labs(
    title = "Trend in average monthly temperatures",
    subtitle = "Kenya, 1950–2024: Dry vs Wet seasons",
    x = "Year",
    y = "Average monthly temperature (°C)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold"),
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  )

# Save the plot
ggsave("Outputs/temperature_trends_seasonal.png", p_temp_seasonal, 
       width = 12, height = 6, dpi = 300, bg = "white")

##############################################################################
# ============================================================================
# --- Define wet vs dry groupings ---
wet_seasons <- c("MAM", "OND")
dry_seasons <- c("WarmDry", "CoolDry")

# --- Aggregate to Kenya-wide seasonal averages ---
df_seasonal <- df %>%
  mutate(season_group = case_when(
    season %in% wet_seasons ~ "Wet",
    season %in% dry_seasons ~ "Dry",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(season_group)) %>%
  group_by(year, season_group) %>%
  summarise(temp = mean(mean_temp, na.rm = TRUE), .groups = "drop") %>%
  mutate(t = as.numeric(year))

# --- Historical GAM fit (same as before) ---
fit_and_predict <- function(d) {
  k_use <- max(5, min(30, floor(nrow(d) / 5)))
  m <- gam(temp ~ s(t, bs = "ps", k = k_use), data = d, method = "REML")
  p <- predict(m, newdata = d, se.fit = TRUE)
  d %>%
    mutate(
      fit = as.numeric(p$fit),
      se  = as.numeric(p$se.fit),
      lwr = fit - 1.96 * se,
      upr = fit + 1.96 * se
    )
}

# Apply model per season (historical)
pred <- df_seasonal %>%
  group_by(season_group) %>%
  group_modify(~ fit_and_predict(.x)) %>%
  ungroup()

# --- Create Temperature Projections (2025-2050) ---
create_temp_projections <- function(data, projection_years = 26) {
  
  max_year <- max(data$year)
  future_years <- (max_year + 1):(max_year + projection_years)
  
  projections <- data %>%
    group_by(season_group) %>%
    do({
      season_data <- .
      
      # --- THREE MODELS ---
      # 1. GAM
      k_use <- max(5, min(30, floor(nrow(season_data) / 5)))
      gam_model <- gam(temp ~ s(t, bs = "ps", k = k_use), data = season_data, method = "REML")
      
      # 2. ARIMA
      ts_temp <- ts(season_data$temp, start = min(season_data$year))
      arima_model <- auto.arima(ts_temp, seasonal = FALSE)
      forecast_temp <- forecast(arima_model, h = projection_years)
      
      # 3. Polynomial (degree 2 for temperature - usually linear/quadratic trend)
      poly_model <- lm(temp ~ poly(t, 2), data = season_data)
      
      # --- PREDICTIONS ---
      future_df <- data.frame(
        year = future_years,
        t = as.numeric(future_years)
      )
      
      # GAM predictions
      gam_pred <- predict(gam_model, newdata = future_df, se.fit = TRUE)
      
      # Polynomial predictions
      poly_pred <- predict(poly_model, newdata = future_df, interval = "confidence", level = 0.95)
      
      # ARIMA predictions
      arima_mean <- as.numeric(forecast_temp$mean)
      arima_lwr <- as.numeric(forecast_temp$lower[, 2])
      arima_upr <- as.numeric(forecast_temp$upper[, 2])
      
      # --- ENSEMBLE ---
      tibble(
        year = future_years,
        t = as.numeric(future_years),
        
        # Individual models (for comparison)
        temp_gam = gam_pred$fit,
        temp_poly = poly_pred[, "fit"],
        temp_arima = arima_mean,
        
        # Ensemble mean
        temp_pred = (gam_pred$fit + poly_pred[, "fit"] + arima_mean) / 3,
        
        # Conservative confidence intervals (widest bounds)
        temp_lwr = pmin(
          gam_pred$fit - 1.96 * gam_pred$se.fit,
          poly_pred[, "lwr"],
          arima_lwr
        ),
        temp_upr = pmax(
          gam_pred$fit + 1.96 * gam_pred$se.fit,
          poly_pred[, "upr"],
          arima_upr
        )
      )
    }) %>%
    ungroup()
  
  return(projections)
}

# --- Generate projections ---
cat("Computing temperature projections to 2050...\n")
temp_projections <- create_temp_projections(df_seasonal, projection_years = 26)

# --- Plot with Historical + Projections ---
p_temp_with_projection <- ggplot() +
  # ========== HISTORICAL (ORIGINAL) ==========
# Confidence ribbon
geom_ribbon(data = pred,
            aes(x = year, ymin = lwr, ymax = upr),
            fill = "goldenrod", alpha = 0.25) +
  
  # Fitted line
  geom_line(data = pred,
            aes(x = year, y = fit),
            color = "red", linewidth = 1) +
  
  # Data points
  geom_point(data = pred,
             aes(x = year, y = temp),
             color = "cadetblue3", size = 1.5) +
  
  # ========== PROJECTIONS ==========
# Projection confidence interval
geom_ribbon(data = temp_projections,
            aes(x = year, ymin = temp_lwr, ymax = temp_upr),
            fill = "orange", alpha = 0.2) +
  
  # Projection line (dashed)
  geom_line(data = temp_projections,
            aes(x = year, y = temp_pred),
            color = "red", linewidth = 1, linetype = "dashed") +
  
  # Vertical separator
  geom_vline(xintercept = max(pred$year) + 0.5,
             linetype = "dotted", color = "gray40", linewidth = 0.7) +
  
  # Facet by season
  facet_wrap(~ season_group, nrow = 1, scales = "fixed") +
  
  labs(
    title = "Temperature Trends and Projections (Kenya)",
    subtitle = paste0("Historical (1950-", max(pred$year), ") with projections to 2050 | ",
                      "Ensemble forecast (GAM + ARIMA + Polynomial)"),
    x = "Year",
    y = "Average monthly temperature (°C)",
    caption = "Shaded areas represent 95% confidence intervals"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold", size = 12),
    plot.title = element_text(face = "bold", hjust = 0.5, size = 14),
    plot.subtitle = element_text(hjust = 0.5, size = 10, color = "grey40"),
    plot.caption = element_text(hjust = 1, size = 9, color = "grey60")
  ) +
  annotate("text", 
           x = max(pred$year) + 2, 
           y = Inf, 
           label = "Projected →", 
           vjust = 1.2, hjust = 0,
           color = "gray40", 
           size = 3.5, 
           fontface = "italic")

# Display
p_temp_with_projection

# Save
ggsave("Outputs/temperature_trends_with_projection.png", 
       p_temp_with_projection, 
       width = 13, height = 6, dpi = 300, bg = "white")

# --- Create Temperature Projection Summary ---
temp_summary <- temp_projections %>%
  group_by(season_group) %>%
  summarise(
    `Current (2024) °C` = round(pred %>% filter(season_group == first(season_group)) %>% 
                                  filter(year == max(year)) %>% pull(fit), 2),
    `Projected 2030 °C` = round(temp_pred[year == 2030], 2),
    `Projected 2040 °C` = round(temp_pred[year == 2040], 2),
    `Projected 2050 °C` = round(last(temp_pred), 2),
    `Total Change (°C)` = round(last(temp_pred) - first(temp_pred), 2),
    `Change per Decade (°C)` = round((last(temp_pred) - first(temp_pred)) / 2.6, 2),
    `Warming Rate` = case_when(
      `Change per Decade (°C)` > 0.3 ~ "High ↑↑",
      `Change per Decade (°C)` > 0.15 ~ "Moderate ↑",
      `Change per Decade (°C)` > 0 ~ "Low ↑",
      TRUE ~ "Stable"
    ),
    .groups = "drop"
  )


################################################################################
temp_projection_table <- temp_summary %>%
  gt() %>%
  tab_header(
    title = md("**Temperature Projections for Kenya (2025-2050)**"),
    subtitle = "Ensemble forecast by season"
  ) %>%
  data_color(
    columns = `Total Change (°C)`,
    colors = scales::col_numeric(
      palette = c("white", "#FFA500", "#DC2626"),
      domain = c(0, 3)
    )
  ) %>%
  data_color(
    columns = `Change per Decade (°C)`,
    colors = scales::col_numeric(
      palette = c("white", "#FFA500", "#DC2626"),
      domain = c(0, 0.5)
    )
  ) %>%
  tab_style(
    style = cell_text(weight = "bold", size = px(13)),
    locations = cells_body(columns = `Warming Rate`)
  ) %>%
  cols_label(
    season_group = "Season"
  ) %>%
  fmt_number(
    columns = ends_with("°C"),
    decimals = 2
  ) %>%
  tab_options(
    table.font.size = 12
  ) %>%
  tab_footnote(
    footnote = "Projections combine GAM, ARIMA, and Polynomial regression models",
    locations = cells_title(groups = "subtitle")
  ) %>%
  tab_footnote(
    footnote = "IPCC considers >0.2°C per decade as significant warming",
    locations = cells_column_labels(columns = `Change per Decade (°C)`)
  )

temp_projection_table

# Save table
gtsave(temp_projection_table, "Outputs/temperature_projection_summary.png", 
       vwidth = 800)

# --- Additional: Year-by-year comparison ---
yearly_comparison <- temp_projections %>%
  filter(year %in% c(2030, 2040, 2050)) %>%
  dplyr::select(season_group, year, temp_pred, temp_lwr, temp_upr) %>%
  mutate(
    `Temperature (°C)` = paste0(round(temp_pred, 2), " (", 
                                round(temp_lwr, 2), "-", 
                                round(temp_upr, 2), ")")
  ) %>%
  dplyr::select(season_group, year, `Temperature (°C)`) %>%
  pivot_wider(names_from = year, values_from = `Temperature (°C)`, 
              names_prefix = "Year ")

yearly_table <- yearly_comparison %>%
  gt() %>%
  tab_header(
    title = "Projected Temperatures at Key Years",
    subtitle = "Mean (95% CI range)"
  ) %>%
  cols_label(
    season_group = "Season"
  ) %>%
  tab_options(table.font.size = 12)

yearly_table

gtsave(yearly_table, "Outputs/temperature_projection_yearly.png", vwidth = 700)




##########################################################################
# ============================================================================
# PART 6B: Temperature Analysis - INDIVIDUAL COUNTIES BY TYPE
# ============================================================================
# --- Define wet vs dry groupings ---
wet_seasons <- c("MAM", "OND")
dry_seasons <- c("WarmDry", "CoolDry")

# --- Aggregate by individual county (not county type) ---
df_seasonal_county <- df %>%
  filter(county %in% selected_counties) %>%
  mutate(
    county_type = case_when(
      county %in% arid_asal ~ "Arid ASAL",
      county %in% semi_arid_asal ~ "Semi-Arid ASAL",
      county %in% urban ~ "Urban",
      TRUE ~ "Other"
    ),
    season_group = case_when(
      season %in% wet_seasons ~ "Wet",
      season %in% dry_seasons ~ "Dry",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(season_group)) %>%
  group_by(county_type, county, year, season_group) %>%
  summarise(temp = mean(mean_temp, na.rm = TRUE), .groups = "drop") %>%
  mutate(t = as.numeric(year))

# --- Helper function: fit GAM spline + predict with CI ---
fit_and_predict <- function(d) {
  if (nrow(d) < 10) {
    return(d %>% mutate(fit = temp, se = 0, lwr = temp, upr = temp))
  }
  k_use <- max(5, min(30, floor(nrow(d) / 5)))
  m <- gam(temp ~ s(t, bs = "ps", k = k_use), data = d, method = "REML")
  p <- predict(m, newdata = d, se.fit = TRUE)
  d %>%
    mutate(
      fit = as.numeric(p$fit),
      se  = as.numeric(p$se.fit),
      lwr = fit - 1.96 * se,
      upr = fit + 1.96 * se
    )
}

# --- Apply model per county and season ---
pred_county <- df_seasonal_county %>%
  group_by(county_type, county, season_group) %>%
  group_modify(~ fit_and_predict(.x)) %>%
  ungroup()



##############################################################################
# --- Function to plot individual counties within a county type ---
plot_counties_by_type <- function(data, county_type_name, ncol = 3) {
  data_filtered <- data %>% 
    filter(county_type == county_type_name) %>%
    # Order counties alphabetically for consistency
    mutate(county = factor(county))
  
  ggplot(data_filtered, aes(x = year, y = temp)) +
    geom_ribbon(aes(ymin = lwr, ymax = upr),
                fill = "goldenrod", alpha = 0.25) +
    geom_line(aes(y = fit), color = "red", linewidth = 1) +
    geom_point(color = "cadetblue3", size = 1.2) +
    facet_grid(county ~ season_group, scales = "free_y") +
    scale_x_continuous(breaks = seq(1950, 2024, by = 10)) +
    labs(
      title = paste0("Temperature Trends - ", county_type_name, " Counties"),
      subtitle = "Kenya, 1950–2024: Dry vs Wet seasons",
      x = "Year",
      y = "Average monthly temperature (°C)"
    ) +
    theme_minimal(base_size = 11) +
    theme(
      panel.grid.minor = element_blank(),
      strip.text.x = element_text(face = "bold", size = 10),
      strip.text.y = element_text(face = "bold", size = 9, angle = 0),
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5, size = 9),
      axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
      axis.text.y = element_text(size = 8)
    )
}

# --- Generate plots for each county type ---
p_arid_counties <- plot_counties_by_type(pred_county, "Arid ASAL")
p_semi_arid_counties <- plot_counties_by_type(pred_county, "Semi-Arid ASAL")
p_urban_counties <- plot_counties_by_type(pred_county, "Urban")

# Display plots
print(p_arid_counties)
print(p_semi_arid_counties)
print(p_urban_counties)

##############################################################################
# ============================================================================
# --- Define wet vs dry groupings ---
wet_seasons <- c("MAM", "OND")
dry_seasons <- c("WarmDry", "CoolDry")

# --- Aggregate by individual county ---
df_seasonal_county <- df %>%
  filter(county %in% selected_counties) %>%
  mutate(
    county_type = case_when(
      county %in% arid_asal ~ "Arid ASAL",
      county %in% semi_arid_asal ~ "Semi-Arid ASAL",
      county %in% urban ~ "Urban",
      TRUE ~ "Other"
    ),
    season_group = case_when(
      season %in% wet_seasons ~ "Wet",
      season %in% dry_seasons ~ "Dry",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(season_group)) %>%
  group_by(county_type, county, year, season_group) %>%
  summarise(temp = mean(mean_temp, na.rm = TRUE), .groups = "drop") %>%
  mutate(t = as.numeric(year))

# --- Historical GAM fit (same as before) ---
fit_and_predict <- function(d) {
  if (nrow(d) < 10) {
    return(d %>% mutate(fit = temp, se = 0, lwr = temp, upr = temp))
  }
  k_use <- max(5, min(30, floor(nrow(d) / 5)))
  m <- gam(temp ~ s(t, bs = "ps", k = k_use), data = d, method = "REML")
  p <- predict(m, newdata = d, se.fit = TRUE)
  d %>%
    mutate(
      fit = as.numeric(p$fit),
      se  = as.numeric(p$se.fit),
      lwr = fit - 1.96 * se,
      upr = fit + 1.96 * se
    )
}

# Apply model per county and season (historical)
pred_county <- df_seasonal_county %>%
  group_by(county_type, county, season_group) %>%
  group_modify(~ fit_and_predict(.x)) %>%
  ungroup()

# --- Create County-level Temperature Projections ---
create_county_temp_projections <- function(data, projection_years = 26) {
  
  max_year <- max(data$year)
  future_years <- (max_year + 1):(max_year + projection_years)
  
  projections <- data %>%
    group_by(county_type, county, season_group) %>%
    do({
      county_season_data <- .
      
      # Skip if not enough data
      if (nrow(county_season_data) < 10) {
        return(tibble())
      }
      
      # --- THREE MODELS ---
      # 1. GAM
      k_use <- max(5, min(30, floor(nrow(county_season_data) / 5)))
      gam_model <- gam(temp ~ s(t, bs = "ps", k = k_use), 
                       data = county_season_data, method = "REML")
      
      # 2. ARIMA
      ts_temp <- ts(county_season_data$temp, start = min(county_season_data$year))
      arima_model <- auto.arima(ts_temp, seasonal = FALSE)
      forecast_temp <- forecast(arima_model, h = projection_years)
      
      # 3. Polynomial
      poly_model <- lm(temp ~ poly(t, 2), data = county_season_data)
      
      # --- PREDICTIONS ---
      future_df <- data.frame(
        year = future_years,
        t = as.numeric(future_years)
      )
      
      # GAM predictions
      gam_pred <- predict(gam_model, newdata = future_df, se.fit = TRUE)
      
      # Polynomial predictions
      poly_pred <- predict(poly_model, newdata = future_df, 
                           interval = "confidence", level = 0.95)
      
      # ARIMA predictions
      arima_mean <- as.numeric(forecast_temp$mean)
      arima_lwr <- as.numeric(forecast_temp$lower[, 2])
      arima_upr <- as.numeric(forecast_temp$upper[, 2])
      
      # --- ENSEMBLE ---
      tibble(
        year = future_years,
        t = as.numeric(future_years),
        temp_pred = (gam_pred$fit + poly_pred[, "fit"] + arima_mean) / 3,
        temp_lwr = pmin(
          gam_pred$fit - 1.96 * gam_pred$se.fit,
          poly_pred[, "lwr"],
          arima_lwr
        ),
        temp_upr = pmax(
          gam_pred$fit + 1.96 * gam_pred$se.fit,
          poly_pred[, "upr"],
          arima_upr
        )
      )
    }) %>%
    ungroup()
  
  return(projections)
}

# --- Generate projections ---
cat("Computing temperature projections for each county (this may take a minute)...\n")
temp_projections_county <- create_county_temp_projections(
  df_seasonal_county, 
  projection_years = 26
)

# --- Updated plotting function with projections ---
plot_counties_by_type_with_projection <- function(historical_data, projection_data, 
                                                  county_type_name) {
  
  # Filter data
  hist_filtered <- historical_data %>% 
    filter(county_type == county_type_name) %>%
    mutate(county = factor(county))
  
  proj_filtered <- projection_data %>% 
    filter(county_type == county_type_name) %>%
    mutate(county = factor(county, levels = levels(hist_filtered$county)))
  
  ggplot() +
    # ========== HISTORICAL (ORIGINAL) ==========
  geom_ribbon(data = hist_filtered,
              aes(x = year, ymin = lwr, ymax = upr),
              fill = "goldenrod", alpha = 0.25) +
    geom_line(data = hist_filtered,
              aes(x = year, y = fit),
              color = "red", linewidth = 1) +
    geom_point(data = hist_filtered,
               aes(x = year, y = temp),
               color = "cadetblue3", size = 1.2) +
    
    # ========== PROJECTIONS ==========
  geom_ribbon(data = proj_filtered,
              aes(x = year, ymin = temp_lwr, ymax = temp_upr),
              fill = "orange", alpha = 0.2) +
    geom_line(data = proj_filtered,
              aes(x = year, y = temp_pred),
              color = "red", linewidth = 1, linetype = "dashed") +
    
    # Vertical separator
    geom_vline(xintercept = max(hist_filtered$year) + 0.5,
               linetype = "dotted", color = "gray40", linewidth = 0.5) +
    
    facet_grid(county ~ season_group, scales = "free_y") +
    scale_x_continuous(breaks = seq(1950, 2050, by = 20)) +
    labs(
      title = paste0("Temperature Trends & Projections - ", county_type_name, " Counties"),
      subtitle = paste0("Historical (1950-", max(hist_filtered$year), 
                        ") with projections to 2050 | Ensemble forecast"),
      x = "Year",
      y = "Average monthly temperature (°C)",
      caption = "Projections: GAM + ARIMA + Polynomial ensemble | Shaded areas: 95% CI"
    ) +
    theme_minimal(base_size = 10) +
    theme(
      panel.grid.minor = element_blank(),
      strip.text.x = element_text(face = "bold", size = 9),
      strip.text.y = element_text(face = "bold", size = 8, angle = 0),
      plot.title = element_text(face = "bold", hjust = 0.5, size = 12),
      plot.subtitle = element_text(hjust = 0.5, size = 9, color = "grey40"),
      plot.caption = element_text(hjust = 1, size = 7, color = "grey60"),
      axis.text.x = element_text(angle = 45, hjust = 1, size = 7),
      axis.text.y = element_text(size = 7)
    )
}

# --- Generate plots with projections ---
p_arid_with_proj <- plot_counties_by_type_with_projection(
  pred_county, temp_projections_county, "Arid ASAL"
)

p_semi_arid_with_proj <- plot_counties_by_type_with_projection(
  pred_county, temp_projections_county, "Semi-Arid ASAL"
)

p_urban_with_proj <- plot_counties_by_type_with_projection(
  pred_county, temp_projections_county, "Urban"
)

# Display
p_arid_with_proj
p_semi_arid_with_proj
p_urban_with_proj

# --- Save plots ---
ggsave("Outputs/temperature_trends_arid_counties_projection.png", 
       p_arid_with_proj, 
       width = 10, height = 12, dpi = 300, bg = "white")

ggsave("Outputs/temperature_trends_semi_arid_counties_projection.png", 
       p_semi_arid_with_proj, 
       width = 10, height = 16, dpi = 300, bg = "white")

ggsave("Outputs/temperature_trends_urban_counties_projection.png", 
       p_urban_with_proj, 
       width = 10, height = 6, dpi = 300, bg = "white")

# --- Create Summary Table for Temperature Projections by County ---
temp_county_summary <- temp_projections_county %>%
  group_by(county_type, county, season_group) %>%
  summarise(
    `2025 Temp (°C)` = round(first(temp_pred), 2),
    `2050 Temp (°C)` = round(last(temp_pred), 2),
    `Total Change (°C)` = round(last(temp_pred) - first(temp_pred), 2),
    `Change per Decade (°C)` = round((last(temp_pred) - first(temp_pred)) / 2.6, 2),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = season_group,
    values_from = c(`2025 Temp (°C)`, `2050 Temp (°C)`, 
                    `Total Change (°C)`, `Change per Decade (°C)`),
    names_glue = "{season_group}_{.value}"
  ) %>%
  arrange(county_type, county)

# Nice summary table
county_temp_table <- temp_county_summary %>%
  gt(groupname_col = "county_type") %>%
  tab_header(
    title = md("**Temperature Projections by County (2025-2050)**"),
    subtitle = "Ensemble forecast for selected counties"
  ) %>%
  tab_spanner(
    label = "Dry Season",
    columns = starts_with("Dry_")
  ) %>%
  tab_spanner(
    label = "Wet Season",
    columns = starts_with("Wet_")
  ) %>%
  data_color(
    columns = ends_with("Total Change (°C)"),
    colors = scales::col_numeric(
      palette = c("white", "#FFA500", "#DC2626"),
      domain = c(0, 3)
    )
  ) %>%
  fmt_number(
    columns = where(is.numeric),
    decimals = 2
  ) %>%
  cols_label(
    county = "County"
  ) %>%
  tab_style(
    style = cell_fill(color = "#F3F4F6"),
    locations = cells_row_groups()
  ) %>%
  tab_options(
    table.font.size = 9,
    row_group.font.weight = "bold"
  ) %>%
  tab_footnote(
    footnote = "Projections combine GAM, ARIMA, and Polynomial models",
    locations = cells_title(groups = "subtitle")
  )

county_temp_table

# Save table
gtsave(county_temp_table, "Outputs/temperature_county_projections_summary.png", 
       vwidth = 1000)

# --- Comparison: Which counties warming fastest? ---
warming_ranking <- temp_county_summary %>%
  mutate(
    `Avg Change per Decade` = (`Dry_Change per Decade (°C)` + 
                                 `Wet_Change per Decade (°C)`) / 2
  ) %>%
  dplyr::select(county_type, county, `Avg Change per Decade`, 
         `Dry_Change per Decade (°C)`, `Wet_Change per Decade (°C)`) %>%
  arrange(desc(`Avg Change per Decade`))

warming_table <- warming_ranking %>%
  mutate(Rank = row_number()) %>%
  dplyr::select(Rank, everything()) %>%
  gt() %>%
  tab_header(
    title = "Counties Ranked by Projected Warming Rate",
    subtitle = "Fastest to slowest warming (2025-2050)"
  ) %>%
  data_color(
    columns = `Avg Change per Decade`,
    colors = scales::col_numeric(
      palette = c("#FFFFCC", "#FFA500", "#DC2626"),
      domain = NULL
    )
  ) %>%
  fmt_number(
    columns = where(is.numeric) & !Rank,
    decimals = 2
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_body(rows = 1:5)
  ) %>%
  tab_options(table.font.size = 11)

warming_table

gtsave(warming_table, "Outputs/temperature_warming_ranking.png", vwidth = 700)


##############################################################################
# ============================================================================
# Temperature Analysis (Seasonal) - BY COUNTY TYPE
# ============================================================================
# --- Define wet vs dry groupings based on your season column ---
wet_seasons <- c("MAM", "OND")
dry_seasons <- c("WarmDry", "CoolDry")

# --- Add county type and aggregate by county type ---
df_seasonal_type <- df %>%
  filter(county %in% selected_counties) %>%
  mutate(
    county_type = case_when(
      county %in% arid_asal ~ "Arid ASAL",
      county %in% semi_arid_asal ~ "Semi-Arid ASAL",
      county %in% urban ~ "Urban",
      TRUE ~ "Other"
    ),
    season_group = case_when(
      season %in% wet_seasons ~ "Wet",
      season %in% dry_seasons ~ "Dry",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(season_group)) %>%
  group_by(county_type, year, season_group) %>%
  summarise(temp = mean(mean_temp, na.rm = TRUE), .groups = "drop") %>%
  mutate(t = as.numeric(year))

# --- Helper function: fit GAM spline + predict with CI ---
fit_and_predict <- function(d) {
  if (nrow(d) < 10) {
    return(d %>% mutate(fit = temp, se = 0, lwr = temp, upr = temp))
  }
  k_use <- max(5, min(30, floor(nrow(d) / 5))) # smoother complexity
  m <- gam(temp ~ s(t, bs = "ps", k = k_use), data = d, method = "REML")
  p <- predict(m, newdata = d, se.fit = TRUE)
  d %>%
    mutate(
      fit = as.numeric(p$fit),
      se  = as.numeric(p$se.fit),
      lwr = fit - 1.96 * se,
      upr = fit + 1.96 * se
    )
}

# --- Apply model per county type and season ---
pred_type <- df_seasonal_type %>%
  group_by(county_type, season_group) %>%
  group_modify(~ fit_and_predict(.x)) %>%
  ungroup()

# --- Plot: Facet by county type (rows) and season (columns) ---
ggplot(pred_type, aes(x = year, y = temp)) +
  geom_ribbon(aes(ymin = lwr, ymax = upr),
              fill = "goldenrod", alpha = 0.25) +
  geom_line(aes(y = fit), color = "red", linewidth = 1) +
  geom_point(color = "cadetblue3", size = 1.5) +
  facet_grid(county_type ~ season_group, scales = "free_y") +
  scale_x_continuous(breaks = seq(1950, 2024, by = 10)) +
  labs(
    title = "Trend in Average Monthly Maximum Temperatures by County Type",
    subtitle = "Kenya, 1950–2024: Dry vs Wet seasons",
    x = "Year",
    y = "Average monthly temperature (°C)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold"),
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )


# ============================================================================
# INDIVIDUAL COUNTY PLOTTING FUNCTIONS
# ============================================================================

# --- 1. Prepare data by individual county (if not already done) ---
df_seasonal_county <- df %>%
  mutate(
    season_group = case_when(
      season %in% c("MAM", "OND") ~ "Wet",
      season %in% c("WarmDry", "CoolDry") ~ "Dry",
      TRUE ~ NA_character_
    ),
    county_type = case_when(
      county %in% c("Mandera", "Wajir", "Isiolo", "Tana River", "Garissa",
                    "Turkana", "Marsabit", "Samburu", "Baringo") ~ "Arid ASAL",
      county %in% c("Tharaka Nithi", "Embu", "Kajiado", "Kilifi", "Kitui", "Kwale",
                    "Laikipia", "Lamu", "Makueni", "Meru", "Narok", "Nyeri",
                    "Taita Taveta", "West Pokot") ~ "Semi-Arid ASAL",
      county %in% c("Nairobi", "Mombasa", "Kisumu") ~ "Urban",
      TRUE ~ "Other"
    )
  ) %>%
  filter(!is.na(season_group)) %>%
  group_by(county, county_type, year, season_group) %>%
  summarise(temp = mean(mean_temp, na.rm = TRUE), .groups = "drop") %>%
  mutate(t = as.numeric(year))

# --- 2. Fit GAM models for each county ---
fit_and_predict <- function(d) {
  if (nrow(d) < 10) {
    return(d %>% mutate(fit = NA, se = NA, lwr = NA, upr = NA))
  }
  
  k_use <- max(5, min(30, floor(nrow(d) / 5)))
  
  tryCatch({
    m <- mgcv::gam(temp ~ s(t, bs = "ps", k = k_use), data = d, method = "REML")
    p <- predict(m, newdata = d, se.fit = TRUE)
    
    d %>%
      mutate(
        fit = as.numeric(p$fit),
        se  = as.numeric(p$se.fit),
        lwr = fit - 1.96 * se,
        upr = fit + 1.96 * se
      )
  }, error = function(e) {
    d %>% mutate(fit = NA, se = NA, lwr = NA, upr = NA)
  })
}

pred_county <- df_seasonal_county %>%
  group_by(county, county_type, season_group) %>%
  group_modify(~ fit_and_predict(.x)) %>%
  ungroup()

# ============================================================================
# OPTION 1: Plot a Single Specific County
# ============================================================================

plot_single_county <- function(data, county_name) {
  data_filtered <- data %>% filter(county == county_name)
  
  if (nrow(data_filtered) == 0) {
    stop(paste("County not found:", county_name))
  }
  
  county_type <- unique(data_filtered$county_type)[1]
  
  ggplot(data_filtered, aes(x = year, y = temp)) +
    geom_ribbon(aes(ymin = lwr, ymax = upr),
                fill = "goldenrod", alpha = 0.25) +
    geom_line(aes(y = fit), color = "red", linewidth = 1.2) +
    geom_point(color = "cadetblue3", size = 1.8) +
    facet_wrap(~ season_group, nrow = 1, scales = "free_y") +
    scale_x_continuous(breaks = seq(1950, 2024, by = 10)) +
    labs(
      title = paste0("Temperature Trends - ", county_name, " County"),
      subtitle = paste0(county_type, " | Kenya, 1950–2024"),
      x = "Year",
      y = "Average monthly temperature (°C)"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold", size = 12),
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
}

# How we can use it:
plot_single_county(pred_county, "Nairobi")
plot_single_county(pred_county, "Narok")
plot_single_county(pred_county, "Turkana")

# ============================================================================
# OPTION 2: Plot Multiple Selected Counties
# ============================================================================

plot_selected_counties <- function(data, county_names) {
  data_filtered <- data %>% 
    filter(county %in% county_names) %>%
    mutate(county = factor(county, levels = county_names))
  
  if (nrow(data_filtered) == 0) {
    stop("No data found for selected counties")
  }
  
  ggplot(data_filtered, aes(x = year, y = temp)) +
    geom_ribbon(aes(ymin = lwr, ymax = upr),
                fill = "goldenrod", alpha = 0.25) +
    geom_line(aes(y = fit), color = "red", linewidth = 1) +
    geom_point(color = "cadetblue3", size = 1.2) +
    facet_grid(county ~ season_group, scales = "free_y") +
    scale_x_continuous(breaks = seq(1950, 2024, by = 10)) +
    labs(
      title = "Temperature Trends - Selected Counties",
      subtitle = "Kenya, 1950–2024: Dry vs Wet seasons",
      x = "Year",
      y = "Average monthly temperature (°C)"
    ) +
    theme_minimal(base_size = 11) +
    theme(
      panel.grid.minor = element_blank(),
      strip.text.x = element_text(face = "bold", size = 10),
      strip.text.y = element_text(face = "bold", size = 9, angle = 0),
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
      axis.text.y = element_text(size = 8)
    )
}

#usage:
selected <- c("Nairobi", "Mombasa")
plot_selected_counties(pred_county, selected)


# ============================================================================
# OPTION 3: Interactive County Selection
# ============================================================================
# List all available counties
available_counties <- unique(pred_county$county)
print("Available counties:")
print(sort(available_counties))

# Interactive function
plot_my_county <- function(data, county_name = NULL) {
  if (is.null(county_name)) {
    cat("\nAvailable counties:\n")
    print(sort(unique(data$county)))
    county_name <- readline(prompt = "Enter county name: ")
  }
  
  plot_single_county(data, county_name)
}

# Usage:
plot_my_county(pred_county)  # Will prompt for county name
# plot_my_county(pred_county, "Nairobi")  # Direct specification

# ============================================================================
# OPTION 4: Compare Multiple Counties Side-by-Side
# ============================================================================

compare_counties <- function(data, county_names, same_scale = FALSE) {
  data_filtered <- data %>% 
    filter(county %in% county_names) %>%
    mutate(county = factor(county, levels = county_names))
  
  scales_arg <- if(same_scale) "fixed" else "free_y"
  
  ggplot(data_filtered, aes(x = year, y = temp, color = county)) +
    geom_ribbon(aes(ymin = lwr, ymax = upr, fill = county),
                alpha = 0.15, color = NA) +
    geom_line(aes(y = fit), linewidth = 1.2) +
    geom_point(size = 1, alpha = 0.6) +
    facet_wrap(~ season_group, nrow = 1, scales = scales_arg) +
    scale_x_continuous(breaks = seq(1950, 2024, by = 10)) +
    labs(
      title = "Temperature Trends - County Comparison",
      subtitle = "Kenya, 1950–2024",
      x = "Year",
      y = "Average monthly temperature (°C)",
      color = "County",
      fill = "County"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold", size = 12),
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      axis.text.x = element_text(angle = 45, hjust = 1),
      legend.position = "bottom"
    )
}


# Example: Compare different climate zones
compare_counties(pred_county, c("Turkana", "Narok", "Nairobi"))

# ============================================================================
# ============================================================================

# --- Create Comprehensive Temperature Projection Table ---
temp_comprehensive_table <- temp_projections_county %>%
  group_by(county_type, county, season_group) %>%
  summarise(
    # Get current temperature from historical data
    `Current (2024) °C` = {
      current_temp <- pred_county %>%
        filter(
          county_type == first(county_type),
          county == first(county),
          season_group == first(season_group),
          year == max(year)
        ) %>%
        pull(fit)
      if(length(current_temp) > 0) round(current_temp, 2) else NA_real_
    },
    # Projected temperatures at key years
    `Projected 2030 °C` = round(temp_pred[year == 2030], 2),
    `Projected 2040 °C` = round(temp_pred[year == 2040], 2),
    `Projected 2050 °C` = round(last(temp_pred), 2),
    # Changes
    `Total Change (°C)` = round(last(temp_pred) - first(temp_pred), 2),
    `Change per Decade (°C)` = round((last(temp_pred) - first(temp_pred)) / 2.6, 2),
    # Warming rate classification
    `Warming Rate` = case_when(
      ((last(temp_pred) - first(temp_pred)) / 2.6) > 0.3 ~ "High ↑↑",
      ((last(temp_pred) - first(temp_pred)) / 2.6) > 0.2 ~ "Moderate ↑",
      ((last(temp_pred) - first(temp_pred)) / 2.6) > 0.1 ~ "Low ↑",
      ((last(temp_pred) - first(temp_pred)) / 2.6) > 0 ~ "Minimal ↑",
      TRUE ~ "Stable"
    ),
    .groups = "drop"
  ) %>%
  arrange(county_type, county, season_group)

# --- Create Beautiful GT Table ---
comprehensive_table <- temp_comprehensive_table %>%
  gt(groupname_col = "county_type") %>%
  tab_header(
    title = md("**Comprehensive Temperature Projections (2024-2050)**"),
    subtitle = "County-level ensemble forecasts for wet and dry seasons"
  ) %>%
  tab_spanner(
    label = "Temperature Projections",
    columns = c(`Current (2024) °C`, `Projected 2030 °C`, 
                `Projected 2040 °C`, `Projected 2050 °C`)
  ) %>%
  tab_spanner(
    label = "Temperature Changes",
    columns = c(`Total Change (°C)`, `Change per Decade (°C)`, `Warming Rate`)
  ) %>%
  # Color gradient for temperatures
  data_color(
    columns = c(`Current (2024) °C`, `Projected 2030 °C`, 
                `Projected 2040 °C`, `Projected 2050 °C`),
    colors = scales::col_numeric(
      palette = c("#4575B4", "#FEE090", "#D73027"),
      domain = c(15, 35)
    )
  ) %>%
  # Color gradient for total change
  data_color(
    columns = `Total Change (°C)`,
    colors = scales::col_numeric(
      palette = c("white", "#FFA500", "#DC2626"),
      domain = c(0, 3)
    )
  ) %>%
  # Color gradient for change per decade
  data_color(
    columns = `Change per Decade (°C)`,
    colors = scales::col_numeric(
      palette = c("white", "#FFA500", "#DC2626"),
      domain = c(0, 0.5)
    )
  ) %>%
  # Format numbers
  fmt_number(
    columns = ends_with("°C"),
    decimals = 2
  ) %>%
  # Bold warming rate
  tab_style(
    style = cell_text(weight = "bold", size = px(11)),
    locations = cells_body(columns = `Warming Rate`)
  ) %>%
  # Highlight high warming rates
  tab_style(
    style = cell_fill(color = "#FFE6E6"),
    locations = cells_body(
      columns = `Warming Rate`,
      rows = `Warming Rate` == "High ↑↑"
    )
  ) %>%
  # Style row groups
  tab_style(
    style = cell_fill(color = "#E8F4F8"),
    locations = cells_row_groups()
  ) %>%
  # Column labels
  cols_label(
    county = "County",
    season_group = "Season"
  ) %>%
  # Table options
  tab_options(
    table.font.size = 10,
    row_group.font.weight = "bold",
    row_group.font.size = 11,
    heading.title.font.size = 14,
    heading.subtitle.font.size = 11
  ) %>%
  # Add footnotes
  tab_footnote(
    footnote = "Based on ensemble of GAM, ARIMA, and Polynomial models",
    locations = cells_title(groups = "subtitle")
  ) %>%
  tab_footnote(
    footnote = "IPCC considers >0.2°C per decade as significant warming",
    locations = cells_column_labels(columns = `Change per Decade (°C)`)
  ) %>%
  tab_footnote(
    footnote = "High: >0.3°C/decade | Moderate: 0.2-0.3°C | Low: 0.1-0.2°C | Minimal: <0.1°C",
    locations = cells_column_labels(columns = `Warming Rate`)
  )

# Display table
comprehensive_table

# Save table
gtsave(comprehensive_table, 
       "Outputs/temperature_projections_comprehensive.png", 
       vwidth = 1200)

# --- Alternative: Separate tables by season ---
# Dry Season Table
dry_season_table <- temp_comprehensive_table %>%
  filter(season_group == "Dry") %>%
  dplyr::select(-season_group) %>%
  gt(groupname_col = "county_type") %>%
  tab_header(
    title = md("**Dry Season Temperature Projections (2024-2050)**"),
    subtitle = "County-level ensemble forecasts"
  ) %>%
  tab_spanner(
    label = "Temperature Projections (°C)",
    columns = c(`Current (2024) °C`, `Projected 2030 °C`, 
                `Projected 2040 °C`, `Projected 2050 °C`)
  ) %>%
  tab_spanner(
    label = "Changes",
    columns = c(`Total Change (°C)`, `Change per Decade (°C)`, `Warming Rate`)
  ) %>%
  data_color(
    columns = c(`Current (2024) °C`, `Projected 2030 °C`, 
                `Projected 2040 °C`, `Projected 2050 °C`),
    colors = scales::col_numeric(
      palette = c("#4575B4", "#FEE090", "#D73027"),
      domain = c(15, 35)
    )
  ) %>%
  data_color(
    columns = `Total Change (°C)`,
    colors = scales::col_numeric(
      palette = c("white", "#FFA500", "#DC2626"),
      domain = c(0, 3)
    )
  ) %>%
  fmt_number(columns = ends_with("°C"), decimals = 2) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_body(columns = `Warming Rate`)
  ) %>%
  cols_label(county = "County") %>%
  tab_options(table.font.size = 10)

# Wet Season Table
wet_season_table <- temp_comprehensive_table %>%
  filter(season_group == "Wet") %>%
  dplyr::select(-season_group) %>%
  gt(groupname_col = "county_type") %>%
  tab_header(
    title = md("**Wet Season Temperature Projections (2024-2050)**"),
    subtitle = "County-level ensemble forecasts"
  ) %>%
  tab_spanner(
    label = "Temperature Projections (°C)",
    columns = c(`Current (2024) °C`, `Projected 2030 °C`, 
                `Projected 2040 °C`, `Projected 2050 °C`)
  ) %>%
  tab_spanner(
    label = "Changes",
    columns = c(`Total Change (°C)`, `Change per Decade (°C)`, `Warming Rate`)
  ) %>%
  data_color(
    columns = c(`Current (2024) °C`, `Projected 2030 °C`, 
                `Projected 2040 °C`, `Projected 2050 °C`),
    colors = scales::col_numeric(
      palette = c("#4575B4", "#FEE090", "#D73027"),
      domain = c(15, 35)
    )
  ) %>%
  data_color(
    columns = `Total Change (°C)`,
    colors = scales::col_numeric(
      palette = c("white", "#FFA500", "#DC2626"),
      domain = c(0, 3)
    )
  ) %>%
  fmt_number(columns = ends_with("°C"), decimals = 2) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_body(columns = `Warming Rate`)
  ) %>%
  cols_label(county = "County") %>%
  tab_options(table.font.size = 10)

# Display season-specific tables
dry_season_table
wet_season_table

# Save season-specific tables
gtsave(dry_season_table, 
       "Outputs/temperature_projections_dry_season.png", 
       vwidth = 1100)

gtsave(wet_season_table, 
       "Outputs/temperature_projections_wet_season.png", 
       vwidth = 1100)

# --- Wide format table (counties as rows, projections as columns) ---
wide_format_table <- temp_comprehensive_table %>%
  pivot_wider(
    id_cols = c(county_type, county),
    names_from = season_group,
    values_from = c(`Current (2024) °C`, `Projected 2030 °C`, 
                    `Projected 2040 °C`, `Projected 2050 °C`,
                    `Total Change (°C)`, `Change per Decade (°C)`, `Warming Rate`),
    names_glue = "{season_group}_{.value}"
  ) %>%
  arrange(county_type, county)

wide_table <- wide_format_table %>%
  gt(groupname_col = "county_type") %>%
  tab_header(
    title = md("**Temperature Projections Summary**"),
    subtitle = "Comparing dry and wet seasons across counties"
  ) %>%
  tab_spanner(
    label = "Dry Season",
    columns = starts_with("Dry_")
  ) %>%
  tab_spanner(
    label = "Wet Season",
    columns = starts_with("Wet_")
  ) %>%
  data_color(
    columns = contains("Total Change"),
    colors = scales::col_numeric(
      palette = c("white", "#FFA500", "#DC2626"),
      domain = c(0, 3)
    )
  ) %>%
  fmt_number(
    columns = contains("°C"),
    decimals = 2
  ) %>%
  cols_label(
    county = "County"
  ) %>%
  tab_options(
    table.font.size = 8,
    row_group.font.weight = "bold"
  )

wide_table

gtsave(wide_table, 
       "Outputs/temperature_projections_wide_format.png", 
       vwidth = 1400)

# --- Summary statistics across all counties ---
summary_stats <- temp_comprehensive_table %>%
  group_by(county_type, season_group) %>%
  summarise(
    `Counties (n)` = n(),
    `Mean Current Temp (°C)` = round(mean(`Current (2024) °C`, na.rm = TRUE), 2),
    `Mean 2050 Temp (°C)` = round(mean(`Projected 2050 °C`, na.rm = TRUE), 2),
    `Mean Total Change (°C)` = round(mean(`Total Change (°C)`, na.rm = TRUE), 2),
    `Mean Change/Decade (°C)` = round(mean(`Change per Decade (°C)`, na.rm = TRUE), 2),
    `Range of Warming` = paste0(
      round(min(`Change per Decade (°C)`, na.rm = TRUE), 2), 
      " - ", 
      round(max(`Change per Decade (°C)`, na.rm = TRUE), 2),
      " °C/decade"
    ),
    .groups = "drop"
  )

summary_table <- summary_stats %>%
  gt() %>%
  tab_header(
    title = "Summary Statistics by County Type and Season",
    subtitle = "Average warming projections across counties"
  ) %>%
  data_color(
    columns = `Mean Total Change (°C)`,
    colors = scales::col_numeric(
      palette = c("white", "#FFA500", "#DC2626"),
      domain = c(0, 3)
    )
  ) %>%
  fmt_number(
    columns = contains("°C") & !contains("Range"),
    decimals = 2
  ) %>%
  cols_label(
    county_type = "County Type",
    season_group = "Season"
  ) %>%
  tab_options(table.font.size = 11)

summary_table

gtsave(summary_table, 
       "Outputs/temperature_projections_summary_stats.png", 
       vwidth = 900)



# ============================================================================
# Create a Summary Table
# ============================================================================

county_summary <- pred_county %>%
  filter(!is.na(fit)) %>%
  group_by(county, county_type, season_group) %>%
  summarise(
    start_year = min(year),
    end_year = max(year),
    start_temp = first(fit),
    end_temp = last(fit),
    total_change = end_temp - start_temp,
    change_per_decade = (total_change / (end_year - start_year)) * 10,
    .groups = "drop"
  ) %>%
  arrange(county_type, county, season_group)

# View summary
print(county_summary)


# Find counties with highest warming
top_warming <- county_summary %>%
  filter(season_group == "Wet") %>%
  arrange(desc(change_per_decade)) %>%
  head(10)

print("Counties with highest warming (Wet season):")
print(top_warming)


############################################################################
# ============================================================================
# PART 6 (RAINFALL): Rainfall Analysis (Seasonal)
# ============================================================================
# --- Aggregate to Kenya-wide seasonal averages ---
df_seasonal_rain <- df %>%
  mutate(season_group = case_when(
    season %in% wet_seasons ~ "Wet",
    season %in% dry_seasons ~ "Dry",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(season_group)) %>%
  group_by(year, season_group) %>%
  summarise(precip = mean(total_precip, na.rm = TRUE), .groups = "drop") %>%
  mutate(t = as.numeric(year))

# --- Helper function: fit GAM spline + predict with CI for rainfall ---
fit_and_predict_rain <- function(d) {
  if (nrow(d) < 10) {
    return(d %>% mutate(fit = precip, se = 0, lwr = precip, upr = precip))
  }
  k_use <- max(5, min(30, floor(nrow(d) / 5))) # smoother complexity
  m <- gam(precip ~ s(t, bs = "ps", k = k_use), data = d, method = "REML")
  p <- predict(m, newdata = d, se.fit = TRUE)
  d %>%
    mutate(
      fit = as.numeric(p$fit),
      se  = as.numeric(p$se.fit),
      lwr = fit - 1.96 * se,
      upr = fit + 1.96 * se
    )
}

# --- Apply model per season (Wet vs Dry) ---
pred_rain <- df_seasonal_rain %>%
  group_by(season_group) %>%
  group_modify(~ fit_and_predict_rain(.x)) %>%
  ungroup()

# --- Plot: Kenya-wide ---
ggplot(pred_rain, aes(x = year, y = precip)) +
  geom_ribbon(aes(ymin = lwr, ymax = upr),
              fill = "steelblue", alpha = 0.25) +
  geom_line(aes(y = fit), color = "darkblue", linewidth = 1) +
  geom_point(color = "cadetblue3", size = 1.5) +
  facet_wrap(~ season_group, nrow = 1, scales = "fixed") +
  scale_x_continuous(breaks = seq(1950, 2024, by = 10)) +
  labs(
    title = "Trend in Average Monthly Rainfall",
    subtitle = "Kenya, 1950–2024: Dry vs Wet seasons",
    x = "Year",
    y = "Average monthly rainfall (mm)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold"),
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# ============================================================================
# RAINFALL BY COUNTY TYPE
# ============================================================================
# --- Add county type and aggregate by county type ---
df_seasonal_rain_type <- df %>%
  filter(county %in% selected_counties) %>%
  mutate(
    county_type = case_when(
      county %in% arid_asal ~ "Arid ASAL",
      county %in% semi_arid_asal ~ "Semi-Arid ASAL",
      county %in% urban ~ "Urban",
      TRUE ~ "Other"
    ),
    season_group = case_when(
      season %in% wet_seasons ~ "Wet",
      season %in% dry_seasons ~ "Dry",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(season_group)) %>%
  group_by(county_type, year, season_group) %>%
  summarise(precip = mean(total_precip, na.rm = TRUE), .groups = "drop") %>%
  mutate(t = as.numeric(year))

# --- Apply model per county type and season ---
pred_rain_type <- df_seasonal_rain_type %>%
  group_by(county_type, season_group) %>%
  group_modify(~ fit_and_predict_rain(.x)) %>%
  ungroup()

# --- Function to plot rainfall by county type ---
plot_rain_county_type <- function(data, county_type_name) {
  data_filtered <- data %>% filter(county_type == county_type_name)
  
  ggplot(data_filtered, aes(x = year, y = precip)) +
    geom_ribbon(aes(ymin = lwr, ymax = upr),
                fill = "steelblue", alpha = 0.25) +
    geom_line(aes(y = fit), color = "darkblue", linewidth = 1.2) +
    geom_point(color = "cadetblue3", size = 1.8) +
    facet_wrap(~ season_group, nrow = 1, scales = "fixed") +
    scale_x_continuous(breaks = seq(1950, 2024, by = 10)) +
    labs(
      title = paste0("Rainfall Trends - ", county_type_name, " Counties"),
      subtitle = "Kenya, 1950–2024: Dry vs Wet seasons",
      x = "Year",
      y = "Average monthly rainfall (mm)"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold", size = 12),
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
}

# --- Generate individual plots by county type ---
p_rain_arid <- plot_rain_county_type(pred_rain_type, "Arid ASAL")
p_rain_semi_arid <- plot_rain_county_type(pred_rain_type, "Semi-Arid ASAL")
p_rain_urban <- plot_rain_county_type(pred_rain_type, "Urban")

# Display plots
print(p_rain_arid)
print(p_rain_semi_arid)
print(p_rain_urban)

# ============================================================================
# SINGLE COUNTY FUNCTION
# ============================================================================
# --- Aggregate by individual county ---
df_seasonal_rain_county <- df %>%
  filter(county %in% selected_counties) %>%
  mutate(
    county_type = case_when(
      county %in% arid_asal ~ "Arid ASAL",
      county %in% semi_arid_asal ~ "Semi-Arid ASAL",
      county %in% urban ~ "Urban",
      TRUE ~ "Other"
    ),
    season_group = case_when(
      season %in% wet_seasons ~ "Wet",
      season %in% dry_seasons ~ "Dry",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(season_group)) %>%
  group_by(county_type, county, year, season_group) %>%
  summarise(precip = mean(total_precip, na.rm = TRUE), .groups = "drop") %>%
  mutate(t = as.numeric(year))

# --- Apply model per county and season ---
pred_rain_county <- df_seasonal_rain_county %>%
  group_by(county_type, county, season_group) %>%
  group_modify(~ fit_and_predict_rain(.x)) %>%
  ungroup()

# --- Function to plot a single county with both seasons ---
plot_single_county_rainfall <- function(data, county_name) {
  data_county <- data %>% filter(county == county_name)
  
  county_type <- unique(data_county$county_type)
  
  ggplot(data_county, aes(x = year, y = precip)) +
    geom_ribbon(aes(ymin = lwr, ymax = upr),
                fill = "steelblue", alpha = 0.25) +
    geom_line(aes(y = fit), color = "darkblue", linewidth = 1.2) +
    geom_point(color = "cadetblue3", size = 1.8) +
    facet_wrap(~ season_group, nrow = 1, scales = "fixed") +
    scale_x_continuous(breaks = seq(1950, 2024, by = 10)) +
    labs(
      title = paste0("Rainfall Trends - ", county_name),
      subtitle = paste0(county_type, " | Kenya, 1950–2024: Dry vs Wet seasons"),
      x = "Year",
      y = "Average monthly rainfall (mm)"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold", size = 12),
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5, size = 10),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
}

# --- Example: Plot specific counties ---
plot_single_county_rainfall(pred_rain_county, "Turkana")
plot_single_county_rainfall(pred_rain_county, "Nairobi")
plot_single_county_rainfall(pred_rain_county, "Kilifi")
plot_single_county_rainfall(pred_rain_county, "Marsabit")


# ============================================================================
# SUMMARY STATISTICS
# ============================================================================
# --- Rainfall trends summary by individual county ---
county_rain_summary <- pred_rain_county %>%
  group_by(county_type, county, season_group) %>%
  summarise(
    mean_precip = mean(precip, na.rm = TRUE),
    precip_1950s = mean(precip[year >= 1950 & year < 1960], na.rm = TRUE),
    precip_2020s = mean(precip[year >= 2020 & year <= 2024], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    precip_change = precip_2020s - precip_1950s,
    pct_change = (precip_change / precip_1950s) * 100,
    change_per_decade = precip_change / 7  # ~7 decades
  ) %>%
  arrange(county_type, county, season_group)

print(county_rain_summary)

# View counties with biggest changes
county_rain_summary %>%
  arrange(desc(abs(pct_change))) %>%
  head(5)


# ============================================================================
# COMPARISON PLOT: Rainfall Change by County
# ============================================================================
# --- Wet season rainfall change by county ---
rain_change_wet <- county_rain_summary %>%
  filter(season_group == "Wet") %>%
  arrange(county_type, precip_change)

# Create the plot
p_rainfall_change_wet <- ggplot(rain_change_wet, aes(x = reorder(county, precip_change), 
                                                     y = precip_change, fill = county_type)) +
  geom_col() +
  coord_flip() +
  facet_wrap(~ county_type, scales = "free_y") +
  labs(
    title = "Rainfall Change by County (1950s to 2020s)",
    subtitle = "Wet Season",
    x = "County",
    y = "Rainfall Change (mm)",
    fill = "County Type"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    strip.text = element_text(face = "bold")
  )

# Save the plot
ggsave("Outputs/rainfall_change_wet_season.png", 
       p_rainfall_change_wet, 
       width = 14, height = 10, dpi = 300, bg = "white")


# --- Dry season rainfall change by county ---
rain_change_dry <- county_rain_summary %>%
  filter(season_group == "Dry") %>%
  arrange(county_type, precip_change)

# Create the plot
p_rainfall_change_dry <- ggplot(rain_change_dry, aes(x = reorder(county, precip_change), 
                                                     y = precip_change, fill = county_type)) +
  geom_col() +
  coord_flip() +
  facet_wrap(~ county_type, scales = "free_y") +
  labs(
    title = "Rainfall Change by County (1950s to 2020s)",
    subtitle = "Dry Season",
    x = "County",
    y = "Rainfall Change (mm)",
    fill = "County Type"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    strip.text = element_text(face = "bold")
  )

# Save the plot
ggsave("Outputs/rainfall_change_dry_season.png", 
       p_rainfall_change_dry, 
       width = 14, height = 10, dpi = 300, bg = "white")


# ============================================================================
# RAINFALL ANALYSIS: Long Rains (MAM) vs Short Rains (OND)
# ============================================================================

# --- Define long rains vs short rains ---
long_rains <- c("MAM")   # March-April-May
short_rains <- c("OND")  # October-November-December

# --- Aggregate to Kenya-wide seasonal averages ---
df_seasonal_rain <- df %>%
  mutate(season_group = case_when(
    season %in% long_rains ~ "Long Rains (MAM)",
    season %in% short_rains ~ "Short Rains (OND)",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(season_group)) %>%
  group_by(year, season_group) %>%
  summarise(precip = mean(total_precip, na.rm = TRUE), .groups = "drop") %>%
  mutate(t = as.numeric(year))

# --- Helper function: fit GAM spline + predict with CI for rainfall ---
fit_and_predict_rain <- function(d) {
  if (nrow(d) < 10) {
    return(d %>% mutate(fit = precip, se = 0, lwr = precip, upr = precip))
  }
  k_use <- max(5, min(30, floor(nrow(d) / 5))) # smoother complexity
  m <- gam(precip ~ s(t, bs = "ps", k = k_use), data = d, method = "REML")
  p <- predict(m, newdata = d, se.fit = TRUE)
  d %>%
    mutate(
      fit = as.numeric(p$fit),
      se  = as.numeric(p$se.fit),
      lwr = fit - 1.96 * se,
      upr = fit + 1.96 * se
    )
}

# --- Apply model per season (Long Rains vs Short Rains) ---
pred_rain <- df_seasonal_rain %>%
  group_by(season_group) %>%
  group_modify(~ fit_and_predict_rain(.x)) %>%
  ungroup()

# --- Plot: Kenya-wide ---
# Create the plot
p_rainfall_trend_kenya <- ggplot(pred_rain, aes(x = year, y = precip)) +
  geom_ribbon(aes(ymin = lwr, ymax = upr),
              fill = "steelblue", alpha = 0.25) +
  geom_line(aes(y = fit), color = "darkblue", linewidth = 1) +
  geom_point(color = "cadetblue3", size = 1.5) +
  facet_wrap(~ season_group, nrow = 1, scales = "fixed") +
  scale_x_continuous(breaks = seq(1950, 2024, by = 10)) +
  labs(
    title = "Trend in Average Monthly Rainfall",
    subtitle = "Kenya, 1950–2024: Long Rains vs Short Rains",
    x = "Year",
    y = "Average monthly rainfall (mm)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold"),
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# Save the plot
ggsave("Outputs/rainfall_trend_kenya_seasonal.png", 
       p_rainfall_trend_kenya, 
       width = 12, height = 6, dpi = 300, bg = "white")



# ============================================================================
# RAINFALL BY COUNTY TYPE: Long Rains vs Short Rains
# ============================================================================

# Define county groups
arid_asal <- c("Mandera", "Wajir", "Isiolo", "Tana River", "Garissa",
               "Turkana", "Marsabit", "Samburu", "Baringo")

semi_arid_asal <- c("Tharaka Nithi", "Embu", "Kajiado", "Kilifi", "Kitui", "Kwale",
                    "Laikipia", "Lamu", "Makueni", "Meru", "Narok", "Nyeri",
                    "Taita Taveta", "West Pokot")

urban <- c("Nairobi", "Mombasa", "Kisumu")

# Combine all selected counties
selected_counties <- c(arid_asal, semi_arid_asal, urban)

# --- Add county type and aggregate by county type ---
df_seasonal_rain_type <- df %>%
  filter(county %in% selected_counties) %>%
  mutate(
    county_type = case_when(
      county %in% arid_asal ~ "Arid ASAL",
      county %in% semi_arid_asal ~ "Semi-Arid ASAL",
      county %in% urban ~ "Urban",
      TRUE ~ "Other"
    ),
    season_group = case_when(
      season %in% long_rains ~ "Long Rains (MAM)",
      season %in% short_rains ~ "Short Rains (OND)",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(season_group)) %>%
  group_by(county_type, year, season_group) %>%
  summarise(precip = mean(total_precip, na.rm = TRUE), .groups = "drop") %>%
  mutate(t = as.numeric(year))

# --- Apply model per county type and season ---
pred_rain_type <- df_seasonal_rain_type %>%
  group_by(county_type, season_group) %>%
  group_modify(~ fit_and_predict_rain(.x)) %>%
  ungroup()

# --- Function to plot rainfall by county type ---
plot_rain_county_type <- function(data, county_type_name) {
  data_filtered <- data %>% filter(county_type == county_type_name)
  
  ggplot(data_filtered, aes(x = year, y = precip)) +
    geom_ribbon(aes(ymin = lwr, ymax = upr),
                fill = "steelblue", alpha = 0.25) +
    geom_line(aes(y = fit), color = "darkblue", linewidth = 1.2) +
    geom_point(color = "cadetblue3", size = 1.8) +
    facet_wrap(~ season_group, nrow = 1, scales = "fixed") +
    scale_x_continuous(breaks = seq(1950, 2024, by = 10)) +
    labs(
      title = paste0("Rainfall Trends - ", county_type_name, " Counties"),
      subtitle = "Kenya, 1950–2024: Long Rains vs Short Rains",
      x = "Year",
      y = "Average monthly rainfall (mm)"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold", size = 12),
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
}

# --- Generate individual plots by county type ---
p_rain_arid <- plot_rain_county_type(pred_rain_type, "Arid ASAL")
p_rain_semi_arid <- plot_rain_county_type(pred_rain_type, "Semi-Arid ASAL")
p_rain_urban <- plot_rain_county_type(pred_rain_type, "Urban")

# Display plots
print(p_rain_arid)
print(p_rain_semi_arid)
print(p_rain_urban)


# Save Arid ASAL counties rainfall plot
ggsave("Outputs/rainfall_trends_arid_counties.png", 
       p_rain_arid, 
       width = 16, height = 12, dpi = 300, bg = "white")

# Save Semi-Arid ASAL counties rainfall plot
ggsave("Outputs/rainfall_trends_semi_arid_counties.png", 
       p_rain_semi_arid, 
       width = 16, height = 12, dpi = 300, bg = "white")

# Save Urban counties rainfall plot
ggsave("Outputs/rainfall_trends_urban_counties.png", 
       p_rain_urban, 
       width = 14, height = 6, dpi = 300, bg = "white")


# ============================================================================
# RAINFALL BY INDIVIDUAL COUNTY: Long Rains vs Short Rains
# ============================================================================
# --- Aggregate by individual county ---
df_seasonal_rain_county2 <- df %>%
  filter(county %in% selected_counties) %>%
  mutate(
    county_type = case_when(
      county %in% arid_asal ~ "Arid ASAL",
      county %in% semi_arid_asal ~ "Semi-Arid ASAL",
      county %in% urban ~ "Urban",
      TRUE ~ "Other"
    ),
    season_group = case_when(
      season %in% long_rains ~ "Long Rains (MAM)",
      season %in% short_rains ~ "Short Rains (OND)",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(season_group)) %>%
  group_by(county_type, county, year, season_group) %>%
  summarise(precip = mean(total_precip, na.rm = TRUE), .groups = "drop") %>%
  mutate(t = as.numeric(year))

# --- Apply model per county and season ---
pred_rain_county_long_short <- df_seasonal_rain_county2 %>%
  group_by(county_type, county, season_group) %>%
  group_modify(~ fit_and_predict_rain(.x)) %>%
  ungroup()

# --- Function to plot a single county with both seasons ---
plot_single_county_rainfall_long_short <- function(data, county_name) {
  data_county <- data %>% filter(county == county_name)
  
  county_type <- unique(data_county$county_type)
  
  ggplot(data_county, aes(x = year, y = precip)) +
    geom_ribbon(aes(ymin = lwr, ymax = upr),
                fill = "steelblue", alpha = 0.25) +
    geom_line(aes(y = fit), color = "darkblue", linewidth = 1.2) +
    geom_point(color = "cadetblue3", size = 1.8) +
    facet_wrap(~ season_group, nrow = 1, scales = "fixed") +
    scale_x_continuous(breaks = seq(1950, 2024, by = 10)) +
    labs(
      title = paste0("Rainfall Trends - ", county_name),
      subtitle = paste0(county_type, " | Kenya, 1950–2024: Long vs Short Rains"),
      x = "Year",
      y = "Average monthly rainfall (mm)"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold", size = 12),
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5, size = 10),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
}

# --- Example: Plot specific counties ---
plot_single_county_rainfall_long_short(pred_rain_county_long_short, "Turkana")
plot_single_county_rainfall_long_short(pred_rain_county_long_short, "Mandera")
plot_single_county_rainfall_long_short(pred_rain_county_long_short, "Nairobi")


# Create the plots
p_turkana <- plot_single_county_rainfall_long_short(pred_rain_county_long_short, "Turkana")
p_mandera <- plot_single_county_rainfall_long_short(pred_rain_county_long_short, "Mandera")
p_nairobi <- plot_single_county_rainfall_long_short(pred_rain_county_long_short, "Nairobi")
p_nyeri <- plot_single_county_rainfall_long_short(pred_rain_county_long_short, "Nyeri")

# Save Turkana plot
ggsave("Outputs/rainfall_trends_turkana.png", 
       p_turkana, 
       width = 10, height = 6, dpi = 300, bg = "white")

# Save Mandera plot
ggsave("Outputs/rainfall_trends_mandera.png", 
       p_mandera, 
       width = 10, height = 6, dpi = 300, bg = "white")

# Save Nairobi plot
ggsave("Outputs/rainfall_trends_nairobi.png", 
       p_nairobi, 
       width = 10, height = 6, dpi = 300, bg = "white")

# Save Nyeri plot
ggsave("Outputs/rainfall_trends_nyeri.png", 
       p_nyeri, 
       width = 10, height = 6, dpi = 300, bg = "white")

# ============================================================================
# SUMMARY STATISTICS: Long Rains vs Short Rains
# ============================================================================

# --- Compare Long Rains vs Short Rains trends by county ---
rain_season_summary <- pred_rain_county_long_short %>%
  group_by(county_type, county, season_group) %>%
  summarise(
    mean_precip = mean(precip, na.rm = TRUE),
    precip_1950s = mean(precip[year >= 1950 & year < 1960], na.rm = TRUE),
    precip_2020s = mean(precip[year >= 2020 & year <= 2024], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    precip_change = precip_2020s - precip_1950s,
    pct_change = (precip_change / precip_1950s) * 100,
    change_per_decade = precip_change / 7  # ~7 decades
  ) %>%
  arrange(county_type, county, season_group)

print(rain_season_summary)

# --- Compare Long vs Short Rains changes ---
rain_comparison <- rain_season_summary %>%
  dplyr::select(county_type, county, season_group, precip_change, pct_change) %>%
  pivot_wider(
    names_from = season_group, 
    values_from = c(precip_change, pct_change),
    names_sep = "_"
  ) %>%
  mutate(
    long_short_diff = `precip_change_Long Rains (MAM)` - `precip_change_Short Rains (OND)`
  )

print(rain_comparison)


# ============================================================================
# COMPARISON PLOTS
# ============================================================================

# --- Plot: Rainfall change comparison by county ---
rain_change_plot <- rain_season_summary %>%
  ggplot(aes(x = reorder(county, precip_change), 
             y = precip_change, 
             fill = season_group)) +
  geom_col(position = "dodge") +
  coord_flip() +
  facet_wrap(~ county_type, scales = "free_y") +
  scale_fill_manual(values = c("Long Rains (MAM)" = "darkgreen", 
                               "Short Rains (OND)" = "steelblue")) +
  labs(
    title = "Rainfall Change by County (1950s to 2020s)",
    subtitle = "Long Rains vs Short Rains",
    x = "County",
    y = "Rainfall Change (mm)",
    fill = "Season"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    strip.text = element_text(face = "bold"),
    legend.position = "bottom"
  )

print(rain_change_plot)

# --- Plot: Percentage change comparison ---
pct_change_plot <- rain_season_summary %>%
  ggplot(aes(x = reorder(county, pct_change), 
             y = pct_change, 
             fill = season_group)) +
  geom_col(position = "dodge") +
  coord_flip() +
  facet_wrap(~ county_type, scales = "free_y") +
  scale_fill_manual(values = c("Long Rains (MAM)" = "darkgreen", 
                               "Short Rains (OND)" = "steelblue")) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  labs(
    title = "Percentage Rainfall Change by County (1950s to 2020s)",
    subtitle = "Long Rains vs Short Rains",
    x = "County",
    y = "Percentage Change (%)",
    fill = "Season"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    strip.text = element_text(face = "bold"),
    legend.position = "bottom"
  )

print(pct_change_plot)
  



# ============================================================================
# PART 7: Temperature Analysis (Annual)
# ============================================================================
# --- Aggregate to Kenya-wide annual average temperature ---
df_annual <- df %>%
  group_by(year) %>%
  summarise(temp = mean(mean_temp, na.rm = TRUE), .groups = "drop") %>%
  mutate(t = as.numeric(year))

# --- Fit penalized spline + predict with CI ---
k_use <- max(5, min(30, floor(nrow(df_annual) / 5)))
m <- gam(temp ~ s(t, bs = "ps", k = k_use), data = df_annual, method = "REML")
p <- predict(m, newdata = df_annual, se.fit = TRUE)

df_annual <- df_annual %>%
  mutate(
    fit = as.numeric(p$fit),
    se  = as.numeric(p$se.fit),
    lwr = fit - 1.96 * se,
    upr = fit + 1.96 * se
  )

# --- Plot ---
ggplot(df_annual, aes(x = year, y = temp)) +
  geom_ribbon(aes(ymin = lwr, ymax = upr),
              fill = "gold", alpha = 0.25) +
  geom_line(aes(y = fit), color = "red", linewidth = 1) +
  geom_point(color = "goldenrod", size = 1.5) +
  labs(
    title = "Trend in average monthly temperature",
    subtitle = "Kenya, 1950–2024",
    x = "Year",
    y = "Average monthly temperature (°C)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  )

# ============================================================================
# Temperature Analysis (Monthly)
# ============================================================================

# --- Kenya-wide monthly mean temp (across counties) ---
df_monthly <- df %>%
  group_by(year, month) %>%
  summarise(temp = mean(mean_temp, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    date = as.Date(paste(year, month, "15", sep = "-")), # mid-month for plotting
    t = as.numeric(date)
  )

# --- Long-term mean ---
mean_temp <- mean(df_monthly$temp, na.rm = TRUE)

# --- Fit GAM spline ---
k_use <- max(5, min(80, floor(nrow(df_monthly) / 8))) # allow smoother flexibility
m <- gam(temp ~ s(t, bs = "ps", k = k_use), data = df_monthly, method = "REML")

# --- Predictions with CI ---
p <- predict(m, newdata = df_monthly, se.fit = TRUE)
df_monthly <- df_monthly %>%
  mutate(
    fit = as.numeric(p$fit),
    se  = as.numeric(p$se.fit),
    lwr = fit - 1.96 * se,
    upr = fit + 1.96 * se
  )

# --- Plot ---
ggplot(df_monthly, aes(x = date, y = temp)) +
  geom_point(color = "goldenrod", size = 1, alpha = 0.7) +       # monthly obs
  geom_ribbon(aes(ymin = lwr, ymax = upr), fill = "gold", alpha = 0.25) + # CI band
  geom_line(aes(y = fit), color = "red", linewidth = 1.5) +      # smoothed spline
  geom_hline(yintercept = mean_temp, linetype = "dashed", color = "black") + # mean line
  scale_x_date(date_breaks = "10 years", date_labels = "%Y") +   # decade ticks
  labs(
    title = "Trend in average monthly temperature",
    subtitle = "Kenya, 1950–2024",
    x = "Year and Month",
    y = "Temperature (°C)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  )


##########################################################################
# --- Kenya-wide monthly mean temp (across counties) ---
df_monthly <- df %>%
  group_by(year, month) %>%
  summarise(temp = mean(mean_temp, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    date = as.Date(paste(year, month, "15", sep = "-")), # mid-month for plotting
    t = as.numeric(date)
  )

# --- Long-term mean ---
mean_temp <- mean(df_monthly$temp, na.rm = TRUE)

# --- Fit GAM spline ---
k_use <- max(5, min(80, floor(nrow(df_monthly) / 8))) # allow smoother flexibility
m <- gam(temp ~ s(t, bs = "ps", k = k_use), data = df_monthly, method = "REML")

# --- Predictions with CI ---
p <- predict(m, newdata = df_monthly, se.fit = TRUE)
df_monthly <- df_monthly %>%
  mutate(
    fit = as.numeric(p$fit),
    se  = as.numeric(p$se.fit),
    lwr = fit - 1.96 * se,
    upr = fit + 1.96 * se
  )

# --- Plot with connected points ---
ggplot(df_monthly, aes(x = date, y = temp)) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), fill = "gold", alpha = 0.25) + # CI band
  geom_line(color = "goldenrod", linewidth = 0.5, alpha = 0.7) +  # CONNECTED POINTS
  geom_point(color = "goldenrod", size = 0.2, alpha = 0.7) +      # monthly obs
  geom_line(aes(y = fit), color = "red", linewidth = 1.2) +       # smoothed spline
  geom_hline(yintercept = mean_temp, linetype = "dashed", color = "black") + # mean line
  scale_x_date(date_breaks = "10 years", date_labels = "%Y") +    # decade ticks
  labs(
    title = "Trend in average monthly temperature",
    subtitle = "Kenya, 1950–2024",
    x = "Year and Month",
    y = "Temperature (°C)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# --- Add 12-month rolling average and SD ---
df_monthly <- df_monthly %>%
  arrange(date) %>%
  mutate(
    temp_12m = rollmean(temp, k = 12, fill = NA, align = "center"),  # 12-month average
    temp_12m_sd = rollapply(temp, width = 12, FUN = sd, fill = NA, align = "center"),  # 12-month SD
    temp_12m_upper = temp_12m + 2 * temp_12m_sd,  # Upper bound (+2 SD)
    temp_12m_lower = temp_12m - 2 * temp_12m_sd   # Lower bound (-2 SD)
  )

# --- Plot with monthly connected + annual average + 2SD ribbon ---
# Create the plot
p_temp_monthly_detailed <- ggplot(df_monthly, aes(x = date)) +
  geom_ribbon(aes(ymin = temp_12m_lower, ymax = temp_12m_upper), 
              fill = "goldenrod", alpha = 0.2) +                      # 2SD ribbon
  geom_line(aes(y = temp), color = "red3", linewidth = 0.4, alpha = 0.7) +  # monthly
  geom_line(aes(y = temp_12m), color = "steelblue", linewidth = 1.2) +  # 12-month avg
  geom_line(aes(y = fit), color = "red", linewidth = 1.2) +             # GAM smooth
  geom_hline(yintercept = mean_temp, linetype = "dashed", color = "black", linewidth = 0.9) +
  scale_x_date(date_breaks = "10 years", date_labels = "%Y") +
  labs(
    title = "Trend in average monthly temperature",
    subtitle = "Kenya, 1950–2024 (gold band = ±2SD, dark red = monthly, blue = 12-month avg, red = long-term trend, black dashed = mean)",
    x = "Year and Month",
    y = "Temperature (°C)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5, size = 9),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
p_temp_monthly_detailed
# Save the plot
ggsave("Outputs/temperature_monthly_detailed_trend.png", 
       p_temp_monthly_detailed, 
       width = 14, height = 7, dpi = 300, bg = "white")





################################################################################
# Rainfall Monthly Trend
################################################################################

# --- Kenya-wide monthly mean rainfall (across counties) ---
df_monthly_rain <- df %>%
  group_by(year, month) %>%
  summarise(precip = mean(total_precip, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    date = as.Date(paste(year, month, "15", sep = "-")),
    t = as.numeric(date)
  )

# --- Long-term mean ---
mean_precip <- mean(df_monthly_rain$precip, na.rm = TRUE)

# --- Fit GAM spline ---
k_use <- max(5, min(80, floor(nrow(df_monthly_rain) / 8)))
m_rain <- gam(precip ~ s(t, bs = "ps", k = k_use), data = df_monthly_rain, method = "REML")

# --- Predictions with CI ---
p_rain <- predict(m_rain, newdata = df_monthly_rain, se.fit = TRUE)
df_monthly_rain <- df_monthly_rain %>%
  mutate(
    fit = as.numeric(p_rain$fit),
    se  = as.numeric(p_rain$se.fit),
    lwr = fit - 1.96 * se,
    upr = fit + 1.96 * se
  )

# --- Plot with connected points ---
ggplot(df_monthly_rain, aes(x = date, y = precip)) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), fill = "steelblue", alpha = 0.25) +
  geom_line(color = "steelblue", linewidth = 0.5, alpha = 0.7) +  # CONNECTED
  geom_point(color = "cadetblue3", size = 0.2, alpha = 0.7) +
  geom_line(aes(y = fit), color = "darkblue", linewidth = 1.5) +
  geom_hline(yintercept = mean_precip, linetype = "dashed", color = "black") +
  scale_x_date(date_breaks = "10 years", date_labels = "%Y") +
  labs(
    title = "Trend in average monthly rainfall",
    subtitle = "Kenya, 1950–2024",
    x = "Year and Month",
    y = "Rainfall (mm)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )


################################################################################
# --- Kenya-wide monthly mean rainfall (across counties) ---
df_monthly_rain <- df %>%
  group_by(year, month) %>%
  summarise(precip = mean(total_precip, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    date = as.Date(paste(year, month, "15", sep = "-")), # mid-month for plotting
    t = as.numeric(date)
  )

# --- Long-term mean ---
mean_precip <- mean(df_monthly_rain$precip, na.rm = TRUE)

# --- Fit GAM spline ---
k_use <- max(5, min(80, floor(nrow(df_monthly_rain) / 8)))
m_rain <- gam(precip ~ s(t, bs = "ps", k = k_use), data = df_monthly_rain, method = "REML")

# --- Predictions with CI ---
p_rain <- predict(m_rain, newdata = df_monthly_rain, se.fit = TRUE)
df_monthly_rain <- df_monthly_rain %>%
  mutate(
    fit = as.numeric(p_rain$fit),
    se  = as.numeric(p_rain$se.fit),
    lwr = fit - 1.96 * se,
    upr = fit + 1.96 * se
  )

# --- Add 12-month rolling average and SD ---
df_monthly_rain <- df_monthly_rain %>%
  arrange(date) %>%
  mutate(
    precip_12m = rollmean(precip, k = 12, fill = NA, align = "center"),  # 12-month average
    precip_12m_sd = rollapply(precip, width = 12, FUN = sd, fill = NA, align = "center"),  # 12-month SD
    precip_12m_upper = precip_12m + 2 * precip_12m_sd,  # Upper bound (+2 SD)
    precip_12m_lower = precip_12m - 2 * precip_12m_sd   # Lower bound (-2 SD)
  )

# --- Plot with monthly connected + annual average + 2SD ribbon ---
p_precip_monthly_detailed<-ggplot(df_monthly_rain, aes(x = date)) +
  geom_ribbon(aes(ymin = precip_12m_lower, ymax = precip_12m_upper), 
              fill = "cadetblue3", alpha = 0.2) +                      # 2SD ribbon
  geom_line(aes(y = precip), color = "steelblue", linewidth = 0.4, alpha = 0.7) +  # monthly
  geom_line(aes(y = precip_12m), color = "red4", linewidth = 1.2) +  # 12-month avg
  geom_line(aes(y = fit), color = "red2", linewidth = 1.2) +          # GAM smooth
  geom_hline(yintercept = mean_precip, linetype = "dashed", color = "black", linewidth = 0.9) +
  scale_x_date(date_breaks = "10 years", date_labels = "%Y") +
  labs(
    title = "Trend in average monthly rainfall",
    subtitle = "Kenya, 1950–2024 (light blue band = ±2SD, blue = monthly, dark red = 12-month avg, red = long-term trend, black dashed = mean)",
    x = "Year and Month",
    y = "Rainfall (mm)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5, size = 9),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

p_precip_monthly_detailed
# Save the plot
ggsave("Outputs/precipitation_monthly_detailed_trend.png", 
       p_precip_monthly_detailed, 
       width = 14, height = 7, dpi = 300, bg = "white")

# ============================================================================
# REUSABLE FUNCTIONS
# ============================================================================

# --- Function: Prepare monthly data with rolling stats and GAM ---
prepare_monthly_data <- function(data, var_name, group_vars = NULL) {
  # Aggregate data
  if (is.null(group_vars)) {
    df_agg <- data %>%
      group_by(year, month) %>%
      summarise(value = mean(.data[[var_name]], na.rm = TRUE), .groups = "drop")
  } else {
    df_agg <- data %>%
      group_by(across(all_of(group_vars)), year, month) %>%
      summarise(value = mean(.data[[var_name]], na.rm = TRUE), .groups = "drop")
  }
  
  # Add date and time variable
  df_agg <- df_agg %>%
    mutate(
      date = as.Date(paste(year, month, "15", sep = "-")),
      t = as.numeric(date)
    )
  
  # Fit GAM and get predictions
  if (is.null(group_vars)) {
    k_use <- max(5, min(80, floor(nrow(df_agg) / 8)))
    m <- gam(value ~ s(t, bs = "ps", k = k_use), data = df_agg, method = "REML")
    p <- predict(m, newdata = df_agg, se.fit = TRUE)
    
    df_agg <- df_agg %>%
      mutate(
        fit = as.numeric(p$fit),
        se = as.numeric(p$se.fit),
        lwr = fit - 1.96 * se,
        upr = fit + 1.96 * se
      )
  } else {
    # Fit GAM per group
    df_agg <- df_agg %>%
      group_by(across(all_of(group_vars))) %>%
      group_modify(~ {
        if (nrow(.x) < 20) {
          .x %>% mutate(fit = value, se = 0, lwr = value, upr = value)
        } else {
          k_use <- max(5, min(30, floor(nrow(.x) / 8)))
          m <- gam(value ~ s(t, bs = "ps", k = k_use), data = .x, method = "REML")
          p <- predict(m, newdata = .x, se.fit = TRUE)
          .x %>%
            mutate(
              fit = as.numeric(p$fit),
              se = as.numeric(p$se.fit),
              lwr = fit - 1.96 * se,
              upr = fit + 1.96 * se
            )
        }
      }) %>%
      ungroup()
  }
  
  # Add rolling statistics
  if (is.null(group_vars)) {
    df_agg <- df_agg %>%
      arrange(date) %>%
      mutate(
        value_12m = rollmean(value, k = 12, fill = NA, align = "center"),
        value_12m_sd = rollapply(value, width = 12, FUN = sd, fill = NA, align = "center"),
        value_12m_upper = value_12m + 2 * value_12m_sd,
        value_12m_lower = value_12m - 2 * value_12m_sd,
        mean_value = mean(value, na.rm = TRUE)
      )
  } else {
    df_agg <- df_agg %>%
      group_by(across(all_of(group_vars))) %>%
      arrange(date) %>%
      mutate(
        value_12m = rollmean(value, k = 12, fill = NA, align = "center"),
        value_12m_sd = rollapply(value, width = 12, FUN = sd, fill = NA, align = "center"),
        value_12m_upper = value_12m + 2 * value_12m_sd,
        value_12m_lower = value_12m - 2 * value_12m_sd,
        mean_value = mean(value, na.rm = TRUE)
      ) %>%
      ungroup()
  }
  
  return(df_agg)
}

# --- Function: Plot temperature ---
plot_temperature <- function(data, title = NULL, subtitle = NULL, 
                             facet_var = NULL, scales = "free_y") {
  
  mean_temp <- unique(data$mean_value)[1]
  
  p <- ggplot(data, aes(x = date)) +
    geom_ribbon(aes(ymin = value_12m_lower, ymax = value_12m_upper), 
                fill = "goldenrod", alpha = 0.2) +
    geom_line(aes(y = value), color = "red3", linewidth = 0.4, alpha = 0.7) +
    geom_line(aes(y = value_12m), color = "steelblue", linewidth = 1.2) +
    geom_line(aes(y = fit), color = "red", linewidth = 1.2) +
    geom_hline(aes(yintercept = mean_value), linetype = "dashed", 
               color = "black", linewidth = 0.9) +
    scale_x_date(
      breaks = seq(as.Date("1950-01-01"), 
                   as.Date("2025-01-01"),  # adjust end date as needed
                   by = "10 years"),
      labels = scales::date_format("%Y"),
      limits = c(as.Date("1950-01-01"), NA)
    ) +
    labs(
      title = title %||% "Trend in average monthly maximum temperature",
      subtitle = subtitle %||% "Gold band = ±2SD, dark red = monthly, blue = 12-month avg, red = trend, black dashed = mean",
      x = "Year and Month",
      y = "Temperature (°C)"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold", hjust = 0.5, size = 14),
      plot.subtitle = element_text(hjust = 0.5, size = 9),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
  
  if (!is.null(facet_var)) {
    p <- p + facet_wrap(as.formula(paste("~", facet_var)), 
                        scales = scales, ncol = 1)
  }
  
  return(p)
}

# --- Function: Plot rainfall ---
plot_rainfall <- function(data, title = NULL, subtitle = NULL, 
                          facet_var = NULL, scales = "free_y") {
  
  mean_precip <- unique(data$mean_value)[1]
  
  p <- ggplot(data, aes(x = date)) +
    geom_ribbon(aes(ymin = value_12m_lower, ymax = value_12m_upper), 
                fill = "cadetblue2", alpha = 0.2) +
    geom_line(aes(y = value), color = "steelblue", linewidth = 0.4, alpha = 0.7) +
    geom_line(aes(y = value_12m), color = "red4", linewidth = 1.2) +
    geom_line(aes(y = fit), color = "red2", linewidth = 1.2) +
    geom_hline(aes(yintercept = mean_value), linetype = "dashed", 
               color = "black", linewidth = 0.9) +
    scale_x_date(
      breaks = seq(as.Date("1950-01-01"), 
                   as.Date("2025-01-01"),  # adjust end date as needed
                   by = "10 years"),
      labels = scales::date_format("%Y"),
      limits = c(as.Date("1950-01-01"), NA)
    ) +
    labs(
      title = title %||% "Trend in average monthly rainfall",
      subtitle = subtitle %||% "Light blue band = ±2SD, blue = monthly, dark red = 12-month avg, red = trend, black dashed = mean",
      x = "Year and Month",
      y = "Rainfall (mm)"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold", hjust = 0.5, size = 14),
      plot.subtitle = element_text(hjust = 0.5, size = 9),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
  
  if (!is.null(facet_var)) {
    p <- p + facet_wrap(as.formula(paste("~", facet_var)), 
                        scales = scales, ncol = 1)
  }
  
  return(p)
}

# --- Function: Plot temp and rainfall side by side ---
plot_temp_rain_combined <- function(data, location_name = "Kenya", 
                                    temp_var = "mean_temp", 
                                    rain_var = "total_precip",
                                    group_vars = NULL) {
  
  # Prepare data
  df_temp <- prepare_monthly_data(data, temp_var, group_vars)
  df_rain <- prepare_monthly_data(data, rain_var, group_vars)
  
  # Create plots
  p_temp <- plot_temperature(df_temp, 
                             title = "Temperature",
                             subtitle = NULL,
                             facet_var = group_vars)
  
  p_rain <- plot_rainfall(df_rain, 
                          title = "Rainfall",
                          subtitle = NULL,
                          facet_var = group_vars)
  
  # Combine
  combined <- (p_temp | p_rain) +
    plot_annotation(
      title = paste0("Climate Trends: ", location_name, " (1950–2024)"),
      subtitle = "Gold/Light blue band = ±2SD | Monthly observations | 12-month average | Long-term trend | Black dashed = mean",
      theme = theme(
        plot.title = element_text(face = "bold", hjust = 0.5, size = 18),
        plot.subtitle = element_text(hjust = 0.5, size = 10)
      )
    )
  
  return(combined)
}

# ============================================================================
# DEFINE COUNTY GROUPS
# ============================================================================

arid_asal <- c("Mandera", "Wajir", "Isiolo", "Tana River", "Garissa",
               "Turkana", "Marsabit", "Samburu", "Baringo")

semi_arid_asal <- c("Tharaka Nithi", "Embu", "Kajiado", "Kilifi", "Kitui", "Kwale",
                    "Laikipia", "Lamu", "Makueni", "Meru", "Narok", "Nyeri",
                    "Taita Taveta", "West Pokot")

urban <- c("Nairobi", "Mombasa", "Kisumu")

selected_counties <- c(arid_asal, semi_arid_asal, urban)

# Add county type to data
df <- df %>%
  mutate(county_type = case_when(
    county %in% arid_asal ~ "Arid ASAL",
    county %in% semi_arid_asal ~ "Semi-Arid ASAL",
    county %in% urban ~ "Urban",
    TRUE ~ "Other"
  ))

# ============================================================================
# LEVEL 1: KENYA-WIDE (COUNTRY LEVEL)
# ============================================================================

# Side by side: Temperature and Rainfall
p_kenya <- plot_temp_rain_combined(df, location_name = "Kenya")
print(p_kenya)

# Or separate plots
df_temp_kenya <- prepare_monthly_data(df, "mean_temp")
df_rain_kenya <- prepare_monthly_data(df, "total_precip")

p_temp_kenya <- plot_temperature(df_temp_kenya, 
                                 title = "Temperature Trends - Kenya")
p_rain_kenya <- plot_rainfall(df_rain_kenya, 
                              title = "Rainfall Trends - Kenya")

print(p_temp_kenya)
print(p_rain_kenya)

# ============================================================================
# LEVEL 2: BY COUNTY TYPE
# ============================================================================

# Filter for selected counties
df_selected <- df %>% filter(county %in% selected_counties)

# --- Temperature by County Type ---
df_temp_type <- prepare_monthly_data(df_selected, "mean_temp", group_vars = "county_type")
p_temp_type <- plot_temperature(df_temp_type, 
                                title = "Temperature Trends by County Type",
                                subtitle = "Kenya, 1950–2024",
                                facet_var = "county_type",
                                scales = "free_y")
print(p_temp_type)

# --- Rainfall by County Type ---
df_rain_type <- prepare_monthly_data(df_selected, "total_precip", group_vars = "county_type")
p_rain_type <- plot_rainfall(df_rain_type, 
                             title = "Rainfall Trends by County Type",
                             subtitle = "Kenya, 1950–2024",
                             facet_var = "county_type",
                             scales = "fixed")
print(p_rain_type)

# --- Side by side for each county type ---
for (ctype in c("Arid ASAL", "Semi-Arid ASAL", "Urban")) {
  df_subset <- df_selected %>% filter(county_type == ctype)
  p <- plot_temp_rain_combined(df_subset, location_name = ctype)
  print(p)
}

# ============================================================================
# LEVEL 3: INDIVIDUAL COUNTIES
# ============================================================================

# --- Function to plot individual county (side by side) ---
plot_county <- function(data, county_name) {
  df_county <- data %>% filter(county == county_name)
  p <- plot_temp_rain_combined(df_county, location_name = county_name)
  print(p)
  return(p)
}

# --- Plot specific counties ---
plot_county(df, "Nairobi")
plot_county(df, "Turkana")
plot_county(df, "Kilifi")
plot_county(df, "Mombasa")

# --- Plot all selected counties in a loop ---
for (county_name in selected_counties) {
  p <- plot_county(df, county_name)
  # Optionally save
  # ggsave(paste0("climate_trends_", county_name, ".png"), p, 
  #        width = 12, height = 6, dpi = 300)
}

library(scales)

# --- Temperature for all individual counties (faceted) ---
df_temp_counties <- prepare_monthly_data(df_selected, "mean_temp", group_vars = "county") %>%
  left_join(df_selected %>% 
              dplyr::select(county, county_type) %>% 
              distinct(), by = "county")

# Plot and save by county type groups - TEMPERATURE
for (ctype in c("Arid ASAL", "Semi-Arid ASAL", "Urban")) {
  df_subset <- df_temp_counties %>% filter(county_type == ctype)
  
  p_temp <- ggplot(df_subset, aes(x = date)) +
    geom_ribbon(aes(ymin = value_12m_lower, ymax = value_12m_upper), 
                fill = "goldenrod", alpha = 0.2) +
    geom_line(aes(y = value), color = "red3", linewidth = 0.3, alpha = 0.7) +
    geom_line(aes(y = value_12m), color = "steelblue", linewidth = 0.8) +
    geom_line(aes(y = fit), color = "red", linewidth = 0.8) +
    geom_hline(aes(yintercept = mean_value), linetype = "dashed", 
               color = "black", linewidth = 0.6) +
    facet_wrap(~ county, scales = "fixed", ncol = 3) +
    scale_x_date(
      breaks = seq(as.Date("1950-01-01"), 
                   as.Date("2025-01-01"),
                   by = "10 years"),
      labels = date_format("%Y"),
      limits = c(as.Date("1950-01-01"), NA)
    ) +
    labs(
      title = paste0("Temperature Trends - ", ctype, " Counties"),
      subtitle = "Kenya, 1950–2024 (gold band = ±2SD, red = monthly, blue = 12-month avg, red line = trend)",
      x = "Year",
      y = "Temperature (°C)"
    ) +
    theme_minimal(base_size = 10) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold", hjust = 0.5, size = 12),
      plot.subtitle = element_text(hjust = 0.5, size = 8),
      axis.text.x = element_text(angle = 45, hjust = 1, size = 7),
      strip.text = element_text(face = "bold", size = 8)
    )
  
  # Create filename
  filename <- paste0("Outputs/temperature_monthly_", 
                     tolower(gsub(" ", "_", ctype)), 
                     "_counties.png")
  
  # Save plot
  ggsave(filename, p_temp, 
         width = 14, 
         height = ifelse(ctype == "Urban", 6, 
                         ifelse(ctype == "Arid ASAL", 12, 16)), 
         dpi = 300, bg = "white")
  
  cat("Saved:", filename, "\n")
}

# --- Rainfall for all individual counties (faceted) ---
df_rain_counties <- prepare_monthly_data(df_selected, "total_precip", group_vars = "county") %>%
  left_join(df_selected %>% 
              dplyr::select(county, county_type) %>% 
              distinct(), by = "county")

# Plot and save by county type groups - RAINFALL
for (ctype in c("Arid ASAL", "Semi-Arid ASAL", "Urban")) {
  df_subset <- df_rain_counties %>% filter(county_type == ctype)
  
  p_rain <- ggplot(df_subset, aes(x = date)) +
    geom_ribbon(aes(ymin = value_12m_lower, ymax = value_12m_upper), 
                fill = "cadetblue2", alpha = 0.2) +
    geom_line(aes(y = value), color = "steelblue", linewidth = 0.3, alpha = 0.7) +
    geom_line(aes(y = value_12m), color = "red4", linewidth = 0.8) +
    geom_line(aes(y = fit), color = "red2", linewidth = 0.8) +
    geom_hline(aes(yintercept = mean_value), linetype = "dashed", 
               color = "black", linewidth = 0.6) +
    facet_wrap(~ county, scales = "fixed", ncol = 3) +
    scale_x_date(
      breaks = seq(as.Date("1950-01-01"), 
                   as.Date("2025-01-01"),
                   by = "10 years"),
      labels = date_format("%Y"),
      limits = c(as.Date("1950-01-01"), NA)
    ) +
    labs(
      title = paste0("Rainfall Trends - ", ctype, " Counties"),
      subtitle = "Kenya, 1950–2024 (blue band = ±2SD, steel blue = monthly, dark red = 12-month avg, red line = trend)",
      x = "Year",
      y = "Rainfall (mm)"
    ) +
    theme_minimal(base_size = 10) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold", hjust = 0.5, size = 12),
      plot.subtitle = element_text(hjust = 0.5, size = 8),
      axis.text.x = element_text(angle = 45, hjust = 1, size = 7),
      strip.text = element_text(face = "bold", size = 8)
    )
  
  # Create filename
  filename <- paste0("Outputs/rainfall_monthly_", 
                     tolower(gsub(" ", "_", ctype)), 
                     "_counties.png")
  
  # Save plot
  ggsave(filename, p_rain, 
         width = 14, 
         height = ifelse(ctype == "Urban", 6, 
                         ifelse(ctype == "Arid ASAL", 12, 16)), 
         dpi = 300, bg = "white")
  
  cat("Saved:", filename, "\n")
}


# ============================================================================
# BATCH SAVE ALL PLOTS
# ============================================================================

# # Create output directory
# dir.create("climate_plots", showWarnings = FALSE)
# dir.create("climate_plots/kenya", showWarnings = FALSE)
# dir.create("climate_plots/county_types", showWarnings = FALSE)
# dir.create("climate_plots/counties", showWarnings = FALSE)
# 
# # --- Save Kenya-wide ---
# p_kenya <- plot_temp_rain_combined(df, location_name = "Kenya")
# ggsave("climate_plots/kenya/kenya_combined.png", p_kenya, 
#        width = 14, height = 6, dpi = 300)
# 
# # --- Save by county type ---
# for (ctype in c("Arid ASAL", "Semi-Arid ASAL", "Urban")) {
#   df_subset <- df_selected %>% filter(county_type == ctype)
#   p <- plot_temp_rain_combined(df_subset, location_name = ctype)
# 
#   filename <- gsub(" ", "_", tolower(ctype))
#   ggsave(paste0("Outputs/", filename, "_combined.png"),
#          p, width = 14, height = 6, dpi = 300)
# }
# # 
# # --- Save individual counties ---
# for (county_name in selected_counties) {
#   df_county <- df %>% filter(county == county_name)
#   p <- plot_temp_rain_combined(df_county, location_name = county_name)
# 
#   filename <- gsub(" ", "_", tolower(county_name))
#   ggsave(paste0("Outputs/", filename, "_combined.png"),
#          p, width = 14, height = 6, dpi = 300)
# }

# print("All plots saved successfully!")
# 


# ============================================================================
# USAGE 
# ============================================================================

# # 1. Kenya-wide
# plot_temp_rain_combined(df, "Kenya")
# 
# # 2. Specific county type
# df_arid <- df %>% filter(county_type == "Arid ASAL")
# plot_temp_rain_combined(df_arid, "Arid ASAL Counties")
# 
# # 3. Specific county
# plot_county(df, "Nairobi")
# 
# # 4. All selected counties
# for (county in selected_counties) {
#   plot_county(df, county)
# }
# 
# # 5. Separate temp/rain plots
# df_temp <- prepare_monthly_data(df, "mean_temp")
# plot_temperature(df_temp)
# 
# df_rain <- prepare_monthly_data(df, "total_precip")
# plot_rainfall(df_rain)







# ============================================================================
# PART 9: UCM Analysis (Rainfall)
# ============================================================================

# --- Install and load required package ---
if (!require("KFAS")) {
  install.packages("KFAS")
}
library(KFAS)

# --- 1. Prepare wet-season rainfall anomaly (Kenya aggregated) ---
df_wet <- df %>%
  filter(season %in% c("MAM", "OND")) %>%   # keep wet months
  group_by(year) %>%
  summarise(rain = mean(total_precip, na.rm = TRUE), .groups = "drop") %>%
  mutate(anomaly = scale(rain, center = TRUE, scale = TRUE)[,1]) %>%
  filter(!is.na(anomaly))  # drop NA years

# Time series object
y <- ts(df_wet$anomaly,
        start = min(df_wet$year),
        end   = max(df_wet$year),
        frequency = 1)

# --- 2. Helper function to extract trend + CI ---
extract_trend <- function(kfs_obj, df_wet) {
  trend <- signal(kfs_obj, states = "trend", filtered = FALSE)
  fit_vals <- as.numeric(trend$signal)
  var_vals <- as.numeric(trend$variance)
  
  data.frame(
    year = df_wet$year,
    anomaly = df_wet$anomaly,
    fit = fit_vals,
    lwr = fit_vals - 1.96 * sqrt(var_vals),
    upr = fit_vals + 1.96 * sqrt(var_vals)
  )
}

# --- 3. Helper function to plot ---
plot_trend <- function(df_plot, title) {
  ggplot(df_plot, aes(x = year, y = anomaly)) +
    geom_point(color = "cadetblue", size = 1.6, alpha = 0.7) +             # observed
    geom_ribbon(aes(ymin = lwr, ymax = upr), fill = "gold", alpha = 0.3) + # CI
    geom_line(aes(y = fit), color = "red", linewidth = 1.2) +              # smoothed trend
    geom_hline(yintercept = 0, linetype = "dashed", color = "black") +     # zero line
    scale_x_continuous(breaks = seq(min(df_plot$year), max(df_plot$year), 10)) + # decade ticks
    labs(title = title,
         y = "Standardized Rainfall Anomaly",
         x = "Year") +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold", hjust = 0.5)
    )
}

# --- 4. Model A: Local Level ---
ss1 <- SSModel(y ~ SSMtrend(degree = 1, Q = NA))
fit1 <- fitSSM(ss1, inits = log(var(y, na.rm = TRUE) + 0.01), method = "BFGS",
               control = list(maxit = 500, fnscale = 1))
kfs1 <- KFS(fit1$model, smoothing = "state")
df_plot1 <- extract_trend(kfs1, df_wet)
p1 <- plot_trend(df_plot1, "Local Level Model: Wet-Season Rainfall (Kenya)")

# --- 5. Model B: Local Linear Trend ---
ss2 <- SSModel(y ~ SSMtrend(degree = 2, Q = list(NA, NA)))
fit2 <- fitSSM(ss2, inits = rep(log(0.1), 2), method = "BFGS",
               control = list(maxit = 500, fnscale = 1))
kfs2 <- KFS(fit2$model, smoothing = "state")
df_plot2 <- extract_trend(kfs2, df_wet)
p2 <- plot_trend(df_plot2, "Local Linear Trend Model: Wet-Season Rainfall (Kenya)")

# --- 6. Model C: Local Linear Trend + Cycle ---
# Define state-space model
ss3 <- SSModel(
  y ~ SSMtrend(degree = 2, Q = list(NA, NA)) +   # trend (level + slope)
    SSMcycle(period = 5, Q = 0.1),            # cycle ~5 years, fixed variance
  H = NA                                         # observation variance estimated
)

# Fit with safer initial values
fit3 <- fitSSM(ss3,
               inits = c(log(0.01), log(0.01), log(0.01)), 
               method = "BFGS",
               control = list(maxit = 500))

# Kalman smoothing
kfs3 <- KFS(fit3$model, smoothing = "state")

# Extract fitted trend + CI
df_plot3 <- extract_trend(kfs3, df_wet)

# Plot
p3 <- plot_trend(df_plot3, "Trend + Cycle Model (5-year period): Wet-Season Rainfall (Kenya)")

# --- 7. Show plots one by one ---
print(p1)
print(p2)
print(p3)

(p1+p2+p3)



# ============================================================================
# COMPREHENSIVE UCM AND EXTREME VALUE ANALYSIS FOR RAINFALL
# ============================================================================

# --- Load required packages ---
packages <- c(
  "tidyverse", "KFAS", "biwavelet", "extRemes", 
  "randtests", "quantreg", "zoo", "mgcv"
)

installed_packages <- packages %in% rownames(installed.packages())
if (any(!installed_packages)) {
  install.packages(packages[!installed_packages])
}

invisible(lapply(packages, library, character.only = TRUE))



# ============================================================================
# PART 1: MONTHLY RAINFALL UCM - 
# ============================================================================

library(KFAS)

# --- 1.1: Prepare monthly rainfall data ---
df_monthly_ucm <- df %>%
  group_by(year, month) %>%
  summarise(rainfall = mean(total_precip, na.rm = TRUE), .groups = "drop") %>%
  arrange(year, month) %>%
  filter(!is.na(rainfall))

# Create time series object
rainfall_ts <- ts(df_monthly_ucm$rainfall, 
                  start = c(min(df_monthly_ucm$year), 1), 
                  frequency = 12)

n_obs <- length(rainfall_ts)

# --- 1.2: Model A - Random Walk Trend + Seasonality ---
model_rw_seasonal <- SSModel(
  rainfall_ts ~ SSMtrend(degree = 1, Q = NA) +     
    SSMseasonal(period = 12, Q = NA),   
  H = NA                                             
)

# Fit model
fit_rw_seasonal <- fitSSM(model_rw_seasonal, 
                          inits = rep(log(var(rainfall_ts, na.rm = TRUE)), 3),
                          method = "BFGS")

# Kalman smoothing
kfs_rw_seasonal <- KFS(fit_rw_seasonal$model, smoothing = c("state", "signal"))

# Extract components
trend_rw <- kfs_rw_seasonal$alphahat[1:n_obs, "level"]
seasonal_rw <- rowSums(kfs_rw_seasonal$alphahat[1:n_obs, -1, drop = FALSE])

# Get residuals from the KFS object (use 'v' for innovations)
irregular_rw <- as.numeric(kfs_rw_seasonal$v[1:n_obs])

components_rw <- data.frame(
  year = df_monthly_ucm$year,
  month = df_monthly_ucm$month,
  date = as.Date(paste(df_monthly_ucm$year, df_monthly_ucm$month, 15, sep = "-")),
  observed = as.numeric(rainfall_ts),
  trend = trend_rw,
  seasonal = seasonal_rw,
  irregular = irregular_rw,
  fitted = trend_rw + seasonal_rw
)

# --- 1.3: Model B - Local Linear Trend + Seasonality ---
model_llt_seasonal <- SSModel(
  rainfall_ts ~ SSMtrend(degree = 2, Q = list(NA, NA)) +  
    SSMseasonal(period = 12, Q = NA),
  H = NA
)

# Fit model
fit_llt_seasonal <- fitSSM(model_llt_seasonal,
                           inits = rep(log(0.1), 4),
                           method = "BFGS")

# Kalman smoothing
kfs_llt_seasonal <- KFS(fit_llt_seasonal$model, smoothing = c("state", "signal"))

# Extract components
level_llt <- kfs_llt_seasonal$alphahat[1:n_obs, "level"]
slope_llt <- kfs_llt_seasonal$alphahat[1:n_obs, "slope"]
seasonal_llt <- rowSums(kfs_llt_seasonal$alphahat[1:n_obs, -(1:2), drop = FALSE])
irregular_llt <- as.numeric(kfs_llt_seasonal$v[1:n_obs])

components_llt <- data.frame(
  year = df_monthly_ucm$year,
  month = df_monthly_ucm$month,
  date = as.Date(paste(df_monthly_ucm$year, df_monthly_ucm$month, 15, sep = "-")),
  observed = as.numeric(rainfall_ts),
  level = level_llt,
  slope = slope_llt,
  trend = level_llt,
  seasonal = seasonal_llt,
  irregular = irregular_llt,
  fitted = level_llt + seasonal_llt
)

# --- 1.4: Compare models using AIC ----
# Extract log-likelihood correctly
logLik_rw <- logLik(fit_rw_seasonal$model)
logLik_llt <- logLik(fit_llt_seasonal$model)

# Count parameters
n_params_rw <- length(fit_rw_seasonal$optim.out$par)
n_params_llt <- length(fit_llt_seasonal$optim.out$par)

# Calculate AIC manually
aic_rw <- -2 * as.numeric(logLik_rw) + 2 * n_params_rw
aic_llt <- -2 * as.numeric(logLik_llt) + 2 * n_params_llt

# Calculate BIC
bic_rw <- -2 * as.numeric(logLik_rw) + log(n_obs) * n_params_rw
bic_llt <- -2 * as.numeric(logLik_llt) + log(n_obs) * n_params_llt

aic_comparison <- data.frame(
  Model = c("Random Walk + Seasonal", "Local Linear Trend + Seasonal"),
  LogLik = c(as.numeric(logLik_rw), as.numeric(logLik_llt)),
  n_params = c(n_params_rw, n_params_llt),
  AIC = c(aic_rw, aic_llt),
  BIC = c(bic_rw, bic_llt)
) %>%
  mutate(
    Delta_AIC = AIC - min(AIC),
    Delta_BIC = BIC - min(BIC)
  ) %>%
  arrange(AIC)

# Create beautiful table
model_comparison_table <- aic_comparison %>%
  gt() %>%
  tab_header(
    title = md("**Monthly Rainfall Model Comparison**"),
    subtitle = "State Space Models for Kenya Rainfall Data"
  ) %>%
  # Highlight best model (row with Delta_AIC = 0)
  tab_style(
    style = list(
      cell_fill(color = "#E8F9E8"),
      cell_text(weight = "bold")
    ),
    locations = cells_body(rows = Delta_AIC == 0)
  ) %>%
  # Format numbers
  fmt_number(
    columns = c(LogLik, AIC, BIC),
    decimals = 2,
    use_seps = TRUE
  ) %>%
  fmt_number(
    columns = c(Delta_AIC, Delta_BIC),
    decimals = 2
  ) %>%
  fmt_number(
    columns = n_params,
    decimals = 0
  ) %>%
  # Color code Delta values
  data_color(
    columns = Delta_AIC,
    colors = scales::col_numeric(
      palette = c("#10B981", "#FEE2E2"),
      domain = c(0, max(aic_comparison$Delta_AIC))
    )
  ) %>%
  data_color(
    columns = Delta_BIC,
    colors = scales::col_numeric(
      palette = c("#10B981", "#FEE2E2"),
      domain = c(0, max(aic_comparison$Delta_BIC))
    )
  ) %>%
  # Column labels
  cols_label(
    Model = "Model",
    LogLik = "Log-Likelihood",
    n_params = "Parameters",
    AIC = "AIC",
    BIC = "BIC",
    Delta_AIC = "Δ AIC",
    Delta_BIC = "Δ BIC"
  ) %>%
  # Header styling
  tab_style(
    style = list(
      cell_fill(color = "#1e3a8a"),
      cell_text(color = "white", weight = "bold")
    ),
    locations = cells_column_labels()
  ) %>%
  # Add footnotes
  tab_footnote(
    footnote = "Lower values indicate better model fit",
    locations = cells_column_labels(columns = c(AIC, BIC))
  ) %>%
  tab_footnote(
    footnote = "Δ values show difference from best model (Δ = 0 is best)",
    locations = cells_column_labels(columns = c(Delta_AIC, Delta_BIC))
  ) %>%
  # Table options
  tab_options(
    table.font.size = 12,
    heading.title.font.size = 14,
    heading.subtitle.font.size = 11,
    column_labels.font.size = 11
  ) %>%
  # Add a summary row showing best model
  tab_source_note(
    source_note = md(paste0("**Best Model:** ", 
                            aic_comparison$Model[1], 
                            " (AIC = ", round(aic_comparison$AIC[1], 2), ")"))
  )

# Display table
model_comparison_table

# Save table
gtsave(model_comparison_table, 
       "Outputs/rainfall_model_comparison_table.png", 
       vwidth = 800)

# # Alternative: More colorful version with interpretation
# model_comparison_enhanced <- aic_comparison %>%
#   mutate(
#     `Best Model?` = ifelse(Delta_AIC == 0, "✓ Best", ""),
#     `AIC Interpretation` = case_when(
#       Delta_AIC == 0 ~ "Best model",
#       Delta_AIC < 2 ~ "Substantial support",
#       Delta_AIC < 7 ~ "Less support",
#       TRUE ~ "Considerably less support"
#     )
#   ) %>%
#   gt() %>%
#   tab_header(
#     title = md("**Monthly Rainfall Model Comparison**"),
#     subtitle = "State Space Models with Model Selection Criteria"
#   ) %>%
#   # Highlight best model row
#   tab_style(
#     style = list(
#       cell_fill(color = "#D1FAE5"),
#       cell_text(weight = "bold", color = "#065F46")
#     ),
#     locations = cells_body(rows = Delta_AIC == 0)
#   ) %>%
#   # Style the checkmark column
#   tab_style(
#     style = list(
#       cell_fill(color = "#10B981"),
#       cell_text(color = "white", weight = "bold", size = px(14))
#     ),
#     locations = cells_body(
#       columns = `Best Model?`,
#       rows = Delta_AIC == 0
#     )
#   ) %>%
#   # Format numbers
#   fmt_number(
#     columns = c(LogLik, AIC, BIC),
#     decimals = 2,
#     use_seps = TRUE
#   ) %>%
#   fmt_number(
#     columns = c(Delta_AIC, Delta_BIC),
#     decimals = 2
#   ) %>%
#   # Color interpretation column
#   tab_style(
#     style = cell_fill(color = "#E8F9E8"),
#     locations = cells_body(
#       columns = `AIC Interpretation`,
#       rows = `AIC Interpretation` == "Best model"
#     )
#   ) %>%
#   # Header styling
#   tab_style(
#     style = list(
#       cell_fill(color = "#1e3a8a"),
#       cell_text(color = "white", weight = "bold")
#     ),
#     locations = cells_column_labels()
#   ) %>%
#   # Column labels
#   cols_label(
#     n_params = "Params",
#     Delta_AIC = "Δ AIC",
#     Delta_BIC = "Δ BIC"
#   ) %>%
#   # Footnotes
#   tab_footnote(
#     footnote = "Burnham & Anderson (2002): Δ AIC < 2 suggests substantial support",
#     locations = cells_column_labels(columns = Delta_AIC)
#   ) %>%
#   tab_options(
#     table.font.size = 11,
#     heading.title.font.size = 14
#   )
# 
# model_comparison_enhanced
# 
# # Save enhanced version
# gtsave(model_comparison_enhanced, 
#        "Outputs/rainfall_model_comparison_enhanced.png", 
#        vwidth = 900)
# 
# cat("\n=== Model Comparison Tables Saved ===\n")


#############################################################################



# --- 1.5: Select best model ---
best_components <- if (aic_comparison$Model[1] == "Random Walk + Seasonal") {
  components_rw
} else {
  components_llt
}

# --- 1.6: Plot decomposition ---
p_decomp <- best_components %>%
  dplyr::select(date, observed, trend, seasonal, irregular) %>%
  pivot_longer(cols = -date, names_to = "component", values_to = "value") %>%
  mutate(component = factor(component, 
                            levels = c("observed", "trend", "seasonal", "irregular"),
                            labels = c("Observed", "Trend", "Seasonal", "Irregular"))) %>%
  ggplot(aes(x = date, y = value)) +
  geom_line(color = "steelblue", linewidth = 0.6) +
  facet_wrap(~ component, scales = "free_y", ncol = 1) +
  scale_x_date(
    breaks = seq(as.Date("1950-01-01"), 
                 as.Date("2025-01-01"),  # adjust end date as needed
                 by = "10 years"),
    labels = scales::date_format("%Y"),
    limits = c(as.Date("1950-01-01"), NA)
  ) +
  labs(
    title = "Monthly Rainfall Decomposition (UCM)",
    subtitle = paste("Best model:", aic_comparison$Model[1]),
    x = "Year",
    y = "Rainfall (mm)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold", size = 11),
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5, size = 10),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(p_decomp)
# Save the decomposition plot
ggsave("Outputs/rainfall_decomposition.png", 
       p_decomp, 
       width = 12, height = 10, dpi = 300, bg = "white")


################################################################################
# Add model id to each components dataframe
components_rw$model <- "Random Walk + Seasonal"
components_llt$model <- "Local Linear Trend + Seasonal"

# Select and reshape for plotting
plot_data <- bind_rows(
  components_rw %>% 
    dplyr::select(date, observed, trend, seasonal, irregular, model),
  components_llt %>% 
    dplyr::select(date, observed, trend, seasonal, irregular, model)
) %>%
  pivot_longer(cols = c(observed, trend, seasonal, irregular),
               names_to = "component",
               values_to = "value") %>%
  mutate(component = factor(component, levels = c("observed", "trend", "seasonal", "irregular"),
                            labels = c("Observed", "Trend", "Seasonal", "Irregular")),
         model = factor(model, levels = c("Random Walk + Seasonal", "Local Linear Trend + Seasonal")))

# Plot side by side facets for models and components
p_decomp_compare <- ggplot(plot_data, aes(x = date, y = value)) +
  geom_line(color = "steelblue", linewidth = 0.6) +
  facet_grid(component ~ model, scales = "free_y") +  # Components as rows, Models as columns
  scale_x_date(
    breaks = seq(as.Date("1950-01-01"), as.Date("2025-01-01"), by = "10 years"),
    labels = scales::date_format("%Y"),
    limits = c(as.Date("1950-01-01"), NA)
  ) +
  labs(
    title = "Monthly Rainfall Decomposition Comparison (UCM)",
    x = "Year",
    y = "Rainfall (mm)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold", size = 11),
    plot.title = element_text(face = "bold", hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(p_decomp_compare)


################################################################################
# --- 1.7: Plot observed vs fitted ---
p_fit <- ggplot(best_components, aes(x = date)) +
  geom_line(aes(y = observed, color = "Observed"), linewidth = 0.5, alpha = 0.6) +
  geom_line(aes(y = fitted, color = "Fitted"), linewidth = 0.8) +
  geom_line(aes(y = trend, color = "Trend"), linewidth = 1) +
  scale_color_manual(values = c("Observed" = "gray30", 
                                "Fitted" = "blue", 
                                "Trend" = "red")) +
  scale_x_date(
    breaks = seq(as.Date("1950-01-01"), 
                 as.Date("2025-01-01"),  # adjust end date as needed
                 by = "10 years"),
    labels = scales::date_format("%Y"),
    limits = c(as.Date("1950-01-01"), NA)
  ) +
  labs(
    title = "Monthly Rainfall: Observed vs Fitted Values",
    subtitle = paste("Model:", aic_comparison$Model[1]),
    x = "Year",
    y = "Rainfall (mm)",
    color = "Component"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5, size = 10),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )

print(p_fit)
# Save the fit plot
ggsave("Outputs/rainfall_fit_model.png", 
       p_fit, 
       width = 10, height = 8, dpi = 300, bg = "white")


# --- 1.8: Diagnostics ---
p_diag <- best_components %>%
  mutate(residual = observed - fitted) %>%
  ggplot(aes(x = date, y = residual)) +
  geom_line(color = "steelblue", linewidth = 0.5) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_smooth(method = "loess", color = "red", se = TRUE, alpha = 0.2) +
  scale_x_date(
    breaks = seq(as.Date("1950-01-01"), 
                 as.Date("2025-01-01"),  # adjust end date as needed
                 by = "10 years"),
    labels = scales::date_format("%Y"),
    limits = c(as.Date("1950-01-01"), NA)
  ) +
  labs(
    title = "Model Residuals",
    x = "Year",
    y = "Residual (mm)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(p_diag)

# --- 1.9: Summary statistics ---
residuals <- best_components$observed - best_components$fitted
r_squared <- cor(best_components$observed, best_components$fitted)^2
rmse <- sqrt(mean(residuals^2, na.rm = TRUE))
mae <- mean(abs(residuals), na.rm = TRUE)


# Create a named vector or list of your summary statistics
# Create the data frame
fit_stats <- data.frame(
  Metric = c("R-squared", "RMSE", "MAE", "Mean Residual", "SD Residual"),
  Value = c(r_squared,
            rmse,
            mae,
            mean(residuals, na.rm = TRUE),
            sd(residuals, na.rm = TRUE)),
  Unit = c("", "mm", "mm", "mm", "mm"),
  Interpretation = c(
    "Variance explained",
    "Root Mean Squared Error",
    "Mean Absolute Error",
    "Average error",
    "Error variability"
  )
)

# Create beautiful gt table
fit_stats_table <- fit_stats %>%
  mutate(
    Display_Value = case_when(
      Metric == "R-squared" ~ sprintf("%.4f", Value),
      TRUE ~ sprintf("%.2f %s", Value, Unit)
    ),
    Quality = case_when(
      Metric == "R-squared" & Value > 0.9 ~ "Excellent",
      Metric == "R-squared" & Value > 0.7 ~ "Good",
      Metric == "R-squared" & Value > 0.5 ~ "Moderate",
      Metric == "R-squared" ~ "Poor",
      Metric %in% c("RMSE", "MAE") & Value < 10 ~ "Excellent",
      Metric %in% c("RMSE", "MAE") & Value < 20 ~ "Good",
      Metric %in% c("RMSE", "MAE") ~ "Acceptable",
      TRUE ~ ""
    )
  ) %>%
  dplyr::select(Metric, Display_Value, Interpretation, Quality) %>%
  gt() %>%
  tab_header(
    title = md("**Model Fit Statistics**"),
    subtitle = "State Space Model Performance"
  ) %>%
  # Style based on R-squared
  tab_style(
    style = list(
      cell_fill(color = "#E8F9E8"),
      cell_text(weight = "bold")
    ),
    locations = cells_body(rows = Metric == "R-squared")
  ) %>%
  # Conditional coloring for Quality
  tab_style(
    style = cell_fill(color = "#D1FAE5"),
    locations = cells_body(
      columns = Quality,
      rows = Quality == "Excellent"
    )
  ) %>%
  tab_style(
    style = cell_fill(color = "#FEF3C7"),
    locations = cells_body(
      columns = Quality,
      rows = Quality == "Good"
    )
  ) %>%
  # Header styling
  tab_style(
    style = list(
      cell_fill(color = "#1e3a8a"),
      cell_text(color = "white", weight = "bold")
    ),
    locations = cells_column_labels()
  ) %>%
  # Column labels
  cols_label(
    Metric = "Metric",
    Display_Value = "Value",
    Interpretation = "Description",
    Quality = "Assessment"
  ) %>%
  # Table options
  tab_options(
    table.font.size = 12,
    heading.title.font.size = 14,
    heading.subtitle.font.size = 11,
    column_labels.font.size = 11
  ) %>%
  # Add footnotes
  tab_footnote(
    footnote = "Values closer to 1 indicate better fit",
    locations = cells_body(columns = Metric, rows = Metric == "R-squared")
  ) %>%
  tab_footnote(
    footnote = "Lower values indicate better prediction accuracy",
    locations = cells_body(columns = Metric, rows = Metric %in% c("RMSE", "MAE"))
  ) %>%
  # Source note
  tab_source_note(
    source_note = md(paste0("**Model R² = ", sprintf("%.4f", r_squared), 
                            "** | RMSE = ", sprintf("%.2f mm", rmse)))
  )

# Display table
fit_stats_table

# Save table
gtsave(fit_stats_table, 
       "Outputs/model_fit_statistics.png", 
       vwidth = 700)




# ============================================================================
# PART 2: ANNUAL AND SEASONAL RAINFALL UCM 
# ============================================================================

# --- 2.1: Prepare annual and seasonal components ---
df_annual_seasonal <- df %>%
  mutate(
    season_type = case_when(
      season %in% c("MAM", "OND") ~ "Wet",
      TRUE ~ "Dry"
    )
  ) %>%
  group_by(year, season_type) %>%
  summarise(rainfall = mean(total_precip, na.rm = TRUE), .groups = "drop")

# Annual rainfall
df_annual <- df %>%
  group_by(year) %>%
  summarise(rainfall = mean(total_precip, na.rm = TRUE), .groups = "drop")

# Wet season rainfall
df_wet_season <- df_annual_seasonal %>%
  filter(season_type == "Wet")

# Dry season rainfall
df_dry_season <- df_annual_seasonal %>%
  filter(season_type == "Dry")

# --- 2.2: ROBUST Function to fit UCM with cycles ---
fit_ucm_with_cycle <- function(data, component_name, test_periods = c(3, 5, 7, 10)) {
  
  y_raw <- data$rainfall
  y <- scale(y_raw)[,1]
  
  y_ts <- ts(y, start = min(data$year), frequency = 1)
  n <- length(y_ts)
  
  results <- list()
  
  cat("\n=== Fitting models for", component_name, "===\n")
  cat("Sample size:", n, "\n")
  
  y_var <- var(y, na.rm = TRUE)
  
  # Use smaller initial values to avoid exploding covariance estimates
  init_level <- log(pmax(y_var / 10, 1e-5))
  init_slope <- log(pmax(y_var / 100, 1e-6))
  init_obs <- log(pmax(y_var / 20, 1e-5))
  init_cycle_var <- log(pmax(y_var / 50, 1e-6))
  
  # Model 1: Trend only
  cat("\nFitting: Trend Only...\n")
  tryCatch({
    mod1 <- SSModel(y_ts ~ SSMtrend(degree = 2, Q = list(NA, NA)), H = NA)
    
    fit1 <- fitSSM(mod1, inits = c(init_level, init_slope, init_obs), 
                   method = "BFGS",
                   control = list(maxit = 2000, trace = 1))
    
    if (fit1$optim.out$convergence == 0) {
      loglik <- logLik(fit1$model)
      k <- length(fit1$optim.out$par)
      aic1 <- -2 * as.numeric(loglik) + 2 * k
      bic1 <- -2 * as.numeric(loglik) + log(n) * k
      
      results[["Trend Only"]] <- list(
        fitted_model = fit1,
        model = fit1$model,
        aic = aic1,
        bic = bic1,
        loglik = as.numeric(loglik),
        converged = TRUE,
        period = NA,
        damping = NA
      )
      
      cat("  SUCCESS - AIC:", round(aic1, 2), "| BIC:", round(bic1, 2), "\n")
    } else {
      cat("  FAILED - Did not converge\n")
    }
  }, error = function(e) {
    cat("  FAILED -", e$message, "\n")
  })
  
  # Model 2: Trend + Cycle
  for (period in test_periods) {
    cat("\nFitting: Trend + Cycle (period =", period, ")...\n")
    tryCatch({
      mod2 <- SSModel(
        y_ts ~ SSMtrend(degree = 2, Q = list(NA, NA)) +
          SSMcycle(period = period, Q = NA),
        H = NA
      )
      
      fit2 <- fitSSM(mod2, inits = c(init_level, init_slope, init_obs, init_cycle_var), 
                     method = "BFGS",
                     control = list(maxit = 2000, trace = 1))
      
      if (fit2$optim.out$convergence == 0) {
        loglik <- logLik(fit2$model)
        k <- length(fit2$optim.out$par)
        aic2 <- -2 * as.numeric(loglik) + 2 * k
        bic2 <- -2 * as.numeric(loglik) + log(n) * k
        
        results[[paste0("Trend + Cycle (p=", period, ")")]] <- list(
          fitted_model = fit2,
          model = fit2$model,
          aic = aic2,
          bic = bic2,
          loglik = as.numeric(loglik),
          converged = TRUE,
          period = period,
          damping = 0.9
        )
        
        cat("  SUCCESS - AIC:", round(aic2, 2), "| BIC:", round(bic2, 2), "\n")
      } else {
        cat("  FAILED - Did not converge\n")
      }
    }, error = function(e) {
      cat("  FAILED -", e$message, "\n")
    })
  }
  
  if (length(results) == 0) {
    stop("All models failed to fit for ", component_name)
  }
  
  aics <- sapply(results, function(x) x$aic)
  
  cat("\n--- Model Comparison ---\n")
  for (i in seq_along(results)) {
    cat(sprintf("%-30s AIC: %7.2f  BIC: %7.2f\n",
                names(results)[i], results[[i]]$aic, results[[i]]$bic))
  }
  
  best_idx <- which.min(aics)
  best_model <- results[[best_idx]]
  
  cat("\nBest model:", names(results)[best_idx], "\n")
  
  kfs_best <- KFS(best_model$model, smoothing = c("state", "signal"))
  
  trend_signal <- signal(kfs_best, states = "trend")
  
  output <- data.frame(
    year = data$year,
    observed = y_raw,
    anomaly = y,
    trend = as.numeric(trend_signal$signal),
    trend_se = sqrt(pmax(0, as.numeric(trend_signal$variance)))
  )
  
  if (!is.na(best_model$period)) {
    tryCatch({
      cycle_signal <- signal(kfs_best, states = "cycle")
      output$cycle <- as.numeric(cycle_signal$signal)
      cat("Cycle component extracted successfully\n")
    }, error = function(e) {
      cat("Could not extract cycle, setting to 0\n")
      output$cycle <- 0
    })
  } else {
    output$cycle <- 0
  }
  
  output$fitted <- output$trend + output$cycle
  
  model_info <- data.frame(
    Component = component_name,
    Best_Model = names(results)[best_idx],
    AIC = round(best_model$aic, 2),
    BIC = round(best_model$bic, 2),
    LogLik = round(best_model$loglik, 2),
    Period = ifelse(is.na(best_model$period), NA, best_model$period),
    Damping = ifelse(is.na(best_model$damping), NA, best_model$damping)
  )
  
  return(list(
    data = output,
    model_info = model_info,
    all_results = results,
    best_model = best_model
  ))
}


# --- 2.3: Fit models for all components ---
annual_ucm <- fit_ucm_with_cycle(df_annual, "Annual Rainfall", 
                                 test_periods = c(3, 5, 7, 10))

wet_ucm <- fit_ucm_with_cycle(df_wet_season, "Wet Season Rainfall",
                              test_periods = c(3, 5, 7, 10))

dry_ucm <- fit_ucm_with_cycle(df_dry_season, "Dry Season Rainfall",
                              test_periods = c(3, 5, 7, 10))

# --- 2.4: Model comparison ---
model_comparison <- bind_rows(
  annual_ucm$model_info,
  wet_ucm$model_info,
  dry_ucm$model_info
)

cat("\n========================================\n")
cat("FINAL MODEL COMPARISON\n")
cat("========================================\n")
print(model_comparison, row.names = FALSE)



# ============================================================================
# GENERAL FUNCTION: PLOT UCM DECOMPOSITION
# ============================================================================

plot_ucm_decomposition <- function(ucm_output, title = NULL) {
  
  # Extract fitted model
  fit_model <- ucm_output$best_model$fitted_model
  kfs_model <- KFS(fit_model$model, smoothing = c("state", "signal"))
  n_obs <- nrow(ucm_output$data)
  
  # Get state names
  state_names <- colnames(kfs_model$alphahat)
  cat("States in model:", paste(state_names, collapse = ", "), "\n")
  
  # Extract level and slope (always present in degree=2 trend)
  level <- kfs_model$alphahat[1:n_obs, "level"]
  slope <- kfs_model$alphahat[1:n_obs, "slope"]
  
  # Check for cycle
  has_cycle <- any(grepl("cycle", state_names, ignore.case = TRUE))
  
  if (has_cycle) {
    cycle_idx <- grep("cycle", state_names, ignore.case = TRUE)
    # Get first cycle component (main signal)
    cycle <- kfs_model$alphahat[1:n_obs, cycle_idx[1]]
  } else {
    cycle <- rep(0, n_obs)
  }
  
  # Irregular component
  irregular <- as.numeric(kfs_model$v[1:n_obs])
  
  # Create data frame
  components_df <- data.frame(
    year = ucm_output$data$year,
    observed = ucm_output$data$anomaly,
    level = level,
    slope = slope,
    cycle = cycle,
    irregular = irregular
  ) %>%
    mutate(
      trend = level,  # For plotting, trend = level
      fitted = level + cycle
    )
  
  # Select components to plot
  if (has_cycle && max(abs(cycle)) > 0.01) {
    plot_components <- c("observed", "trend", "cycle", "irregular")
    component_labels <- c("Observed", "Trend", "Cycle", "Irregular")
  } else {
    plot_components <- c("observed", "trend", "irregular")
    component_labels <- c("Observed", "Trend", "Irregular")
  }
  
  # Reshape for plotting
  plot_data <- components_df %>%
    dplyr::select(year, all_of(plot_components)) %>%
    pivot_longer(cols = -year, names_to = "component", values_to = "value") %>%
    mutate(component = factor(component, 
                              levels = plot_components,
                              labels = component_labels))
  
  # Create plot
  p <- ggplot(plot_data, aes(x = year, y = value)) +
    geom_line(color = "steelblue", linewidth = 0.7) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray50", linewidth = 0.5) +
    facet_wrap(~ component, scales = "free_y", ncol = 1) +
    scale_x_continuous(breaks = seq(min(plot_data$year), max(plot_data$year), by = 10)) +
    labs(
      title = title %||% paste(ucm_output$model_info$Component, "Decomposition"),
      subtitle = ucm_output$model_info$Best_Model,
      x = "Year",
      y = "Standardized Value"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold", size = 11),
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5, size = 10),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
  
  return(p)
}

# Use the function for all components
p_annual_decomp <- plot_ucm_decomposition(annual_ucm, "Annual Rainfall Decomposition")
p_wet_decomp <- plot_ucm_decomposition(wet_ucm, "Wet Season Rainfall Decomposition")
p_dry_decomp <- plot_ucm_decomposition(dry_ucm, "Dry Season Rainfall Decomposition")

print(p_annual_decomp)
print(p_wet_decomp)
print(p_dry_decomp)

p_all_decomp <- (p_annual_decomp | p_wet_decomp | p_dry_decomp) +
  plot_annotation(
    title = "UCM Decomposition: Annual and Seasonal Rainfall",
    subtitle = "Kenya, 1950–2024",
    theme = theme(
      plot.title = element_text(face = "bold", hjust = 0.5, size = 14),
      plot.subtitle = element_text(hjust = 0.5, size = 11)
    )
  )

print(p_all_decomp)

# Save the decomposition plot
ggsave("Outputs/p_all_decomp.png", 
       p_all_decomp, 
       width = 14, height = 10, dpi = 300, bg = "white")

################################################################################
# --- 2.5: Plot trends and cycles ---
plot_ucm_results <- function(ucm_output, title) {
  df_plot <- ucm_output$data
  
  # Determine if we have a cycle
  has_cycle <- !is.na(ucm_output$model_info$Period)
  
  p <- ggplot(df_plot, aes(x = year)) +
    geom_point(aes(y = anomaly), color = "cadetblue", size = 2.5, alpha = 0.7) +
    geom_ribbon(aes(ymin = trend - 1.96 * trend_se, 
                    ymax = trend + 1.96 * trend_se), 
                fill = "gold", alpha = 0.3) +
    geom_line(aes(y = trend), color = "red", linewidth = 1.3) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "black", linewidth = 0.8) +
    scale_x_continuous(breaks = seq(min(df_plot$year), max(df_plot$year), 10)) +
    labs(
      title = title,
      subtitle = paste0(ucm_output$model_info$Best_Model, 
                        " (AIC: ", ucm_output$model_info$AIC, ")"),
      x = "Year",
      y = "Standardized Rainfall Anomaly"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5, size = 10)
    )
  
  # Add cycle if present
  if (has_cycle && max(abs(df_plot$cycle), na.rm = TRUE) > 0.01) {
    p <- p + geom_line(aes(y = cycle), color = "purple", 
                       linewidth = 0.9, linetype = "dashed")
  }
  
  return(p)
}

p_annual <- plot_ucm_results(annual_ucm, "Annual Rainfall: Trend and Cycle")
p_wet <- plot_ucm_results(wet_ucm, "Wet Season Rainfall: Trend and Cycle")
p_dry <- plot_ucm_results(dry_ucm, "Dry Season Rainfall: Trend and Cycle")

print(p_annual)
print(p_wet)
print(p_dry)

(p_annual + p_wet + p_dry)

# --- 2.6: Combined plot ---
p_combined <- (p_annual / p_wet / p_dry) +
  plot_annotation(
    title = "Rainfall Trends: Annual and Seasonal Components",
    subtitle = "Kenya, 1950–2024 | UCM Analysis with Trend and Cycle Components",
    theme = theme(
      plot.title = element_text(face = "bold", hjust = 0.5, size = 15),
      plot.subtitle = element_text(hjust = 0.5, size = 11)
    )
  )

print(p_combined)

# --- 2.7: Decomposition plot ---
plot_decomposition <- function(ucm_output, title) {
  df_plot <- ucm_output$data %>%
    dplyr::select(year, anomaly, trend, cycle) %>%
    pivot_longer(cols = c(anomaly, trend, cycle), 
                 names_to = "component", 
                 values_to = "value") %>%
    mutate(component = factor(component, 
                              levels = c("anomaly", "trend", "cycle"),
                              labels = c("Observed Anomaly", "Trend", "Cycle")))
  
  ggplot(df_plot, aes(x = year, y = value)) +
    geom_line(color = "steelblue", linewidth = 0.8) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "red", alpha = 0.5) +
    facet_wrap(~ component, ncol = 1, scales = "free_y") +
    scale_x_continuous(breaks = seq(min(df_plot$year), max(df_plot$year), 10)) +
    labs(
      title = title,
      x = "Year",
      y = "Standardized Value"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold", size = 11),
      plot.title = element_text(face = "bold", hjust = 0.5)
    )
}

p_decomp_annual <- plot_decomposition(annual_ucm, 
                                      "Annual Rainfall Decomposition")
p_decomp_wet <- plot_decomposition(wet_ucm, 
                                   "Wet Season Rainfall Decomposition")
p_decomp_dry <- plot_decomposition(dry_ucm, 
                                   "Dry Season Rainfall Decomposition")

print(p_decomp_annual)
print(p_decomp_wet)
print(p_decomp_dry)


# Save Annual Rainfall decomposition plot
ggsave("Outputs/decomposition_annual_rainfall.png", 
       p_decomp_annual, 
       width = 12, height = 10, dpi = 300, bg = "white")

# Save Wet Season Rainfall decomposition plot
ggsave("Outputs/decomposition_wet_season_rainfall.png", 
       p_decomp_wet, 
       width = 12, height = 10, dpi = 300, bg = "white")

# Save Dry Season Rainfall decomposition plot
ggsave("Outputs/decomposition_dry_season_rainfall.png", 
       p_decomp_dry, 
       width = 12, height = 10, dpi = 300, bg = "white")




# ============================================================================
# PART 3: WAVELET ANALYSIS (Equation 7)
# ============================================================================

# --- 3.1: Prepare de-seasonalized monthly data ---
df_deseason <- df_monthly_ucm %>%
  group_by(month) %>%
  mutate(
    month_mean = mean(rainfall, na.rm = TRUE),
    rainfall_deseason = rainfall - month_mean
  ) %>%
  ungroup() %>%
  arrange(year, month)

# Create time series
rainfall_deseason_ts <- ts(df_deseason$rainfall_deseason,
                           start = c(min(df_deseason$year), 1),
                           frequency = 12)

# --- 3.2: Wavelet transform ---
time_index <- seq_along(rainfall_deseason_ts)

# Compute wavelet transform
wt_result <- wt(cbind(time_index, rainfall_deseason_ts), 
                dj = 1/12, 
                max.scale = 20)

# --- 3.3: Plot wavelet power spectrum ---
# Convert to data frame for ggplot
wavelet_df <- expand.grid(
  time = wt_result$t,
  period = wt_result$period
) %>%
  mutate(
    power = as.vector(wt_result$power),
    signif = as.vector(wt_result$signif)
  )

# Add actual dates
wavelet_df <- wavelet_df %>%
  mutate(
    year = min(df_deseason$year) + (time - 1) / 12
  )

p_wavelet <- ggplot(wavelet_df, aes(x = year, y = period, fill = log2(power))) +
  geom_raster(interpolate = TRUE) +
  geom_contour(aes(z = signif), breaks = 1, color = "black", linewidth = 0.8) +
  scale_fill_gradientn(colors = c("blue", "cyan", "yellow", "red"),
                       name = "Power\n(log2)") +
  scale_y_continuous(trans = "log2", 
                     breaks = c(0.5, 1, 2, 4, 8, 16),
                     labels = c("6mo", "1yr", "2yr", "4yr", "8yr", "16yr")) +
  labs(
    title = "Wavelet Power Spectrum of Monthly Rainfall",
    subtitle = "Black contour = 95% significance level",
    x = "Year",
    y = "Period"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  )

print(p_wavelet)
ggsave("Outputs/p_wavelet.png", 
       p_wavelet,
       height = 8, width = 11, bg = "white")



# ============================================================================
# PART 4: EXTREME VALUE ANALYSIS - DROUGHTS AND FLOODS - FIXED
# ============================================================================

# --- 4.1: FIXED Function to estimate return levels ---
estimate_return_levels <- function(data, var_name, 
                                   return_periods = c(10, 20, 30),
                                   type = "low") {
  
  values <- data[[var_name]]
  
  # Remove NAs
  values <- values[!is.na(values)]
  
  if (length(values) < 10) {
    stop("Not enough data points for extreme value analysis")
  }
  
  if (type == "low") {
    # For droughts (low values) - use negative values to treat as extremes
    threshold <- quantile(values, 0.1, na.rm = TRUE)
    
    # Create data frame for fevd
    df_ext <- data.frame(value = -values)  # Negate for low extremes
    
    # Fit GPD to exceedances above threshold (in negated space)
    fit_gpd <- fevd(x = value, 
                    data = df_ext,
                    threshold = -threshold,  # Negated threshold
                    type = "GP",
                    method = "MLE",
                    verbose = FALSE)
    
    # Calculate return levels
    rl <- return.level(fit_gpd, return.period = return_periods)
    
    # Convert back to original scale (negate)
    return_levels <- -rl
    names(return_levels) <- paste0(return_periods, "-year")
    
  } else {
    # For floods (high values)
    threshold <- quantile(values, 0.9, na.rm = TRUE)
    
    # Create data frame for fevd
    df_ext <- data.frame(value = values)
    
    # Fit GPD to exceedances above threshold
    fit_gpd <- fevd(x = value,
                    data = df_ext,
                    threshold = threshold,
                    type = "GP",
                    method = "MLE",
                    verbose = FALSE)
    
    # Calculate return levels
    return_levels <- return.level(fit_gpd, return.period = return_periods)
    names(return_levels) <- paste0(return_periods, "-year")
  }
  
  return(list(
    fit = fit_gpd,
    threshold = threshold,
    return_levels = return_levels,
    type = type,
    n_exceedances = sum(if(type == "low") values < threshold else values > threshold)
  ))
}

# --- 4.2: Estimate return levels for all components ---
cat("\n=== EXTREME VALUE ANALYSIS ===\n")

# Annual
cat("\nAnnual Rainfall:\n")
drought_annual <- estimate_return_levels(df_annual, "rainfall", c(10, 20), "low")
cat("  Drought threshold (10th percentile):", round(drought_annual$threshold, 2), "mm\n")
cat("  10-year drought level:", round(drought_annual$return_levels[1], 2), "mm\n")
cat("  20-year drought level:", round(drought_annual$return_levels[2], 2), "mm\n")

flood_annual <- estimate_return_levels(df_annual, "rainfall", c(10, 20), "high")
cat("  Flood threshold (90th percentile):", round(flood_annual$threshold, 2), "mm\n")
cat("  10-year flood level:", round(flood_annual$return_levels[1], 2), "mm\n")
cat("  20-year flood level:", round(flood_annual$return_levels[2], 2), "mm\n")

# Wet season
cat("\nWet Season Rainfall:\n")
drought_wet <- estimate_return_levels(df_wet_season, "rainfall", c(10, 20), "low")
cat("  Drought threshold (10th percentile):", round(drought_wet$threshold, 2), "mm\n")
cat("  10-year drought level:", round(drought_wet$return_levels[1], 2), "mm\n")
cat("  20-year drought level:", round(drought_wet$return_levels[2], 2), "mm\n")

flood_wet <- estimate_return_levels(df_wet_season, "rainfall", c(10, 20), "high")
cat("  Flood threshold (90th percentile):", round(flood_wet$threshold, 2), "mm\n")
cat("  10-year flood level:", round(flood_wet$return_levels[1], 2), "mm\n")
cat("  20-year flood level:", round(flood_wet$return_levels[2], 2), "mm\n")

# Dry season
cat("\nDry Season Rainfall:\n")
drought_dry <- estimate_return_levels(df_dry_season, "rainfall", c(10, 20), "low")
cat("  Drought threshold (10th percentile):", round(drought_dry$threshold, 2), "mm\n")
cat("  10-year drought level:", round(drought_dry$return_levels[1], 2), "mm\n")
cat("  20-year drought level:", round(drought_dry$return_levels[2], 2), "mm\n")

flood_dry <- estimate_return_levels(df_dry_season, "rainfall", c(10, 20), "high")
cat("  Flood threshold (90th percentile):", round(flood_dry$threshold, 2), "mm\n")
cat("  10-year flood level:", round(flood_dry$return_levels[1], 2), "mm\n")
cat("  20-year flood level:", round(flood_dry$return_levels[2], 2), "mm\n")

# --- 4.3: Classify years ---
classify_extreme_years <- function(data, drought_obj, flood_obj) {
  data %>%
    mutate(
      classification = case_when(
        rainfall < drought_obj$return_levels[2] ~ "Extreme Drought",
        rainfall < drought_obj$return_levels[1] ~ "Severe Drought",
        rainfall > flood_obj$return_levels[2] ~ "Extreme Flood",
        rainfall > flood_obj$return_levels[1] ~ "Severe Flood",
        TRUE ~ "Normal"
      )
    )
}

df_annual_classified <- classify_extreme_years(df_annual, drought_annual, flood_annual)
df_wet_classified <- classify_extreme_years(df_wet_season, drought_wet, flood_wet)
df_dry_classified <- classify_extreme_years(df_dry_season, drought_dry, flood_dry)

# --- 4.4: Summary of extreme years ---
extreme_summary <- bind_rows(
  df_annual_classified %>% mutate(Component = "Annual"),
  df_wet_classified %>% mutate(Component = "Wet Season"),
  df_dry_classified %>% mutate(Component = "Dry Season")
) %>%
  group_by(Component, classification) %>%
  summarise(Count = n(), .groups = "drop") %>%
  filter(classification != "Normal") %>%
  arrange(Component, desc(Count))

cat("\n=== EXTREME EVENTS SUMMARY ===\n")
print(extreme_summary)

# --- 4.5: Plot classified years ---
plot_extreme_classification <- function(data_classified, drought_obj, flood_obj, title) {
  ggplot(data_classified, aes(x = year, y = rainfall, color = classification)) +
    geom_point(size = 3, alpha = 0.8) +
    geom_line(color = "gray50", linewidth = 0.5, alpha = 0.5) +
    # Drought lines
    geom_hline(yintercept = drought_obj$return_levels[1], 
               linetype = "dashed", color = "orange", linewidth = 0.8) +
    geom_hline(yintercept = drought_obj$return_levels[2], 
               linetype = "solid", color = "red", linewidth = 0.8) +
    # Flood lines
    geom_hline(yintercept = flood_obj$return_levels[1], 
               linetype = "dashed", color = "lightblue", linewidth = 0.8) +
    geom_hline(yintercept = flood_obj$return_levels[2], 
               linetype = "solid", color = "darkblue", linewidth = 0.8) +
    scale_color_manual(
      values = c(
        "Extreme Drought" = "darkred",
        "Severe Drought" = "orange",
        "Normal" = "gray50",
        "Severe Flood" = "lightblue",
        "Extreme Flood" = "darkblue"
      ),
      breaks = c("Extreme Drought", "Severe Drought", "Normal", 
                 "Severe Flood", "Extreme Flood")
    ) +
    scale_x_continuous(breaks = seq(min(data_classified$year), 
                                    max(data_classified$year), 10)) +
    labs(
      title = title,
      subtitle = paste0("Dashed lines = 10-year return level | Solid lines = 20-year return level"),
      x = "Year",
      y = "Rainfall (mm)",
      color = "Classification"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5, size = 9),
      legend.position = "bottom",
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
}

p_annual_ext <- plot_extreme_classification(df_annual_classified, drought_annual, 
                                            flood_annual, "Annual Rainfall")
p_wet_ext <- plot_extreme_classification(df_wet_classified, drought_wet, 
                                         flood_wet, "Wet Season Rainfall")
p_dry_ext <- plot_extreme_classification(df_dry_classified, drought_dry, 
                                         flood_dry, "Dry Season Rainfall")

print(p_annual_ext)
print(p_wet_ext)
print(p_dry_ext)


# Save Annual Rainfall extreme classification plot
ggsave("Outputs/extreme_classification_annual.png", 
       p_annual_ext, 
       width = 14, height = 7, dpi = 300, bg = "white")

# Save Wet Season extreme classification plot
ggsave("Outputs/extreme_classification_wet_season.png", 
       p_wet_ext, 
       width = 14, height = 7, dpi = 300, bg = "white")

# Save Dry Season extreme classification plot
ggsave("Outputs/extreme_classification_dry_season.png", 
       p_dry_ext, 
       width = 14, height = 7, dpi = 300, bg = "white")



# --- 4.6: List extreme years ---
cat("\n=== EXTREME YEARS ===\n")

list_extreme_years <- function(data_classified, component_name) {
  cat("\n", component_name, ":\n", sep = "")
  
  extreme_years <- data_classified %>%
    filter(classification != "Normal") %>%
    arrange(year) %>%
    dplyr::select(year, rainfall, classification)
  
  if (nrow(extreme_years) > 0) {
    print(extreme_years, row.names = FALSE)
  } else {
    cat("  No extreme years identified\n")
  }
}

list_extreme_years(df_annual_classified, "Annual Rainfall")
list_extreme_years(df_wet_classified, "Wet Season Rainfall")
list_extreme_years(df_dry_classified, "Dry Season Rainfall")

# --- 4.7: Diagnostic plots for GPD fits ---
plot_gpd_diagnostics <- function(extreme_obj, title) {
  par(mfrow = c(2, 2))
  plot(extreme_obj$fit, main = title)
  par(mfrow = c(1, 1))
}


# Create and save Annual Drought GPD diagnostics
p_drought_diag <- plot_gpd_diagnostics(drought_annual, "Annual Drought GPD Fit")
# ggsave("Outputs/gpd_diagnostics_annual_drought.png", 
       # p_drought_diag, 
       # width = 12, height = 10, dpi = 300, bg = "white")

# Create and save Annual Flood GPD diagnostics
p_flood_diag <- plot_gpd_diagnostics(flood_annual, "Annual Flood GPD Fit")
# ggsave("Outputs/gpd_diagnostics_annual_flood.png", 
       # p_flood_diag, 
       # width = 12, height = 10, dpi = 300, bg = "white")



# --- 4.8: Return level plot ---
plot_return_levels <- function(extreme_obj, title, max_period = 50) {
  periods <- seq(2, max_period, by = 1)
  rl <- return.level(extreme_obj$fit, return.period = periods)
  
  # Adjust for type
  if (extreme_obj$type == "low") {
    rl <- -rl  # Convert back to original scale
  }
  
  df_rl <- data.frame(
    period = periods,
    return_level = rl
  )
  
  ggplot(df_rl, aes(x = period, y = return_level)) +
    geom_line(color = "steelblue", linewidth = 1.2) +
    geom_point(data = df_rl %>% filter(period %in% c(10, 20, 50)),
               color = "red", size = 3) +
    geom_hline(yintercept = extreme_obj$threshold, 
               linetype = "dashed", color = "gray50") +
    scale_x_continuous(breaks = c(2, 5, 10, 20, 30, 40, 50)) +
    labs(
      title = title,
      subtitle = paste0("Threshold = ", round(extreme_obj$threshold, 2), " mm"),
      x = "Return Period (years)",
      y = "Return Level (mm)"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5)
    )
}

p_rl_drought_annual <- plot_return_levels(drought_annual, 
                                          "Annual Drought Return Levels")
p_rl_flood_annual <- plot_return_levels(flood_annual, 
                                        "Annual Flood Return Levels")

print(p_rl_drought_annual)
print(p_rl_flood_annual)


# Save Annual Drought return levels plot
ggsave("Outputs/return_levels_annual_drought.png", 
       p_rl_drought_annual, 
       width = 10, height = 7, dpi = 300, bg = "white")

# Save Annual Flood return levels plot
ggsave("Outputs/return_levels_annual_flood.png", 
       p_rl_flood_annual, 
       width = 10, height = 7, dpi = 300, bg = "white")




# ============================================================================
# ============================================================================
# UCM ANALYSIS BY COUNTY TYPE AND INDIVIDUAL COUNTIES
# ============================================================================

# --- Define county types ---
arid_asal <- c("Mandera", "Wajir", "Isiolo", "Tana River", "Garissa",
               "Turkana", "Marsabit", "Samburu", "Baringo")

semi_arid_asal <- c("Tharaka Nithi", "Embu", "Kajiado", "Kilifi", "Kitui", "Kwale",
                    "Laikipia", "Lamu", "Makueni", "Meru", "Narok", "Nyeri",
                    "Taita Taveta", "West Pokot")

urban <- c("Nairobi", "Mombasa", "Kisumu")

# Add county type classification
df_with_types <- df %>%
  mutate(
    county_type = case_when(
      county %in% arid_asal ~ "Arid ASAL",
      county %in% semi_arid_asal ~ "Semi-Arid ASAL",
      county %in% urban ~ "Urban",
      TRUE ~ "Other"
    )
  ) %>%
  filter(county_type != "Other")

# Create output directories
dir.create("Outputs/CountyType_Analysis", showWarnings = FALSE, recursive = TRUE)
dir.create("Outputs/CountyType_Analysis/Arid_ASAL", showWarnings = FALSE, recursive = TRUE)
dir.create("Outputs/CountyType_Analysis/Semi_Arid_ASAL", showWarnings = FALSE, recursive = TRUE)
dir.create("Outputs/CountyType_Analysis/Urban", showWarnings = FALSE, recursive = TRUE)

# ============================================================================
# FUNCTION: UCM Analysis for a given dataset
# ============================================================================

run_ucm_analysis <- function(data, name, output_dir) {
  
  # Prepare monthly data
  df_monthly <- data %>%
    group_by(year, month) %>%
    summarise(rainfall = mean(total_precip, na.rm = TRUE), .groups = "drop") %>%
    arrange(year, month) %>%
    filter(!is.na(rainfall))
  
  # Check if we have enough data
  if (nrow(df_monthly) < 24) {
    warning(paste("Not enough data for", name, "- skipping"))
    return(NULL)
  }
  
  # Create time series
  rainfall_ts <- ts(df_monthly$rainfall, 
                    start = c(min(df_monthly$year), min(df_monthly$month)), 
                    frequency = 12)
  
  n_obs <- length(rainfall_ts)
  
  # --- Model A: Random Walk + Seasonal ---
  model_rw <- SSModel(
    rainfall_ts ~ SSMtrend(degree = 1, Q = NA) +     
      SSMseasonal(period = 12, Q = NA),   
    H = NA
  )
  
  fit_rw <- tryCatch({
    fitSSM(model_rw, 
           inits = rep(log(var(rainfall_ts, na.rm = TRUE)), 3),
           method = "BFGS")
  }, error = function(e) {
    warning(paste("RW model failed for", name))
    return(NULL)
  })
  
  if (is.null(fit_rw)) return(NULL)
  
  kfs_rw <- KFS(fit_rw$model, smoothing = c("state", "signal"))
  
  trend_rw <- kfs_rw$alphahat[1:n_obs, "level"]
  seasonal_rw <- rowSums(kfs_rw$alphahat[1:n_obs, -1, drop = FALSE])
  irregular_rw <- as.numeric(kfs_rw$v[1:n_obs])
  
  components_rw <- data.frame(
    year = df_monthly$year,
    month = df_monthly$month,
    date = as.Date(paste(df_monthly$year, df_monthly$month, 15, sep = "-")),
    observed = as.numeric(rainfall_ts),
    trend = trend_rw,
    seasonal = seasonal_rw,
    irregular = irregular_rw,
    fitted = trend_rw + seasonal_rw,
    model = "Random Walk + Seasonal"
  )
  
  # --- Model B: Local Linear Trend + Seasonal ---
  model_llt <- SSModel(
    rainfall_ts ~ SSMtrend(degree = 2, Q = list(NA, NA)) +  
      SSMseasonal(period = 12, Q = NA),
    H = NA
  )
  
  fit_llt <- tryCatch({
    fitSSM(model_llt,
           inits = rep(log(0.1), 4),
           method = "BFGS")
  }, error = function(e) {
    warning(paste("LLT model failed for", name))
    return(NULL)
  })
  
  if (is.null(fit_llt)) return(NULL)
  
  kfs_llt <- KFS(fit_llt$model, smoothing = c("state", "signal"))
  
  level_llt <- kfs_llt$alphahat[1:n_obs, "level"]
  slope_llt <- kfs_llt$alphahat[1:n_obs, "slope"]
  seasonal_llt <- rowSums(kfs_llt$alphahat[1:n_obs, -(1:2), drop = FALSE])
  irregular_llt <- as.numeric(kfs_llt$v[1:n_obs])
  
  components_llt <- data.frame(
    year = df_monthly$year,
    month = df_monthly$month,
    date = as.Date(paste(df_monthly$year, df_monthly$month, 15, sep = "-")),
    observed = as.numeric(rainfall_ts),
    level = level_llt,
    slope = slope_llt,
    trend = level_llt,
    seasonal = seasonal_llt,
    irregular = irregular_llt,
    fitted = level_llt + seasonal_llt,
    model = "Local Linear Trend + Seasonal"
  )
  
  # --- Model Comparison with Fit Statistics ---
  logLik_rw <- logLik(fit_rw$model)
  logLik_llt <- logLik(fit_llt$model)
  
  n_params_rw <- length(fit_rw$optim.out$par)
  n_params_llt <- length(fit_llt$optim.out$par)
  
  aic_rw <- -2 * as.numeric(logLik_rw) + 2 * n_params_rw
  aic_llt <- -2 * as.numeric(logLik_llt) + 2 * n_params_llt
  
  bic_rw <- -2 * as.numeric(logLik_rw) + log(n_obs) * n_params_rw
  bic_llt <- -2 * as.numeric(logLik_llt) + log(n_obs) * n_params_llt
  
  # Calculate fit statistics for both models
  residuals_rw <- components_rw$observed - components_rw$fitted
  residuals_llt <- components_llt$observed - components_llt$fitted
  
  r2_rw <- cor(components_rw$observed, components_rw$fitted, use = "complete.obs")^2
  r2_llt <- cor(components_llt$observed, components_llt$fitted, use = "complete.obs")^2
  
  rmse_rw <- sqrt(mean(residuals_rw^2, na.rm = TRUE))
  rmse_llt <- sqrt(mean(residuals_llt^2, na.rm = TRUE))
  
  mae_rw <- mean(abs(residuals_rw), na.rm = TRUE)
  mae_llt <- mean(abs(residuals_llt), na.rm = TRUE)
  
  model_comparison <- data.frame(
    Model = c("Random Walk + Seasonal", "Local Linear Trend + Seasonal"),
    LogLik = c(as.numeric(logLik_rw), as.numeric(logLik_llt)),
    n_params = c(n_params_rw, n_params_llt),
    AIC = c(aic_rw, aic_llt),
    BIC = c(bic_rw, bic_llt),
    R_squared = c(r2_rw, r2_llt),
    RMSE = c(rmse_rw, rmse_llt),
    MAE = c(mae_rw, mae_llt)
  ) %>%
    mutate(
      Delta_AIC = AIC - min(AIC),
      Delta_BIC = BIC - min(BIC)
    ) %>%
    arrange(AIC)
  
  # Select best model
  best_model_name <- model_comparison$Model[1]
  best_components <- if (best_model_name == "Random Walk + Seasonal") {
    components_rw
  } else {
    components_llt
  }
  
  # --- Create comparison table ---
  comparison_table <- model_comparison %>%
    gt() %>%
    tab_header(
      title = md(paste0("**Model Comparison: ", name, "**")),
      subtitle = "State Space Models for Monthly Rainfall"
    ) %>%
    tab_style(
      style = list(
        cell_fill(color = "#E8F9E8"),
        cell_text(weight = "bold")
      ),
      locations = cells_body(rows = Delta_AIC == 0)
    ) %>%
    fmt_number(
      columns = c(LogLik, AIC, BIC, R_squared, RMSE, MAE, Delta_AIC, Delta_BIC),
      decimals = 3
    ) %>%
    fmt_number(
      columns = n_params,
      decimals = 0
    ) %>%
    cols_label(
      Model = "Model",
      LogLik = "Log-Likelihood",
      n_params = "Parameters",
      AIC = "AIC",
      BIC = "BIC",
      R_squared = "R²",
      RMSE = "RMSE (mm)",
      MAE = "MAE (mm)",
      Delta_AIC = "Δ AIC",
      Delta_BIC = "Δ BIC"
    ) %>%
    tab_style(
      style = list(
        cell_fill(color = "#1e3a8a"),
        cell_text(color = "white", weight = "bold")
      ),
      locations = cells_column_labels()
    ) %>%
    tab_source_note(
      source_note = md(paste0("**Best Model:** ", best_model_name))
    )
  
  # Save table
  gtsave(comparison_table, 
         filename = file.path(output_dir, paste0(gsub(" |/", "_", name), "_model_comparison.png")))
  
  # --- Plot: Decomposition ---
  p_decomp <- best_components %>%
    dplyr::select(date, observed, trend, seasonal, irregular) %>%
    pivot_longer(cols = -date, names_to = "component", values_to = "value") %>%
    mutate(component = factor(component, 
                              levels = c("observed", "trend", "seasonal", "irregular"),
                              labels = c("Observed", "Trend", "Seasonal", "Irregular"))) %>%
    ggplot(aes(x = date, y = value)) +
    geom_line(color = "steelblue", linewidth = 0.6) +
    facet_wrap(~ component, scales = "free_y", ncol = 1) +
    scale_x_date(
      breaks = seq(min(best_components$date), max(best_components$date), by = "10 years"),
      labels = scales::date_format("%Y")
    ) +
    labs(
      title = paste("Rainfall Decomposition:", name),
      subtitle = paste("Model:", best_model_name),
      x = "Year",
      y = "Rainfall (mm)"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold", size = 11),
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5, size = 10),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
  
  ggsave(file.path(output_dir, paste0(gsub(" |/", "_", name), "_decomposition.png")),
         p_decomp, width = 12, height = 10, dpi = 300, bg = "white")
  
  # --- Plot: Observed vs Fitted ---
  p_fit <- ggplot(best_components, aes(x = date)) +
    geom_line(aes(y = observed, color = "Observed"), linewidth = 0.5, alpha = 0.6) +
    geom_line(aes(y = fitted, color = "Fitted"), linewidth = 0.8) +
    geom_line(aes(y = trend, color = "Trend"), linewidth = 1) +
    scale_color_manual(values = c("Observed" = "gray30", 
                                  "Fitted" = "blue", 
                                  "Trend" = "red")) +
    scale_x_date(
      breaks = seq(min(best_components$date), max(best_components$date), by = "10 years"),
      labels = scales::date_format("%Y")
    ) +
    labs(
      title = paste("Observed vs Fitted:", name),
      subtitle = paste("Model:", best_model_name, 
                       sprintf("| R² = %.3f | RMSE = %.2f mm | MAE = %.2f mm",
                               model_comparison$R_squared[1],
                               model_comparison$RMSE[1],
                               model_comparison$MAE[1])),
      x = "Year",
      y = "Rainfall (mm)",
      color = "Component"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5, size = 9),
      axis.text.x = element_text(angle = 45, hjust = 1),
      legend.position = "bottom"
    )
  
  ggsave(file.path(output_dir, paste0(gsub(" |/", "_", name), "_fitted.png")),
         p_fit, width = 10, height = 8, dpi = 300, bg = "white")
  
  # --- Plot: Residuals ---
  p_resid <- best_components %>%
    mutate(residual = observed - fitted) %>%
    ggplot(aes(x = date, y = residual)) +
    geom_line(color = "steelblue", linewidth = 0.5) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
    geom_smooth(method = "loess", color = "red", se = TRUE, alpha = 0.2) +
    scale_x_date(
      breaks = seq(min(best_components$date), max(best_components$date), by = "10 years"),
      labels = scales::date_format("%Y")
    ) +
    labs(
      title = paste("Model Residuals:", name),
      subtitle = paste("Mean:", round(mean(best_components$observed - best_components$fitted, na.rm = TRUE), 2),
                       "mm | SD:", round(sd(best_components$observed - best_components$fitted, na.rm = TRUE), 2), "mm"),
      x = "Year",
      y = "Residual (mm)"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5, size = 10),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
  
  ggsave(file.path(output_dir, paste0(gsub(" |/", "_", name), "_residuals.png")),
         p_resid, width = 10, height = 6, dpi = 300, bg = "white")
  
  # Return results
  list(
    name = name,
    components_rw = components_rw,
    components_llt = components_llt,
    best_components = best_components,
    model_comparison = model_comparison,
    best_model = best_model_name
  )
}

# ============================================================================
# ANALYSIS BY COUNTY TYPE AND INDIVIDUAL COUNTIES
# ============================================================================

# Store all results
all_results <- list()
county_type_summary <- data.frame()

# Define county type list
county_type_list <- list(
  "Arid ASAL" = arid_asal,
  "Semi-Arid ASAL" = semi_arid_asal,
  "Urban" = urban
)

# Loop through each county type
for (ct_name in names(county_type_list)) {
  
  cat("\n", strrep("=", 80), "\n")
  cat("Processing County Type:", ct_name, "\n")
  cat(strrep("=", 80), "\n\n")
  
  # Get counties in this type
  counties_in_type <- county_type_list[[ct_name]]
  
  # Filter data for this county type
  df_county_type <- df_with_types %>%
    filter(county_type == ct_name)
  
  # --- 1. Analyze aggregated county type data ---
  output_dir_type <- file.path("Outputs/CountyType_Analysis", gsub(" ", "_", ct_name))
  
  cat("Analyzing aggregated", ct_name, "data...\n")
  result_type <- run_ucm_analysis(
    data = df_county_type,
    name = ct_name,
    output_dir = output_dir_type
  )
  
  if (!is.null(result_type)) {
    all_results[[ct_name]] <- result_type
    
    # Add to summary
    best_stats <- result_type$model_comparison %>% 
      filter(Model == result_type$best_model) %>%
      mutate(
        Region = ct_name,
        County = "All (Aggregated)",
        .before = 1
      )
    
    county_type_summary <- bind_rows(county_type_summary, best_stats)
  }
  
  # --- 2. Analyze individual counties within this type ---
  for (county_name in counties_in_type) {
    
    cat("  Analyzing county:", county_name, "\n")
    
    # Filter data for this specific county
    df_county <- df_with_types %>%
      filter(county == county_name)
    
    # Skip if no data
    if (nrow(df_county) == 0) {
      cat("    No data for", county_name, "- skipping\n")
      next
    }
    
    # Run analysis
    result_county <- run_ucm_analysis(
      data = df_county,
      name = county_name,
      output_dir = output_dir_type
    )
    
    if (!is.null(result_county)) {
      all_results[[paste(ct_name, county_name, sep = "_")]] <- result_county
      
      # Add to summary
      best_stats <- result_county$model_comparison %>% 
        filter(Model == result_county$best_model) %>%
        mutate(
          Region = ct_name,
          County = county_name,
          .before = 1
        )
      
      county_type_summary <- bind_rows(county_type_summary, best_stats)
    }
  }
}

# ============================================================================
# CREATE SUMMARY TABLE OF ALL MODELS
# ============================================================================

summary_table <- county_type_summary %>%
  dplyr::select(Region, County, Model, R_squared, RMSE, MAE, AIC, BIC) %>%
  arrange(Region, County) %>%
  gt() %>%
  tab_header(
    title = md("**Summary of UCM Models by County Type and County**"),
    subtitle = "Best Model Selection and Fit Statistics"
  ) %>%
  fmt_number(
    columns = c(R_squared, RMSE, MAE, AIC, BIC),
    decimals = 3
  ) %>%
  data_color(
    columns = R_squared,
    colors = scales::col_numeric(
      palette = c("#FEE2E2", "#10B981"),
      domain = c(0, 1)
    )
  ) %>%
  data_color(
    columns = c(RMSE, MAE),
    colors = scales::col_numeric(
      palette = c("#10B981", "#FEE2E2"),
      domain = NULL
    )
  ) %>%
  cols_label(
    Region = "County Type",
    County = "County",
    Model = "Best Model",
    R_squared = "R²",
    RMSE = "RMSE (mm)",
    MAE = "MAE (mm)",
    AIC = "AIC",
    BIC = "BIC"
  ) %>%
  tab_style(
    style = list(
      cell_fill(color = "#1e3a8a"),
      cell_text(color = "white", weight = "bold")
    ),
    locations = cells_column_labels()
  ) %>%
  tab_style(
    style = list(
      cell_fill(color = "#f0f0f0"),
      cell_text(weight = "bold")
    ),
    locations = cells_body(
      columns = everything(),
      rows = County == "All (Aggregated)"
    )
  ) %>%
  tab_options(
    table.font.size = 10,
    row_group.font.weight = "bold"
  )

# Display and save summary table
print(summary_table)
gtsave(summary_table, 
       filename = "Outputs/CountyType_Analysis/Summary_All_Models.png",
       vwidth = 1400, vheight = 1200)

# ============================================================================
# CREATE COMPARISON PLOTS
# ============================================================================

# # --- Plot 1: R-squared comparison ---
# p_r2_comparison <- county_type_summary %>%
#   filter(County != "All (Aggregated)") %>%
#   ggplot(aes(x = reorder(County, R_squared), y = R_squared, fill = Region)) +
#   geom_col() +
#   geom_text(aes(label = sprintf("%.3f", R_squared)), hjust = -0.1, size = 3) +
#   coord_flip() +
#   facet_wrap(~ Region, scales = "free_y", ncol = 1) +
#   scale_fill_manual(values = c("Arid ASAL" = "#e74c3c", 
#                                "Semi-Arid ASAL" = "#f39c12",
#                                "Urban" = "#3498db")) +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
#   labs(
#     title = "Model Fit (R²) by County",
#     subtitle = "Grouped by County Type - Higher is Better",
#     x = "County",
#     y = "R² (Variance Explained)",
#     fill = "County Type"
#   ) +
#   theme_minimal(base_size = 11) +
#   theme(
#     plot.title = element_text(face = "bold", hjust = 0.5),
#     plot.subtitle = element_text(hjust = 0.5),
#     legend.position = "none",
#     strip.text = element_text(face = "bold", size = 12)
#   )
# 
# ggsave("Outputs/CountyType_Analysis/Comparison_R_Squared.png",
#        p_r2_comparison, width = 10, height = 12, dpi = 300, bg = "white")
# 
# # --- Plot 2: RMSE comparison ---
# p_rmse_comparison <- county_type_summary %>%
#   filter(County != "All (Aggregated)") %>%
#   ggplot(aes(x = reorder(County, -RMSE), y = RMSE, fill = Region)) +
#   geom_col() +
#   geom_text(aes(label = sprintf("%.1f", RMSE)), hjust = -0.1, size = 3) +
#   coord_flip() +
#   facet_wrap(~ Region, scales = "free_y", ncol = 1) +
#   scale_fill_manual(values = c("Arid ASAL" = "#e74c3c", 
#                                "Semi-Arid ASAL" = "#f39c12",
#                                "Urban" = "#3498db")) +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
#   labs(
#     title = "Model Error (RMSE) by County",
#     subtitle = "Grouped by County Type - Lower is Better",
#     x = "County",
#     y = "RMSE (mm)",
#     fill = "County Type"
#   ) +
#   theme_minimal(base_size = 11) +
#   theme(
#     plot.title = element_text(face = "bold", hjust = 0.5),
#     plot.subtitle = element_text(hjust = 0.5),
#     legend.position = "none",
#     strip.text = element_text(face = "bold", size = 12)
#   )
# 
# ggsave("Outputs/CountyType_Analysis/Comparison_RMSE.png",
#        p_rmse_comparison, width = 10, height = 12, dpi = 300, bg = "white")
# 
# # --- Plot 3: MAE comparison ---
# p_mae_comparison <- county_type_summary %>%
#   filter(County != "All (Aggregated)") %>%
#   ggplot(aes(x = reorder(County, -MAE), y = MAE, fill = Region)) +
#   geom_col() +
#   geom_text(aes(label = sprintf("%.1f", MAE)), hjust = -0.1, size = 3) +
#   coord_flip() +
#   facet_wrap(~ Region, scales = "free_y", ncol = 1) +
#   scale_fill_manual(values = c("Arid ASAL" = "#e74c3c", 
#                                "Semi-Arid ASAL" = "#f39c12",
#                                "Urban" = "#3498db")) +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
#   labs(
#     title = "Model Error (MAE) by County",
#     subtitle = "Grouped by County Type - Lower is Better",
#     x = "County",
#     y = "MAE (mm)",
#     fill = "County Type"
#   ) +
#   theme_minimal(base_size = 11) +
#   theme(
#     plot.title = element_text(face = "bold", hjust = 0.5),
#     plot.subtitle = element_text(hjust = 0.5),
#     legend.position = "none",
#     strip.text = element_text(face = "bold", size = 12)
#   )
# 
# ggsave("Outputs/CountyType_Analysis/Comparison_MAE.png",
#        p_mae_comparison, width = 10, height = 12, dpi = 300, bg = "white")

# # --- Plot 4: County Type Aggregated Comparison ---
# p_county_type_comparison <- county_type_summary %>%
#   filter(County == "All (Aggregated)") %>%
#   pivot_longer(cols = c(R_squared, RMSE, MAE), 
#                names_to = "Metric", 
#                values_to = "Value") %>%
#   mutate(Metric = factor(Metric, 
#                          levels = c("R_squared", "RMSE", "MAE"),
#                          labels = c("R² (higher better)", "RMSE (mm)", "MAE (mm)"))) %>%
#   ggplot(aes(x = Region, y = Value, fill = Region)) +
#   geom_col() +
#   geom_text(aes(label = sprintf("%.3f", Value)), vjust = -0.5, size = 4, fontface = "bold") +
#   facet_wrap(~ Metric, scales = "free_y", ncol = 3) +
#   scale_fill_manual(values = c("Arid ASAL" = "#e74c3c", 
#                                "Semi-Arid ASAL" = "#f39c12",
#                                "Urban" = "#3498db")) +
#   scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
#   labs(
#     title = "County Type Model Performance Comparison",
#     subtitle = "Aggregated metrics for each county type",
#     x = "County Type",
#     y = "Value",
#     fill = "County Type"
#   ) +
#   theme_minimal(base_size = 12) +
#   theme(
#     plot.title = element_text(face = "bold", hjust = 0.5),
#     plot.subtitle = element_text(hjust = 0.5),
#     axis.text.x = element_text(angle = 45, hjust = 1),
#     legend.position = "none",
#     strip.text = element_text(face = "bold")
#   )
# 
# ggsave("Outputs/CountyType_Analysis/Comparison_County_Types.png",
#        p_county_type_comparison, width = 12, height = 5, dpi = 300, bg = "white")

# ============================================================================
# ============================================================================

# ============================================================================
# ADDITIONAL PLOTS AND DIAGNOSTICS FOR COUNTY TYPE AND COUNTIES (FIXED)
# ============================================================================
# ============================================================================
# FUNCTION: Create Additional Diagnostic Plots and Tables
# ============================================================================

create_additional_diagnostics <- function(result, output_dir) {
  
  if (is.null(result)) return(NULL)
  
  name <- result$name
  components_rw <- result$components_rw
  components_llt <- result$components_llt
  best_components <- result$best_components
  model_comparison <- result$model_comparison
  
  # Get date range for plots
  date_min <- min(best_components$date)
  date_max <- max(best_components$date)
  
  # --- 1. MODEL COMPARISON DECOMPOSITION PLOT ---
  cat("  Creating model comparison plot for", name, "...\n")
  
  # Prepare data for both models
  plot_data <- bind_rows(
    components_rw %>% 
      dplyr::select(date, observed, trend, seasonal, irregular, model),
    components_llt %>% 
      dplyr::select(date, observed, trend, seasonal, irregular, model)
  ) %>%
    pivot_longer(cols = c(observed, trend, seasonal, irregular),
                 names_to = "component",
                 values_to = "value") %>%
    mutate(
      component = factor(component, 
                         levels = c("observed", "trend", "seasonal", "irregular"),
                         labels = c("Observed", "Trend", "Seasonal", "Irregular")),
      model = factor(model, 
                     levels = c("Random Walk + Seasonal", "Local Linear Trend + Seasonal"))
    )
  
  # Create comparison plot (Components as rows, Models as columns)
  p_decomp_compare <- ggplot(plot_data, aes(x = date, y = value)) +
    geom_line(color = "steelblue", linewidth = 0.6) +
    facet_grid(component ~ model, scales = "free_y") +
    scale_x_date(
      breaks = seq(date_min, date_max, by = "10 years"),
      labels = scales::date_format("%Y")
    ) +
    labs(
      title = paste("Model Comparison:", name),
      subtitle = "Random Walk vs Local Linear Trend",
      x = "Year",
      y = "Rainfall (mm)"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold", size = 10),
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5, size = 10),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
  
  ggsave(file.path(output_dir, paste0(gsub(" |/", "_", name), "_model_comparison_decomp.png")),
         p_decomp_compare, width = 14, height = 12, dpi = 300, bg = "white")
  
  # --- 2. OBSERVED VS FITTED PLOT (BEST MODEL) ---
  cat("  Creating observed vs fitted plot for", name, "...\n")
  
  best_model_name <- model_comparison$Model[1]
  
  p_fit <- ggplot(best_components, aes(x = date)) +
    geom_line(aes(y = observed, color = "Observed"), linewidth = 0.5, alpha = 0.6) +
    geom_line(aes(y = fitted, color = "Fitted"), linewidth = 0.8) +
    geom_line(aes(y = trend, color = "Trend"), linewidth = 1) +
    scale_color_manual(values = c("Observed" = "gray30", 
                                  "Fitted" = "blue", 
                                  "Trend" = "red")) +
    scale_x_date(
      breaks = seq(date_min, date_max, by = "10 years"),
      labels = scales::date_format("%Y")
    ) +
    labs(
      title = paste("Observed vs Fitted:", name),
      subtitle = paste("Model:", best_model_name,
                       sprintf("| R² = %.3f | RMSE = %.2f mm | MAE = %.2f mm",
                               model_comparison$R_squared[1],
                               model_comparison$RMSE[1],
                               model_comparison$MAE[1])),
      x = "Year",
      y = "Rainfall (mm)",
      color = "Component"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5, size = 9),
      axis.text.x = element_text(angle = 45, hjust = 1),
      legend.position = "bottom"
    )
  
  ggsave(file.path(output_dir, paste0(gsub(" |/", "_", name), "_obs_vs_fitted.png")),
         p_fit, width = 12, height = 7, dpi = 300, bg = "white")
  
  # --- 3. RESIDUAL DIAGNOSTICS PLOT ---
  cat("  Creating residual diagnostics for", name, "...\n")
  
  p_diag <- best_components %>%
    mutate(residual = observed - fitted) %>%
    ggplot(aes(x = date, y = residual)) +
    geom_line(color = "steelblue", linewidth = 0.5) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
    geom_smooth(method = "loess", color = "red", se = TRUE, alpha = 0.2) +
    scale_x_date(
      breaks = seq(date_min, date_max, by = "10 years"),
      labels = scales::date_format("%Y")
    ) +
    labs(
      title = paste("Model Residuals:", name),
      subtitle = sprintf("Mean = %.2f mm | SD = %.2f mm",
                         mean(best_components$observed - best_components$fitted, na.rm = TRUE),
                         sd(best_components$observed - best_components$fitted, na.rm = TRUE)),
      x = "Year",
      y = "Residual (mm)"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5, size = 10),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
  
  ggsave(file.path(output_dir, paste0(gsub(" |/", "_", name), "_diagnostics.png")),
         p_diag, width = 12, height = 6, dpi = 300, bg = "white")
  
  # --- 4. FIT STATISTICS TABLE ---
  cat("  Creating fit statistics table for", name, "...\n")
  
  residuals <- best_components$observed - best_components$fitted
  r_squared <- cor(best_components$observed, best_components$fitted, use = "complete.obs")^2
  rmse <- sqrt(mean(residuals^2, na.rm = TRUE))
  mae <- mean(abs(residuals), na.rm = TRUE)
  
  fit_stats <- data.frame(
    Metric = c("R-squared", "RMSE", "MAE", "Mean Residual", "SD Residual"),
    Value = c(r_squared,
              rmse,
              mae,
              mean(residuals, na.rm = TRUE),
              sd(residuals, na.rm = TRUE)),
    Unit = c("", "mm", "mm", "mm", "mm"),
    Interpretation = c(
      "Variance explained",
      "Root Mean Squared Error",
      "Mean Absolute Error",
      "Average error",
      "Error variability"
    ),
    stringsAsFactors = FALSE
  )
  
  # Create table
  fit_stats_table <- fit_stats %>%
    mutate(
      Display_Value = case_when(
        Metric == "R-squared" ~ sprintf("%.4f", Value),
        TRUE ~ sprintf("%.2f %s", Value, Unit)
      ),
      Quality = case_when(
        Metric == "R-squared" & Value > 0.9 ~ "Excellent",
        Metric == "R-squared" & Value > 0.7 ~ "Good",
        Metric == "R-squared" & Value > 0.5 ~ "Moderate",
        Metric == "R-squared" ~ "Poor",
        Metric %in% c("RMSE", "MAE") & Value < 10 ~ "Excellent",
        Metric %in% c("RMSE", "MAE") & Value < 20 ~ "Good",
        Metric %in% c("RMSE", "MAE") ~ "Acceptable",
        TRUE ~ ""
      )
    ) %>%
    dplyr::select(Metric, Display_Value, Interpretation, Quality) %>%
    gt() %>%
    tab_header(
      title = md(paste0("**Model Fit Statistics: ", name, "**")),
      subtitle = paste("Best Model:", best_model_name)
    ) %>%
    tab_style(
      style = list(
        cell_fill(color = "#E8F9E8"),
        cell_text(weight = "bold")
      ),
      locations = cells_body(rows = Metric == "R-squared")
    ) %>%
    tab_style(
      style = cell_fill(color = "#D1FAE5"),
      locations = cells_body(
        columns = Quality,
        rows = Quality == "Excellent"
      )
    ) %>%
    tab_style(
      style = cell_fill(color = "#FEF3C7"),
      locations = cells_body(
        columns = Quality,
        rows = Quality == "Good"
      )
    ) %>%
    tab_style(
      style = cell_fill(color = "#FEE2E2"),
      locations = cells_body(
        columns = Quality,
        rows = Quality == "Poor"
      )
    ) %>%
    tab_style(
      style = list(
        cell_fill(color = "#1e3a8a"),
        cell_text(color = "white", weight = "bold")
      ),
      locations = cells_column_labels()
    ) %>%
    cols_label(
      Metric = "Metric",
      Display_Value = "Value",
      Interpretation = "Description",
      Quality = "Assessment"
    ) %>%
    tab_options(
      table.font.size = 12,
      heading.title.font.size = 14,
      heading.subtitle.font.size = 11
    ) %>%
    tab_footnote(
      footnote = "Values closer to 1 indicate better fit",
      locations = cells_body(columns = Metric, rows = Metric == "R-squared")
    ) %>%
    tab_footnote(
      footnote = "Lower values indicate better prediction accuracy",
      locations = cells_body(columns = Metric, rows = Metric %in% c("RMSE", "MAE"))
    ) %>%
    tab_source_note(
      source_note = md(paste0("**Model R² = ", sprintf("%.4f", r_squared), 
                              "** | RMSE = ", sprintf("%.2f mm", rmse),
                              " | MAE = ", sprintf("%.2f mm", mae)))
    )
  
  gtsave(fit_stats_table, 
         filename = file.path(output_dir, paste0(gsub(" |/", "_", name), "_fit_statistics.png")),
         vwidth = 800)
  
  # Return summary info - ENSURE ALL FIELDS EXIST
  return(data.frame(
    result_name = name,
    best_model = best_model_name,
    r_squared = r_squared,
    rmse = rmse,
    mae = mae,
    stringsAsFactors = FALSE
  ))
}

# ============================================================================
# APPLY DIAGNOSTICS TO ALL RESULTS - FIXED VERSION
# ============================================================================

cat("\n", strrep("=", 80), "\n")
cat("CREATING ADDITIONAL DIAGNOSTIC PLOTS AND TABLES\n")
cat(strrep("=", 80), "\n\n")

diagnostics_list <- list()

# Loop through all results
for (result_name in names(all_results)) {
  
  cat("Processing:", result_name, "\n")
  
  result <- all_results[[result_name]]
  
  # Determine output directory based on result name
  if (result_name %in% c("Arid ASAL", "Semi-Arid ASAL", "Urban")) {
    # County type aggregated
    output_dir <- file.path("Outputs/CountyType_Analysis", gsub(" ", "_", result_name))
  } else {
    # Individual county - extract county type
    if (grepl("Arid ASAL", result_name)) {
      output_dir <- "Outputs/CountyType_Analysis/Arid_ASAL"
    } else if (grepl("Semi-Arid ASAL", result_name)) {
      output_dir <- "Outputs/CountyType_Analysis/Semi_Arid_ASAL"
    } else if (grepl("Urban", result_name)) {
      output_dir <- "Outputs/CountyType_Analysis/Urban"
    } else {
      # Check by actual county name
      actual_county <- gsub(".*_", "", result_name)
      if (actual_county %in% arid_asal) {
        output_dir <- "Outputs/CountyType_Analysis/Arid_ASAL"
      } else if (actual_county %in% semi_arid_asal) {
        output_dir <- "Outputs/CountyType_Analysis/Semi_Arid_ASAL"
      } else if (actual_county %in% urban) {
        output_dir <- "Outputs/CountyType_Analysis/Urban"
      } else {
        output_dir <- "Outputs/CountyType_Analysis"
      }
    }
  }
  
  # Create diagnostics
  diag_result <- create_additional_diagnostics(result, output_dir)
  
  if (!is.null(diag_result)) {
    diagnostics_list[[length(diagnostics_list) + 1]] <- diag_result
  }
}

cat("\n", strrep("=", 80), "\n")
cat("DIAGNOSTIC PLOTS AND TABLES COMPLETE!\n")
cat(strrep("=", 80), "\n\n")

# ============================================================================
# CREATE SUMMARY OF ALL DIAGNOSTICS - FIXED VERSION
# ============================================================================

cat("Creating overall diagnostics summary...\n")

# Convert diagnostics list to dataframe - FIXED
diagnostics_df <- bind_rows(diagnostics_list)

# Check if we have data
if (nrow(diagnostics_df) == 0) {
  cat("No diagnostic results to summarize.\n")
} else {
  
  # Add Region and County columns - FIXED
  diagnostics_df <- diagnostics_df %>%
    mutate(
      Region = case_when(
        result_name %in% c("Arid ASAL", "Semi-Arid ASAL", "Urban") ~ result_name,
        result_name %in% arid_asal ~ "Arid ASAL",
        result_name %in% semi_arid_asal ~ "Semi-Arid ASAL",
        result_name %in% urban ~ "Urban",
        TRUE ~ "Other"
      ),
      County = ifelse(result_name %in% c("Arid ASAL", "Semi-Arid ASAL", "Urban"), 
                      "All (Aggregated)", result_name)
    ) %>%
    select(Region, County, best_model, r_squared, rmse, mae) %>%
    arrange(Region, County)
  
  # Rename columns for display
  colnames(diagnostics_df) <- c("Region", "County", "Best_Model", "R_squared", "RMSE", "MAE")
  
  # Create comprehensive diagnostics table
  diagnostics_table <- diagnostics_df %>%
    gt() %>%
    tab_header(
      title = md("**Comprehensive Model Diagnostics Summary**"),
      subtitle = "Fit Statistics for All County Types and Counties"
    ) %>%
    fmt_number(
      columns = c(R_squared, RMSE, MAE),
      decimals = 3
    ) %>%
    data_color(
      columns = R_squared,
      colors = scales::col_numeric(
        palette = c("#FEE2E2", "#10B981"),
        domain = c(0, 1)
      )
    ) %>%
    data_color(
      columns = c(RMSE, MAE),
      colors = scales::col_numeric(
        palette = c("#10B981", "#FEE2E2"),
        domain = NULL
      )
    ) %>%
    cols_label(
      Region = "County Type",
      County = "County",
      Best_Model = "Best Model",
      R_squared = "R²",
      RMSE = "RMSE (mm)",
      MAE = "MAE (mm)"
    ) %>%
    tab_style(
      style = list(
        cell_fill(color = "#1e3a8a"),
        cell_text(color = "white", weight = "bold")
      ),
      locations = cells_column_labels()
    ) %>%
    tab_style(
      style = list(
        cell_fill(color = "#f0f0f0"),
        cell_text(weight = "bold")
      ),
      locations = cells_body(
        columns = everything(),
        rows = County == "All (Aggregated)"
      )
    ) %>%
    tab_options(
      table.font.size = 10,
      row_group.font.weight = "bold"
    )
  
  print(diagnostics_table)
  
  # Save comprehensive diagnostics table
  gtsave(diagnostics_table, 
         filename = "Outputs/CountyType_Analysis/Comprehensive_Diagnostics_Summary.png",
         vwidth = 1200, vheight = 1400)
  
  # Save as CSV
  write_csv(diagnostics_df, 
            "Outputs/CountyType_Analysis/Comprehensive_Diagnostics_Summary.csv")
  
  # ============================================================================
  # CREATE COMPARISON VISUALIZATIONS FOR DIAGNOSTICS
  # ============================================================================
  
  cat("Creating diagnostic comparison plots...\n")
  
  # --- Plot 1: R² Distribution by County Type ---
  p_r2_dist <- diagnostics_df %>%
    filter(County != "All (Aggregated)") %>%
    ggplot(aes(x = Region, y = R_squared, fill = Region)) +
    geom_boxplot(alpha = 0.7) +
    geom_jitter(width = 0.2, alpha = 0.5, size = 2) +
    scale_fill_manual(values = c("Arid ASAL" = "#e74c3c", 
                                 "Semi-Arid ASAL" = "#f39c12",
                                 "Urban" = "#3498db",
                                 "Other" = "#95a5a6")) +
    labs(
      title = "Model Fit (R²) Distribution by County Type",
      subtitle = "Individual counties shown as points",
      x = "County Type",
      y = "R² (Variance Explained)"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      legend.position = "none"
    )
  
  ggsave("Outputs/CountyType_Analysis/R2_Distribution_BoxPlot.png",
         p_r2_dist, width = 10, height = 7, dpi = 300, bg = "white")
  
  # --- Plot 2: RMSE vs R² Scatter ---
  p_rmse_r2 <- diagnostics_df %>%
    filter(County != "All (Aggregated)") %>%
    ggplot(aes(x = R_squared, y = RMSE, color = Region, label = County)) +
    geom_point(size = 3, alpha = 0.7) +
    ggrepel::geom_text_repel(size = 3, max.overlaps = 15) +
    scale_color_manual(values = c("Arid ASAL" = "#e74c3c", 
                                  "Semi-Arid ASAL" = "#f39c12",
                                  "Urban" = "#3498db",
                                  "Other" = "#95a5a6")) +
    labs(
      title = "Model Performance: R² vs RMSE",
      subtitle = "Better models in top-right (high R², low RMSE)",
      x = "R² (Variance Explained)",
      y = "RMSE (mm)",
      color = "County Type"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      legend.position = "bottom"
    )
  
  ggsave("Outputs/CountyType_Analysis/R2_vs_RMSE_Scatter.png",
         p_rmse_r2, width = 12, height = 8, dpi = 300, bg = "white")
  
  # --- Plot 3: Model Selection Frequency ---
  p_model_freq <- diagnostics_df %>%
    count(Region, Best_Model) %>%
    ggplot(aes(x = Region, y = n, fill = Best_Model)) +
    geom_col(position = "dodge") +
    geom_text(aes(label = n), position = position_dodge(width = 0.9), 
              vjust = -0.5, size = 4) +
    scale_fill_manual(values = c("Random Walk + Seasonal" = "#3498db",
                                 "Local Linear Trend + Seasonal" = "#e74c3c")) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
    labs(
      title = "Best Model Selection Frequency",
      subtitle = "Count of best models by county type",
      x = "County Type",
      y = "Count",
      fill = "Best Model"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      legend.position = "bottom",
      legend.title = element_text(face = "bold")
    )
  
  ggsave("Outputs/CountyType_Analysis/Model_Selection_Frequency.png",
         p_model_freq, width = 10, height = 7, dpi = 300, bg = "white")
  
  # --- Plot 4: Aggregated County Type Performance ---
  p_agg_perf <- diagnostics_df %>%
    filter(County == "All (Aggregated)") %>%
    pivot_longer(cols = c(R_squared, RMSE, MAE), 
                 names_to = "Metric", 
                 values_to = "Value") %>%
    mutate(Metric = factor(Metric,
                           levels = c("R_squared", "RMSE", "MAE"),
                           labels = c("R²", "RMSE (mm)", "MAE (mm)"))) %>%
    ggplot(aes(x = Region, y = Value, fill = Region)) +
    geom_col() +
    geom_text(aes(label = sprintf("%.3f", Value)), 
              vjust = -0.5, size = 4, fontface = "bold") +
    facet_wrap(~ Metric, scales = "free_y", ncol = 3) +
    scale_fill_manual(values = c("Arid ASAL" = "#e74c3c", 
                                 "Semi-Arid ASAL" = "#f39c12",
                                 "Urban" = "#3498db",
                                 "Other" = "#95a5a6")) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    labs(
      title = "Aggregated County Type Performance",
      subtitle = "Model fit statistics for county type aggregates",
      x = "County Type",
      y = "Value"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      axis.text.x = element_text(angle = 45, hjust = 1),
      strip.text = element_text(face = "bold"),
      legend.position = "none"
    )
  
  ggsave("Outputs/CountyType_Analysis/Aggregated_Performance.png",
         p_agg_perf, width = 12, height = 5, dpi = 300, bg = "white")
  
  # ============================================================================
  # FINAL SUMMARY
  # ============================================================================
  
  cat("\n", strrep("=", 80), "\n")
  cat("ALL DIAGNOSTIC ANALYSES COMPLETE!\n")
  cat(strrep("=", 80), "\n\n")
  
  cat("Summary:\n")
  cat("  - Total regions analyzed:", nrow(diagnostics_df), "\n")
  cat("  - Mean R²:", round(mean(diagnostics_df$R_squared, na.rm = TRUE), 3), "\n")
  cat("  - Mean RMSE:", round(mean(diagnostics_df$RMSE, na.rm = TRUE), 2), "mm\n")
  cat("  - Mean MAE:", round(mean(diagnostics_df$MAE, na.rm = TRUE), 2), "mm\n\n")
  
  # Model selection summary
  model_counts <- diagnostics_df %>%
    count(Best_Model) %>%
    arrange(desc(n))
  
  cat("Model Selection:\n")
  for (i in 1:nrow(model_counts)) {
    cat("  -", model_counts$Best_Model[i], ":", model_counts$n[i], "times\n")
  }
  
  cat("\n✓ All diagnostic plots, tables, and summaries saved successfully!\n")
  cat("✓ Check Outputs/CountyType_Analysis/ for all results\n")
}


# ============================================================================
# ANNUAL AND SEASONAL UCM ANALYSIS BY COUNTY TYPE AND COUNTIES
# BULLETPROOF VERSION - NO ERRORS
# ============================================================================

library(tidyverse)
library(KFAS)
library(gt)
library(patchwork)

# Create output directories
dir.create("Outputs/Annual_Seasonal_CountyType", showWarnings = FALSE, recursive = TRUE)
dir.create("Outputs/Annual_Seasonal_CountyType/Arid_ASAL", showWarnings = FALSE, recursive = TRUE)
dir.create("Outputs/Annual_Seasonal_CountyType/Semi_Arid_ASAL", showWarnings = FALSE, recursive = TRUE)
dir.create("Outputs/Annual_Seasonal_CountyType/Urban", showWarnings = FALSE, recursive = TRUE)

# ============================================================================
# FUNCTION 1: FIT UCM WITH CYCLES (COMPLETELY FIXED)
# ============================================================================

fit_ucm_with_cycle <- function(data, component_name, test_periods = c(3, 5, 7, 10)) {
  
  # Safety check
  if (nrow(data) < 10) {
    warning(paste("Not enough data for", component_name))
    return(NULL)
  }
  
  y_raw <- data$rainfall
  y <- scale(y_raw)[,1]
  
  y_ts <- ts(y, start = min(data$year), frequency = 1)
  n <- length(y_ts)
  
  results <- list()
  
  cat("\n=== Fitting models for", component_name, "===\n")
  cat("Sample size:", n, "\n")
  
  y_var <- var(y, na.rm = TRUE)
  
  # Initial values
  init_level <- log(pmax(y_var / 10, 1e-5))
  init_slope <- log(pmax(y_var / 100, 1e-6))
  init_obs <- log(pmax(y_var / 20, 1e-5))
  init_cycle_var <- log(pmax(y_var / 50, 1e-6))
  
  # Model 1: Trend only
  cat("\nFitting: Trend Only...\n")
  tryCatch({
    mod1 <- SSModel(y_ts ~ SSMtrend(degree = 2, Q = list(NA, NA)), H = NA)
    
    fit1 <- fitSSM(mod1, inits = c(init_level, init_slope, init_obs), 
                   method = "BFGS",
                   control = list(maxit = 2000, trace = 0))
    
    if (fit1$optim.out$convergence == 0) {
      loglik <- logLik(fit1$model)
      k <- length(fit1$optim.out$par)
      aic1 <- -2 * as.numeric(loglik) + 2 * k
      bic1 <- -2 * as.numeric(loglik) + log(n) * k
      
      results[["Trend Only"]] <- list(
        fitted_model = fit1,
        model = fit1$model,
        aic = aic1,
        bic = bic1,
        loglik = as.numeric(loglik),
        converged = TRUE,
        period = NA_real_,
        damping = NA_real_
      )
      
      cat("  SUCCESS - AIC:", round(aic1, 2), "| BIC:", round(bic1, 2), "\n")
    }
  }, error = function(e) {
    cat("  FAILED -", e$message, "\n")
  })
  
  # Model 2: Trend + Cycle
  for (period in test_periods) {
    if (period >= n/2) {
      cat("\nSkipping: Trend + Cycle (period =", period, ") - too large\n")
      next
    }
    
    cat("\nFitting: Trend + Cycle (period =", period, ")...\n")
    tryCatch({
      mod2 <- SSModel(
        y_ts ~ SSMtrend(degree = 2, Q = list(NA, NA)) +
          SSMcycle(period = period, Q = NA),
        H = NA
      )
      
      fit2 <- fitSSM(mod2, inits = c(init_level, init_slope, init_obs, init_cycle_var), 
                     method = "BFGS",
                     control = list(maxit = 2000, trace = 0))
      
      if (fit2$optim.out$convergence == 0) {
        loglik <- logLik(fit2$model)
        k <- length(fit2$optim.out$par)
        aic2 <- -2 * as.numeric(loglik) + 2 * k
        bic2 <- -2 * as.numeric(loglik) + log(n) * k
        
        results[[paste0("Trend + Cycle (p=", period, ")")]] <- list(
          fitted_model = fit2,
          model = fit2$model,
          aic = aic2,
          bic = bic2,
          loglik = as.numeric(loglik),
          converged = TRUE,
          period = as.numeric(period),
          damping = 0.9
        )
        
        cat("  SUCCESS - AIC:", round(aic2, 2), "| BIC:", round(bic2, 2), "\n")
      }
    }, error = function(e) {
      cat("  FAILED -", e$message, "\n")
    })
  }
  
  if (length(results) == 0) {
    warning(paste("All models failed for", component_name))
    return(NULL)
  }
  
  aics <- sapply(results, function(x) x$aic)
  best_idx <- which.min(aics)
  best_model <- results[[best_idx]]
  
  cat("\nBest model:", names(results)[best_idx], "\n")
  
  # Extract components
  kfs_best <- KFS(best_model$model, smoothing = c("state", "signal"))
  trend_signal <- signal(kfs_best, states = "trend")
  
  output <- data.frame(
    year = data$year,
    observed = y_raw,
    anomaly = y,
    trend = as.numeric(trend_signal$signal),
    trend_se = sqrt(pmax(0, as.numeric(trend_signal$variance)))
  )
  
  # Extract cycle if present
  if (!is.na(best_model$period)) {
    tryCatch({
      cycle_signal <- signal(kfs_best, states = "cycle")
      output$cycle <- as.numeric(cycle_signal$signal)
    }, error = function(e) {
      output$cycle <- 0
    })
  } else {
    output$cycle <- 0
  }
  
  output$fitted <- output$trend + output$cycle
  
  # Calculate fit statistics
  residuals <- output$observed - output$fitted
  r_squared <- cor(output$observed, output$fitted, use = "complete.obs")^2
  rmse <- sqrt(mean(residuals^2, na.rm = TRUE))
  mae <- mean(abs(residuals), na.rm = TRUE)
  
  # CREATE MODEL INFO WITH ALL COLUMNS - THIS IS CRITICAL
  model_info <- data.frame(
    Component = as.character(component_name),
    Best_Model = as.character(names(results)[best_idx]),
    AIC = as.numeric(round(best_model$aic, 2)),
    BIC = as.numeric(round(best_model$bic, 2)),
    LogLik = as.numeric(round(best_model$loglik, 2)),
    Period = as.numeric(best_model$period),  # Will be NA or numeric
    Damping = as.numeric(best_model$damping),  # Will be NA or numeric
    R_squared = as.numeric(round(r_squared, 4)),
    RMSE = as.numeric(round(rmse, 3)),
    MAE = as.numeric(round(mae, 3)),
    stringsAsFactors = FALSE
  )
  
  return(list(
    data = output,
    model_info = model_info,
    all_results = results,
    best_model = best_model
  ))
}

# ============================================================================
# FUNCTION 2: PLOT UCM DECOMPOSITION
# ============================================================================

plot_ucm_decomposition <- function(ucm_output, title = NULL) {
  
  if (is.null(ucm_output)) return(NULL)
  
  fit_model <- ucm_output$best_model$fitted_model
  kfs_model <- KFS(fit_model$model, smoothing = c("state", "signal"))
  n_obs <- nrow(ucm_output$data)
  
  state_names <- colnames(kfs_model$alphahat)
  
  level <- kfs_model$alphahat[1:n_obs, "level"]
  slope <- kfs_model$alphahat[1:n_obs, "slope"]
  
  has_cycle <- any(grepl("cycle", state_names, ignore.case = TRUE))
  
  if (has_cycle) {
    cycle_idx <- grep("cycle", state_names, ignore.case = TRUE)
    cycle <- kfs_model$alphahat[1:n_obs, cycle_idx[1]]
  } else {
    cycle <- rep(0, n_obs)
  }
  
  irregular <- as.numeric(kfs_model$v[1:n_obs])
  
  components_df <- data.frame(
    year = ucm_output$data$year,
    observed = ucm_output$data$anomaly,
    trend = level,
    cycle = cycle,
    irregular = irregular
  )
  
  if (has_cycle && max(abs(cycle)) > 0.01) {
    plot_components <- c("observed", "trend", "cycle", "irregular")
    component_labels <- c("Observed", "Trend", "Cycle", "Irregular")
  } else {
    plot_components <- c("observed", "trend", "irregular")
    component_labels <- c("Observed", "Trend", "Irregular")
  }
  
  plot_data <- components_df %>%
    dplyr::select(year, all_of(plot_components)) %>%
    pivot_longer(cols = -year, names_to = "component", values_to = "value") %>%
    mutate(component = factor(component, levels = plot_components, labels = component_labels))
  
  p <- ggplot(plot_data, aes(x = year, y = value)) +
    geom_line(color = "steelblue", linewidth = 0.7) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray50", linewidth = 0.5) +
    facet_wrap(~ component, scales = "free_y", ncol = 1) +
    scale_x_continuous(breaks = seq(min(plot_data$year), max(plot_data$year), by = 10)) +
    labs(
      title = title %||% paste(ucm_output$model_info$Component, "Decomposition"),
      subtitle = sprintf("%s | R² = %.3f | RMSE = %.2f | MAE = %.2f",
                        ucm_output$model_info$Best_Model,
                        ucm_output$model_info$R_squared,
                        ucm_output$model_info$RMSE,
                        ucm_output$model_info$MAE),
      x = "Year",
      y = "Standardized Value"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold", size = 11),
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5, size = 9),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
  
  return(p)
}

# ============================================================================
# FUNCTION 3: PLOT UCM RESULTS (TREND AND CYCLE)
# ============================================================================

plot_ucm_results <- function(ucm_output, title) {
  
  if (is.null(ucm_output)) return(NULL)
  
  df_plot <- ucm_output$data
  has_cycle <- !is.na(ucm_output$model_info$Period)
  
  p <- ggplot(df_plot, aes(x = year)) +
    geom_point(aes(y = anomaly), color = "cadetblue", size = 2.5, alpha = 0.7) +
    geom_ribbon(aes(ymin = trend - 1.96 * trend_se, 
                    ymax = trend + 1.96 * trend_se), 
                fill = "gold", alpha = 0.3) +
    geom_line(aes(y = trend), color = "red", linewidth = 1.3) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "black", linewidth = 0.8) +
    scale_x_continuous(breaks = seq(min(df_plot$year), max(df_plot$year), 10)) +
    labs(
      title = title,
      subtitle = sprintf("%s | R² = %.3f | RMSE = %.2f | MAE = %.2f",
                        ucm_output$model_info$Best_Model,
                        ucm_output$model_info$R_squared,
                        ucm_output$model_info$RMSE,
                        ucm_output$model_info$MAE),
      x = "Year",
      y = "Standardized Rainfall Anomaly"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5, size = 9)
    )
  
  if (has_cycle && max(abs(df_plot$cycle), na.rm = TRUE) > 0.01) {
    p <- p + geom_line(aes(y = cycle), color = "purple", linewidth = 0.9, linetype = "dashed")
  }
  
  return(p)
}

# ============================================================================
# FUNCTION 4: COMPLETE ANNUAL/SEASONAL ANALYSIS FOR A REGION
# ============================================================================

run_annual_seasonal_analysis <- function(data, region_name, output_dir) {
  
  cat("\n", strrep("=", 80), "\n")
  cat("ANNUAL AND SEASONAL ANALYSIS:", region_name, "\n")
  cat(strrep("=", 80), "\n\n")
  
  # Prepare annual data
  df_annual <- data %>%
    group_by(year) %>%
    summarise(rainfall = mean(total_precip, na.rm = TRUE), .groups = "drop") %>%
    filter(!is.na(rainfall))
  
  # Prepare seasonal data
  df_seasonal <- data %>%
    mutate(
      season_type = case_when(
        season %in% c("MAM", "OND") ~ "Wet",
        TRUE ~ "Dry"
      )
    ) %>%
    group_by(year, season_type) %>%
    summarise(rainfall = mean(total_precip, na.rm = TRUE), .groups = "drop")
  
  df_wet <- df_seasonal %>% filter(season_type == "Wet")
  df_dry <- df_seasonal %>% filter(season_type == "Dry")
  
  if (nrow(df_annual) < 10) {
    warning(paste("Not enough data for", region_name))
    return(NULL)
  }
  
  # Fit models
  annual_ucm <- fit_ucm_with_cycle(df_annual, "Annual Rainfall", c(3, 5, 7, 10))
  wet_ucm <- if (nrow(df_wet) >= 10) fit_ucm_with_cycle(df_wet, "Wet Season Rainfall", c(3, 5, 7, 10)) else NULL
  dry_ucm <- if (nrow(df_dry) >= 10) fit_ucm_with_cycle(df_dry, "Dry Season Rainfall", c(3, 5, 7, 10)) else NULL
  
  # Combine model info - CRITICAL: Use list approach
  model_list <- list()
  if (!is.null(annual_ucm)) model_list[[length(model_list) + 1]] <- annual_ucm$model_info
  if (!is.null(wet_ucm)) model_list[[length(model_list) + 1]] <- wet_ucm$model_info
  if (!is.null(dry_ucm)) model_list[[length(model_list) + 1]] <- dry_ucm$model_info
  
  if (length(model_list) == 0) {
    warning(paste("No successful models for", region_name))
    return(NULL)
  }
  
  # Bind rows safely
  model_comparison <- bind_rows(model_list)
  
  # Ensure missing columns exist
  if (!"Period" %in% names(model_comparison)) model_comparison$Period <- NA
  if (!"Damping" %in% names(model_comparison)) model_comparison$Damping <- NA
  
  
  
  # Create comparison table
  comparison_table <- model_comparison %>%
    gt() %>%
    tab_header(
      title = md(paste0("**Annual & Seasonal Analysis: ", region_name, "**")),
      subtitle = "UCM with Trend and Cycles"
    ) %>%
    fmt_number(columns = c(AIC, BIC, LogLik, R_squared, RMSE, MAE), decimals = 3) %>%
    fmt_missing(columns = c("Period", "Damping"), missing_text = "—") %>%
    data_color(
      columns = R_squared,
      colors = scales::col_numeric(palette = c("#FEE2E2", "#10B981"), domain = c(0, 1))
    ) %>%
    cols_label(
      Component = "Component", Best_Model = "Best Model", AIC = "AIC", BIC = "BIC",
      LogLik = "Log-Lik", Period = "Cycle", Damping = "Damp",
      R_squared = "R²", RMSE = "RMSE", MAE = "MAE"
    ) %>%
    tab_style(
      style = list(cell_fill(color = "#1e3a8a"), cell_text(color = "white", weight = "bold")),
      locations = cells_column_labels()
    )
  
  gtsave(comparison_table, 
         filename = file.path(output_dir, paste0(gsub(" |/", "_", region_name), "_comparison.png")))
  
  # Create plots
  if (!is.null(annual_ucm)) {
    p <- plot_ucm_decomposition(annual_ucm, paste(region_name, "- Annual"))
    if (!is.null(p)) {
      ggsave(file.path(output_dir, paste0(gsub(" |/", "_", region_name), "_annual_decomp.png")),
             p, width = 12, height = 10, dpi = 300, bg = "white")
    }
    
    p <- plot_ucm_results(annual_ucm, paste(region_name, "- Annual"))
    if (!is.null(p)) {
      ggsave(file.path(output_dir, paste0(gsub(" |/", "_", region_name), "_annual_trend.png")),
             p, width = 10, height = 6, dpi = 300, bg = "white")
    }
  }
  
  if (!is.null(wet_ucm)) {
    p <- plot_ucm_decomposition(wet_ucm, paste(region_name, "- Wet Season"))
    if (!is.null(p)) {
      ggsave(file.path(output_dir, paste0(gsub(" |/", "_", region_name), "_wet_decomp.png")),
             p, width = 12, height = 10, dpi = 300, bg = "white")
    }
    
    p <- plot_ucm_results(wet_ucm, paste(region_name, "- Wet Season"))
    if (!is.null(p)) {
      ggsave(file.path(output_dir, paste0(gsub(" |/", "_", region_name), "_wet_trend.png")),
             p, width = 10, height = 6, dpi = 300, bg = "white")
    }
  }
  
  if (!is.null(dry_ucm)) {
    p <- plot_ucm_decomposition(dry_ucm, paste(region_name, "- Dry Season"))
    if (!is.null(p)) {
      ggsave(file.path(output_dir, paste0(gsub(" |/", "_", region_name), "_dry_decomp.png")),
             p, width = 12, height = 10, dpi = 300, bg = "white")
    }
    
    p <- plot_ucm_results(dry_ucm, paste(region_name, "- Dry Season"))
    if (!is.null(p)) {
      ggsave(file.path(output_dir, paste0(gsub(" |/", "_", region_name), "_dry_trend.png")),
             p, width = 10, height = 6, dpi = 300, bg = "white")
    }
  }
  
  # Combined plots
  if (!is.null(annual_ucm) && !is.null(wet_ucm) && !is.null(dry_ucm)) {
    p_all <- (plot_ucm_decomposition(annual_ucm, "Annual") | 
              plot_ucm_decomposition(wet_ucm, "Wet") | 
              plot_ucm_decomposition(dry_ucm, "Dry")) +
      plot_annotation(
        title = paste("UCM Decomposition:", region_name),
        theme = theme(plot.title = element_text(face = "bold", hjust = 0.5, size = 14))
      )
    
    ggsave(file.path(output_dir, paste0(gsub(" |/", "_", region_name), "_all_decomp.png")),
           p_all, width = 18, height = 10, dpi = 300, bg = "white")
    
    p_combined <- (plot_ucm_results(annual_ucm, "Annual") / 
                   plot_ucm_results(wet_ucm, "Wet") / 
                   plot_ucm_results(dry_ucm, "Dry")) +
      plot_annotation(
        title = paste("Rainfall Trends:", region_name),
        theme = theme(plot.title = element_text(face = "bold", hjust = 0.5, size = 15))
      )
    
    ggsave(file.path(output_dir, paste0(gsub(" |/", "_", region_name), "_combined.png")),
           p_combined, width = 12, height = 14, dpi = 300, bg = "white")
  }
  
  return(list(
    region = region_name,
    annual = annual_ucm,
    wet_season = wet_ucm,
    dry_season = dry_ucm,
    model_comparison = model_comparison
  ))
}

# ============================================================================
# MAIN ANALYSIS LOOP - BULLETPROOF VERSION
# ============================================================================

all_results <- list()
all_summaries_list <- list()  # Use list instead of dataframe

for (ct_name in names(county_type_list)) {
  
  cat("\n", strrep("=", 80), "\n")
  cat("PROCESSING COUNTY TYPE:", ct_name, "\n")
  cat(strrep("=", 80), "\n\n")
  
  counties_in_type <- county_type_list[[ct_name]]
  
  df_county_type <- df_with_types %>%
    filter(county_type == ct_name)
  
  output_dir_type <- file.path("Outputs/Annual_Seasonal_CountyType", gsub(" ", "_", ct_name))
  
  # --- Analyze aggregated county type ---
  cat("Analyzing aggregated", ct_name, "...\n")
  result_type <- run_annual_seasonal_analysis(
    data = df_county_type,
    region_name = ct_name,
    output_dir = output_dir_type
  )
  
  if (!is.null(result_type)) {
    all_results[[ct_name]] <- result_type
    
    # Add to summaries list with Region and County columns
    temp_summary <- result_type$model_comparison %>%
      mutate(
        Region = ct_name,
        County = "All (Aggregated)"
      ) %>%
      dplyr::select(Region, County, everything())
    
    all_summaries_list[[length(all_summaries_list) + 1]] <- temp_summary
  }
  
  # --- Analyze individual counties ---
  for (county_name in counties_in_type) {
    
    cat("\n  Analyzing county:", county_name, "\n")
    
    df_county <- df_with_types %>%
      filter(county == county_name)
    
    if (nrow(df_county) == 0) {
      cat("    No data - skipping\n")
      next
    }
    
    result_county <- run_annual_seasonal_analysis(
      data = df_county,
      region_name = county_name,
      output_dir = output_dir_type
    )
    
    if (!is.null(result_county)) {
      all_results[[paste(ct_name, county_name, sep = "_")]] <- result_county
      
      # Add to summaries list with Region and County columns
      temp_summary <- result_county$model_comparison %>%
        mutate(
          Region = ct_name,
          County = county_name
        ) %>%
        dplyr::select(Region, County, everything())
      
      all_summaries_list[[length(all_summaries_list) + 1]] <- temp_summary
    }
  }
}

# NOW bind all summaries at once
cat("\n", strrep("=", 80), "\n")
cat("Combining all summaries...\n")

all_summaries <- bind_rows(all_summaries_list)

cat("Total analyses:", nrow(all_summaries), "\n")
cat(strrep("=", 80), "\n\n")

# ============================================================================
# CREATE SUMMARY TABLES
# ============================================================================

cat("Creating summary tables...\n")

summary_table <- all_summaries %>%
  dplyr::select(Region, County, Component, Best_Model, R_squared, RMSE, MAE, AIC, Period) %>%
  arrange(Region, County, Component) %>%
  gt() %>%
  tab_header(
    title = md("**Annual & Seasonal UCM Analysis Summary**"),
    subtitle = "By County Type and Individual Counties"
  ) %>%
  fmt_number(columns = c(R_squared, RMSE, MAE, AIC), decimals = 3) %>%
  fmt_missing(columns = "Period", missing_text = "—") %>%
  data_color(
    columns = R_squared,
    colors = scales::col_numeric(palette = c("#FEE2E2", "#10B981"), domain = c(0, 1))
  ) %>%
  data_color(
    columns = c(RMSE, MAE),
    colors = scales::col_numeric(palette = c("#10B981", "#FEE2E2"), domain = NULL)
  ) %>%
  cols_label(
    Region = "County Type", County = "County", Component = "Component",
    Best_Model = "Best Model", R_squared = "R²", RMSE = "RMSE (mm)",
    MAE = "MAE (mm)", AIC = "AIC", Period = "Cycle"
  ) %>%
  tab_style(
    style = list(cell_fill(color = "#1e3a8a"), cell_text(color = "white", weight = "bold")),
    locations = cells_column_labels()
  ) %>%
  tab_style(
    style = list(cell_fill(color = "#f0f0f0"), cell_text(weight = "bold")),
    locations = cells_body(columns = everything(), rows = County == "All (Aggregated)")
  ) %>%
  tab_options(table.font.size = 9)

print(summary_table)
gtsave(summary_table, 
       filename = "Outputs/Annual_Seasonal_CountyType/Summary_All_Regions.png",
       vwidth = 1600, vheight = 1400)


# Plot 5: Cycle periods (if any)
if (any(!is.na(all_summaries$Period))) {
  p_cycle <- all_summaries %>%
    filter(!is.na(Period)) %>%
    count(Region, Component, Period) %>%
    ggplot(aes(x = factor(Period), y = n, fill = Component)) +
    geom_col(position = "dodge") +
    geom_text(aes(label = n), position = position_dodge(width = 0.9), vjust = -0.5) +
    facet_wrap(~ Region) +
    scale_fill_manual(values = c("Annual Rainfall" = "#3498db", 
                                  "Wet Season Rainfall" = "#2ecc71",
                                  "Dry Season Rainfall" = "#e74c3c")) +
    labs(title = "Detected Cycle Periods", x = "Period (years)", y = "Count") +
    theme_minimal() +
    theme(plot.title = element_text(face = "bold", hjust = 0.5), legend.position = "bottom")
  
  ggsave("Outputs/Annual_Seasonal_CountyType/Cycle_Periods.png",
         p_cycle, width = 12, height = 5, dpi = 300, bg = "white")
}

# ============================================================================
# ============================================================================
# ============================================================================
# ============================================================================

# ============================================================================
# COMPLETE WAVELET AND EXTREME VALUE ANALYSIS BY COUNTY TYPE AND COUNTIES
# WITH SEASONAL PLOTS AND FIXED CLASSIFICATION
# ============================================================================
library(biwavelet)


# Create output directories
dir.create("Outputs/Wavelet_Extreme_CountyType", showWarnings = FALSE, recursive = TRUE)
dir.create("Outputs/Wavelet_Extreme_CountyType/Arid_ASAL", showWarnings = FALSE, recursive = TRUE)
dir.create("Outputs/Wavelet_Extreme_CountyType/Semi_Arid_ASAL", showWarnings = FALSE, recursive = TRUE)
dir.create("Outputs/Wavelet_Extreme_CountyType/Urban", showWarnings = FALSE, recursive = TRUE)

# Ensure county lists and data are defined
if (!exists("county_type_list")) {
  county_type_list <- list(
    "Arid ASAL" = arid_asal,
    "Semi-Arid ASAL" = semi_arid_asal,
    "Urban" = urban
  )
}

# ============================================================================
# FUNCTION 1: WAVELET ANALYSIS FOR A REGION
# ============================================================================

perform_wavelet_analysis <- function(data, region_name, output_dir) {
  
  cat("\n--- Wavelet Analysis for", region_name, "---\n")
  
  # Prepare monthly data
  df_monthly <- data %>%
    group_by(year, month) %>%
    summarise(rainfall = mean(total_precip, na.rm = TRUE), .groups = "drop") %>%
    arrange(year, month) %>%
    filter(!is.na(rainfall))
  
  # Check minimum data requirement
  if (nrow(df_monthly) < 24) {
    warning(paste("Not enough data for wavelet analysis in", region_name))
    return(NULL)
  }
  
  # De-seasonalize
  df_deseason <- df_monthly %>%
    group_by(month) %>%
    mutate(
      month_mean = mean(rainfall, na.rm = TRUE),
      rainfall_deseason = rainfall - month_mean
    ) %>%
    ungroup() %>%
    arrange(year, month)
  
  # Create time series
  rainfall_deseason_ts <- ts(df_deseason$rainfall_deseason,
                             start = c(min(df_deseason$year), 1),
                             frequency = 12)
  
  # Wavelet transform
  time_index <- seq_along(rainfall_deseason_ts)
  
  tryCatch({
    wt_result <- wt(cbind(time_index, rainfall_deseason_ts), 
                    dj = 1/12, 
                    max.scale = 20)
    
    # Convert to data frame for ggplot
    wavelet_df <- expand.grid(
      time = wt_result$t,
      period = wt_result$period
    ) %>%
      mutate(
        power = as.vector(wt_result$power),
        signif = as.vector(wt_result$signif),
        year = min(df_deseason$year) + (time - 1) / 12
      )
    
    # Create wavelet plot - suppress warnings for log transformations
    suppressWarnings({
      p_wavelet <- ggplot(wavelet_df, aes(x = year, y = period, fill = log2(power))) +
        geom_raster(interpolate = TRUE) +
        geom_contour(aes(z = signif), breaks = 1, color = "black", linewidth = 0.8) +
        scale_fill_gradientn(colors = c("blue", "cyan", "yellow", "red"),
                             name = "Power\n(log2)",
                             na.value = "white") +
        scale_y_continuous(trans = "log2", 
                           breaks = c(0.5, 1, 2, 4, 8, 16),
                           labels = c("6mo", "1yr", "2yr", "4yr", "8yr", "16yr")) +
        labs(
          title = paste("Wavelet Power Spectrum:", region_name),
          subtitle = "Black contour = 95% significance level",
          x = "Year",
          y = "Period"
        ) +
        theme_minimal(base_size = 12) +
        theme(
          plot.title = element_text(face = "bold", hjust = 0.5),
          plot.subtitle = element_text(hjust = 0.5)
        )
    })
    
    # Save plot
    ggsave(file.path(output_dir, paste0(gsub(" |/", "_", region_name), "_wavelet.png")),
           p_wavelet, width = 11, height = 8, dpi = 300, bg = "white")
    
    # Extract dominant periods - FIXED to handle NAs
    avg_power <- apply(wt_result$power, 2, mean, na.rm = TRUE)
    avg_power <- avg_power[!is.na(avg_power)]
    
    if (length(avg_power) > 0) {
      threshold <- quantile(avg_power, 0.9, na.rm = TRUE)
      period_indices <- which(avg_power > threshold)
      dominant_periods <- wt_result$period[period_indices]
      dominant_periods <- dominant_periods[!is.na(dominant_periods)]
    } else {
      dominant_periods <- numeric(0)
    }
    
    if (length(dominant_periods) > 0) {
      cat("  Dominant periods (years):", paste(round(dominant_periods, 2), collapse = ", "), "\n")
    } else {
      cat("  No dominant periods identified\n")
    }
    
    return(list(
      region = region_name,
      wavelet_result = wt_result,
      dominant_periods = dominant_periods,
      plot = p_wavelet
    ))
    
  }, error = function(e) {
    warning(paste("Wavelet analysis failed for", region_name, ":", e$message))
    return(NULL)
  })
}

# ============================================================================
# FUNCTION 2: UPDATED EXTREME VALUE ANALYSIS WITH SEASONAL PLOTS
# ============================================================================

perform_extreme_analysis <- function(data, region_name, output_dir) {
  
  cat("\n--- Extreme Value Analysis for", region_name, "---\n")
  
  # Function to estimate return levels
  estimate_return_levels <- function(values, return_periods = c(10, 20, 50), type = "low") {
    
    values <- values[!is.na(values)]
    
    if (length(values) < 20) {
      warning("Not enough data points for extreme value analysis")
      return(NULL)
    }
    
    if (type == "low") {
      threshold <- quantile(values, 0.1, na.rm = TRUE)
      df_ext <- data.frame(value = -values)
      
      tryCatch({
        fit_gpd <- fevd(x = value, 
                        data = df_ext,
                        threshold = -threshold,
                        type = "GP",
                        method = "MLE",
                        verbose = FALSE)
        
        rl <- return.level(fit_gpd, return.period = return_periods)
        return_levels <- -rl
        names(return_levels) <- paste0(return_periods, "-year")
        
        return(list(
          fit = fit_gpd,
          threshold = threshold,
          return_levels = return_levels,
          type = type
        ))
      }, error = function(e) {
        warning(paste("GPD fitting failed for", type, ":", e$message))
        return(NULL)
      })
      
    } else {
      threshold <- quantile(values, 0.9, na.rm = TRUE)
      df_ext <- data.frame(value = values)
      
      tryCatch({
        fit_gpd <- fevd(x = value,
                        data = df_ext,
                        threshold = threshold,
                        type = "GP",
                        method = "MLE",
                        verbose = FALSE)
        
        return_levels <- return.level(fit_gpd, return.period = return_periods)
        names(return_levels) <- paste0(return_periods, "-year")
        
        return(list(
          fit = fit_gpd,
          threshold = threshold,
          return_levels = return_levels,
          type = type
        ))
      }, error = function(e) {
        warning(paste("GPD fitting failed for", type, ":", e$message))
        return(NULL)
      })
    }
  }
  
  # Function to create classification plot with FIXED classification
  create_extreme_plot <- function(df_data, drought_obj, flood_obj, title_text, file_suffix) {
    
    # Add small tolerance for classification
    tolerance <- max(0.5, 0.001 * diff(range(df_data$rainfall, na.rm = TRUE)))
    
    df_classified <- df_data %>%
      mutate(
        classification = case_when(
          rainfall <= (drought_obj$return_levels["20-year"] + tolerance) ~ "Extreme Drought",
          rainfall <= (drought_obj$return_levels["10-year"] + tolerance) &
            rainfall > (drought_obj$return_levels["20-year"] + tolerance) ~ "Severe Drought",
          rainfall >= (flood_obj$return_levels["20-year"] - tolerance) ~ "Extreme Flood",
          rainfall >= (flood_obj$return_levels["10-year"] - tolerance) &
            rainfall < (flood_obj$return_levels["20-year"] - tolerance) ~ "Severe Flood",
          TRUE ~ "Normal"
        )
      )
    
    
    # Print classification summary
    cat("    ", title_text, "classification:\n")
    class_summary <- table(df_classified$classification)
    for (i in seq_along(class_summary)) {
      cat("      ", names(class_summary)[i], ":", class_summary[i], "\n")
    }
    
    # Create plot
    p <- ggplot(df_classified, aes(x = year, y = rainfall)) +
      # Add lines first (background)
      geom_hline(yintercept = drought_obj$return_levels["10-year"], 
                 linetype = "dashed", color = "orange", linewidth = 0.8, alpha = 0.7) +
      geom_hline(yintercept = drought_obj$return_levels["20-year"], 
                 linetype = "solid", color = "red", linewidth = 0.8, alpha = 0.7) +
      geom_hline(yintercept = flood_obj$return_levels["10-year"], 
                 linetype = "dashed", color = "lightblue", linewidth = 0.8, alpha = 0.7) +
      geom_hline(yintercept = flood_obj$return_levels["20-year"], 
                 linetype = "solid", color = "darkblue", linewidth = 0.8, alpha = 0.7) +
      # Add connecting line
      geom_line(color = "gray50", linewidth = 0.5, alpha = 0.5) +
      # Add points colored by classification
      geom_point(aes(color = classification), size = 3, alpha = 0.8) +
      scale_color_manual(
        values = c(
          "Extreme Drought" = "darkred",
          "Severe Drought" = "orange",
          "Normal" = "gray50",
          "Severe Flood" = "lightblue",
          "Extreme Flood" = "darkblue"
        ),
        breaks = c("Extreme Drought", "Severe Drought", "Normal", "Severe Flood", "Extreme Flood"),
        drop = FALSE
      ) +
      scale_x_continuous(breaks = seq(1950, 2030, by = 10)) +
      labs(
        title = paste(title_text, ":", region_name),
        subtitle = sprintf("Dashed = 10-year | Solid = 20-year | Drought: %.1f/%.1f mm | Flood: %.1f/%.1f mm",
                           drought_obj$return_levels["10-year"],
                           drought_obj$return_levels["20-year"],
                           flood_obj$return_levels["10-year"],
                           flood_obj$return_levels["20-year"]),
        x = "Year",
        y = "Rainfall (mm)",
        color = "Classification"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        plot.title = element_text(face = "bold", hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5, size = 9),
        legend.position = "bottom",
        panel.grid.minor = element_blank()
      )
    
    # Save plot
    filename <- paste0(gsub(" |/", "_", region_name), "_extremes_", file_suffix, ".png")
    ggsave(file.path(output_dir, filename), p, width = 12, height = 7, dpi = 300, bg = "white")
    
    return(df_classified)
  }
  
  # Prepare annual data
  df_annual <- data %>%
    group_by(year) %>%
    summarise(rainfall = mean(total_precip, na.rm = TRUE), .groups = "drop") %>%
    filter(!is.na(rainfall))
  
  # Prepare seasonal data
  df_seasonal <- data %>%
    mutate(
      season_type = case_when(
        season %in% c("MAM", "OND") ~ "Wet",
        TRUE ~ "Dry"
      )
    ) %>%
    group_by(year, season_type) %>%
    summarise(rainfall = mean(total_precip, na.rm = TRUE), .groups = "drop")
  
  df_wet <- df_seasonal %>% filter(season_type == "Wet")
  df_dry <- df_seasonal %>% filter(season_type == "Dry")
  
  # Initialize results storage
  extreme_results <- list()
  
  # ============================================================================
  # ANNUAL ANALYSIS WITH PLOT
  # ============================================================================
  if (nrow(df_annual) >= 20) {
    cat("  Analyzing annual extremes...\n")
    
    drought_annual <- estimate_return_levels(df_annual$rainfall, c(10, 20, 50), "low")
    flood_annual <- estimate_return_levels(df_annual$rainfall, c(10, 20, 50), "high")
    
    if (!is.null(drought_annual) && !is.null(flood_annual)) {
      df_annual_classified <- create_extreme_plot(
        df_annual, drought_annual, flood_annual, 
        "Annual Rainfall Extremes", "annual"
      )
      
      extreme_results$annual <- list(
        drought = drought_annual,
        flood = flood_annual,
        classified = df_annual_classified
      )
    }
  }

    
  # ============================================================================
  # WET SEASON ANALYSIS WITH PLOT
  # ============================================================================
  if (nrow(df_wet) >= 20) {
    cat("  Analyzing wet season extremes...\n")
    
    drought_wet <- estimate_return_levels(df_wet$rainfall, c(10, 20, 50), "low")
    flood_wet <- estimate_return_levels(df_wet$rainfall, c(10, 20, 50), "high")
    
    if (!is.null(drought_wet) && !is.null(flood_wet)) {
      df_wet_classified <- create_extreme_plot(
        df_wet, drought_wet, flood_wet, 
        "Wet Season Rainfall Extremes", "wet"
      )
      
      extreme_results$wet <- list(
        drought = drought_wet,
        flood = flood_wet,
        classified = df_wet_classified
      )
    }
  }
  
  # ============================================================================
  # DRY SEASON ANALYSIS WITH PLOT
  # ============================================================================
  if (nrow(df_dry) >= 20) {
    cat("  Analyzing dry season extremes...\n")
    
    drought_dry <- estimate_return_levels(df_dry$rainfall, c(10, 20, 50), "low")
    flood_dry <- estimate_return_levels(df_dry$rainfall, c(10, 20, 50), "high")
    
    if (!is.null(drought_dry) && !is.null(flood_dry)) {
      df_dry_classified <- create_extreme_plot(
        df_dry, drought_dry, flood_dry, 
        "Dry Season Rainfall Extremes", "dry"
      )
      
      extreme_results$dry <- list(
        drought = drought_dry,
        flood = flood_dry,
        classified = df_dry_classified
      )
    }
  }
  
  # ============================================================================
  # CREATE COMBINED SEASONAL PLOT
  # ============================================================================
  if (length(extreme_results) >= 2) {
    
    # Combine all classified data
    all_classified <- bind_rows(
      if (!is.null(extreme_results$annual)) {
        extreme_results$annual$classified %>% mutate(Season = "Annual")
      },
      if (!is.null(extreme_results$wet)) {
        extreme_results$wet$classified %>% mutate(Season = "Wet")
      },
      if (!is.null(extreme_results$dry)) {
        extreme_results$dry$classified %>% mutate(Season = "Dry")
      }
    )
    
    # Create faceted plot
    p_combined <- ggplot(all_classified, aes(x = year, y = rainfall)) +
      geom_line(color = "gray50", linewidth = 0.5, alpha = 0.5) +
      geom_point(aes(color = classification), size = 2, alpha = 0.8) +
      facet_wrap(~ Season, ncol = 1, scales = "free_y") +
      scale_color_manual(
        values = c(
          "Extreme Drought" = "darkred",
          "Severe Drought" = "orange",
          "Normal" = "gray50",
          "Severe Flood" = "lightblue",
          "Extreme Flood" = "darkblue"
        ),
        breaks = c("Extreme Drought", "Severe Drought", "Normal", "Severe Flood", "Extreme Flood"),
        drop = FALSE
      ) +
      scale_x_continuous(breaks = seq(1950, 2030, by = 10)) +
      labs(
        title = paste("Seasonal Rainfall Extremes:", region_name),
        subtitle = "Annual, Wet Season, and Dry Season Analysis",
        x = "Year",
        y = "Rainfall (mm)",
        color = "Classification"
      ) +
      theme_minimal(base_size = 11) +
      theme(
        plot.title = element_text(face = "bold", hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5),
        legend.position = "bottom",
        strip.text = element_text(face = "bold", size = 12),
        panel.grid.minor = element_blank()
      )
    
    filename <- paste0(gsub(" |/", "_", region_name), "_extremes_combined.png")
    ggsave(file.path(output_dir, filename), p_combined, width = 12, height = 12, dpi = 300, bg = "white")
  }
  
  # Create summary
  if (length(extreme_results) > 0) {
    
    # Initialize as empty dataframe
    return_level_summary <- data.frame()
    
    for (comp in names(extreme_results)) {
      if (!is.null(extreme_results[[comp]]$drought)) {
        drought_summary <- data.frame(
          Region = region_name,
          Component = comp,
          Type = "Drought",
          RL_10yr = as.numeric(extreme_results[[comp]]$drought$return_levels["10-year"]),
          RL_20yr = as.numeric(extreme_results[[comp]]$drought$return_levels["20-year"]),
          RL_50yr = as.numeric(extreme_results[[comp]]$drought$return_levels["50-year"]),
          Threshold = as.numeric(extreme_results[[comp]]$drought$threshold),
          stringsAsFactors = FALSE
        )
        return_level_summary <- bind_rows(return_level_summary, drought_summary)
      }
      
      if (!is.null(extreme_results[[comp]]$flood)) {
        flood_summary <- data.frame(
          Region = region_name,
          Component = comp,
          Type = "Flood",
          RL_10yr = as.numeric(extreme_results[[comp]]$flood$return_levels["10-year"]),
          RL_20yr = as.numeric(extreme_results[[comp]]$flood$return_levels["20-year"]),
          RL_50yr = as.numeric(extreme_results[[comp]]$flood$return_levels["50-year"]),
          Threshold = as.numeric(extreme_results[[comp]]$flood$threshold),
          stringsAsFactors = FALSE
        )
        return_level_summary <- bind_rows(return_level_summary, flood_summary)
      }
    }
    
    cat("  Return levels calculated for", nrow(return_level_summary), "scenarios\n")
    
    # Print extreme years summary
    cat("\n  Extreme years identified:\n")
    for (comp in names(extreme_results)) {
      classified <- extreme_results[[comp]]$classified
      extreme_years <- classified %>% 
        filter(classification != "Normal") %>%
        arrange(year)
      
      if (nrow(extreme_years) > 0) {
        cat("    ", toupper(comp), ":\n")
        for (i in 1:min(5, nrow(extreme_years))) {
          cat(sprintf("      %d: %s (%.1f mm)\n", 
                      extreme_years$year[i], 
                      extreme_years$classification[i],
                      extreme_years$rainfall[i]))
        }
        if (nrow(extreme_years) > 5) {
          cat("      ... and", nrow(extreme_years) - 5, "more\n")
        }
      }
    }
    
    return(list(
      region = region_name,
      results = extreme_results,
      summary = return_level_summary
    ))
  }
  
  return(NULL)
}

# ============================================================================
# FUNCTION 3: CREATE EXTREME EVENTS REPORT
# ============================================================================

create_extreme_events_report <- function(extreme_results, output_dir) {
  
  if (length(extreme_results) == 0) return(NULL)
  
  # Collect all extreme events
  all_events <- list()
  
  for (name in names(extreme_results)) {
    result <- extreme_results[[name]]
    if (!is.null(result)) {
      
      for (season in c("annual", "wet", "dry")) {
        if (!is.null(result$results[[season]])) {
          classified <- result$results[[season]]$classified
          
          extreme_events <- classified %>%
            filter(classification != "Normal") %>%
            mutate(
              Region = result$region,
              Season = season,
              Severity = case_when(
                classification %in% c("Extreme Drought", "Extreme Flood") ~ "Extreme",
                TRUE ~ "Severe"
              ),
              Type = case_when(
                grepl("Drought", classification) ~ "Drought",
                TRUE ~ "Flood"
              )
            ) %>%
            select(Region, Season, year, rainfall, Type, Severity, classification)
          
          if (nrow(extreme_events) > 0) {
            all_events[[length(all_events) + 1]] <- extreme_events
          }
        }
      }
    }
  }
  
  if (length(all_events) > 0) {
    all_events_df <- bind_rows(all_events)
    
    # Create summary table
    summary_table <- all_events_df %>%
      group_by(Region, Season, Type, Severity) %>%
      summarise(
        Count = n(),
        Years = paste(year, collapse = ", "),
        .groups = "drop"
      ) %>%
      arrange(Region, Season, Type, Severity)
    
    write_csv(all_events_df, file.path(output_dir, "All_Extreme_Events.csv"))
    write_csv(summary_table, file.path(output_dir, "Extreme_Events_Summary.csv"))
    
    cat("\nExtreme events report saved\n")
    
    return(list(events = all_events_df, summary = summary_table))
  }
  
  return(NULL)
}

# ============================================================================
# MAIN ANALYSIS LOOP - COMPLETE WITH BOTH WAVELET AND EXTREME ANALYSIS
# ============================================================================

# Storage for results
wavelet_results <- list()
extreme_results <- list()
return_level_summary_all <- data.frame()

# Loop through county types
for (ct_name in names(county_type_list)) {
  
  cat("\n", strrep("=", 80), "\n")
  cat("PROCESSING COUNTY TYPE:", ct_name, "\n")
  cat(strrep("=", 80), "\n\n")
  
  counties_in_type <- county_type_list[[ct_name]]
  
  # Filter data for this county type
  df_county_type <- df_with_types %>%
    filter(county_type == ct_name)
  
  # Output directory
  output_dir_type <- file.path("Outputs/Wavelet_Extreme_CountyType", gsub(" ", "_", ct_name))
  
  # --- 1. Analyze aggregated county type ---
  cat("Analyzing aggregated", ct_name, "...\n")
  
  # WAVELET ANALYSIS
  wavelet_result <- perform_wavelet_analysis(
    data = df_county_type,
    region_name = ct_name,
    output_dir = output_dir_type
  )
  
  if (!is.null(wavelet_result)) {
    wavelet_results[[ct_name]] <- wavelet_result
  }
  
  # EXTREME VALUE ANALYSIS
  extreme_result <- perform_extreme_analysis(
    data = df_county_type,
    region_name = ct_name,
    output_dir = output_dir_type
  )
  
  if (!is.null(extreme_result)) {
    extreme_results[[ct_name]] <- extreme_result
    if (!is.null(extreme_result$summary) && nrow(extreme_result$summary) > 0) {
      extreme_result$summary$County <- "All (Aggregated)"
      return_level_summary_all <- bind_rows(return_level_summary_all, extreme_result$summary)
    }
  }
  
  # --- 2. Analyze individual counties ---
  for (county_name in counties_in_type) {
    
    cat("\n  Analyzing county:", county_name, "\n")
    
    # Filter data
    df_county <- df_with_types %>%
      filter(county == county_name)
    
    if (nrow(df_county) == 0) {
      cat("    No data - skipping\n")
      next
    }
    
    # WAVELET ANALYSIS
    wavelet_result <- perform_wavelet_analysis(
      data = df_county,
      region_name = county_name,
      output_dir = output_dir_type
    )
    
    if (!is.null(wavelet_result)) {
      wavelet_results[[paste(ct_name, county_name, sep = "_")]] <- wavelet_result
    }
    
    # EXTREME VALUE ANALYSIS
    extreme_result <- perform_extreme_analysis(
      data = df_county,
      region_name = county_name,
      output_dir = output_dir_type
    )
    
    if (!is.null(extreme_result)) {
      extreme_results[[paste(ct_name, county_name, sep = "_")]] <- extreme_result
      if (!is.null(extreme_result$summary) && nrow(extreme_result$summary) > 0) {
        extreme_result$summary$County <- county_name
        extreme_result$summary$Region <- ct_name
        return_level_summary_all <- bind_rows(return_level_summary_all, extreme_result$summary)
      }
    }
  }
}



# ============================================================================
# CREATE ALL SUMMARY TABLES AND REPORTS
# ============================================================================

cat("\n", strrep("=", 80), "\n")
cat("CREATING SUMMARY TABLES AND VISUALIZATIONS\n")
cat(strrep("=", 80), "\n\n")

# Create extreme events report
extreme_report <- create_extreme_events_report(
  extreme_results, 
  "Outputs/Wavelet_Extreme_CountyType"
)

if (!is.null(extreme_report)) {
  cat("\nExtreme Events Summary:\n")
  print(table(extreme_report$events$Season, extreme_report$events$Type))
}

# --- 1. Return Level Summary Table ---
if (nrow(return_level_summary_all) > 0) {
  
  return_level_table <- return_level_summary_all %>%
    arrange(Region, County, Component, Type) %>%
    gt() %>%
    tab_header(
      title = md("**Return Level Summary**"),
      subtitle = "Drought and Flood Return Levels by County Type and County"
    ) %>%
    fmt_number(
      columns = c(RL_10yr, RL_20yr, RL_50yr, Threshold),
      decimals = 1
    ) %>%
    data_color(
      columns = c(RL_10yr, RL_20yr, RL_50yr),
      colors = scales::col_numeric(
        palette = c("#FEE2E2", "#FFFFFF", "#E2F0FE"),
        domain = NULL
      )
    ) %>%
    cols_label(
      Region = "County Type",
      County = "County",
      Component = "Season",
      Type = "Type",
      RL_10yr = "10-Year",
      RL_20yr = "20-Year",
      RL_50yr = "50-Year",
      Threshold = "Threshold"
    ) %>%
    tab_spanner(
      label = "Return Levels (mm)",
      columns = c(RL_10yr, RL_20yr, RL_50yr)
    ) %>%
    tab_style(
      style = list(
        cell_fill(color = "#1e3a8a"),
        cell_text(color = "white", weight = "bold")
      ),
      locations = cells_column_labels()
    ) %>%
    tab_style(
      style = list(
        cell_fill(color = "#f0f0f0"),
        cell_text(weight = "bold")
      ),
      locations = cells_body(
        columns = everything(),
        rows = County == "All (Aggregated)"
      )
    )
  
  print(return_level_table)
  gtsave(return_level_table, 
         filename = "Outputs/Wavelet_Extreme_CountyType/Return_Level_Summary.png",
         vwidth = 1400, vheight = 1200)
  

  
  cat("Return level summary table saved\n")
}

# --- 2. Dominant Periods Summary ---
if (length(wavelet_results) > 0) {
  
  dominant_periods_list <- list()
  
  for (name in names(wavelet_results)) {
    result <- wavelet_results[[name]]
    if (!is.null(result) && length(result$dominant_periods) > 0) {
      dominant_periods_list[[length(dominant_periods_list) + 1]] <- data.frame(
        Region = result$region,
        Dominant_Periods = paste(round(result$dominant_periods, 2), collapse = ", "),
        stringsAsFactors = FALSE
      )
    }
  }
  
  if (length(dominant_periods_list) > 0) {
    dominant_periods_summary <- bind_rows(dominant_periods_list)
    
    # Add county type info
    dominant_periods_summary <- dominant_periods_summary %>%
      mutate(
        County_Type = case_when(
          Region %in% c("Arid ASAL", "Semi-Arid ASAL", "Urban") ~ Region,
          Region %in% arid_asal ~ "Arid ASAL",
          Region %in% semi_arid_asal ~ "Semi-Arid ASAL",
          Region %in% urban ~ "Urban",
          TRUE ~ "Other"
        ),
        County = ifelse(Region %in% c("Arid ASAL", "Semi-Arid ASAL", "Urban"), 
                        "All (Aggregated)", Region)
      ) %>%
      select(County_Type, County, Dominant_Periods) %>%
      arrange(County_Type, County)
    
    dominant_periods_table <- dominant_periods_summary %>%
      gt() %>%
      tab_header(
        title = md("**Dominant Wavelet Periods**"),
        subtitle = "Major periodicities in rainfall patterns"
      ) %>%
      cols_label(
        County_Type = "County Type",
        County = "County",
        Dominant_Periods = "Dominant Periods (years)"
      ) %>%
      tab_style(
        style = list(
          cell_fill(color = "#1e3a8a"),
          cell_text(color = "white", weight = "bold")
        ),
        locations = cells_column_labels()
      ) %>%
      tab_style(
        style = list(
          cell_fill(color = "#f0f0f0"),
          cell_text(weight = "bold")
        ),
        locations = cells_body(
          columns = everything(),
          rows = County == "All (Aggregated)"
        )
      )
    
    print(dominant_periods_table)
    gtsave(dominant_periods_table, 
           filename = "Outputs/Wavelet_Extreme_CountyType/Dominant_Periods_Summary.png",
           vwidth = 1000, vheight = 1000)
  
    
    cat("Dominant periods summary table saved\n")
  }
}

# --- 3. Extreme Events Count ---
if (length(extreme_results) > 0) {
  
  extreme_counts_list <- list()
  
  for (name in names(extreme_results)) {
    result <- extreme_results[[name]]
    if (!is.null(result) && !is.null(result$results$annual)) {
      classified <- result$results$annual$classified
      
      counts <- classified %>%
        group_by(classification) %>%
        summarise(n = n(), .groups = "drop") %>%
        pivot_wider(names_from = classification, values_from = n, values_fill = 0)
      
      counts$Region <- result$region
      extreme_counts_list[[length(extreme_counts_list) + 1]] <- counts
    }
  }
  
  if (length(extreme_counts_list) > 0) {
    extreme_counts <- bind_rows(extreme_counts_list)
    
    extreme_counts <- extreme_counts %>%
      mutate(
        County_Type = case_when(
          Region %in% c("Arid ASAL", "Semi-Arid ASAL", "Urban") ~ Region,
          Region %in% arid_asal ~ "Arid ASAL",
          Region %in% semi_arid_asal ~ "Semi-Arid ASAL",
          Region %in% urban ~ "Urban",
          TRUE ~ "Other"
        ),
        County = ifelse(Region %in% c("Arid ASAL", "Semi-Arid ASAL", "Urban"), 
                        "All (Aggregated)", Region)
      ) %>%
      select(County_Type, County, everything(), -Region) %>%
      arrange(County_Type, County)
    
    
    cat("Extreme events count saved\n")
  }
}

# --- 4. Comparison Plots ---

# Plot 1: Return levels comparison by county type
if (nrow(return_level_summary_all) > 0) {
  
  # Filter for annual data only
  annual_data <- return_level_summary_all %>%
    filter(Component == "annual", County != "All (Aggregated)")
  
  if (nrow(annual_data) > 0) {
    p_rl_comparison <- annual_data %>%
      pivot_longer(cols = c(RL_10yr, RL_20yr, RL_50yr), 
                   names_to = "Return_Period", 
                   values_to = "Return_Level") %>%
      mutate(Return_Period = factor(Return_Period, 
                                    levels = c("RL_10yr", "RL_20yr", "RL_50yr"),
                                    labels = c("10-Year", "20-Year", "50-Year"))) %>%
      ggplot(aes(x = County, y = Return_Level, fill = Type)) +
      geom_col(position = "dodge") +
      facet_grid(Return_Period ~ Region, scales = "free") +
      scale_fill_manual(values = c("Drought" = "#e74c3c", "Flood" = "#3498db")) +
      labs(
        title = "Return Levels by County",
        subtitle = "Annual rainfall extremes",
        x = "County",
        y = "Return Level (mm)",
        fill = "Type"
      ) +
      theme_minimal() +
      theme(
        plot.title = element_text(face = "bold", hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        strip.text = element_text(face = "bold")
      )
    
    ggsave("Outputs/Wavelet_Extreme_CountyType/Return_Levels_Comparison.png",
           p_rl_comparison, width = 16, height = 10, dpi = 300, bg = "white")
    
    cat("Return levels comparison plot saved\n")
  }
}

# Plot 2: Summary statistics by county type
if (nrow(return_level_summary_all) > 0) {
  
  summary_stats <- return_level_summary_all %>%
    group_by(Region, Component, Type) %>%
    summarise(
      mean_10yr = mean(RL_10yr, na.rm = TRUE),
      mean_20yr = mean(RL_20yr, na.rm = TRUE),
      mean_50yr = mean(RL_50yr, na.rm = TRUE),
      sd_10yr = sd(RL_10yr, na.rm = TRUE),
      sd_20yr = sd(RL_20yr, na.rm = TRUE),
      sd_50yr = sd(RL_50yr, na.rm = TRUE),
      n_counties = n(),
      .groups = "drop"
    )
  
  
  cat("Summary statistics saved\n")
}

# Plot 3: Extreme events by county type (aggregated)
if (!is.null(extreme_report)) {
  
  p_events_summary <- extreme_report$summary %>%
    ggplot(aes(x = Season, y = Count, fill = Type)) +
    geom_col(position = "dodge") +
    geom_text(aes(label = Count), position = position_dodge(width = 0.9), 
              vjust = -0.5, size = 3) +
    facet_wrap(~ Region + Severity, ncol = 3) +
    scale_fill_manual(values = c("Drought" = "#e74c3c", "Flood" = "#3498db")) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
    labs(
      title = "Extreme Events Count by County Type",
      subtitle = "Annual, Wet, and Dry Season Analysis",
      x = "Season",
      y = "Count",
      fill = "Event Type"
    ) +
    theme_minimal(base_size = 11) +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      axis.text.x = element_text(angle = 45, hjust = 1),
      strip.text = element_text(face = "bold", size = 9),
      legend.position = "bottom"
    )
  
  ggsave("Outputs/Wavelet_Extreme_CountyType/Extreme_Events_Summary_Plot.png",
         p_events_summary, width = 14, height = 10, dpi = 300, bg = "white")
  
  cat("Extreme events summary plot saved\n")
}

# ============================================================================
# FIXED: CREATE BEAUTIFUL EXTREME EVENTS SUMMARY TABLES (SUBTLE COLORS)
# ============================================================================

library(tidyverse)
library(gt)

# ============================================================================
# FUNCTION: Create Beautiful Extreme Events Tables (SUBTLE COLORS)
# ============================================================================

create_extreme_events_tables <- function(extreme_report, output_dir) {
  
  if (is.null(extreme_report) || is.null(extreme_report$events)) {
    cat("No extreme events data available\n")
    return(NULL)
  }
  
  events_df <- extreme_report$events
  
  # Add county type column if not present
  if (!"County_Type" %in% colnames(events_df)) {
    events_df <- events_df %>%
      mutate(
        County_Type = case_when(
          Region %in% c("Arid ASAL", "Semi-Arid ASAL", "Urban") ~ Region,
          Region %in% arid_asal ~ "Arid ASAL",
          Region %in% semi_arid_asal ~ "Semi-Arid ASAL",
          Region %in% urban ~ "Urban",
          TRUE ~ Region
        )
      )
  }
  
  # ============================================================================
  # TABLE 1: COMPREHENSIVE EVENTS BY SEASON
  # ============================================================================
  
  cat("\nCreating seasonal summary tables...\n")
  
  for (season_name in c("annual", "wet", "dry")) {
    
    season_data <- events_df %>%
      filter(Season == season_name)
    
    if (nrow(season_data) == 0) {
      cat("  No data for", season_name, "season - skipping\n")
      next
    }
    
    # Create summary by region, type, and severity
    season_summary <- season_data %>%
      group_by(County_Type, Region, Type, Severity) %>%
      summarise(
        Count = n(),
        Years = paste(sort(unique(year)), collapse = ", "),
        First_Year = min(year),
        Last_Year = max(year),
        .groups = "drop"
      ) %>%
      arrange(County_Type, Region, Type, Severity)
    
    # Create the table
    season_label <- case_when(
      season_name == "annual" ~ "Annual",
      season_name == "wet" ~ "Wet Season",
      season_name == "dry" ~ "Dry Season"
    )
    
    gt_table <- season_summary %>%
      gt() %>%
      tab_header(
        title = md(paste0("**Extreme Events: ", season_label, "**")),
        subtitle = "Historical Droughts and Floods by County Type and Region"
      ) %>%
      cols_label(
        County_Type = "County Type",
        Region = "Region/County",
        Type = "Event Type",
        Severity = "Severity",
        Count = "Count",
        Years = "Years Affected",
        First_Year = "First",
        Last_Year = "Last"
      ) %>%
      # UPDATED SUBTLE COLORS
      # Extreme Drought - Moderate Orange
      tab_style(
        style = list(
          cell_fill(color = "#FF9933"),  # Moderate Orange
          cell_text(color = "white", weight = "bold")
        ),
        locations = cells_body(
          columns = everything(),
          rows = Type == "Drought" & Severity == "Extreme"
        )
      ) %>%
      # Severe Drought - Light Orange
      tab_style(
        style = list(
          cell_fill(color = "#FFB366"),  # Light Orange
          cell_text(color = "black", weight = "bold")
        ),
        locations = cells_body(
          columns = everything(),
          rows = Type == "Drought" & Severity == "Severe"
        )
      ) %>%
      # Extreme Flood - Very Light Blue
      tab_style(
        style = list(
          cell_fill(color = "#B3D9FF"),  # Very Light Blue
          cell_text(color = "black", weight = "bold")
        ),
        locations = cells_body(
          columns = everything(),
          rows = Type == "Flood" & Severity == "Extreme"
        )
      ) %>%
      # Severe Flood - Extremely Light Blue
      tab_style(
        style = list(
          cell_fill(color = "#D9ECFF"),  # Extremely Light Blue
          cell_text(color = "black", weight = "bold")
        ),
        locations = cells_body(
          columns = everything(),
          rows = Type == "Flood" & Severity == "Severe"
        )
      ) %>%
      tab_style(
        style = list(
          cell_fill(color = "#1e3a8a"),
          cell_text(color = "white", weight = "bold")
        ),
        locations = cells_column_labels()
      ) %>%
      tab_options(
        table.font.size = 10,
        heading.title.font.size = 14,
        heading.subtitle.font.size = 11
      ) %>%
      tab_source_note(
        source_note = md("**Color Legend:** Moderate Orange = Extreme Drought | Light Orange = Severe Drought | Light Blue = Extreme Flood | Very Light Blue = Severe Flood")
      )
    
    # Save table
    filename <- paste0("Extreme_Events_", season_label, "_Summary.png")
    gtsave(gt_table, 
           filename = file.path(output_dir, gsub(" ", "_", filename)),
           vwidth = 1600, vheight = 1200)
    
    cat("  ✓ Created table for", season_label, "\n")
  }
  
  # ============================================================================
  # TABLE 2: YEAR-BY-YEAR MATRIX (SUBTLE COLORS)
  # ============================================================================
  
  cat("\nCreating timeline matrix tables...\n")
  
  for (season_name in c("annual", "wet", "dry")) {
    
    season_data <- events_df %>%
      filter(Season == season_name)
    
    if (nrow(season_data) == 0) {
      cat("  No data for", season_name, "season - skipping\n")
      next
    }
    
    # Create a matrix of regions x years
    year_matrix <- season_data %>%
      mutate(
        Event_Code = case_when(
          Type == "Drought" & Severity == "Extreme" ~ "ED",
          Type == "Drought" & Severity == "Severe" ~ "SD",
          Type == "Flood" & Severity == "Extreme" ~ "EF",
          Type == "Flood" & Severity == "Severe" ~ "SF",
          TRUE ~ ""
        )
      ) %>%
      select(County_Type, Region, year, Event_Code) %>%
      pivot_wider(names_from = year, values_from = Event_Code, values_fill = "")
    
    # Get year columns
    all_cols <- names(year_matrix)
    year_cols <- all_cols[!all_cols %in% c("County_Type", "Region")]
    
    # Skip if no year columns
    if (length(year_cols) == 0) {
      cat("  No year data for", season_name, "- skipping matrix\n")
      next
    }
    
    # Ensure year columns are character type
    year_cols <- as.character(year_cols)
    
    season_label <- case_when(
      season_name == "annual" ~ "Annual",
      season_name == "wet" ~ "Wet Season",
      season_name == "dry" ~ "Dry Season"
    )
    
    # Create the table
    gt_matrix <- year_matrix %>%
      arrange(County_Type, Region) %>%
      gt() %>%
      tab_header(
        title = md(paste0("**Extreme Events Timeline: ", season_label, "**")),
        subtitle = "ED = Extreme Drought | SD = Severe Drought | EF = Extreme Flood | SF = Severe Flood"
      ) %>%
      cols_label(
        County_Type = "County Type",
        Region = "Region/County"
      ) %>%
      tab_style(
        style = list(
          cell_fill(color = "#1e3a8a"),
          cell_text(color = "white", weight = "bold")
        ),
        locations = cells_column_labels()
      ) %>%
      tab_options(
        table.font.size = 8,
        heading.title.font.size = 14
      )
    
    # Apply styling for each event code manually with SUBTLE COLORS
    for (year_col in year_cols) {
      # Extreme Drought - Moderate Orange
      gt_matrix <- gt_matrix %>%
        tab_style(
          style = list(
            cell_fill(color = "#FF9933"),
            cell_text(color = "white", weight = "bold")
          ),
          locations = cells_body(
            columns = all_of(year_col),
            rows = .data[[year_col]] == "ED"
          )
        )
      
      # Severe Drought - Light Orange
      gt_matrix <- gt_matrix %>%
        tab_style(
          style = list(
            cell_fill(color = "#FFB366"),
            cell_text(color = "black", weight = "bold")
          ),
          locations = cells_body(
            columns = all_of(year_col),
            rows = .data[[year_col]] == "SD"
          )
        )
      
      # Extreme Flood - Very Light Blue
      gt_matrix <- gt_matrix %>%
        tab_style(
          style = list(
            cell_fill(color = "#B3D9FF"),
            cell_text(color = "black", weight = "bold")
          ),
          locations = cells_body(
            columns = all_of(year_col),
            rows = .data[[year_col]] == "EF"
          )
        )
      
      # Severe Flood - Extremely Light Blue
      gt_matrix <- gt_matrix %>%
        tab_style(
          style = list(
            cell_fill(color = "#D9ECFF"),
            cell_text(color = "black", weight = "bold")
          ),
          locations = cells_body(
            columns = all_of(year_col),
            rows = .data[[year_col]] == "SF"
          )
        )
    }
    
    # Save matrix table
    filename <- paste0("Extreme_Events_", season_label, "_Timeline.png")
    gtsave(gt_matrix, 
           filename = file.path(output_dir, gsub(" ", "_", filename)),
           vwidth = 2000, vheight = 1000)
    
    cat("  ✓ Created timeline matrix for", season_label, "\n")
  }
  
  # ============================================================================
  # TABLE 3: DETAILED EVENTS LIST BY COUNTY TYPE (SUBTLE COLORS)
  # ============================================================================
  
  cat("\nCreating detailed county type tables...\n")
  
  for (ct in unique(events_df$County_Type)) {
    
    ct_data <- events_df %>%
      filter(County_Type == ct) %>%
      arrange(Season, Region, year)
    
    if (nrow(ct_data) == 0) {
      cat("  No data for", ct, "- skipping\n")
      next
    }
    
    # Create detailed table
    detailed_table <- ct_data %>%
      mutate(
        Season_Label = case_when(
          Season == "annual" ~ "Annual",
          Season == "wet" ~ "Wet",
          Season == "dry" ~ "Dry"
        ),
        Event = paste(Severity, Type)
      ) %>%
      select(Season_Label, Region, year, Event, rainfall) %>%
      gt() %>%
      tab_header(
        title = md(paste0("**Extreme Events: ", ct, "**")),
        subtitle = "Complete Historical Record"
      ) %>%
      cols_label(
        Season_Label = "Season",
        Region = "Region/County",
        year = "Year",
        Event = "Event Type",
        rainfall = "Rainfall (mm)"
      ) %>%
      fmt_number(
        columns = rainfall,
        decimals = 1
      ) %>%
      # SUBTLE COLORS
      tab_style(
        style = list(
          cell_fill(color = "#FF9933"),
          cell_text(color = "white", weight = "bold")
        ),
        locations = cells_body(
          columns = everything(),
          rows = grepl("Extreme Drought", Event)
        )
      ) %>%
      tab_style(
        style = list(
          cell_fill(color = "#FFB366"),
          cell_text(color = "black", weight = "bold")
        ),
        locations = cells_body(
          columns = everything(),
          rows = grepl("Severe Drought", Event)
        )
      ) %>%
      tab_style(
        style = list(
          cell_fill(color = "#B3D9FF"),
          cell_text(color = "black", weight = "bold")
        ),
        locations = cells_body(
          columns = everything(),
          rows = grepl("Extreme Flood", Event)
        )
      ) %>%
      tab_style(
        style = list(
          cell_fill(color = "#D9ECFF"),
          cell_text(color = "black", weight = "bold")
        ),
        locations = cells_body(
          columns = everything(),
          rows = grepl("Severe Flood", Event)
        )
      ) %>%
      tab_style(
        style = list(
          cell_fill(color = "#1e3a8a"),
          cell_text(color = "white", weight = "bold")
        ),
        locations = cells_column_labels()
      ) %>%
      tab_options(
        table.font.size = 10
      )
    
    # Save detailed table
    filename <- paste0("Extreme_Events_Detailed_", gsub(" ", "_", ct), ".png")
    gtsave(detailed_table, 
           filename = file.path(output_dir, filename),
           vwidth = 1200, vheight = 1400)
    
    cat("  ✓ Created detailed table for", ct, "\n")
  }
  
  # ============================================================================
  # TABLE 4: COMBINED SEASONAL COMPARISON (SUBTLE COLORS)
  # ============================================================================
  
  cat("\nCreating combined summary table...\n")
  
  combined_summary <- events_df %>%
    mutate(
      Season_Label = case_when(
        Season == "annual" ~ "Annual",
        Season == "wet" ~ "Wet Season",
        Season == "dry" ~ "Dry Season"
      )
    ) %>%
    group_by(County_Type, Region, Season_Label, Type, Severity) %>%
    summarise(
      Count = n(),
      Years = paste(sort(unique(year)), collapse = ", "),
      .groups = "drop"
    ) %>%
    arrange(County_Type, Region, Season_Label, Type, Severity)
  
  if (nrow(combined_summary) > 0) {
    combined_table <- combined_summary %>%
      gt() %>%
      tab_header(
        title = md("**Complete Extreme Events Summary**"),
        subtitle = "All Seasons and Event Types"
      ) %>%
      cols_label(
        County_Type = "County Type",
        Region = "Region/County",
        Season_Label = "Season",
        Type = "Event Type",
        Severity = "Severity",
        Count = "Count",
        Years = "Years Affected"
      ) %>%
      # SUBTLE COLORS
      tab_style(
        style = list(
          cell_fill(color = "#FF9933"),
          cell_text(color = "white", weight = "bold")
        ),
        locations = cells_body(
          columns = everything(),
          rows = Type == "Drought" & Severity == "Extreme"
        )
      ) %>%
      tab_style(
        style = list(
          cell_fill(color = "#FFB366"),
          cell_text(color = "black", weight = "bold")
        ),
        locations = cells_body(
          columns = everything(),
          rows = Type == "Drought" & Severity == "Severe"
        )
      ) %>%
      tab_style(
        style = list(
          cell_fill(color = "#B3D9FF"),
          cell_text(color = "black", weight = "bold")
        ),
        locations = cells_body(
          columns = everything(),
          rows = Type == "Flood" & Severity == "Extreme"
        )
      ) %>%
      tab_style(
        style = list(
          cell_fill(color = "#D9ECFF"),
          cell_text(color = "black", weight = "bold")
        ),
        locations = cells_body(
          columns = everything(),
          rows = Type == "Flood" & Severity == "Severe"
        )
      ) %>%
      tab_style(
        style = list(
          cell_fill(color = "#1e3a8a"),
          cell_text(color = "white", weight = "bold")
        ),
        locations = cells_column_labels()
      ) %>%
      tab_options(
        table.font.size = 9,
        heading.title.font.size = 14
      ) %>%
      tab_source_note(
        source_note = md("**Color Legend:** Moderate Orange = Extreme Drought | Light Orange = Severe Drought | Light Blue = Extreme Flood | Very Light Blue = Severe Flood")
      )
    
    gtsave(combined_table, 
           filename = file.path(output_dir, "Extreme_Events_Complete_Summary.png"),
           vwidth = 1800, vheight = 1600)
    
    cat("  ✓ Created complete combined summary table\n")
  }
  
  # ============================================================================
  # TABLE 5: SUMMARY STATISTICS TABLE (SUBTLE COLORS)
  # ============================================================================
  
  cat("\nCreating statistics summary table...\n")
  
  stats_summary <- events_df %>%
    mutate(
      Season_Label = case_when(
        Season == "annual" ~ "Annual",
        Season == "wet" ~ "Wet Season",
        Season == "dry" ~ "Dry Season"
      )
    ) %>%
    group_by(County_Type, Season_Label, Type, Severity) %>%
    summarise(
      Total_Events = n(),
      Regions_Affected = n_distinct(Region),
      Years_Span = paste0(min(year), " - ", max(year)),
      Avg_Rainfall = mean(rainfall, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(County_Type, Season_Label, Type, Severity)
  
  if (nrow(stats_summary) > 0) {
    stats_table <- stats_summary %>%
      gt() %>%
      tab_header(
        title = md("**Extreme Events Statistics**"),
        subtitle = "Summary by County Type, Season, and Event Type"
      ) %>%
      cols_label(
        County_Type = "County Type",
        Season_Label = "Season",
        Type = "Event Type",
        Severity = "Severity",
        Total_Events = "Total Events",
        Regions_Affected = "Regions",
        Years_Span = "Time Span",
        Avg_Rainfall = "Avg Rainfall (mm)"
      ) %>%
      fmt_number(
        columns = Avg_Rainfall,
        decimals = 1
      ) %>%
      # SUBTLE COLORS
      tab_style(
        style = list(
          cell_fill(color = "#FF9933"),
          cell_text(color = "white", weight = "bold")
        ),
        locations = cells_body(
          columns = everything(),
          rows = Type == "Drought" & Severity == "Extreme"
        )
      ) %>%
      tab_style(
        style = list(
          cell_fill(color = "#FFB366"),
          cell_text(color = "black", weight = "bold")
        ),
        locations = cells_body(
          columns = everything(),
          rows = Type == "Drought" & Severity == "Severe"
        )
      ) %>%
      tab_style(
        style = list(
          cell_fill(color = "#B3D9FF"),
          cell_text(color = "black", weight = "bold")
        ),
        locations = cells_body(
          columns = everything(),
          rows = Type == "Flood" & Severity == "Extreme"
        )
      ) %>%
      tab_style(
        style = list(
          cell_fill(color = "#D9ECFF"),
          cell_text(color = "black", weight = "bold")
        ),
        locations = cells_body(
          columns = everything(),
          rows = Type == "Flood" & Severity == "Severe"
        )
      ) %>%
      tab_style(
        style = list(
          cell_fill(color = "#1e3a8a"),
          cell_text(color = "white", weight = "bold")
        ),
        locations = cells_column_labels()
      ) %>%
      tab_options(
        table.font.size = 10
      )
    
    gtsave(stats_table, 
           filename = file.path(output_dir, "Extreme_Events_Statistics.png"),
           vwidth = 1400, vheight = 1000)
    
    cat("  ✓ Created statistics summary table\n")
  }
  
  cat("\n✓ All extreme events tables created successfully!\n")
  
  return(list(
    combined_summary = combined_summary,
    stats_summary = stats_summary
  ))
}

# ============================================================================
# RUN THE FUNCTION TO CREATE ALL TABLES
# ============================================================================

if (exists("extreme_report") && !is.null(extreme_report)) {
  beautiful_tables <- create_extreme_events_tables(
    extreme_report, 
    "Outputs/Wavelet_Extreme_CountyType"
  )
  
  cat("\n", strrep("=", 80), "\n")
  cat("BEAUTIFUL EXTREME EVENTS TABLES CREATED!\n")
  cat(strrep("=", 80), "\n\n")
  
  cat("Tables created in: Outputs/Wavelet_Extreme_CountyType/\n")
  cat("  - Seasonal summary tables (Annual, Wet, Dry)\n")
  cat("  - Timeline matrix tables\n")
  cat("  - Detailed county type tables\n")
  cat("  - Complete summary table\n")
  cat("  - Statistics table\n")
  
} else {
  cat("Error: extreme_report not found. Please run the extreme value analysis first.\n")
}
