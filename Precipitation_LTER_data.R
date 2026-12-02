# -------------------------------------------------------
# 15. SUMMARIZE MAY-AUGUST PRECIPITATION
# -------------------------------------------------------

precip_daily <- read_csv(
  file.path(data_dir, "ntl20_v14.csv"),
  show_col_types = FALSE
) %>%
  mutate(
    sampledate = as.Date(sampledate),
    year = year(sampledate),
    month = month(sampledate)
  )

precip_summary <- precip_daily %>%
  filter(month %in% 5:8) %>%
  group_by(year) %>%
  summarise(
    summer_precip_mm = sum(precip_raw_mm, na.rm = TRUE),
    rainy_days = sum(precip_raw_mm > 0, na.rm = TRUE),
    mean_daily_precip = mean(precip_raw_mm, na.rm = TRUE),
    .groups = "drop"
  )

# Remove years without DOC measurements
doc_precip_complete <- doc_precip %>%
  filter(
    !is.na(mean_doc),
    !is.na(summer_precip_mm)
  )

# DOC versus summer precipitation
p_precip <- ggplot(
  doc_precip_complete,
  aes(x = summer_precip_mm, y = mean_doc)
) +
  geom_point(
    color = col_point,
    size = 3
  ) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    color = col_trend,
    fill = col_trend,
    linetype = "dashed",
    alpha = 0.15
  ) +
  geom_text(
    aes(label = year),
    nudge_y = 0.2,
    size = 3,
    check_overlap = TRUE
  ) +
  labs(
    title = "Summer precipitation vs. DOC",
    subtitle = "May–August precipitation and mean May–August DOC",
    x = "May–August precipitation (mm)",
    y = expression(DOC~(mg~C~L^{-1}))
  ) +
  theme_browning

print(p_precip)

# Regression
lm_precip <- lm(
  mean_doc ~ summer_precip_mm,
  data = doc_precip_complete
)

summary(lm_precip)

# -------------------------------------------------------
# 16. COMBINE DOC AND PRECIPITATION
# -------------------------------------------------------

doc_precip <- doc_summary %>%
  left_join(precip_summary, by = "year")

print(doc_precip, n = Inf)



# Model accounting for long-term DOC trend
model_year_precip <- lm(
  mean_doc ~ year + summer_precip_mm,
  data = doc_precip_complete
)

summary(model_year_precip)


#######################################

# -------------------------------------------------------
# ANNUAL SUMMER PRECIPITATION
# -------------------------------------------------------

# Calculate long-term average
mean_precip <- mean(
  precip_anomaly$summer_precip_mm,
  na.rm = TRUE
)

p_annual_precip <- ggplot(
  precip_anomaly,
  aes(x = year, y = summer_precip_mm)
) +
  
  # Annual precipitation bars
  geom_col(
    aes(fill = precip_anomaly > 0),
    width = 0.8
  ) +
  
  # Long-term average
  geom_hline(
    yintercept = mean_precip,
    linetype = "dashed",
    color = "black",
    linewidth = 0.8
  ) +
  
  # Label for average line
  annotate(
    "label",
    x = 2024,
    y = mean_precip + 35,
    label = paste0(
      "1985–2024 mean = ",
      round(mean_precip),
      " mm"
    ),
    hjust = 1,
    size = 4,
    label.size = 0,
    fill = "white"
  )+
  
  scale_fill_manual(
    values = c(
      "TRUE" = "#397C9B",
      "FALSE" = "#C58B53"
    ),
    labels = c(
      "FALSE" = "Below average",
      "TRUE" = "Above average"
    ),
    name = "Precipitation"
  ) +
  
  labs(
    title = "Interannual variation in summer precipitation",
    subtitle = paste(
      "Total accumulated precipitation, May 1–August 31,",
      "1985–2024"
    ),
    x = "Year",
    y = "Total precipitation (mm)",
    caption = paste(
      "Blue bars = above-average precipitation;",
      "orange bars = below-average precipitation.",
      "Dashed line = long-term summer average."
    )
  ) +
  
  theme_browning +
  
  theme(
    plot.caption = element_text(
      size = 10,
      color = "gray40",
      hjust = 0
    )
  )

print(p_annual_precip)

######################
# -------------------------------------------------------
# DOC AND PRECIPITATION: 2006–2015
# -------------------------------------------------------

# Keep all years, including years without DOC measurements
doc_precip_period <- tibble(
  year = 2006:2015
) %>%
  left_join(doc_summary, by = "year") %>%
  left_join(precip_summary, by = "year")

# DOC time series
p_doc_period <- ggplot(
  doc_precip_period,
  aes(x = year, y = mean_doc)
) +
  geom_line(
    color = col_point,
    linewidth = 1
  ) +
  geom_point(
    color = col_point,
    size = 3
  ) +
  scale_x_continuous(breaks = 2006:2015) +
  labs(
    title = "DOC concentrations",
    x = "Year",
    y = expression(DOC~(mg~C~L^{-1}))
  ) +
  theme_browning

# Precipitation time series
p_precip_period <- ggplot(
  doc_precip_period,
  aes(x = year, y = summer_precip_mm)
) +
  geom_col(
    aes(fill = summer_precip_mm > mean(precip_summary$summer_precip_mm)),
    width = 0.7
  ) +
  geom_hline(
    yintercept = mean(precip_summary$summer_precip_mm),
    linetype = "dashed"
  ) +
  scale_fill_manual(
    values = c(
      "TRUE" = "#397C9B",
      "FALSE" = "#C58B53"
    ),
    guide = "none"
  ) +
  scale_x_continuous(breaks = 2006:2015) +
  labs(
    title = "Summer precipitation",
    x = "Year",
    y = "Total precipitation (mm)"
  ) +
  theme_browning

# Combine
p_doc_period / p_precip_period
