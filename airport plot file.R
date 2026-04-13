# ============================================================
# Busiest Passenger Airports — Data Wrangling (R)
# ============================================================
# Airports:
#   ATL  Hartsfield-Jackson Atlanta International Airport
#   FRA  Frankfurt Airport
#   PKX  Beijing Daxing International Airport
#   DXB  Dubai International Airport
#   LHR  London Heathrow Airport
#   DFW  Dallas/Fort Worth International Airport
#
# Years: 2020–2025
# Source: Wikipedia — List of Busiest Airports by Passenger Traffic
# Passengers measured in millions (total enplaned + deplaned + transit)
# ============================================================

library(tidyverse)

# ------------------------------------------------------------
# 1. Enter raw data directly from Wikipedia's table
#    (wide format, one column per year)
# ------------------------------------------------------------
airports_wide <- tribble(
  ~iata_code, ~airport_name,                      ~city,              ~country,         ~region,
  ~`2020`, ~`2021`, ~`2022`, ~`2023`, ~`2024`, ~`2025`,
  
  "ATL", "Hartsfield-Jackson Atlanta Intl", "Atlanta",           "United States",  "North America",
  42.92,   75.70,   93.70,  104.65,  108.07,  106.30,
  
  "FRA", "Frankfurt Airport",               "Frankfurt",         "Germany",        "Europe",
  18.77,   24.81,   48.92,   59.36,   61.56,   63.19,
  
  "PKX", "Beijing Daxing Intl",             "Beijing",           "China",          "East Asia",
  16.00,   25.00,   10.23,   39.41,   49.42,   56.00,
  
  "DXB", "Dubai International",             "Dubai",             "UAE",            "Middle East",
  25.84,   29.11,   66.10,   86.90,   92.30,   95.20,
  
  "LHR", "London Heathrow",                 "London",            "United Kingdom", "Europe",
  22.11,   19.39,   61.60,   79.20,   83.86,   84.46,
  
  "DFW", "Dallas/Fort Worth Intl",          "Dallas-Fort Worth", "United States",  "North America",
  39.40,   62.50,   73.40,   81.80,   87.80,   90.00
)

# ------------------------------------------------------------
# 2. Pivot to tidy (long) format
#    One row = one airport × one year
# ------------------------------------------------------------
airports_tidy <- airports_wide |>
  pivot_longer(
    cols      = `2020`:`2025`,
    names_to  = "year",
    values_to = "passengers_millions"
  ) |>
  mutate(year = as.integer(year)) |>
  arrange(iata_code, year)

# ------------------------------------------------------------
# 3. Add year-over-year change columns (within each airport)
# ------------------------------------------------------------
airports_tidy <- airports_tidy |>
  group_by(iata_code) |>
  mutate(
    yoy_change_millions = passengers_millions - lag(passengers_millions),
    yoy_pct_change      = round((passengers_millions / lag(passengers_millions) - 1) * 100, 1)
  ) |>
  ungroup()

# ------------------------------------------------------------
# 4. Enforce factor ordering for airports (by 2024 traffic)
# ------------------------------------------------------------
airport_order <- airports_tidy |>
  filter(year == 2024) |>
  arrange(desc(passengers_millions)) |>
  pull(iata_code)

airports_tidy <- airports_tidy |>
  mutate(iata_code = factor(iata_code, levels = airport_order))

# ------------------------------------------------------------
# 5. Preview
# ------------------------------------------------------------
glimpse(airports_tidy)
print(airports_tidy, n = 36)







# ============================================================
# Busiest Passenger Airports — Line Plot (2020–2025)
# ============================================================

library(tidyverse)

# ------------------------------------------------------------
# Plot-specific wrangling: label data for direct line labels
# (avoids a legend; one label anchored at the 2025 endpoint)
# ------------------------------------------------------------
label_data <- airports_tidy |>
  filter(year == 2025)

# ------------------------------------------------------------
# Plot
# ------------------------------------------------------------
ggplot(airports_tidy, aes(x = year, y = passengers_millions,
                          color = iata_code, group = iata_code)) +
  
  # COVID dip shading
  annotate("rect",
           xmin = 2019.5, xmax = 2021.5,
           ymin = -Inf,   ymax = Inf,
           fill = "grey90", alpha = 0.5) +
  annotate("text",
           x = 2020.5, y = 108,
           label = "COVID-19\nrestrictions",
           size = 3, color = "grey50", fontface = "italic") +
  
  # Lines and points
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.5) +
  
  # Direct endpoint labels (replaces legend)
  geom_text(data  = label_data,
            aes(label = paste0(iata_code, "\n", passengers_millions, "M")),
            hjust  = -0.1,
            size   = 3.2,
            fontface = "bold",
            show.legend = FALSE) +
  
  # Axis formatting
  scale_x_continuous(
    breaks = 2020:2025,
    expand = expansion(mult = c(0.03, 0.16))   # right margin for labels
  ) +
  scale_y_continuous(
    breaks = seq(0, 120, by = 20),
    labels = scales::label_number(suffix = "M"),
    limits = c(0, 120)
  ) +
  scale_color_brewer(palette = "Dark2") +
  
  # Labels
  labs(
    title    = "Annual Passenger Traffic at Six Major Airports (2020–2025)",
    subtitle = "Total passengers (enplaned + deplaned + direct transit), in millions",
    x        = "Year",
    y        = "Passengers (millions)",
    caption  = "Source: Wikipedia — List of Busiest Airports by Passenger Traffic\n2025 figures are preliminary estimates published by each airport's operator."
  ) +
  
  # Theme
  theme_minimal(base_size = 13) +
  theme(
    plot.title       = element_text(face = "bold", size = 14),
    plot.subtitle    = element_text(color = "grey40", margin = margin(b = 10)),
    plot.caption     = element_text(color = "grey50", size = 8, hjust = 0),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    axis.line.x      = element_line(color = "grey70"),
    legend.position  = "none"
  )

