library(tidyverse)
library(readxl)
library(lubridate)

# Standardise names across all datasets
clean_names_text <- function(x) {
  x %>%
    str_squish() %>%
    str_to_lower() %>%
    str_replace_all("\\s+", "_")
}

# Import every catch-log sheet and combine them
catch_file <- here::here(
  "data", "workshop2", "estuary_catch_log.xlsx"
)

catch_clean <- excel_sheets(catch_file) %>%
  map_dfr(~ read_excel(catch_file, sheet = .x)) %>%
  mutate(
    site = clean_names_text(site),
    species = clean_names_text(species),
    date = as.Date(date)
  )

metadata_clean <- read_csv(
  here::here("data", "workshop2", "estuary_metadata.csv"),
  show_col_types = FALSE
) %>%
  mutate(site_name = clean_names_text(site_name))

dictionary_clean <- read_csv(
  here::here("data", "workshop2", "species_dictionary.csv"),
  show_col_types = FALSE
) %>%
  mutate(common_name = clean_names_text(common_name))

sonde_clean <- read_csv(
  here::here("data", "workshop2", "estuary_sonde_data.csv"),
  show_col_types = FALSE
) %>%
  mutate(
    site = clean_names_text(site),
    timestamp = dmy_hm(timestamp, tz = "Australia/Brisbane"),
    date = as.Date(timestamp, tz = "Australia/Brisbane"),
    turbidity = na_if(turbidity, -999)
  )

# Preserve NA if an entire group has no valid readings
mean_valid <- function(x) {
  if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
}

daily_water <- sonde_clean %>%
  group_by(site, date) %>%
  summarise(
    temperature = mean_valid(temperature),
    salinity = mean_valid(salinity),
    turbidity = mean_valid(turbidity),
    .groups = "drop"
  )

catch_complete <- catch_clean %>%
  complete(
    nesting(site, date),
    species = dictionary_clean$common_name
  ) %>%
  mutate(count = coalesce(count, 0))

master_data <- catch_complete %>%
  left_join(
    dictionary_clean,
    by = join_by(species == common_name),
    relationship = "many-to-one"
  ) %>%
  left_join(
    metadata_clean,
    by = join_by(site == site_name),
    relationship = "many-to-one"
  ) %>%
  left_join(
    daily_water,
    by = join_by(site, date),
    relationship = "many-to-one"
  ) %>%
  mutate(
    zone = factor(
      zone,
      levels = c("Upstream", "Middle", "Downstream", "Marine")
    )
  ) %>%
  select(
    site, date, zone, lat, lon,
    scientific_name, count,
    temperature, salinity, turbidity
  ) %>%
  arrange(zone, date, scientific_name)

# Validate the finished dataset
stopifnot(
  nrow(master_data) == 480,
  !anyNA(master_data$scientific_name),
  !anyNA(master_data$zone),
  !anyNA(master_data$salinity),
  !anyDuplicated(
    master_data[c("site", "date", "scientific_name")]
  )
)

glimpse(master_data)

summary_table <- master_data %>%
  group_by(scientific_name, zone) %>%
  summarise(
    n_catch = sum(!is.na(count)),
    mean_count = mean(count, na.rm = TRUE),
    sd_count = sd(count, na.rm = TRUE),
    n_salinity = sum(!is.na(salinity)),
    mean_salinity = mean(salinity, na.rm = TRUE),
    sd_salinity = sd(salinity, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    se_count = sd_count / sqrt(n_catch),
    se_salinity = sd_salinity / sqrt(n_salinity)
  ) %>%
  arrange(scientific_name, zone)

summary_table

estuary_plot <- ggplot(
  summary_table,
  aes(
    x = mean_salinity,
    y = mean_count,
    colour = zone
  )
) +
  geom_errorbar(
    aes(
      ymin = mean_count - se_count,
      ymax = mean_count + se_count
    ),
    width = 0.3
  ) +
  geom_point(size = 3) +
  facet_wrap(~ scientific_name, ncol = 2) +
  scale_colour_viridis_d(drop = FALSE) +
  labs(
    x = "Mean daily salinity",
    y = "Mean daily fish count",
    colour = "Estuary zone",
    caption = paste(
      "Points represent zone means across 30 sampled days.",
      "Error bars show ±1 standard error of fish counts."
    )
  ) +
  theme_minimal() +
  theme(
    strip.text = element_text(face = "italic"),
    legend.position = "bottom"
  )

estuary_plot

dir.create(
  here::here("outputs"),
  recursive = TRUE,
  showWarnings = FALSE
)

write_csv(
  master_data,
  here::here("outputs", "estuary_master_data.csv")
)

write_csv(
  summary_table,
  here::here("outputs", "estuary_summary_table.csv")
)

ggsave(
  here::here("outputs", "estuary_salinity_fish_counts.png"),
  plot = estuary_plot,
  width = 9,
  height = 6,
  dpi = 300
)
