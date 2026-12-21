# This script loads data on enrollment from Open Learnity, calculates key metrics, and generates corresponding visualizations.

library(readr)
library(dplyr)
library(tidyverse)
library(lubridate)
library(here)
library(ggtext)

# Data were downloaded weekly from OpenLearnity via the portal or using the he 00_openlearnity_download.R script
# Since the platform stores only the last login date for each user, successive weekly snapshots were combined to capture changes in users' last-login dates over time. 
# Duplicate records with identical user ID, login date and module were removed. 
# The resulting records were aggregated by month and module.

# Direct measures: user_id, module_title, last_login
# Derived variables: logged_users, logged_users_week

# load data
folder_path <- here::here("data/openlearnity")

# List all CSV files except id.csv
original_files <- list.files(
  path = folder_path,
  pattern = "\\.csv$",
  full.names = TRUE
)

# rename files
renames <- c(
  "data_management_plan_student_profile_info_" = "dmp_",
  "ETH_sensitive_data_student_profile_info_"   = "sensitive_data_",
  "open_fair_data_student_profile_info_"       = "fair_data",
  "open_formats_code_student_profile_info_"    = "openformats_code_",
  "storage_backup_versioning_student_profile_info_" = "storage_backup_versioning_",
  "ETH_RDM-01_2024_student_profile_info_" = "publishing_",
  "ETH_data_licences_student_profile_info_" = "licences_",
  "ETH_code_reproducibility_student_profile_info_" = "reproducibility_",
  "ETH_documentation_metadata_student_profile_info_" = "documentation_metadata_",
  "open_data_organisation_student_profile_info_" = "organisation_"
)

renamed_files <- str_replace_all(original_files, renames)

# Exclude files containing "id.csv"
files <- renamed_files[!grepl("id\\.csv", basename(renamed_files))]

# keep only the columns id, last_login, date_joined
wanted_cols <- c("id", "last_login", "date_joined")

# Process each file
for (file in files) {
  
  cat("Processing:", basename(file), "\n")
  
  # Read CSV
  df <- read_csv(file, show_col_types = FALSE)
  
  # Keep only selected columns
  df_selected <- df |>
    select(any_of(wanted_cols))
  
  # Save back with the same name
  write_csv(df_selected, file)
}

# Join datasets ----

df_openlearnity <- files |>
  map_dfr(~ read_csv(
    .x,
    col_types = cols(.default = "c"),
    show_col_types = FALSE
  ) |>
    mutate(
      file_name = basename(.x),
      module = str_extract(basename(.x), "^[^_]+"),
      
      # Robust date parsing (handles mixed formats)
      last_login = parse_date_time(
        last_login,
        orders = c(
          "ymd HMS", "ymd HM", "ymd",
          "dmy HMS", "dmy HM", "dmy",
          "mdy HMS", "mdy HM", "mdy"
        ),
        tz = "UTC"
      ),
      
      date_joined = parse_date_time(
        date_joined,
        orders = c(
          "ymd HMS", "ymd HM", "ymd",
          "dmy HMS", "dmy HM", "dmy",
          "mdy HMS", "mdy HM", "mdy"
        ),
        tz = "UTC"
      )
    )
  ) |>
  
  # Remove duplicate user + login date + module combinations
  distinct(id, last_login, module, .keep_all = TRUE) |>
  
  # Add module labels
  mutate(
    module_label = recode(
      module,
      dmp = "Writing Data Management Plans",
      documentation = "Data Documentation and Metadata",
      fair = "Open Research Data, Research Data Management, and FAIR",
      licences = "Data and Code Licenses",
      openformats = "Open Formats and Code",
      organisation = "Data Organization and Management",
      publishing = "Data Publishing and Long-Term Preservation",
      reproducibility = "Reproducibility and Code Management",
      sensitive = "Sensitive Data",
      storage = "Data Storage, Backup and Versioning"
    )
  )


# Monthly visits ----

df_openlearnity_monthly_visits <- df_openlearnity |>
  filter(!is.na(last_login)) |>
  mutate(
    month = floor_date(last_login, unit = "month")
  ) |>
  group_by(module, module_label, month) |>
  summarise(
    n_visits = n(),
    .groups = "drop"
  ) |>
  arrange(module, month)


# Define campaign start dates ----

campaign_dates <- tibble(
  module = c(
    "dmp", "documentation", "fair", "licences",
    "openformats", "organisation", "publishing",
    "reproducibility", "sensitive", "storage"
  ),
  campaign_start = as.Date(c(
    "2026-03-23", "2026-06-29", "2026-02-23",
    "2026-11-19", "2026-11-06", "2026-04-21",
    "2026-12-03", "2026-10-26", "2026-05-19",
    "2026-10-01"
  ))
)

# Monthly plot ----

fig1 <- ggplot(
  df_openlearnity_monthly_activity |>
    filter(month >= as.Date("2026-01-01")),
  aes(x = month, y = n_visits)
) +
  
  geom_col(
    fill = "#2C7BB6",
    alpha = 0.8,
    width = 25
  ) +
  
  # Marketing campaign start
  geom_vline(
    data = campaign_dates,
    aes(
      xintercept = campaign_start,
      color = "Marketing campaign"
    ),
    linetype = "dashed",
    linewidth = 0.8
  ) +
  
  scale_x_date(
    date_breaks = "1 month",
    date_labels = "%b %Y",
    expand = expansion(mult = c(0.02, 0.05))
  ) +
  
  facet_wrap(
    ~ module,
    scales = "fixed",
    nrow = 2,
    ncol = 5,
    labeller = labeller(
      module = c(
        "dmp" = "Writing Data\nManagement Plans",
        "documentation" = "Data Documentation\nand Metadata",
        "fair" = "Open Research Data,\nRDM and FAIR",
        "licences" = "Data and\nCode Licences",
        "openformats" = "Open Formats\nand Code",
        "organisation" = "Data Organization\nand Management",
        "publishing" = "Data Publishing and\nLong-Term Preservation",
        "reproducibility" = "Reproducibility and\nCode Management",
        "sensitive" = "Sensitive Data",
        "storage" = "Data Storage,\nBackup and Versioning"
      )
    )
  ) +
  
  scale_color_manual(
    name = "",
    values = c("Marketing campaign" = "red")
  ) +
  
  labs(
    x = "Month",
    y = "Number of logged visits",
    caption = paste0(
      "<b>Selected time period:</b> January 2026 onwards.<br>",
      "<b>Data source:</b> OpenLearnity.<br>"
    )
  ) +
  
  theme_minimal(base_size = 14) +
  
  theme(
    legend.position = "bottom",
    
    axis.text.x = element_text(
      size = 6,
      angle = 90,
      hjust = 1,
      vjust = 1
    ),
    
    axis.text.y = element_text(size = 8),
    strip.text = element_text(size = 9),
    axis.title = element_text(size = 10),
    
    plot.caption = ggtext::element_markdown(
      size = 9,
      hjust = 0,
      lineheight = 1.3
    ),
    
    panel.spacing = unit(1, "lines"),
    panel.grid.minor = element_blank()
  )

fig1

ggsave(
  here::here("figures", "monthly_users_by_module_2026.png"),
  plot = fig1,
  width = 16,
  height = 9,
  dpi = 300
)

# Number of users per module ----

# Select the time period: 

# Jan - Mar 2026
df_openlearnity_users_q1 <- df_openlearnity |>
  filter(last_login >= as.Date("2026-01-01") &
           last_login <= as.Date("2026-03-31")) |>
  distinct(id, module,.keep_all = T) |>
  group_by(module, module_label) |>
  summarise(total_users = n()) |>
  ungroup()

# Apr - Jun 2026
df_openlearnity_users_q2 <- df_openlearnity |>
  filter(last_login >= as.Date("2026-04-01") &
           last_login <= as.Date("2026-06-30")) |>
  distinct(id, module,.keep_all = T) |>
  group_by(module, module_label) |>
  summarise(total_users = n()) |>
  ungroup()

# Jul - Sep 2026
df_openlearnity_users_q3 <- df_openlearnity |>
  filter(last_login >= as.Date("2026-07-01") &
           last_login <= as.Date("2026-09-30")) |>
  distinct(id, module,.keep_all = T) |>
  group_by(module, module_label) |>
  summarise(total_users = n()) |>
  ungroup()



# Jan - Mar 2026 (Q1)
df_openlearnity_users_q1 <- df_openlearnity |>
  filter(
    last_login >= as.Date("2026-01-01"),
    last_login <= as.Date("2026-03-30")
  ) |>
  distinct(id, last_login, module, .keep_all = TRUE) |>
  group_by(module, module_label) |>
  summarise(
    total_visits = n(),
    .groups = "drop"
  ) 
df_openlearnity_users_q1

# Apr - Jun 2026 (Q2)
df_openlearnity_users_q2 <- df_openlearnity |>
  filter(
    last_login >= as.Date("2026-04-01"),
    last_login <= as.Date("2026-06-30")
  ) |>
  distinct(id, last_login, module, .keep_all = TRUE) |>
  group_by(module, module_label) |>
  summarise(
    total_visits = n(),
    .groups = "drop"
  ) 
df_openlearnity_users_q2

# Jul - Sep 2026 (Q3)
df_openlearnity_users_q3 <- df_openlearnity |>
  filter(
    last_login >= as.Date("2026-07-01"),
    last_login <= as.Date("2026-09-30")
  ) |>
  distinct(id, last_login, module, .keep_all = TRUE) |>
  group_by(module, module_label) |>
  summarise(
    total_visits = n(),
    .groups = "drop"
  ) 
df_openlearnity_users_q3

# Oct - Dec 2026 (Q4)
df_openlearnity_users_q4 <- df_openlearnity |>
  filter(
    last_login >= as.Date("2026-10-01"),
    last_login <= as.Date("2026-12-30")
  ) |>
  distinct(id, last_login, module, .keep_all = TRUE) |>
  group_by(module, module_label) |>
  summarise(
    total_visits = n(),
    .groups = "drop"
  ) 
df_openlearnity_users_q4
