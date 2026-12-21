# This script processes data from Matomo (OpenLearnity), calculates key metrics, and generates corresponding visualizations.

library(dplyr)
library(tidyr)
library(ggplot2)
library(ggtext)
library(lubridate)
library(stringr)
library(here)

# data for this script is manually downloaded from the Matomo platform quaterly.

# Matomo ----

# Direct measures: module_title, unique_pageviews, entrances, actions_after_entry, bounces
# Derived variables: engagement_per_entrance, bounces rate

# unique_pageviews: proxy for reach / interest
# engagement_per_entrance: proxy for depth of interaction

# load data ----
matomo_pages_q1 <- read.csv(here("data", "matomo", "matomo_pages_q1.csv"))
matomo_pages_q2 <- read.csv(here("data", "matomo", "matomo_pages_q2.csv"))
matomo_pages_q3 <- read.csv(here("data", "matomo", "matomo_pages_q3.csv"))
matomo_pages_q4 <- read.csv(here("data", "matomo", "matomo_pages_q4.csv"))

pages <- c(
  "/courses/course-v1:open fair data/about",
  "/courses/course-v1:data management plan/about",
  "/courses/course-v1:open data organisation/about",
  "/courses/course-v1:ETH sensitive data/about",
  "/courses/course-v1:ETH documentation metadata/about",
  "/courses/course-v1:storage backup versioning/about",
  "/courses/course-v1:ETH code reproducibility/about",
  "/courses/course-v1:open formats code/about",
  "/courses/course-v1:ETH data licences/about",
  "/courses/course-v1:ETH RDM-01 2024/about"
)

modules <- c(
  "Open Research Data, Research Data Management, and FAIR",
  "Writing Data Management Plans",
  "Data Organization and Management",
  "Sensitive Data",
  "Data Documentation and Metadata",
  "Data Storage, Backup and Versioning",
  "Reproducibility and Code Management",
  "Open Formats and Code",
  "Data and Code Licenses",
  "Data Publishing and Long-Term Preservation"
)

module_map <- setNames(modules, pages)

# Extract and rename
matomo_q1 <- matomo_pages_q1 |>
  filter(Label %in% pages) |>
  mutate(Label = module_map[Label]) |>
  rename(module_title = Label,
         unique_pageviews = Unique.Pageviews,
         pageviews = Pageviews,
         total_time_spent = Total.time.spent.by.visitors..in.seconds.,
         entrances = Entrances,
         bounces = Bounces,
         actions_after_entry = Actions.after.entering.here) |>
  mutate(
    engagement_per_entrance = actions_after_entry / entrances,
    bounce_rate = bounces / entrances * 100
  )

#select variables to plot ----
matomo_q1_metrics <- matomo_q1 |>
  select(
    module_title,
    unique_pageviews,
    engagement_per_entrance,
    bounce_rate
  )

# reshape for plotting ----
matomo_q1_metrics_long <- matomo_q1_metrics |>
  pivot_longer(
    cols = c(unique_pageviews, engagement_per_entrance, bounce_rate),
    names_to = "metric",
    values_to = "value"
  ) |>
  mutate(
    metric = factor(metric,
                    levels = c("unique_pageviews",
                               "engagement_per_entrance",
                               "bounce_rate")),
    
    metric_label = recode(metric,
                          unique_pageviews = "Unique pageviews",
                          engagement_per_entrance = "Engagement per entrance",
                          bounce_rate = "Bounce rate"
    )
  )

# get data from Openlearnity
openlearnity_metrics_q1_long <- df_openlearnity_users_q1 |>
  mutate(
    metric = "total_visits",
    metric_label = "Logged users",
    value = total_visits
  ) |>
  rename(module_title = module_label) |>
  select(module_title, metric, metric_label, value)

# combine datasets OL and Matomo
metrics_ol_matomo_q1 <- bind_rows(openlearnity_metrics_q1_long, matomo_q1_metrics_long) |>
  mutate(metric_label = factor(metric_label,
                               levels = c("Logged users",
                                          "Unique pageviews",
                                          "Engagement per entrance",
                                          "Bounce rate")
  ))

# plot combine OL and Matomo
fig2 <- ggplot(metrics_ol_matomo_q1,
               aes(x = reorder(module_title, value),
                   y = value)) +
  
  geom_col(aes(fill = metric)) +
  coord_flip() +
  
  facet_wrap(~metric_label, scales = "free_x", nrow = 1, strip.position = "bottom") +
  
  scale_y_continuous(labels = scales::label_number(accuracy = 1)) +
  
  scale_fill_manual(values = c(
    "total_visits" = "#7570B3",
    "unique_pageviews" = "#1B9E77",
    "engagement_per_entrance" = "#D95F02",
    "bounce_rate" = "#E6AB02"
  )) +
  
  labs(
    title = "",
    x = "Module",
    y = "",
    fill = "",
    caption = "<b>Selected time period:</b> Jan-Mar 2026.<br>
       <b>Data source:</b> OpenLearnity and Matomo."
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(size = 11),
    axis.text.y = element_text(size = 11),
    strip.text = element_text(size = 11),
    strip.placement = "outside",
    strip.background = element_blank(),
    plot.title = element_text(size = 13),
    axis.title = element_text(size = 11),
    plot.caption = element_markdown(size = 12, hjust = 1, lineheight = 1.3),
  )

fig2

# Quarterly data ----

# Matomo: quarterly analysis ----
# Data manually downloaded from the Matomo platform quarterly.

# Direct measures:
# module_title, unique_pageviews, entrances,
# actions_after_entry, bounces
#
# Derived variables:
# engagement_per_entrance, bounce_rate

# Module mapping ----

pages <- c(
  "/courses/course-v1:open fair data/about",
  "/courses/course-v1:data management plan/about",
  "/courses/course-v1:open data organisation/about",
  "/courses/course-v1:ETH sensitive data/about",
  "/courses/course-v1:ETH documentation metadata/about",
  "/courses/course-v1:storage backup versioning/about",
  "/courses/course-v1:ETH code reproducibility/about",
  "/courses/course-v1:open formats code/about",
  "/courses/course-v1:ETH data licences/about",
  "/courses/course-v1:ETH RDM-01 2024/about"
)

modules <- c(
  "Open Research Data, Research Data Management, and FAIR",
  "Writing Data Management Plans",
  "Data Organization and Management",
  "Sensitive Data",
  "Data Documentation and Metadata",
  "Data Storage, Backup and Versioning",
  "Reproducibility and Code Management",
  "Open Formats and Code",
  "Data and Code Licenses",
  "Data Publishing and Long-Term Preservation"
)

module_map <- setNames(modules, pages)

# Fixed module order for all plots ----

module_order <- c(
  "Writing Data Management Plans",
  "Data Documentation and Metadata",
  "Open Research Data, Research Data Management, and FAIR",
  "Data and Code Licenses",
  "Open Formats and Code",
  "Data Organization and Management",
  "Data Publishing and Long-Term Preservation",
  "Reproducibility and Code Management",
  "Sensitive Data",
  "Data Storage, Backup and Versioning"
)

# Quarterly datasets ----

matomo_data <- list(
  q1 = matomo_pages_q1,
  q2 = matomo_pages_q2,
  q3 = matomo_pages_q3,
  q4 = matomo_pages_q4
)

openlearnity_data <- list(
  q1 = df_openlearnity_users_q1,
  q2 = df_openlearnity_users_q2,
  q3 = df_openlearnity_users_q3,
  q4 = df_openlearnity_users_q4
)

quarter_periods <- c(
  q1 = "Jan-Mar 2026",
  q2 = "Apr-Jun 2026",
  q3 = "Jul-Sep 2026",
  q4 = "Oct-Dec 2026"
)

# Function to process and plot one quarter ----

make_quarter_plot <- function(quarter) {
  
  # Process Matomo data
  matomo <- matomo_data[[quarter]] |>
    filter(Label %in% pages) |>
    mutate(
      Label = unname(module_map[Label])
    ) |>
    group_by(module_title = Label) |>
    summarise(
      unique_pageviews = sum(Unique.Pageviews, na.rm = TRUE),
      pageviews = sum(Pageviews, na.rm = TRUE),
      total_time_spent = sum(Total.time.spent.by.visitors..in.seconds., na.rm = TRUE),
      entrances = sum(Entrances, na.rm = TRUE),
      bounces = sum(Bounces, na.rm = TRUE),
      actions_after_entry = sum(Actions.after.entering.here, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(
      engagement_per_entrance = if_else(
        entrances > 0,
        actions_after_entry / entrances,
        NA_real_
      ),
      bounce_rate = if_else(
        entrances > 0,
        bounces / entrances * 100,
        NA_real_
      )
    )
  
  # Select and reshape Matomo metrics
  matomo_long <- matomo |>
    select(
      module_title,
      unique_pageviews,
      engagement_per_entrance,
      bounce_rate
    ) |>
    pivot_longer(
      cols = c(
        unique_pageviews,
        engagement_per_entrance,
        bounce_rate
      ),
      names_to = "metric",
      values_to = "value"
    ) |>
    mutate(
      metric_label = recode(
        metric,
        unique_pageviews = "Unique pageviews",
        engagement_per_entrance = "Engagement per entrance",
        bounce_rate = "Bounce rate"
      )
    )
  
  # Process OpenLearnity data
  openlearnity_long <- openlearnity_data[[quarter]] |>
    mutate(
      metric = "total_visits",
      metric_label = "Logged visits",
      value = total_visits
    ) |>
    rename(
      module_title = module_label
    ) |>
    select(
      module_title,
      metric,
      metric_label,
      value
    )
  
  # Combine OpenLearnity and Matomo
  combined <- bind_rows(
    openlearnity_long,
    matomo_long
  ) |>
    mutate(
      metric_label = factor(
        metric_label,
        levels = c(
          "Logged visits",
          "Unique pageviews",
          "Engagement per entrance",
          "Bounce rate"
        )
      ),
      # Enforce the same module order everywhere
      module_title = factor(
        module_title,
        levels = module_order
      )
    )
  
  # Plot ----
  ggplot(
    combined,
    aes(
      x = module_title,
      y = value
    )
  ) +
    geom_col(aes(fill = metric)) +
    coord_flip() +
    
    facet_wrap(
      ~metric_label,
      scales = "free_x",
      nrow = 1,
      strip.position = "bottom"
    ) +
    
    scale_x_discrete(
      limits = rev(module_order),
      drop = FALSE
    ) +
    
    scale_y_continuous(
      labels = scales::label_number(accuracy = 1)
    ) +
    
    scale_fill_manual(
      values = c(
        "total_visits" = "#7570B3",
        "unique_pageviews" = "#1B9E77",
        "engagement_per_entrance" = "#D95F02",
        "bounce_rate" = "#E6AB02"
      )
    ) +
    
    labs(
      title = "",
      x = "Module",
      y = "",
      fill = "",
      caption = paste0(
        "<b>Selected time period:</b> ",
        quarter_periods[[quarter]],
        ".<br>",
        "<b>Data source:</b> OpenLearnity and Matomo."
      )
    ) +
    
    theme_minimal() +
    
    theme(
      legend.position = "none",
      axis.text.x = element_text(size = 11),
      axis.text.y = element_text(size = 11),
      strip.text = element_text(size = 11),
      strip.placement = "outside",
      strip.background = element_blank(),
      plot.title = element_text(size = 13),
      axis.title = element_text(size = 11),
      plot.caption = element_markdown(
        size = 12,
        hjust = 1,
        lineheight = 1.3
      )
    )
}

# Generate quarterly plots ----

fig2_q1 <- make_quarter_plot("q1")
fig2_q2 <- make_quarter_plot("q2")
fig2_q3 <- make_quarter_plot("q3")
fig2_q4 <- make_quarter_plot("q4")

# Save plots ----
# Make sure the figures folder exists first.

ggsave(
  here("figures", "matomo_openlearnity_q1.png"),
  plot = fig2_q1,
  width = 16,
  height = 7,
  dpi = 300
)

ggsave(
  here("figures", "matomo_openlearnity_q2.png"),
  plot = fig2_q2,
  width = 16,
  height = 7,
  dpi = 300
)

ggsave(
  here("figures", "matomo_openlearnity_q3.png"),
  plot = fig2_q3,
  width = 16,
  height = 7,
  dpi = 300
)

ggsave(
  here("figures", "matomo_openlearnity_q4.png"),
  plot = fig2_q4,
  width = 16,
  height = 7,
  dpi = 300
)

