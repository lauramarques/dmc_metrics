# This script processes data from Google Analytics (ORD Portal), calculates key metrics, and generates corresponding visualizations.

library(tidyverse)
library(lubridate)
library(here)
library(dplyr)
library(stringr)
library(ggplot2)

# data for this script is manually downloaded from the Google Analytics platform quaterly.

# Direct measures: page_title, views, active_users  

# load data ----
google_analytics_q1 <- read.csv(here("data", "google_analytics", "google_analytics_q1.csv"))
google_analytics_q2 <- read.csv(here("data", "google_analytics", "google_analytics_q2.csv"))
google_analytics_q3 <- read.csv(here("data", "google_analytics", "google_analytics_q3.csv"))

ord_pages <- c(
  "Training Archive",
  "Open Research Data Portal",
  "Research Data Services Explorer",
  "Projects",
  "About",
  "Documents Archive"
)

df_google_analytics_q1 <- google_analytics_q1 |>
  rename(page_title = Page.title.and.screen.class,
         views = Views,
         active_users = Active.users,
         views_per_user = Views.per.active.user,
         average_time_per_user = Average.engagement.time.per.active.user,
         event_count = Event.count,
         key_events = Key.events,
         total_revenue = Total.revenue) |>
  mutate(page_title = str_remove(page_title, " \\| Open Research Data Portal")) |>
  filter(page_title %in% ord_pages) |>
  mutate(page_title = recode(page_title,
                             "Training Archive" = "Training",
                             "Documents Archive" = "Documents",
                             "Research Data Services Explorer" = "Services",
                             "Open Research Data Portal" = "Home")) |>
  mutate(page_title = factor(page_title,
                             levels = c(
                               "Home",
                               "Projects",
                               "Training",
                               "Services",
                               "Documents",
                               "About"
                             )))

# views = intensity of use per page
# active_users = reach per page

# calculate and select variables to plot ----
df_ga_metrics_q1 <- df_google_analytics_q1 |>
  select(
    page_title,
    views,
    active_users)

# reshape for plotting ----
df_ga_metrics_q1_long <- pivot_longer(df_ga_metrics_q1,
                        cols = c(views, active_users),
                        names_to = "metric",
                        values_to = "value") |>
  mutate(
    metric = factor(metric,
                    levels = c("active_users",
                               "views")),
    
    metric_label = recode(metric,
                          active_users = "Active users",
                          views = "Views"
    )
  )

# plot ----

fig3 <- ggplot(df_ga_metrics_q1_long, 
               aes(x = reorder(page_title, value),
                   y = value,
                   fill = metric)) +
  geom_bar(stat = "identity", position = "dodge") +
  coord_flip() +
  scale_fill_discrete(labels = c(
    views = "Views",
    active_users = "Active users"
  )) +
  labs(
    y = "Metric",
    x = "ORD portal pages",
    caption = "<b>Selected time period:</b> Jan-Mar 2026.<br>
       <b>Data source:</b> Google Analytics.") +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(size = 11),
    axis.text.y = element_text(size = 11),
    strip.text = element_text(size = 12),
    plot.title = element_text(size = 14),
    axis.title = element_text(size = 12),
    legend.text = element_text(size = 11),
    plot.caption = element_markdown(size = 12, hjust = 1, lineheight = 1.3)
  )

fig3



# Google Analytics ----

# Page mapping and fixed order ----

ord_pages <- c(
  "Training Archive",
  "Open Research Data Portal",
  "Research Data Services Explorer",
  "Projects",
  "About",
  "Documents Archive"
)

page_order <- c(
  "Home",
  "Projects",
  "Training",
  "Services",
  "Documents",
  "About"
)

# Quarterly datasets ----

google_analytics_data <- list(
  q1 = google_analytics_q1,
  q2 = google_analytics_q2,
  q3 = google_analytics_q3#,
  #q4 = google_analytics_q4
)

quarter_periods <- c(
  q1 = "Jan-Mar 2026",
  q2 = "Apr-Jun 2026",
  q3 = "Jul-Sep 2026"#,
  #q4 = "Oct-Dec 2026"
)

# Function to process and plot one quarter ----

make_ga_plot <- function(quarter) {
  
  # Process Google Analytics data
  ga <- google_analytics_data[[quarter]] |>
    rename(
      page_title = Page.title.and.screen.class,
      views = Views,
      active_users = Active.users,
      views_per_user = Views.per.active.user,
      average_time_per_user =
        Average.engagement.time.per.active.user,
      event_count = Event.count,
      key_events = Key.events,
      total_revenue = Total.revenue
    ) |>
    mutate(
      page_title = str_remove(
        page_title,
        " \\| Open Research Data Portal"
      )
    ) |>
    filter(page_title %in% ord_pages) |>
    mutate(
      page_title = recode(
        page_title,
        "Training Archive" = "Training",
        "Documents Archive" = "Documents",
        "Research Data Services Explorer" = "Services",
        "Open Research Data Portal" = "Home"
      ),
      page_title = factor(
        page_title,
        levels = page_order
      )
    )
  
  # Select metrics to plot
  ga_metrics <- ga |>
    select(
      page_title,
      views,
      active_users
    )
  
  # Reshape for plotting
  ga_metrics_long <- ga_metrics |>
    pivot_longer(
      cols = c(views, active_users),
      names_to = "metric",
      values_to = "value"
    ) |>
    mutate(
      metric = factor(
        metric,
        levels = c("active_users", "views")
      ),
      page_title = factor(
        page_title,
        levels = page_order
      ),
      metric_label = recode(
        metric,
        active_users = "Active users",
        views = "Views"
      )
    )
  
  # Plot
  ggplot(
    ga_metrics_long,
    aes(
      x = page_title,
      y = value,
      fill = metric
    )
  ) +
    geom_bar(
      stat = "identity",
      position = "dodge"
    ) +
    coord_flip() +
    
    # Keep the same page order in every quarter
    scale_x_discrete(
      limits = rev(page_order),
      drop = FALSE
    ) +
    
    scale_fill_discrete(
      breaks = c("views", "active_users"),
      labels = c(
        views = "Views",
        active_users = "Active users"
      )
    ) +
    
    labs(
      y = "Metric",
      x = "ORD portal pages",
      fill = "",
      caption = paste0(
        "<b>Selected time period:</b> ",
        quarter_periods[[quarter]],
        ".<br>",
        "<b>Data source:</b> Google Analytics."
      )
    ) +
    
    theme_minimal() +
    
    theme(
      legend.position = "bottom",
      axis.text.x = element_text(size = 11),
      axis.text.y = element_text(size = 11),
      strip.text = element_text(size = 12),
      plot.title = element_text(size = 14),
      axis.title = element_text(size = 12),
      legend.text = element_text(size = 11),
      plot.caption = element_markdown(
        size = 12,
        hjust = 1,
        lineheight = 1.3
      )
    )
}

# Generate quarterly plots ----
fig3_q1 <- make_ga_plot("q1")
fig3_q2 <- make_ga_plot("q2")
fig3_q3 <- make_ga_plot("q3")
#fig3_q4 <- make_ga_plot("q4")

# Display plots ----
fig3_q1
fig3_q2
fig3_q3

# Save plots ----
# Ensure the figures folder exists.
ggsave(
  here("figures", "google_analytics_q1.png"),
  plot = fig3_q1,
  width = 10,
  height = 6,
  dpi = 300
)

ggsave(
  here("figures", "google_analytics_q2.png"),
  plot = fig3_q2,
  width = 10,
  height = 6,
  dpi = 300
)

ggsave(
  here("figures", "google_analytics_q3.png"),
  plot = fig3_q3,
  width = 10,
  height = 6,
  dpi = 300
)

