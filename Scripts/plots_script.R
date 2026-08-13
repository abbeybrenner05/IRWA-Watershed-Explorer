#Load packages
library(tidyverse)
library(plotly)
library(ggthemes)
library(dplyr)
library(leaflet)
library(sf)
library(viridis)
library(htmlwidgets)
library(htmltools)
library(here)

#Read files
flow_monitoring_2026_2 <- read_rds(here::here("C:/Users/abren/Documents/IRWA Low Flow Water Quality Project/Data/prepared_data/flow_monitoring_2026.rds"))
monthly_summaries_2026 <- read_rds(here::here("C:/Users/abren/Documents/IRWA Low Flow Water Quality Project/Data/prepared_data/monthly_summaries_2026.rds"))
yearly_seasonal_summaries <- read_rds(here::here("C:/Users/abren/Documents/IRWA Low Flow Water Quality Project/Data/prepared_data/yearly_seasonal_summaries.rds"))
#create colors vector for subwatersheds 
subwatershed_color <- c("Lower Ipswich" = "royalblue2", "Middle Ipswich" = "mediumorchid3", "Fish Brook" = "purple4", "Howlett Brook" = "palevioletred", "Upper Ipswich" = "deeppink", "Parker River Headwaters" = "palegreen", "Parker River Outlet" = "springgreen4", "Essex Bay" = "gold1")

#Monthly temp plot
monthly_temp_plot_2026 <- monthly_summaries_2026|>
ggplot(aes(
            x = month,
            y = mean_monthly_temp,
            group = subwatershed,
            color = subwatershed,
            text = hover_text_temp)) +
                geom_line(linewidth = 1) +
                geom_point(size = 2.5) +
                geom_hline(yintercept = 28.5, color = "red", linetype = "dashed", linewidth = 1) +
                scale_x_continuous(breaks = seq(1:12), 
                                    labels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")) +
                scale_color_manual(values = subwatershed_color) +
                labs(
                    title = "Average Monthly Temperature",
                    subtitle = paste0(
                        "Monitoring period: 2022-2026.",
                        " Hover for sample size and interquartile range"
                    ),
                    x = "Month",
                    y = "Mean Water Temperature (°C)",
                    color = "") +
                theme_few() +
                theme(
                    legend.title = element_text(family = NULL),
                    legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1),
  )

#Monthly temp plot interactive              
monthly_temp_plot_2026 <- ggplotly(monthly_temp_plot_2026, 
            tooltip = "text",
        width = 1100,
        height = 950) |>
  layout(autosize = TRUE,
        legend = list(
            orientation = "h",
             x = 0.5,
            xanchor = "center",
            y = -0.15,
            entrywidth = 200,
            entrywidthmode = "pixels"

    ),
        margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            font = list(size = 15),
            title = list(text = paste0('Average Monthly Temperature',
                                        '<br><sup> Monitoring period: 2022-2026</sup>'),
            font = list(size = 20),
                x = 0.5,
                y = 0.95,
                xanchor = "center"),
            xaxis = list(
      domain = c(0, 0.95) # Allocates 95% of the total layout width to the X-axis
    )
  ) |>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )
          
#save as html widget
saveWidget(monthly_temp_plot_2026, "monthly_temp_plot_2026.html", selfcontained = TRUE)

#Yearly temp plot
yearly_temp_plot <- yearly_seasonal_summaries|>
    ggplot(aes( x = month,
            y = median_monthly_temp,
            group = subwatershed,
            color = subwatershed,
            text = hover_text)) +
                geom_line(linewidth = 1) +
                geom_point(size = 2.5)  +
                geom_hline(yintercept = 28.5, color = "red", linetype = "dashed", linewidth = 1) +
                facet_wrap(~year, scales = "free_y", ncol = 2) +
                scale_x_continuous(breaks = seq(from = 1, to = 12, by = 2),
                                    labels = c("Jan", "Mar", "May", "Jul", "Sep", "Nov")) +
                scale_color_manual(values = subwatershed_color) +
                labs(
                    title = "Year to Year Water Temperature",
                    subtitle = paste0(
                        "Median Water Temperature.",
                        " Hover for sample size and interquartile range"
                    ),
                    x = "Month",
                    y = "Median Monthly Temperature (°C)",
                    color = "") +
                theme_few() +
                theme(legend.title = element_text(family = NULL),
                    legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    ),
                    panel.border = element_rect(
    color = "black",
    fill = NA,
    linewidth = 0.6
  ),
                    panel.spacing = unit(1, "lines")
)

#Yearly temp plot interactive
yearly_temp_plot <- ggplotly(yearly_temp_plot, 
          tooltip = "text", 
            width = 1100,
            height = 950) |>
    layout(autosize = TRUE,
            legend = list(
            orientation = "h",
             x = 0.5,
            xanchor = "center",
            y = -0.18,
            entrywidth = 125,
            entrywidthmode = "pixels"
    ),
    margin = list(l = 100, r = 40, t = 80, b = 120),
        font = list(size = 15),
        title = list(font = list(size = 20),
            x = 0.5,
            y = 0.96,
            xanchor = "center"
        )) |>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )

#save as widget
    
saveWidget(yearly_temp_plot, "yearly_temp_plot.html", selfcontained = TRUE)

# DO plots
monthly_do_plot_2026 <- monthly_summaries_2026|>
ggplot(aes(
            x = month,
            y = mean_monthly_do,
            group = subwatershed,
            color = subwatershed,
            text = hover_text_do)) +
                geom_line(linewidth = 1) +
                geom_point(size = 2.5) +
                geom_hline(yintercept = 5, color = "red", linetype = "dashed", linewidth = 1) +
                scale_x_continuous(breaks = seq(1:12), 
                                    labels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")) +
                scale_color_manual(values = subwatershed_color) +
                labs(
                    title = "Monthly Dissolved Oxygen (mg/L)",
                    subtitle = paste0(
                        "Monthly means across available monitoring years.",
                        " Hover for sample size and interquartile range"
                    ),
                    x = "Month",
                    y = "Mean Dissolved Oxygen (mg/L)",
                    color = "") +
                theme_few() +
                theme(legend.title = element_text(family = NULL),
                    legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    ),
  )

monthly_do_plot_2026 <- ggplotly(monthly_do_plot_2026, 
            tooltip = "text",
        width = 1100,
        height = 950) |>
  layout(autosize = TRUE,
        legend = list(
            orientation = "h",
             x = 0.5,
            xanchor = "center",
            y = -0.15,
            entrywidth = 200,
            entrywidthmode = "pixels"
    ),
        margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            font = list(size = 15),
            title = list(text = paste0('Average Monthly Dissolved Oxygen',
                                        '<br><sup> Monitoring period: 2022-2026</sup>'),
            font = list(size = 20),
                x = 0.5,
                y = 0.95,
                xanchor = "center")
            ) |>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )

saveWidget(monthly_do_plot_2026, "monthly_do_plot_2026.html", selfcontained = TRUE)

# Yearly DO Plot
yearly_do_plot <- yearly_seasonal_summaries |>
    filter(median_monthly_do < 19.9) |>
ggplot(aes(
            x = month,
            y = median_monthly_do, 
            group = subwatershed,
            color = subwatershed,
            text = hover_text_do)) +
                geom_line(linewidth = 1) +
                geom_point(size = 2.5) +
                geom_hline(yintercept = 5, color = "red", linetype = "dashed", linewidth = 1) +
                facet_wrap(~year, scales = "free_y", ncol = 2) +
                scale_x_continuous(breaks = seq(from = 1, to = 12, by = 2), 
                                    labels = c("Jan", "Mar", "May", "Jul", "Sep", "Nov")) +
                scale_color_manual(values = subwatershed_color) +
                labs(
                    title = "Year to Year Dissolved Oxygen",
                    subtitle = paste0(
                        "Year-to-year median dissolved oxygen levels.",
                        " Hover for sample size and interquartile range"
                    ),
                    x = "Month",
                    y = "Median Dissolved Oxygen (mg/L)",
                    color = "") +
                theme_few() +
                theme(legend.title = element_text(family = NULL),
                    legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    ),
                    panel.spacing = unit(1, "lines")
  )


yearly_do_plot <- ggplotly(yearly_do_plot, 
            tooltip = "text",
            width = 1150,
            height = 950) |>
  layout(autosize = TRUE,
        legend = list(
            orientation = "h",
             x = 0.5,
            xanchor = "center",
            y = -0.15,
            entrywidth = 150,
            entrywidthmode = "pixels"
    ),
        margin = list(
            l = 70,
            r = 30,
            t = 80,
            b = 170
    ),
            font = list(size = 15),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.99,
                xanchor = "center"
            )
  ) |>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )

#save widget
saveWidget(yearly_do_plot, "yearly_do_plot.html", selfcontained = TRUE)

#Monthly conductivity plot
monthly_cond_plot_2026 <- monthly_summaries_2026|>
ggplot(aes(
            x = month,
            y = mean_monthly_conductivity,
            group = subwatershed,
            color = subwatershed,
            text = hover_text_cond)) +
                geom_line(linewidth = 1) +
                geom_point(size = 2.5) +
                geom_hline(yintercept = 500, color = "red", linetype = "dashed", linewidth = 1) +
                scale_x_continuous(breaks = seq(1:12), 
                                    labels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")) +
                scale_color_manual(values = subwatershed_color) +
                labs(
                    title = "Monthly Specific Conductance (µS/cm)",
                    subtitle = paste0(
                        "Monthly means across available monitoring years.",
                        " Hover for sample size and interquartile range"
                    ),
                    x = "Month",
                    y = "Mean Specific Conductance (µS/cm)",
                    color = "") +
                theme_few() +
                theme(legend.title = element_text(family = NULL),
                    legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    )
  )

monthly_cond_plot_2026 <- ggplotly(monthly_cond_plot_2026, 
            tooltip = "text",
            width = 1100,
            height = 950) |>
  layout(autosize = TRUE, 
        legend = list(
            orientation = "h",
             x = 0.5,
            xanchor = "center",
            y = -0.15,
            entrywidth = 200,
            entrywidthmode = "pixels"
    ),
        margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            font = list(size = 15),
            title = list(text = paste0('Average Monthly Specific Conductance',
                                        '<br><sup> Monitoring period: 2022-2026</sup>'),
            font = list(size = 20),
                x = 0.5,
                y = 0.95,
                xanchor = "center")
            )|>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )

saveWidget(monthly_cond_plot_2026, "monthly_cond_plot_2026.html", selfcontained = TRUE)

#Yearly Conductivity Plot
yearly_cond_plot <- yearly_seasonal_summaries |>
    filter(subwatershed != "Essex Bay") |>
ggplot(aes(
            x = month,
            y = median_monthly_conductivity, 
            group = subwatershed,
            color = subwatershed,
            text = hover_text_cond)) +
                geom_line(linewidth = 1) +
                geom_point(size = 2.5) +
                geom_hline(yintercept = 500, color = "red", linetype = "dashed", linewidth = 1) +
                facet_wrap(~year, scales = "fixed", ncol = 2) +
                scale_x_continuous(breaks = seq(1:12), 
                                    labels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")) +
                scale_color_manual(values = subwatershed_color) +
                labs(
                    title = "Year to Year Conductivity",
                    subtitle = paste0(
                        "Year-to-year specific conductance.",
                        " Hover for sample size and interquartile range"
                    ),
                    x = "Month",
                    y = "Median Monthly Specific Conductance (µS/cm)",
                    color = "") +
                theme_few() +
                theme(legend.title = element_text(family = NULL),
                    legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 15)
    ),
                    panel.spacing = unit(1, "lines")
  )

yearly_cond_plot <- ggplotly(yearly_cond_plot, 
            tooltip = "text",
        width = 1100,
        height = 950) |>
  layout(autosize = TRUE, 
        legend = list(
            orientation = "h",
             x = 0.5,
            xanchor = "center",
            y = -0.15,
            entrywidth = 125,
            entrywidthmode = "pixels"
    ),
        margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            font = list(size = 15),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.99,
                xanchor = "center"
            )) |>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )

#save widget
saveWidget(yearly_cond_plot, "yearly_cond_plot.html", selfcontained = TRUE)

# Monthly E. Coli
monthly_ecoli_plot_2026 <- monthly_summaries_2026|>
ggplot(aes(
            x = month,
            y = median_monthly_ecoli,
            group = subwatershed,
            color = subwatershed,
            text = hover_text_ecoli)) +
                geom_line(linewidth = 1) +
                geom_point(size = 2.5) +
                geom_hline(yintercept = 235, color = "red", linetype = "dashed", linewidth = 1) +
                scale_x_continuous(breaks = seq(1:12), 
                                    labels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")) +
                scale_color_manual(values = subwatershed_color) +
                labs(
                    title = "Monthly Escherichia Coli",
                    subtitle = paste0(
                        "Monthly medians across available monitoring years.",
                        " Hover for sample size and interquartile range"
                    ),
                    x = "Month",
                    y = "Median E. Coli (MPN)",
                    color = "") +
                theme_few() +
                theme(legend.title = element_text(family = NULL),
                    legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                    axis.title.y = element_text(
                                        margin = margin(r = 20)
    )
  )

monthly_ecoli_plot_2026 <- ggplotly(monthly_ecoli_plot_2026, 
            tooltip = "text",
            width = 1100,
            height = 950) |>
  layout(autosize = TRUE, 
        legend = list(
            orientation = "h",
             x = 0.5,
            xanchor = "center",
            y = -0.15,
            entrywidth = 200,
            entrywidthmode = "pixels"
    ),
        margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            font = list(size = 15),
title = list(text = paste0('Median Monthly E. Coli Levels',
                                        '<br><sup> Monitoring period: 2022-2026</sup>'),
            font = list(size = 20),
                x = 0.5,
                y = 0.95,
                xanchor = "center")
            ) |>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )

saveWidget(monthly_ecoli_plot_2026, "monthly_ecoli_plot_2026.html", selfcontained = TRUE)

# Yearly E. Coli
yearly_ecoli_plot <- yearly_seasonal_summaries |>
    filter(subwatershed != "Essex Bay",
            year != 2024) |>
ggplot(aes(
            x = month,
            y = median_monthly_ecoli, 
            group = subwatershed,
            color = subwatershed,
            text = hover_text_ecoli)) +
                geom_line(linewidth = 1) +
                geom_point(size = 2.5) +
                geom_hline(yintercept = 235, color = "red", linetype = "dashed", linewidth = 1) +
                facet_wrap(~year, scales = "free_y", ncol = 2) +
                scale_x_continuous(breaks = seq(1:12), 
                                    labels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")) +
                scale_color_manual(values = subwatershed_color) +
                labs(
                    title = "Year to Year E. Coli",
                    subtitle = paste0(
                        "Hover for sample size and interquartile range"
                    ),
                    x = "Month",
                    y = "Median Monthly E. Coli (MPN)",
                    color = "") +
                theme_few() +
                theme(legend.title = element_text(family = NULL),
                    legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    ),
                    panel.spacing = unit(1, "lines")
  )

yearly_ecoli_plot <- ggplotly(yearly_ecoli_plot, 
            tooltip = "text",
        width = 1100,
        height = 950) |>
  layout(autosize = TRUE, 
        legend = list(
            orientation = "h",
             x = 0.5,
            xanchor = "center",
            y = -0.15,
            entrywidth = 125,
            entrywidthmode = "pixels"
    ),
        margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            font = list(size = 15),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.99,
                xanchor = "center"
            )) |>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )

saveWidget(yearly_ecoli_plot, "yearly_ecoli_plot.html", selfcontained = TRUE)

# Monthly Chloride
monthly_chloride_plot_2026 <- monthly_summaries_2026 |>
ggplot(aes(
            x = month,
            y = median_monthly_chloride,
            group = subwatershed,
            color = subwatershed,
            text = hover_text_chloride)) +
                geom_line(linewidth = 1) +
                geom_point(size = 2.5) +
                geom_hline(yintercept = 230, color = "red", linetype = "dashed", linewidth = 1) +
                scale_x_continuous(breaks = seq(1:12), 
                                    labels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")) +
                scale_color_manual(values = subwatershed_color) +
                labs(
                    title = "Monthly Chloride",
                    subtitle = paste0(
                        "Monthly medians across available monitoring years.",
                        " Hover for sample size and interquartile range"
                    ),
                    x = "Month",
                    y = "Median Chloride (mg/L)",
                    color = "") +
                theme_few() +
                theme(legend.title = element_text(family = NULL),
                    legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    )
  )

monthly_chloride_plot_2026 <- ggplotly(monthly_chloride_plot_2026, 
            tooltip = "text",
            width = 1100,
            height = 950) |>
  layout(autosize = TRUE, 
        legend = list(
            orientation = "h",
             x = 0.5,
            xanchor = "center",
            y = -0.15,
            entrywidth = 125,
            entrywidthmode = "pixels"
    ),
        margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            font = list(size = 15),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.99,
                xanchor = "center"
            )
  ) |>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )

saveWidget(monthly_chloride_plot_2026, "monthly_chloride_plot_2026.html", selfcontained = TRUE)

# Yearly Chloride
yearly_chloride_plot <- yearly_seasonal_summaries |>
    filter(year != 2026) |>
    ggplot(aes(
            x = month,
            y = median_monthly_chloride, 
            group = subwatershed,
            color = subwatershed,
            text = hover_text_chloride)) +
                geom_line(linewidth = 1) +
                geom_point(size = 2.5) +
                geom_hline(yintercept = 230, color = "red", linetype = "dashed", linewidth = 1) +
                facet_wrap(~year, scales = "fixed", ncol = 2) +
                scale_x_continuous(breaks = seq(1:12), 
                                    labels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")) +
                scale_color_manual(values = subwatershed_color) +
                labs(
                    title = "Year to Year Chloride",
                    subtitle = paste0(
                               "Hover for sample size and interquartile range"
                    ),
                    x = "Month",
                    y = "Median Monthly Chloride (mg/L)",
                    color = "") +
                theme_few() +
                theme(legend.title = element_text(family = NULL),
                    legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    ),
                    panel.spacing = unit(1, "lines")
  )

yearly_chloride_plot <- ggplotly(yearly_chloride_plot, 
            tooltip = "text",
        width = 1100,
        height = 950) |>
  layout(autosize = TRUE, 
        legend = list(
            orientation = "h",
             x = 0.5,
            xanchor = "center",
            y = -0.15,
            entrywidth = 125,
            entrywidthmode = "pixels"
    ),
        margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            font = list(size = 15),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.99,
                xanchor = "center"
            )) |>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )
saveWidget(yearly_chloride_plot, "yearly_chloride_plot.html", selfcontained = TRUE)

# Monthly DO Saturation
monthly_do_sat_plot_2026 <- monthly_summaries_2026|>
ggplot(aes(
            x = month,
            y = mean_do_saturation,
            group = subwatershed,
            color = subwatershed,
            text = hover_text_do_saturation)) +
                geom_line(linewidth = 1) +
                geom_point(size = 2.5) +
                geom_hline(yintercept = 28.5, color = "red", linetype = "dashed", linewidth = 1) +
                scale_x_continuous(breaks = seq(1:12), 
                                    labels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")) +
                scale_color_manual(values = subwatershed_color) +
                labs(
                    title = "Monthly Dissolved Oxygen Saturation",
                    subtitle = paste0(
                        "Monthly means across available monitoring years.",
                        " Hover for sample size and interquartile range"
                    ),
                    x = "Month",
                    y = "Mean Dissolved Oxygen Saturation (%)",
                    color = "") +
                theme_few() +
                theme(
                    legend.title = element_text(family = NULL),
                    legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    )
  )            
monthly_do_sat_plot_2026 <- ggplotly(monthly_do_sat_plot_2026, 
            tooltip = "text",
        width = 1100,
        height = 950) |>
  layout(autosize = TRUE,
        legend = list(
            orientation = "h",
             x = 0.5,
            xanchor = "center",
            y = -0.15,
            entrywidth = 200,
            entrywidthmode = "pixels"

    ),
        margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            font = list(size = 15),
            title = list(text = paste0('Average Monthly Dissolved Oxygen Saturation',
                                        '<br><sup> Monitoring period: 2022-2026</sup>'),
            font = list(size = 20),
                x = 0.5,
                y = 0.95,
                xanchor = "center"),
            xaxis = list(
      domain = c(0, 0.95) # Allocates 95% of the total layout width to the X-axis
    )
  ) |>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )
          
saveWidget(monthly_do_sat_plot_2026, "monthly_do_sat_plot_2026.html", selfcontained = TRUE)

# Yearly DO Saturation
yearly_do_sat_plot <- yearly_seasonal_summaries |>
    filter(year != 2026) |>
    ggplot(aes(
            x = month,
            y = median_do_saturation, 
            group = subwatershed,
            color = subwatershed,
            text = hover_text_do_saturation)) +
                geom_line(linewidth = 1) +
                geom_point(size = 2.5) +
                geom_hline(yintercept = 230, color = "red", linetype = "dashed", linewidth = 1) +
                facet_wrap(~year, scales = "fixed", ncol = 2) +
                scale_x_continuous(breaks = seq(1:12), 
                                    labels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")) +
                scale_color_manual(values = subwatershed_color) +
                labs(
                    title = "Year to Year Dissolved Oxygen Saturation",
                    subtitle = paste0(
                               "Hover for sample size and interquartile range"
                    ),
                    x = "Month",
                    y = "Median Dissolved Oxygen Saturation (%)",
                    color = "") +
                theme_few() +
                theme(legend.title = element_text(family = NULL),
                    legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    ),
                    panel.spacing = unit(1, "lines")
  )

yearly_do_sat_plot <- ggplotly(yearly_do_sat_plot, 
            tooltip = "text",
        width = 1100,
        height = 950) |>
  layout(autosize = TRUE, 
        legend = list(
            orientation = "h",
             x = 0.5,
            xanchor = "center",
            y = -0.15,
            entrywidth = 125,
            entrywidthmode = "pixels"
    ),
        margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            font = list(size = 15),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.99,
                xanchor = "center"
            )) |>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )
saveWidget(yearly_do_sat_plot, "yearly_do_sat_plot.html", selfcontained = TRUE)

# Seasonal Patterns

#create seasonal color palettes
seasonal_colors <- c("summer" = "red2", "spring" = "palegreen2", "winter" = "steelblue1", "fall" = "goldenrod1")

#create an order for the seasons
flow_monitoring_2026$season <- flow_monitoring_2026$season |>
    factor(levels = c("winter", "spring", "summer", "fall"))

# Seasonal temperature
seasonal_temp <- flow_monitoring_2026 |>
    filter(water_temp_c <= 35) |>
    ggplot(aes(x = factor(season),
                y = water_temp_c,
                fill = season)) +
                geom_boxplot() +
                labs(title = "Seasonal Water Temperautre",
                    x = "Season",
                    y = "Water Temperature (°C)",
                    fill = "") +
                geom_hline(yintercept = 28.5, color = "red", linetype = "dashed", linewidth = 1) +
                    scale_fill_manual(values = seasonal_colors) +
                    theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    )
  )
seasonal_temp_plot <- ggplotly(seasonal_temp,
            width = 1100,
            height = 950) |>
    layout(autosize = TRUE,
        legend = list(
            x = 0.5,
            xanchor = "center",
            y = -0.15,
            font = list(size = 15),
            entrywidth = 125,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.97,
                xanchor = "center"))|>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )
saveWidget(seasonal_temp_plot, "seasonal_temp_plot.html", selfcontained = TRUE)

# Seasonal temperature by year
seasonal_temp_yearly <- flow_monitoring_2026 |>
    filter(water_temp_c <= 35,
            !is.na(water_temp_c),
        date != ymd("2026-01-25"),
        date != ymd("2025-12-14"),
        date != ymd("2025-12-15")) |>
    ggplot(aes(x = factor(season),
                y = water_temp_c,
                fill = season)) +
                geom_boxplot() +
                labs(title = "Yearly Seasonal Temperature",
                    x = "Season",
                    y = "Water Temperature (°C)",
                    fill = "") +
                    facet_wrap(~year, scales = "fixed", ncol = 2) +
                    scale_fill_manual(values = seasonal_colors) +
                    theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    ),
                    panel.spacing = unit(1, "lines")
  )

seasonal_temp_plot_yearly <- ggplotly(seasonal_temp_yearly,
                                    width = 1100,
                                    height = 950) |>
    layout(autosize = TRUE, 
        legend = list(x = 0.5,
            xanchor = "center",
            y = -0.15,
            font = list(size = 15),
            entrywidth = 125,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.98,
                xanchor = "center"
            )) |>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )
saveWidget(seasonal_temp_plot_yearly, "seasonal_temp_plot_yearly.html", selfcontained = TRUE)

#Seasonal DO
seasonal_do <- flow_monitoring_2026 |>
    filter(dissolved_oxygen_mgl < 20) |>
    ggplot(aes(x = factor(season),
                y = dissolved_oxygen_mgl,
                fill = season)) +
                geom_boxplot() +
        geom_hline(yintercept = 5.0, color = "red", linetype = "dashed", linewidth = 1) +
                labs(title = "Seasonal Dissolved Oxygen",
                    x = "Season",
                    y = "Dissolved Oxygen (mg/L)",
                    fill = "") +
                    scale_fill_manual(values = seasonal_colors) +
                    theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    )
  )
seasonal_do_plot <- ggplotly(seasonal_do,
                            width = 1100,
                            height = 950) |>
    layout(autosize = TRUE, 
            legend = list(x = 0.5,
            xanchor = "center",
            y = -0.15,
            font = list(size = 15),
            entrywidth = 125,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.99,
                xanchor = "center"
            )) |>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )
saveWidget(seasonal_do_plot, "seasonal_do_plot.html", selfcontained = TRUE)

#Seasonal do plot by year
seasonal_do_yearly <- flow_monitoring_2026 |>
    filter(date != ymd("2026-01-25")) |>
    ggplot(aes(x = factor(season),
                y = dissolved_oxygen_mgl,
                fill = season)) +
                geom_boxplot() +
                labs(title = "Yearly Seasonal Dissolved Oxygen",
                    x = "Season",
                    y = "Dissolved Oxygen (mg/L)",
                    fill = "") +
                    facet_wrap(~year, scales = "fixed", ncol = 2) +
                    scale_fill_manual(values = seasonal_colors) +
                theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    ),
                    panel.spacing = unit(1, "lines")
)
  
 seasonal_do_plot_yearly <- ggplotly(seasonal_do_yearly,
            width = 1100,
            height = 950) |>
    layout(autosize = TRUE,
        legend = list(x = 0.5,
            xanchor = "center",
            y = -0.15,
            font = list(size = 15),
            entrywidth = 125,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.99,
                xanchor = "center"
            )
  ) |>
    config(
        responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )

saveWidget(seasonal_do_plot_yearly, "seasonal_do_plot_yearly.html", selfcontained = TRUE)

# Seasonal Conductivity
seasonal_cond <- flow_monitoring_2026 |>
    filter(conductivity_zone == "Freshwater",
            specific_conductance < 2000) |>
    ggplot(aes(x = factor(season),
                y = specific_conductance,
                fill = season)) +
                geom_boxplot() +
    geom_hline(yintercept = 500, color = "red", linetype = "dashed", linewidth = 1) +
                labs(title = "Seasonal Freshwater Specific Conductance",
                    x = "Season",
                    y = "Specific Conductance (µS/cm)",
                    fill = "") +
                    scale_fill_manual(values = seasonal_colors) +
                    theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                   axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    )
  )
seasonal_cond_plot <- ggplotly(seasonal_cond,
        width = 1100,
        height = 950) |>
    layout(autosize = TRUE,
        legend = list(x = 0.5,
            xanchor = "center",
            y = -0.15,
            font = list(size = 18),
            entrywidth = 125,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.99 ,
                xanchor = "center"
            )) |>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )
saveWidget(seasonal_cond_plot, "seasonal_cond_plot.html", selfcontained = TRUE)

#Yearly Seasonal Conductivity
seasonal_cond_yearly <- flow_monitoring_2026 |>
    filter(conductivity_zone == "Freshwater") |>
    ggplot(aes(x = factor(season),
                y = specific_conductance,
                fill = season)) +
                geom_boxplot() +
                labs(title = "Yearly Seasonal Specific Conductance",
                    x = "Season",
                    y = "Specific Conductance (µS/cm)",
                    fill = "") +
                    facet_wrap(~year, scales = "fixed", ncol = 2) +
                    scale_fill_manual(values = seasonal_colors) +
                theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    ),
                    panel.spacing = unit(1, "lines"))
  
 seasonal_cond_plot_yearly <- ggplotly(seasonal_cond_yearly,
            width = 1100,
            height = 950) |>
    layout(autosize = TRUE,
        legend = list(x = 0.5,
            xanchor = "center",
            y = -0.15,
            font = list(size = 15),
            entrywidth = 125,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.99,
                xanchor = "center"
            )
  ) |>
    config(
        responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )

saveWidget(seasonal_cond_plot_yearly, "seasonal_cond_plot_yearly.html", selfcontained = TRUE)

# Seasonal E. Coli
seasonal_ecoli_plot <- flow_monitoring_2026 |>
    filter(!is.na(escherichia_coli),
            escherichia_coli < 2100) |>
    ggplot(aes(x = factor(season),
                y = escherichia_coli,
                fill = season)) +
                geom_boxplot() +
    geom_hline(yintercept = 235, color = "red", linetype = "dashed", linewidth = 1) +
                labs(title = "Seasonal E. Coli Levels",
                    x = "Season",
                    y = "E. Coli (MPN)",
                    fill = "") +
                    scale_fill_manual(values = seasonal_colors) +
                    theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    )
  )
seasonal_ecoli_plot <- ggplotly(seasonal_ecoli_plot,
            width = 1100,
            height = 950) |>
    layout(autosize = TRUE,
        legend = list(
            x = 0.5,
            xanchor = "center",
            y = -0.15,
            font = list(size = 15),
            entrywidth = 125,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.97,
                xanchor = "center"))|>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )

saveWidget(seasonal_ecoli_plot, "seasonal_ecoli_plot.html", selfcontained = TRUE)

# Yeaerly Seasonal E. Coli 
yearly_seasonal_ecoli <- flow_monitoring_2026 |>
    filter(escherichia_coli < 2500) |>
    ggplot(aes(x = factor(season),
                y = escherichia_coli,
                fill = season)) +
                geom_boxplot() +
                labs(title = "Yearly Seasonal E. Coli",
                    x = "Season",
                    y = "E. Coli (MPN)",
                    fill = "") +
                    facet_wrap(~year, scales = "fixed", ncol = 2) +
                    scale_fill_manual(values = seasonal_colors) +
                theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    ),

                    panel.spacing = unit(1, "lines"))
  
 seasonal_ecoli_plot_yearly <- ggplotly(yearly_seasonal_ecoli,
            width = 1100,
            height = 950) |>
    layout(autosize = TRUE,
        legend = list(x = 0.5,
            xanchor = "center",
            y = -0.15,
            font = list(size = 15),
            entrywidth = 125,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.99,
                xanchor = "center"
            )
  ) |>
    config(
        responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )
saveWidget(seasonal_ecoli_plot_yearly, "seasonal_ecoli_plot_yearly.html", selfcontained = TRUE)

# Seasonal chloride 
seasonal_chloride_plot <- flow_monitoring_2026 |>
    filter(!is.na(chloride),
            chloride < 600) |>
    ggplot(aes(x = factor(season),
                y = chloride,
                fill = season)) +
                geom_boxplot() +
                labs(title = "Seasonal Chloride Levels",
                    x = "Season",
                    y = "Chloride (mg/L)",
                    fill = "") +
                    scale_fill_manual(values = seasonal_colors) +
                    theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    )
  )
seasonal_chloride_plot <- ggplotly(seasonal_chloride_plot,
            width = 1100,
            height = 950) |>
    layout(autosize = TRUE,
        legend = list(
            x = 0.5,
            xanchor = "center",
            y = -0.15,
            font = list(size = 15),
            entrywidth = 125,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.97,
                xanchor = "center"))|>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )

saveWidget(seasonal_chloride_plot, "seasonal_chloride_plot.html", selfcontained = TRUE)

# Yearly Seasonal Chloride
seasonal_chloride_plot_yearly <- flow_monitoring_2026 |>
    filter(chloride < 600) |>
    ggplot(aes(x = factor(season),
                y = chloride,
                fill = season)) +
                geom_boxplot() +
                labs(title = "Yearly Seasonal Chloride",
                    x = "Season",
                    y = "Chloride (mg/L)",
                    fill = "") +
                    facet_wrap(~year, scales = "fixed", ncol = 2) +
                    scale_fill_manual(values = seasonal_colors) +
                theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    ),
                    panel.spacing = unit(1, "lines"))
  
 seasonal_chloride_plot_yearly <- ggplotly(seasonal_chloride_plot_yearly,
            width = 1100,
            height = 950) |>
    layout(autosize = TRUE,
        legend = list(x = 0.5,
            xanchor = "center",
            y = -0.15,
            font = list(size = 15),
            entrywidth = 125,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.99,
                xanchor = "center"
            )
  ) |>
    config(
        responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )
saveWidget(seasonal_chloride_plot_yearly, "seasonal_chloride_plot_yearly.html", selfcontained = TRUE)

# Seasonal DO Saturation
seasonal_do_saturation <- flow_monitoring_2026 |>
    filter(do_saturation < 150) |>
    ggplot(aes(x = factor(season),
                y = do_saturation,
                fill = season)) +
                geom_boxplot() +
                labs(title = "Seasonal Dissolved Oxygen Saturation",
                    x = "Season",
                    y = "Dissolved Oxygen Saturation (%)",
                    fill = "") +
                    scale_fill_manual(values = seasonal_colors) +
                    theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                   axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    )
  )
seasonal_do_sat_plot <- ggplotly(seasonal_do_saturation,
            width = 1100,
            height = 950) |>
    layout(autosize = TRUE,
        legend = list(
            x = 0.5,
            xanchor = "center",
            y = -0.15,
            font = list(size = 15),
            entrywidth = 125,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.97,
                xanchor = "center"))|>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )

saveWidget(seasonal_do_sat_plot, "seasonal_do_sat_plot.html", selfcontained = TRUE)

# Yearly Seasonal DO Saturation Plot
seasonal_do_sat_yearly <- flow_monitoring_2026 |>
    filter(do_saturation < 150) |>
    ggplot(aes(x = factor(season),
                y = do_saturation,
                fill = season)) +
                geom_boxplot() +
                labs(title = "Yearly Seasonal Dissolved Oxygen Saturation",
                    x = "Season",
                    y = "Dissolved Oxygen Saturation (%)",
                    fill = "") +
                    facet_wrap(~year, scales = "fixed", ncol = 2) +
                    scale_fill_manual(values = seasonal_colors) +
                theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    ),
                    panel.spacing = unit(1, "lines"))
  
 seasonal_do_sat_plot_yearly <- ggplotly(seasonal_do_sat_yearly,
            width = 1100,
            height = 950) |>
    layout(autosize = TRUE,
        legend = list(x = 0.5,
            xanchor = "center",
            y = -0.15,
            font = list(size = 15),
            entrywidth = 125,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.99,
                xanchor = "center"
            )
  ) |>
    config(
        responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )
saveWidget(seasonal_do_sat_plot_yearly, "seasonal_do_sat_plot_yearly.html", selfcontained = TRUE)

## Spatial Distributions
#Spatial temperature boxplot
spatial_temp <- flow_monitoring_2026 |>
    filter(water_temp_c <= 35) |>
    ggplot(aes(x = factor(subwatershed),
                y = water_temp_c,
                fill = subwatershed)) +
                geom_boxplot() +
                labs(title = "Spatial Water Temperautre",
                    x = "Subwatershed",
                    y = "Water Temperature (°C)",
                    fill = "") +
                    scale_fill_manual(values = subwatershed_color) +
                    theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1),
                    axis.title.x = element_text(
                                    margin = margin(t = 20))
  )
 spatial_temp_plot <- ggplotly(spatial_temp,
            width = 1100,
            height = 950) |>
    layout(autosize = TRUE,
        legend = list(
            x = 0.5,
            xanchor = "center",
            y = -0.15,
            font = list(size = 15),
            entrywidth = 125,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.97,
                xanchor = "center"))|>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )
saveWidget(spatial_temp_plot, "spatial_temp_plot.html", selfcontained = TRUE)


#Spatial DO Plot
spatial_do <- flow_monitoring_2026 |>
    filter(water_temp_c <= 35) |>
    ggplot(aes(x = factor(subwatershed),
                y = dissolved_oxygen_mgl,
                fill = subwatershed)) +
                geom_boxplot() +
                labs(title = "Spatial Dissolved Oxygen",
                    x = "Subwatershed",
                    y = "Dissolved Oxygen (mg/L)",
                    fill = "") +
                    scale_fill_manual(values = subwatershed_color) +
                    theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1),
                    axis.title.x = element_text(
                                    margin = margin(t = 20))
  )
 spatial_do_plot <- ggplotly(spatial_do,
            width = 1100,
            height = 950) |>
    layout(autosize = TRUE,
        legend = list(
            x = 0.5,
            xanchor = "center",
            y = -0.15,
            font = list(size = 15),
            entrywidth = 125,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.97,
                xanchor = "center"))|>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )
saveWidget(spatial_do_plot, "spatial_do_plot.html", selfcontained = TRUE)

#Spatial conductivity plot
spatial_cond <- flow_monitoring_2026 |>
    filter(conductivity_zone == "Freshwater",
            specific_conductance <= 1500) |>
    ggplot(aes(x = factor(subwatershed),
                y = specific_conductance,
                fill = subwatershed)) +
                geom_boxplot() +
                labs(title = "Seasonal Freshwater Specific Conductance",
                    x = "Subwatershed",
                    y = "Dissolved Oxygen Saturation (%)",
                    fill = "") +
                    scale_fill_manual(values = subwatershed_color) +
                    theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1),
                    axis.title.x = element_text(
                                    margin = margin(t = 23))
  )
 spatial_cond_plot <- ggplotly(spatial_cond,
        width = 1100,
        height = 950) |>
    layout(autosize = TRUE,
        legend = list(x = 0.5,
            xanchor = "center",
            y = -0.15,
            font = list(size = 18),
            entrywidth = 125,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.99 ,
                xanchor = "center"
            )) |>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )
saveWidget(spatial_cond_plot, "spatial_cond_plot.html", selfcontained = TRUE)

# Discharge vs Conductivity
discharge_cond_plot <- flow_monitoring_2026 |> 
    filter(!is.na(daily_discharge_cfs)) |>
ggplot(aes(x = daily_discharge_cfs,
            y = specific_conductance)) +
                geom_point() + 
                facet_wrap(~subwatershed_display, scales = "free") +
                geom_smooth(method = "loess") +
                labs(title = "Discharge & Specific Conductance Relationship",
                    x = "Daily Discharge (cfs)",
                    y = "Specific Conductance (µS/cm)") +
                theme_few() +
                theme(
                    legend.title = element_text(family = NULL),
                    legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"))
#Generate interactive plot
 discharge_cond_plot <- ggplotly(discharge_cond_plot,
        width = 1100,
        height = 950) |>
  layout(autosize = TRUE,
        legend = list(
            orientation = "h",
             x = 0.5,
            xanchor = "center",
            y = -0.15,
            entrywidth = 125,
            entrywidthmode = "pixels"

    ),
     margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            font = list(size = 15),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.99,
                xanchor = "center")) |>
                    config(
                        responsive = TRUE,
                        displaylogo = FALSE,
                        modeBarButtonsToRemove = c("lasso2d",
                                                    "select2d"
    )
  )
# Save as widget
  saveWidget(discharge_cond_plot, "daily_cond_plot.html", selfcontained = TRUE)
 
# Spatial E. Coli Plot
spatial_ecoli_plot <- flow_monitoring_2026 |>
    filter(escherichia_coli < 2500) |>
    ggplot(aes(x = factor(subwatershed),
                y = escherichia_coli,
                fill = subwatershed)) +
                geom_boxplot() +
                labs(title = "Spatial E. Coli Levels",
                    x = "Subwatershed",
                    y = "E. Coli (MPN)",
                    fill = "") +
                    scale_fill_manual(values = subwatershed_color) +
                    theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1),
                    axis.title.x = element_text(
                                    margin = margin(t = 20))
  )
 spatial_ecoli_plot <- ggplotly(spatial_ecoli_plot,
            width = 1100,
            height = 950) |>
    layout(autosize = TRUE,
        legend = list(
            x = 0.5,
            xanchor = "center",
            y = -0.15,
            font = list(size = 15),
            entrywidth = 125,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.97,
                xanchor = "center"))|>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )
saveWidget(spatial_ecoli_plot, "spatial_ecoli_plot.html", selfcontained = TRUE)

# Spatial Chloride Plot
spatial_chloride_plot <- flow_monitoring_2026 |>
    filter(chloride < 600) |>
    ggplot(aes(x = factor(subwatershed_display),
                y = chloride,
                fill = subwatershed_display)) +
                geom_boxplot() +
                labs(title = "Spatial Chloride Distributions",
                    x = "Subwatershed",
                    y = "Chloride (mg/L)",
                    fill = "") +
                    scale_fill_manual(values = subwatershed_color) +
                    theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1),
                    axis.title.x = element_text(
                                    margin = margin(t = 20))
  )
 spatial_chloride_plot <- ggplotly(spatial_chloride_plot,
            width = 1100,
            height = 950) |>
    layout(autosize = TRUE,
        legend = list(
            x = 0.5,
            xanchor = "center",
            y = -0.15,
            font = list(size = 15),
            entrywidth = 125,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.97,
                xanchor = "center"))|>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )
saveWidget(spatial_chloride_plot, "spatial_chloride_plot.html", selfcontained = TRUE)

# Spatial DO Saturation Plot
spatial_do_sat <- flow_monitoring_2026 |>
    filter(do_saturation < 150) |>
    ggplot(aes(x = factor(subwatershed),
                y = do_saturation,
                fill = subwatershed)) +
                geom_boxplot() +
                labs(title = "Spatial Dissolved Oxygen Saturation",
                    x = "Subwatershed",
                    y = "Dissolved Oxygen Saturation (%)",
                    fill = "") +
                    scale_fill_manual(values = subwatershed_color) +
                    theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1),
                    axis.title.x = element_text(
                                    margin = margin(t = 20))
  )
 spatial_do_sat_plot <- ggplotly(spatial_do_sat,
            width = 1100,
            height = 950) |>
    layout(autosize = TRUE,
        legend = list(
            x = 0.5,
            xanchor = "center",
            y = -0.15,
            font = list(size = 15),
            entrywidth = 125,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.97,
                xanchor = "center"))|>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )
saveWidget(spatial_do_sat_plot, "spatial_do_sat_plot.html", selfcontained = TRUE)


# Flow Plot
library(scales)
gauge_colors = c("Parker River" = "seagreen3", "South Middleton" = "mediumorchid", "Ipswich" = "dodgerblue2") 
flow_plot <- flow_monitoring_2026_2 |>
    filter(!is.na(gauge_id)) |>
    ggplot(aes(x = date,
                y = daily_discharge_cfs,
                color = gauge_name)) +
                    facet_wrap(~gauge_name, ncol = 1) +
                    geom_line() +
                    scale_y_log10(labels = label_number()) +
                    scale_x_date() +
                    scale_color_manual(values = gauge_colors) +
                    labs(x = "Date",
                        y = "Daily Discharge (cfs)",
                        color = "Gauge Name") +
                    theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1),
                    axis.title.x = element_text(
                                    margin = margin(t = 15)),
                     panel.border = element_rect(color = "black", fill = NA),
                     panel.spacing = unit(1, "lines"))
flow_plot <- ggplotly(flow_plot,
            width = 1100,
            height = 950) |>
    layout(autosize = TRUE,
        legend = list(
            x = 0.5,
            xanchor = "center",
            y = -0.15,
            font = list(size = 15),
            entrywidth = 125,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
            title = list(font = list(size = 20),
                x = 0.5,
                y = 0.97,
                xanchor = "center"),
            xaxis = list(mirror = TRUE, linecolor = "black", showline = TRUE),
    yaxis = list(mirror = TRUE, linecolor = "black", showline = TRUE)
  )|>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )

saveWidget(flow_plot, "flow_plot.html", selfcontained = TRUE)

# Spatial Summer Plots
spatial_temp_summer <- flow_monitoring_2026 |>
            filter(season == "summer",
                water_temp_c <= 35) |>
    ggplot(aes(x = factor(subwatershed),
                y = water_temp_c,
                fill = subwatershed)) +
                geom_boxplot() +
                geom_hline(yintercept = 28.5, color = "red", linetype = "dashed", linewidth = 1) +
                labs(title = "Summer Temperature Distribution",
                    x = "Subwatershed",
                    y = "Water Temperature (°C)",
                    fill = "") +
                    scale_fill_manual(values = subwatershed_color) +
                    theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1),
                    axis.title.x = element_text(
                                    margin = margin(t = 20))
  )
 spatial_temp_plot_summer <- ggplotly(spatial_temp_summer,
            width = 1100,
            height = 950) |>
    layout(autosize = TRUE,
        legend = list(
            x = 0.5,
            xanchor = "center",
            y = -0.25,
            font = list(size = 15),
            entrywidth = 200,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
        title = list(text = paste0('Summer Temperature Distribution',
                                    '<br><sup> June-August, 2022-2026</sup>'),
                x = 0.5,
                y = 0.97,
                xanchor = "center"))|>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )
saveWidget(spatial_temp_plot_summer, "spatial_temp_plot_summer.html", selfcontained = TRUE)

spatial_do_summer <- flow_monitoring_2026 |>
            filter(season == "summer",
                dissolved_oxygen_mgl < 20) |>
    ggplot(aes(x = factor(subwatershed),
                y = dissolved_oxygen_mgl,
                fill = subwatershed)) +
                geom_boxplot() +
                geom_hline(yintercept = 5.0, color = "red", linetype = "dashed", linewidth = 1) +
                labs(title = "Summer Dissolved Oxygen Distribution",
                    x = "Subwatershed",
                    y = "Dissolved Oxygen (mg/L)",
                    fill = "") +
                    scale_fill_manual(values = subwatershed_color) +
                    theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1),
                    axis.title.x = element_text(
                                    margin = margin(t = 20))
  )
 spatial_do_plot_summer <- ggplotly(spatial_do_summer,
            width = 1100,
            height = 950) |>
    layout(autosize = TRUE,
        legend = list(
            x = 0.5,
            xanchor = "center",
            y = -0.25,
            font = list(size = 15),
            entrywidth = 200,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
    title = list(text = paste0('Summer Dissolved Oxygen Distribution',
                                    '<br><sup> June-August, 2022-2026</sup>'),
                x = 0.5,
                y = 0.97,
                xanchor = "center"))|>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )
saveWidget(spatial_do_plot_summer, "spatial_do_plot_summer.html", selfcontained = TRUE)


spatial_do_sat_summer <- flow_monitoring_2026 |>
            filter(season == "summer",
                do_saturation < 130) |>
    ggplot(aes(x = factor(subwatershed),
                y = do_saturation,
                fill = subwatershed)) +
                geom_boxplot() +
            geom_hline(yintercept = 60.0, color = "red", linetype = "dashed", linewidth = 1) +
                labs(title = "Summer Dissolved Oxygen Saturation Distribution",
                    x = "Subwatershed",
                    y = "Dissolved Oxygen Saturation (%)",
                    fill = "") +
                    scale_fill_manual(values = subwatershed_color) +
                    theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1),
                    axis.title.x = element_text(
                                    margin = margin(t = 20))
  )
 spatial_do_sat_plot_summer <- ggplotly(spatial_do_sat_summer,
            width = 1100,
            height = 950) |>
    layout(autosize = TRUE,
        legend = list(
            x = 0.5,
            xanchor = "center",
            y = -0.25,
            font = list(size = 15),
            entrywidth = 200,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
    title = list(text = paste0('Summer Dissolved Oxygen Saturation Distribution',
                                    '<br><sup> June-August, 2022-2026</sup>'),
                x = 0.5,
                y = 0.97,
                xanchor = "center"))|>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )
saveWidget(spatial_do_sat_plot_summer, "spatial_do_sat_plot_summer.html", selfcontained = TRUE)


spatial_cond_summer <- flow_monitoring_2026 |>
            filter(season == "summer",
                conductivity_zone == "Freshwater") |>
    ggplot(aes(x = factor(subwatershed),
                y = specific_conductance,
                fill = subwatershed)) +
                geom_boxplot() +
                labs(title = "Summer Conductivity Distribution",
                    x = "Subwatershed",
                    y = "Specific Conductance (µS/cm)",
                    fill = "") +
                    geom_hline(yintercept = 500, color = "red", linetype = "dashed", linewidth = 1) +
                    scale_fill_manual(values = subwatershed_color) +
                    theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1),
                    axis.title.x = element_text(
                                    margin = margin(t = 20))
  )
 spatial_cond_plot_summer <- ggplotly(spatial_cond_summer,
            width = 1100,
            height = 950) |>
    layout(autosize = TRUE,
        legend = list(
            x = 0.5,
            xanchor = "center",
            y = -0.25,
            font = list(size = 15),
            entrywidth = 200,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
    title = list(text = paste0('Summer Conductivity Distribution',
                                    '<br><sup> June-August, 2022-2026</sup>'),
                x = 0.5,
                y = 0.97,
                xanchor = "center"))|>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )
saveWidget(spatial_cond_plot_summer, "spatial_cond_plot_summer.html", selfcontained = TRUE)

spatial_ecoli_summer <- flow_monitoring_2026 |>
            filter(season == "summer",
                escherichia_coli < 2500,
                conductivity_zone == "Freshwater") |>
    ggplot(aes(x = factor(subwatershed),
                y = escherichia_coli,
                fill = subwatershed)) +
                geom_boxplot() +
                geom_hline(yintercept = 235, color = "red", linetype = "dashed", linewidth = 1) +
                labs(title = "Summer E. Coli Distribution",
                    x = "Subwatershed",
                    y = "E. Coli (MPN)",
                    fill = "") +
                    scale_fill_manual(values = subwatershed_color) +
                    theme_few() +
                    theme(legend.title = element_text(family = NULL),
                        legend.position = "bottom",
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"),
                    axis.text.x = element_text(angle = 45, hjust = 1),
                    axis.title.x = element_text(
                                    margin = margin(t = 20))
  )
 spatial_ecoli_plot_summer <- ggplotly(spatial_ecoli_summer,
            width = 1100,
            height = 950) |>
    layout(autosize = TRUE,
        legend = list(
            x = 0.5,
            xanchor = "center",
            y = -0.25,
            font = list(size = 15),
            entrywidth = 200,
            entrywidthmode = "pixels"),
            margin = list(
            l = 70,
            r = 20,
            t = 80,
            b = 170
    ),
    title = list(text = paste0('Summer E. Coli Distribution',
                                    '<br><sup> June-August, 2022-2026</sup>'),
                x = 0.5,
                y = 0.97,
                xanchor = "center"))|>
    config(
    responsive = TRUE,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d"
    )
  )
saveWidget(spatial_ecoli_plot_summer, "spatial_ecoli_plot_summer.html", selfcontained = TRUE)
