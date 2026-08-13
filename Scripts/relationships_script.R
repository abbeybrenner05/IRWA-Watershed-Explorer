#Read files
flow_monitoring_2026 <- read_rds(here::here("C:/Users/abren/Documents/IRWA Low Flow Water Quality Project/Data/prepared_data/flow_monitoring_2026.rds"))

#Seasonal colors
seasonal_colors <- c("summer" = "red2", "spring" = "palegreen2", "winter" = "steelblue1", "fall" = "goldenrod1")

#create an order for the seasons
flow_monitoring_2026$season <- flow_monitoring_2026$season |>
    factor(levels = c("winter", "spring", "summer", "fall"))

# Gauge colors
gauge_colors = c("Parker River" = "seagreen3", "South Middleton" = "mediumorchid", "Ipswich" = "dodgerblue2") 

# Temperature vs DO 
temp_do_plot <- flow_monitoring_2026 |>
    filter(subwatershed != "Essex Bay",
            water_temp_c < 40,
            !is.na(water_temp_c),
            !is.na(dissolved_oxygen_mgl)) |>
    ggplot(aes(x = water_temp_c,
                y = dissolved_oxygen_mgl,
                color = factor(season))) +
                    geom_point() +
                    scale_color_manual(values = seasonal_colors) +
                    facet_wrap(~subwatershed, scales = "free_x") +
                    geom_smooth(method = "loess", aes(group = 1)) +
                    labs(title = "Temperature versus Dissolved Oxygen",
                        x = "Water Temperature (°C)",
                        y = "Dissolved Oxygen (mg/L)",
                        color = "Season") +
                    theme(axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    )) +
                    theme_few()
temp_do_plot <- ggplotly(temp_do_plot,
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
  saveWidget(temp_do_plot, "temp_do_plot.html", selfcontained = TRUE)

# Temp vs DO Stats
cor.test(flow_monitoring_2026$water_temp_c,
        flow_monitoring_2026$dissolved_oxygen_mgl,
        alternative = "less",
        method = "spearman",
        exact = NULL)

# Flow vs Temp plot
flow_temp_plot <- flow_monitoring_2026|> 
    filter(!is.na(daily_discharge_cfs)) |>
    ggplot(aes(x = daily_discharge_cfs,
            y = water_temp_c,
            color = gauge_name)) +
                geom_point() + 
                facet_wrap(~subwatershed, scales = "free") +
                geom_smooth(method = "loess") +
                labs(title = "Discharge & Temperature Relationship",
                    x = "Daily Discharge (cfs)",
                    y = "Water Temperature (°C)",
                    color = "") +
                scale_color_manual(values = gauge_colors) +
                scale_x_log10(labels = label_number()) +
                theme_few() +
                theme(
                    legend.title = element_text(family = NULL),
                    legend.position = "bottom",
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    ),
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"))

flow_temp_plot <- ggplotly(flow_temp_plot,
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
            l = 100,
            r = 30,
            t = 50,
            b = 80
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
  saveWidget(flow_temp_plot, "flow_temp_plot.html", selfcontained = TRUE)

# Flow vs DO
flow_do_plot <- flow_monitoring_2026 |> 
    filter(!is.na(daily_discharge_cfs),
            subwatershed != "Parker River Headwaters") |>
    ggplot(aes(x = daily_discharge_cfs,
            y = dissolved_oxygen_mgl,
            color = gauge_name)) +
                geom_point() + 
                facet_wrap(~subwatershed, scales = "free") +
                geom_smooth(method = "loess") +
                labs(title = "Discharge & Dissolved Oxygen Relationship",
                    x = "Daily Discharge (cfs)",
                    y = "Dissolved Oxygen (mg/L)",
                    color = "") +
                scale_color_manual(values = gauge_colors) +
                scale_x_log10(labels = label_number()) +
                theme_few() +
                theme(
                    legend.title = element_text(family = NULL),
                    legend.position = "bottom",
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    ),
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"))


flow_do_plot <- ggplotly(flow_do_plot,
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
            l = 100,
            r = 30,
            t = 50,
            b = 80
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
  saveWidget(flow_do_plot, "flow_do_plot.html", selfcontained = TRUE)

# Flow vs Conductivity 
flow_cond_plot <- flow_monitoring_2026 |> 
    filter(!is.na(daily_discharge_cfs)) |>
ggplot(aes(x = daily_discharge_cfs,
            y = specific_conductance,
            color = gauge_name)) +
                geom_point() + 
                facet_wrap(~subwatershed, scales = "free") +
                geom_smooth(method = "loess") +
                labs(title = "Discharge & Specific Conductance Relationship",
                    x = "Daily Discharge (cfs)",
                    y = "Specific Conductance (µS/cm)",
                    color = "") +
                scale_color_manual(values = gauge_colors) +
                scale_x_log10(labels = label_number()) +
                theme_few() +
                theme(
                    legend.title = element_text(family = NULL),
                    legend.position = "bottom",
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 13)
    ),
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"))

flow_cond_plot <- ggplotly(flow_cond_plot,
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
            l = 100,
            r = 30,
            t = 50,
            b = 80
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
  saveWidget(flow_cond_plot, "flow_cond_plot.html", selfcontained = TRUE)

# Flow vs E. Coli
flow_ecoli_plot <- flow_monitoring_2026 |> 
    filter(!is.na(daily_discharge_cfs),
            ! is.na(escherichia_coli)) |>
ggplot(aes(x = daily_discharge_cfs,
            y = escherichia_coli,
            color = gauge_name)) +
                geom_point() + 
                facet_wrap(~subwatershed, scales = "free") +
                geom_smooth(method = "loess") +
                labs(title = "Discharge & E. Coli Relationship",
                    x = "Daily Discharge (cfs)",
                    y = "E. Coli (MPN)",
                    color = "") +
                scale_color_manual(values = gauge_colors) +
                scale_x_log10(labels = label_number()) +
                theme_few() +
                theme(
                    legend.title = element_text(family = NULL),
                    legend.position = "bottom",
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 13)
    ),
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"))

flow_ecoli_plot <- ggplotly(flow_ecoli_plot,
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
            l = 100,
            r = 30,
            t = 50,
            b = 80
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
  saveWidget(flow_ecoli_plot, "flow_ecoli_plot.html", selfcontained = TRUE)

# Flow vs Chloride
flow_chloride_plot <- flow_monitoring_2026 |> 
    filter(!is.na(daily_discharge_cfs)) |>
ggplot(aes(x = daily_discharge_cfs,
            y = chloride,
            color = gauge_name)) +
                geom_point() + 
                facet_wrap(~subwatershed, scales = "free") +
                geom_smooth(method = "loess") +
                labs(title = "Discharge & Chloride Relationship",
                    x = "Daily Discharge (cfs)",
                    y = "Chloride (mg/L)",
                    color = "") +
                scale_color_manual(values = gauge_colors) +
                scale_x_log10(labels = label_number()) +
                theme_few() +
                theme(
                    legend.title = element_text(family = NULL),
                    legend.position = "bottom",
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 14)
    ),
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"))

flow_chloride_plot <- ggplotly(flow_chloride_plot,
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
  saveWidget(flow_chloride_plot, "flow_chloride_plot.html", selfcontained = TRUE)

# Flow vs DO Saturation
flow_do_sat_plot <- flow_monitoring_2026 |> 
    filter(!is.na(daily_discharge_cfs)) |>
    ggplot(aes(x = daily_discharge_cfs,
            y = do_saturation,
            color = gauge_name)) +
                geom_point() + 
                facet_wrap(~subwatershed, scales = "free") +
                geom_smooth(method = "loess") +
                labs(title = "Discharge & Dissolved Oxygen Saturation Relationship",
                    x = "Daily Discharge (cfs)",
                    y = "Dissolved Oxygen Saturation (%)",
                    color = "") +
                scale_color_manual(values = gauge_colors) +
                scale_x_log10(labels = label_number()) +
                theme_few() +
                theme(
                    legend.title = element_text(family = NULL),
                    legend.position = "bottom",
                    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 20)),
                        axis.title.y = element_text(
                                        margin = margin(r = 20)
    ),
                    panel.grid.minor = element_blank(),
                    strip.text = element_text(face = "bold"))


flow_do_sat_plot <- ggplotly(flow_do_sat_plot,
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
            l = 100,
            r = 30,
            t = 50,
            b = 80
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
  saveWidget(flow_do_sat_plot, "flow_do_sat_plot.html", selfcontained = TRUE)
