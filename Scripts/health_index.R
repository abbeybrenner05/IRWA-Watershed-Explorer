# Create Relative River Health Tibble
river_health_data <- flow_monitoring_2026 |> 
  mutate(

    # Dissolved Oxygen
    # >= 9 mg/L = 100
    # 5 mg/L = 60
    # Below 5 declines linearly to 0 at 0 mg/L
    do_score = case_when(
      is.na(dissolved_oxygen_mgl) ~ NA_real_,
      dissolved_oxygen_mgl >= 9 ~ 100,
      dissolved_oxygen_mgl >= 5 ~
        60 + ((dissolved_oxygen_mgl - 5) / (9 - 5)) * 40,
      TRUE ~
        pmax(
          0,
          (dissolved_oxygen_mgl / 5) * 60
        )
    ),


    # Dissolved Oxygen Saturation
    # >= 108% = 100
    # 60% = 60
    # Below 60 declines linearly to 0 at 0%
    do_saturation_score = case_when(
      is.na(do_saturation) ~ NA_real_,
      do_saturation >= 108 ~ 100,
      do_saturation >= 60 ~
        60 + ((do_saturation - 60) / (108 - 60)) * 40,
      TRUE ~
        pmax(
          0,
          (do_saturation / 60) * 60
        )
    ),


    # Water Temperature
    # <= 15 C = 100
    # 28.5 C = 60
    # Same linear slope continues above 28.5 C
    temp_score = case_when(
      is.na(water_temp_c) ~ NA_real_,
      water_temp_c <= 15 ~ 100,
      TRUE ~
        pmax(
          0,
          100 -
            ((water_temp_c - 15) /
              (28.5 - 15)) * 40
        )
    ),


    # Specific Conductance
    # <= 150 uS/cm = 100
    # 500 uS/cm = 60
    # Same linear slope continues above 500
    cond_score = case_when(
      is.na(specific_conductance) ~ NA_real_,
      specific_conductance <= 150 ~ 100,
      TRUE ~
        pmax(
          0,
          100 -
            ((specific_conductance - 150) /
              (500 - 150)) * 40
        )
    ),


    # E. coli
    # <= 65 = 100
    # 235 = 60
    # Same linear slope continues above 235
    ecoli_score = case_when(
      is.na(escherichia_coli) ~ NA_real_,
      escherichia_coli <= 65 ~ 100,
      TRUE ~
        pmax(
          0,
          100 -
            ((escherichia_coli - 65) /
              (235 - 65)) * 40
        )
    ),


    # Chloride
    # <= 20 mg/L = 100
    # 230 mg/L = 60
    # Same linear slope continues above 230
    chloride_score = case_when(
      is.na(chloride) ~ NA_real_,
      chloride <= 20 ~ 100,
      TRUE ~
        pmax(
          0,
          100 -
            ((chloride - 20) /
              (230 - 20)) * 40
        )
    )
  )

# Average River Health Scores
average_river_health <- river_health_data |>
    group_by(site_id) |>
    summarize(mean_do_score = mean(do_score, na.rm = TRUE),
            mean_do_sat_score = mean(do_saturation_score, na.rm = TRUE),
            mean_temp_score = mean(temp_score, na.rm = TRUE),
            mean_cond_score = mean(cond_score, na.rm = TRUE),
            mean_ecoli_score = mean(ecoli_score, na.rm = TRUE),
            mean_chloride_score = mean(chloride_score, na.rm = TRUE),
            n_samples = n()) |>
                mutate(river_health_score = rowMeans(pick("mean_do_score", "mean_do_sat_score", "mean_temp_score", "mean_cond_score", "mean_ecoli_score", "mean_chloride_score"), na.rm = TRUE))

# Pull out featured sites
fb_mr_health <- river_health_data |>
  filter(site_id == "FB-MR") |>
  summarize("Mean DO Score" = mean(do_score, na.rm = TRUE),
            "Mean DO Sat. Score" = mean(do_saturation_score, na.rm = TRUE),
            "Mean Temp. Score" = mean(temp_score, na.rm = TRUE),
            "Mean Cond. Score" = mean(cond_score, na.rm = TRUE),
            "Mean E. Coli Score" = mean(ecoli_score, na.rm = TRUE),
            "Mean Chloride Score" = mean(chloride_score, na.rm = TRUE),
            n_samples = n()) |>
                mutate("Overall Health Score" = rowMeans(pick("Mean DO Score", "Mean DO Sat. Score", "Mean Temp. Score", "Mean Cond. Score", "Mean E. Coli Score"), na.rm = TRUE))

lb_health <- river_health_data |>
  filter(site_id == "LB") |>
  summarize(mean_do_score = mean(do_score, na.rm = TRUE),
            mean_do_sat_score = mean(do_saturation_score, na.rm = TRUE),
            mean_temp_score = mean(temp_score, na.rm = TRUE),
            mean_cond_score = mean(cond_score, na.rm = TRUE),
            mean_ecoli_score = mean(ecoli_score, na.rm = TRUE),
            mean_chloride_score = mean(chloride_score, na.rm = TRUE),
            n_samples = n()) |>
                mutate(overall_health_score = rowMeans(pick("mean_do_score", "mean_do_sat_score", "mean_temp_score", "mean_cond_score", "mean_ecoli_score", "mean_chloride_score"), na.rm = TRUE))

mmb_health <- river_health_data |>
  filter(site_id == "MMB") |>
  summarize(mean_do_score = mean(do_score, na.rm = TRUE),
            mean_do_sat_score = mean(do_saturation_score, na.rm = TRUE),
            mean_temp_score = mean(temp_score, na.rm = TRUE),
            mean_cond_score = mean(cond_score, na.rm = TRUE),
            mean_ecoli_score = mean(ecoli_score, na.rm = TRUE),
            mean_chloride_score = mean(chloride_score, na.rm = TRUE),
            n_samples = n()) |>
                mutate(overall_health_score = rowMeans(pick("mean_do_score", "mean_do_sat_score", "mean_temp_score", "mean_cond_score", "mean_ecoli_score"), na.rm = TRUE))

# Plot these health data by first pivoting longer to have metric and value as columns
fb_mr_health <- fb_mr_health |>
  pivot_longer(
    cols = c("Mean DO Score", "Mean DO Sat. Score", "Mean Temp. Score", "Mean Cond. Score", "Mean E. Coli Score", "Mean Chloride Score", "Overall Health Score"), 
    names_to = "Metric", 
    values_to = "Score"
  )

fb_mr_health_plot <- fb_mr_health |>
  ggplot(aes(x = Metric,
              y = Score)) +
  geom_col() + 
  geom_text(
  aes(label = round(Score, 1)),
  hjust = 0,
  nudge_y = 5
) +
  coord_flip() +
  labs(y = "Score (%)") +
  scale_x_discrete(
  labels = c(
    "Overall Health Score" = "Overall Health",
    "Mean Temp. Score" = "Temperature",
    "Mean E. Coli Score" = "E. coli",
    "Mean DO Score" = "Dissolved Oxygen",
    "Mean DO Sat. Score" = "DO Saturation",
    "Mean Cond. Score" = "Conductivity",
    "Mean Chloride Score" = "Chloride"
  )
) +
  scale_y_continuous(limits = c(0, 100),
  breaks = c(0, 25, 50, 75, 100)) +
  theme_few()

fb_mr_health_plot <- ggplotly(fb_mr_health_plot,
        width = 1000,
        height = 800) |>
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
saveWidget(fb_mr_health_plot, "fb_mr_health_plot.html", selfcontained = TRUE)

## MMB Health Plot

## Watershed Level Health
watershed_river_health <- river_health_data |>
    group_by(subwatershed) |>
    summarize(mean_do_score = mean(do_score, na.rm = TRUE),
            mean_do_sat_score = mean(do_saturation_score, na.rm = TRUE),
            mean_temp_score = mean(temp_score, na.rm = TRUE),
            mean_cond_score = mean(cond_score, na.rm = TRUE),
            mean_ecoli_score = mean(ecoli_score, na.rm = TRUE),
            mean_chloride_score = mean(chloride_score, na.rm = TRUE),
            n_samples = n()) |>
                mutate(river_health_score = rowMeans(pick("mean_do_score", "mean_do_sat_score", "mean_temp_score", "mean_cond_score", "mean_ecoli_score", "mean_chloride_score"), na.rm = TRUE))

# Pull out featured sites
upper_health <- river_health_data|> 
  group_by(subwatershed_display) |>
  filter(subwatershed_display == "Upper Ipswich") |>
  summarize("Mean DO Score" = mean(do_score, na.rm = TRUE),
            "Mean DO Sat. Score" = mean(do_saturation_score, na.rm = TRUE),
            "Mean Temp. Score" = mean(temp_score, na.rm = TRUE),
            "Mean Cond. Score" = mean(cond_score, na.rm = TRUE),
            "Mean E. Coli Score" = mean(ecoli_score, na.rm = TRUE),
            "Mean Chloride Score" = mean(chloride_score, na.rm = TRUE),
            n_samples = n()) |>
                mutate("Overall Health Score" = rowMeans(pick("Mean DO Score", "Mean DO Sat. Score", "Mean Temp. Score", "Mean Cond. Score", "Mean E. Coli Score"), na.rm = TRUE))

middle_health <- river_health_data|> 
  group_by(subwatershed_display) |>
  filter(subwatershed_display == "Middle Ipswich") |>
  summarize("Mean DO Score" = mean(do_score, na.rm = TRUE),
            "Mean DO Sat. Score" = mean(do_saturation_score, na.rm = TRUE),
            "Mean Temp. Score" = mean(temp_score, na.rm = TRUE),
            "Mean Cond. Score" = mean(cond_score, na.rm = TRUE),
            "Mean E. Coli Score" = mean(ecoli_score, na.rm = TRUE),
            "Mean Chloride Score" = mean(chloride_score, na.rm = TRUE),
            n_samples = n()) |>
                mutate("Overall Health Score" = rowMeans(pick("Mean DO Score", "Mean DO Sat. Score", "Mean Temp. Score", "Mean Cond. Score", "Mean E. Coli Score"), na.rm = TRUE))

mr1A_health <- river_health_data |>
  group_by(site_id) |>
  filter(site_id == "MR-1A") |>
  summarize("Mean DO Score" = mean(do_score, na.rm = TRUE),
            "Mean DO Sat. Score" = mean(do_saturation_score, na.rm = TRUE),
            "Mean Temp. Score" = mean(temp_score, na.rm = TRUE),
            "Mean Cond. Score" = mean(cond_score, na.rm = TRUE),
            "Mean E. Coli Score" = mean(ecoli_score, na.rm = TRUE),
            "Mean Chloride Score" = mean(chloride_score, na.rm = TRUE),
            n_samples = n()) |>
                mutate("Overall Health Score" = rowMeans(pick("Mean DO Score", "Mean DO Sat. Score", "Mean Temp. Score", "Mean Cond. Score", "Mean E. Coli Score"), na.rm = TRUE))

lower_health <- river_health_data |>
  group_by(subwatershed_display) |>
  filter(subwatershed_display == "Lower Ipswich") |>
  summarize("Mean DO Score" = mean(do_score, na.rm = TRUE),
            "Mean DO Sat. Score" = mean(do_saturation_score, na.rm = TRUE),
            "Mean Temp. Score" = mean(temp_score, na.rm = TRUE),
            "Mean Cond. Score" = mean(cond_score, na.rm = TRUE),
            "Mean E. Coli Score" = mean(ecoli_score, na.rm = TRUE),
            "Mean Chloride Score" = mean(chloride_score, na.rm = TRUE),
            n_samples = n()) |>
                mutate("Overall Health Score" = rowMeans(pick("Mean DO Score", "Mean DO Sat. Score", "Mean Temp. Score", "Mean Cond. Score", "Mean E. Coli Score"), na.rm = TRUE))

parker_health <- river_health_data |>
  group_by(subwatershed_display) |>
  filter(subwatershed_display %in% c("Parker River Outlet", "Parker River Headwaters")) |>
  summarize("Mean DO Score" = mean(do_score, na.rm = TRUE),
            "Mean DO Sat. Score" = mean(do_saturation_score, na.rm = TRUE),
            "Mean Temp. Score" = mean(temp_score, na.rm = TRUE),
            "Mean Cond. Score" = mean(cond_score, na.rm = TRUE),
            "Mean E. Coli Score" = mean(ecoli_score, na.rm = TRUE),
            "Mean Chloride Score" = mean(chloride_score, na.rm = TRUE),
            n_samples = n()) |>
                mutate("Overall Health Score" = rowMeans(pick("Mean DO Score", "Mean DO Sat. Score", "Mean Temp. Score", "Mean Cond. Score", "Mean E. Coli Score"), na.rm = TRUE))

pr11_health <- river_health_data |>
group_by(site_id) |>
  filter(site_id == "PR11") |>
  summarize("Mean DO Score" = mean(do_score, na.rm = TRUE),
            "Mean DO Sat. Score" = mean(do_saturation_score, na.rm = TRUE),
            "Mean Temp. Score" = mean(temp_score, na.rm = TRUE),
            "Mean Cond. Score" = mean(cond_score, na.rm = TRUE),
            "Mean E. Coli Score" = mean(ecoli_score, na.rm = TRUE),
            "Mean Chloride Score" = mean(chloride_score, na.rm = TRUE),
            n_samples = n()) |>
                mutate("Overall Health Score" = rowMeans(pick("Mean DO Score", "Mean DO Sat. Score", "Mean Temp. Score", "Mean E. Coli Score"), na.rm = TRUE))

fish_brook_health <- river_health_data |>
  group_by(subwatershed_display) |>
  filter(subwatershed_display == "Fish Brook") |>
  summarize("Mean DO Score" = mean(do_score, na.rm = TRUE),
            "Mean DO Sat. Score" = mean(do_saturation_score, na.rm = TRUE),
            "Mean Temp. Score" = mean(temp_score, na.rm = TRUE),
            "Mean Cond. Score" = mean(cond_score, na.rm = TRUE),
            "Mean E. Coli Score" = mean(ecoli_score, na.rm = TRUE),
            "Mean Chloride Score" = mean(chloride_score, na.rm = TRUE),
            n_samples = n()) |>
                mutate("Overall Health Score" = rowMeans(pick("Mean DO Score", "Mean DO Sat. Score", "Mean Temp. Score", "Mean Cond. Score", "Mean E. Coli Score"), na.rm = TRUE))

hb_health <- river_health_data |>
group_by(subwatershed_display) |>
  filter(subwatershed_display == "Howlett Brook") |>
  summarize("Mean DO Score" = mean(do_score, na.rm = TRUE),
            "Mean DO Sat. Score" = mean(do_saturation_score, na.rm = TRUE),
            "Mean Temp. Score" = mean(temp_score, na.rm = TRUE),
            "Mean Cond. Score" = mean(cond_score, na.rm = TRUE),
            "Mean E. Coli Score" = mean(ecoli_score, na.rm = TRUE),
            "Mean Chloride Score" = mean(chloride_score, na.rm = TRUE),
            n_samples = n()) |>
                mutate("Overall Health Score" = rowMeans(pick("Mean DO Score", "Mean DO Sat. Score", "Mean Temp. Score", "Mean Cond. Score", "Mean E. Coli Score"), na.rm = TRUE))
