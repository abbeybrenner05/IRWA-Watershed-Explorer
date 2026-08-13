
#Load Packages
library(tidyverse)
library(ggthemes)
library(plotly)
library(dplyr)
library(leaflet)
library(sf)
library(viridis)
library(htmlwidgets)
library(here)
library(RColorBrewer)

#read and assign files
site_summary_sf <- read_rds(here::here("C:/Users/abren/Documents/IRWA Low Flow Water Quality Project/Data/prepared_data/site_summary_sf_2026.rds"))
watersheds_IRWA <- read_rds(here::here("C:/Users/abren/Documents/IRWA Low Flow Water Quality Project/Data/prepared_data/watersheds_IRWA.rds"))
major_rivers <- read_rds(here::here("C:/Users/abren/Documents/IRWA Low Flow Water Quality Project/Data/prepared_data/major_rivers.rds"))
major_monitored_tributaries <- read_rds(here::here("C:/Users/abren/Documents/IRWA Low Flow Water Quality Project/Data/prepared_data/major_monitored_tributaries.rds"))

#color palette function: keep the option for a continuous color palette but lean towards a color scale based on thresholds for simplicity and consistency. 
pal_color <- function(data, variable, bins, reverse = FALSE) {

  values <- data[[variable]]

  pal <- brewer.pal(3, "RdYlGn")

  if (reverse) {
    pal <- rev(pal)
  }

  colorBin(
    palette = pal,
    bins = bins,
    domain = values,
    na.color = "transparent"
  )
}

pal_do_min <- pal_color(
    data = site_summary_sf,
    variable = "min_summer_do",
    bins = c(0, 3, 5, Inf),
    reverse = FALSE)

pal_summer_do <- pal_color(
    data = site_summary_sf,
    variable = "mean_summer_do",
    bins = c(0, 3, 5, Inf),
    reverse = FALSE)


pal_temp_summer <- pal_color(
    data = site_summary_sf,
    variable = "summer_mean_temp",
    reverse = TRUE,
    bins = c(-Inf, 18, 28, Inf)
)


pal_max_summer_temp <- pal_color(
    data = site_summary_sf,
    variable = "max_summer_temp",
    bins = c(-Inf, 18, 28, Inf)
)

pal_ecoli <- pal_color(
    data = site_summary_sf,
    variable = "median_ecoli",
    reverse = TRUE,
    bins = c(0, 126, 235, Inf)
)

pal_max_ecoli <- pal_color(
    data = site_summary_sf,
    variable = "max_ecoli",
    reverse = TRUE,
    bins = c(0, 126, 235, Inf)
)

pal_cond <- pal_color(
    data = site_summary_sf |>
        filter(conductivity_zone == "Freshwater"),
    variable = "mean_conductivity",
    reverse = TRUE,
    bins = c(-Inf, 250, 500, Inf)
)

pal_summer_cond <- pal_color(
    data = site_summary_sf |>
        filter(conductivity_zone == "Freshwater"),
    variable = "mean_summer_conductivity",
    reverse = TRUE,
    bins = c(-Inf, 250, 500, Inf)
)

pal_max_summer_cond <- pal_color(
    data = site_summary_sf |>
        filter(conductivity_zone == "Freshwater"),
    variable = "max_summer_conductivity",
    reverse = TRUE,
    bins = c(-Inf, 250, 500, Inf)
)



# Create Custom Legend 
custom_legend <- function(title, labels, reverse = FALSE){

  colors <- brewer.pal(3, "RdYlGn")

  if(reverse){
    colors <- rev(colors)
  }

  html <- paste0(

    "<div style='
      background:white;
      padding:10px;
      border-radius:6px;
      box-shadow:0 0 5px rgba(0,0,0,0.3);
      line-height:22px;
    '>",

    "<strong>", title, "</strong><br><br>",

    paste(
      paste0(
        "<i style='background:",
        colors,
        ";width:16px;height:16px;display:inline-block;
        border:1px solid black;
        margin-right:8px;'></i>",
        labels
      ),
      collapse="<br>"
    ),

    "</div>"
  )

  htmltools::HTML(html)

}

temp_legend <- custom_legend(
title = (
  "<strong>Mean Summer Temperature (°C)</strong><br>
  <small>Average of of June-August (2022-2026) </small>"),
  labels = c(
    "Good (≤18)",
    "Fair (18–28)",
    "Poor (>28)"
  ),
  reverse = TRUE
)

max_temp_legend <- custom_legend(
title = (
  "<strong>Maximum Summer Temperature (°C)</strong><br>
  <small>Maximum of June-August (2022-2026) </small>"),
  labels = c(
    "Good (≤18)",
    "Fair (18–28)",
    "Poor (>28)"
  ),
  reverse = TRUE
)

do_legend <- custom_legend(
title = (
  "<strong>Mean Summer Dissolved Oxygen (mg/L)</strong><br>
  <small>Average of June-August (2022-2026) </small>"),
  labels = c(
    "Poor (<3)",
    "Fair (3-5)",
    "Good (>5)"
  ),
  reverse = FALSE
)

min_do_legend <- custom_legend(
title = (
  "<strong>Minimum Summer Dissolved Oxygen (mg/L)</strong><br>
  <small>Minimum of June-August (2022-2026) </small>"),
  labels = c(
    "Poor (<3)",
    "Fair (3-5)",
    "Good (>5)"
  ),
  reverse = FALSE
)

cond_legend <- custom_legend(
title = (
  "<strong>Mean Summer Conductivity (µS/cm)</strong><br>
  <small>Average of June-August (2022-2026) </small>"),
  labels = c(
    "Good (<250)",
    "Fair (250-500))",
    "Poor (>500)"
  ),
  reverse = TRUE
)

max_cond_legend <- custom_legend(
 title = (
  "<strong>Maximum Summer Conductivity (µS/cm)</strong><br>
  <small>Maximum of June–August (2022-2026)</small>"),
  labels = c(
    "Good (<250)",
    "Fair (250-500))",
    "Poor (>500)"
  ),
  reverse = TRUE
)

ecoli_legend <- custom_legend(
 title = (
  "<strong>Median E. Coli (MPN)</strong><br>
  <small>Median of all observations (2022-2026)</small>"),
  labels = c(
    "Good (<126)",
    "Fair (126-235)",
    "Poor (>235)"
  ),
  reverse = TRUE
)

max_ecoli_legend <- custom_legend(
    title = (
        "<strong> Maximum E. Coli (MPN)</strong><br>
        <small> Maximum of all observations (2022-2026)</small>"),
    labels = c(
        "Good (<126)",
        "Fair (126-235)",
        "Poor (>235)"
    ),
    reverse = TRUE
    
)

#map script
watershed_map <- leaflet() |>
    addProviderTiles(providers$CartoDB.Positron) |>
    addPolygons(
        data = watersheds_IRWA,
        color = "black",
        weight = 1,
        fillColor = "lightblue",
        fillOpacity = 0.25,
        popup = ~Name) |>
            addPolylines(
                data = major_monitored_tributaries,
                color = "darkblue",
                weight = 2,
                opacity = 0.8,
                group = "Major Tributaries",
                label = ~SARISNAME
            ) |>
                addPolylines(
                    data = major_rivers,
                    color = "navy",
                    weight = 4,
                    opacity = 0.95,
                    group = "Main Rivers",
                    label = ~SARISNAME
                ) |>
            addCircleMarkers(
                data = site_summary_sf|>
                filter(!is.na(summer_mean_temp)),
                group = "Mean Summer Temperature",
                radius = ~marker_radius,
                fillColor = ~pal_temp_summer(summer_mean_temp),
                fillOpacity = 0.9,
                color = "black",
                weight = 1,
                popup = ~popup_text) |>
            addCircleMarkers(
                data = site_summary_sf |>
                filter(!is.na(max_summer_temp)),
                group = "Maximum Summer Temperature",
                radius = ~marker_radius,
                fillColor = ~pal_max_summer_temp(max_summer_temp),
                fillOpacity = 0.9,
                color = "black",
                weight = 1,
                popup = ~popup_text) |>
            addCircleMarkers(
                data = site_summary_sf |>
                filter(!is.na(mean_summer_do)),
                group = "Mean Summer Dissolved Oxygen",
                radius = ~marker_radius,
                fillColor = ~pal_summer_do(mean_summer_do),
                fillOpacity = 0.9,
                color = "black",
                weight = 1,
                popup = ~popup_text) |>
            addCircleMarkers(
                data = site_summary_sf |>
                filter(!is.na(min_summer_do)),
                group = "Minimum Summer Dissolved Oxygen",
                radius = ~marker_radius,
                fillColor = ~pal_do_min(min_summer_do),
                fillOpacity = 0.9,
                color = "black",
                weight = 1,
                popup = ~popup_text) |>
            addCircleMarkers(
                data = site_summary_sf |>
                filter(conductivity_zone == "Freshwater",
                !is.na(mean_summer_conductivity)),
                group = "Mean Summer Conductivity",
                radius = ~marker_radius,
                fillColor = ~pal_summer_cond(mean_summer_conductivity),
                fillOpacity = 0.9,
                color = "black",
                weight = 1,
                popup = ~popup_text) |>
            addCircleMarkers(
                data = site_summary_sf |>
                filter(conductivity_zone == "Freshwater",
                !is.na(max_summer_conductivity)),
                group =  "Maximum Summer Conductivity",
                radius = ~marker_radius,
                fillColor = ~pal_max_summer_cond(max_summer_conductivity),
                fillOpacity = 0.9,
                color = "black",
                weight = 1,
                popup = ~popup_text) |>
            addCircleMarkers(
                data = site_summary_sf |>
                filter(!is.na(median_ecoli)),
                group = "Median E. Coli",
                radius = ~marker_radius,
                fillColor = ~pal_ecoli(median_ecoli),
                fillOpacity = 0.9,
                color = "black",
                weight = 1,
                popup = ~popup_text) |> 
            addCircleMarkers(
                data = site_summary_sf |>
                filter(!is.na(max_ecoli)),
                group = "Maximum E. Coli",
                radius = ~marker_radius,
                fillColor = ~pal_max_ecoli(max_ecoli),
                fillOpacity = 0.9,
                color = "black",
                weight = 1,
                popup = ~popup_text) |>
                    addControl(
                                temp_legend,
                                position = "bottomright",
                                layerId = "summertempLegend"
                                ) |>
                    addControl(
                                max_temp_legend,
                                position = "bottomright",
                                layerId = "maxtempLegend"
                    ) |>

                    addControl(
                                do_legend,
                                position = "bottomright",
                                layerId = "summerdoLegend"
                    ) |>
                    addControl(
                                min_do_legend,
                                position = "bottomright",
                                layerId = "mindoLegend"
                    ) |>

                    addControl(
                                cond_legend,
                                position = "bottomright",
                                 layerId = "summercondLegend"
                    ) |>
                    addControl(
                                max_cond_legend,
                                position = "bottomright",
                                layerId = "maxcondLegend"
                    ) |>

                    addControl(
                                ecoli_legend,
                                position = "bottomright",
                                layerId = "ecoliLegend"
                    ) |>
                    addControl(
                                max_ecoli_legend,
                                position = "bottomright",
                                layerId = "maxecoliLegend"
                    ) |>
                        addLayersControl(
                            overlayGroups = c("Mean Summer Temperature", "Maximum Summer Temperature", "Mean Summer Dissolved Oxygen", "Minimum Summer Dissolved Oxygen","Mean Summer Conductivity", "Maximum Summer Conductivity", "Median E. Coli", "Maximum E. Coli"), 
                            options = layersControlOptions(collapsed = FALSE)) |>
                                hideGroup(c("Maximum Summer Temperature", "Mean Summer Dissolved Oxygen", "Minimum Summer Dissolved Oxygen", "Mean Summer Conductivity", "Maximum Summer Conductivity", "Median E. Coli", "Maximum E. Coli")) |>
    htmlwidgets::onRender(
  "
  function(el, x) {

    // Hide all custom legends initially
    $('#summertempLegend').hide();
    $('#maxtempLegend').hide();
    $('#summerdoLegend').hide();
    $('#mindoLegend').hide();
    $('#summercondLegend').hide();
    $('#maxcondLegend').hide();
    $('#ecoliLegend').hide();
    $('#maxecoliLegend').hide();

    // When a layer is turned on
    this.on('overlayadd', function(e) {

      // Hide all legends
      $('#summertempLegend').hide();
    $('#maxtempLegend').hide();
    $('#summerdoLegend').hide();
    $('#mindoLegend').hide();
    $('#summercondLegend').hide();
    $('#maxcondLegend').hide();
    $('#ecoliLegend').hide();
    $('#maxecoliLegend').hide();

      // Show matching legend
      if (e.name === 'Mean Summer Temperature') {
        $('#summertempLegend').show();
      }
      if (e.name === 'Maximum Summer Temperature') {
        $('#maxtempLegend').show();
      }

      if (e.name === 'Mean Summer Dissolved Oxygen') {
        $('#summerdoLegend').show();
      }
      if (e.name === 'Minimum Summer Dissolved Oxygen') {
        $('#mindoLegend').show();
      }

      if (e.name === 'Mean Summer Conductivity') {
        $('#summercondLegend').show();
      }
      if (e.name === 'Maximum Summer Conductivity') {
        $('#maxcondLegend').show();
      }

      if (e.name === 'Median E. Coli') {
        $('#ecoliLegend').show();
      }
    if (e.name === 'Maximum E. Coli') {
        $('#maxecoliLegend').show();
      }
    });

    // When a layer is turned off
    this.on('overlayremove', function(e) {

      if (e.name === 'Mean Summer Temperature') {
        $('#summertempLegend').hide();
      }
      if (e.name === 'Maximum Summer Temperature') {
        $('#maxtempLegend').hide();
      }

      if (e.name === 'Mean Summer Dissolved Oxygen') {
        $('#summerdoLegend').hide();
      }
      if (e.name === 'Minimum Summer Dissolved Oxygen') {
        $('#mindoLegend').hide();
      }

      if (e.name === 'Mean Summer Conductivity') {
        $('#summercondLegend').hide();
      }
      if (e.name === 'Maximum Summer Conductivity') {
        $('#maxcondLegend').hide();
      }
      if (e.name === 'Median E. Coli') {
        $('#ecoliLegend').hide();
      }
    if (e.name === 'Maximum E. Coli') {
        $('#maxecoliLegend').hide();
      }

    });

  }
  "
)


