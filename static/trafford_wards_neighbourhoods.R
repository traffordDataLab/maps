# Trafford wards - neighbourhoods
# 2026-12-02

# Ward and neighbourhood (formerly localities) boundaries which came into effect from 2023-05-04

# Source: ONS.
# URL: https://geoportal.statistics.gov.uk/


# load libraries ---------------------------
library(tidyverse) ; library(sf); library(nngeo); library(ggrepel)


## Full Resolution (Clipped to the coastline): https://geoportal.statistics.gov.uk/datasets/ons::wards-may-2023-boundaries-uk-bfc/about
wards <- read_sf("https://services1.arcgis.com/ESMARspQHYMw9BZ9/arcgis/rest/services/WD_MAY_2023_UK_BFC/FeatureServer/0/query?where=%20(LAD23NM%20%3D%20'TRAFFORD')%20&outFields=*&outSR=4326&f=geojson") %>%
    mutate(area = round(Shape__Area, 3),
           area_units = "Square metres") %>%
    select(area_code = WD23CD, area_name = WD23NM, lon = LONG, lat = LAT, area, area_units)


neighbourhoods <- wards %>% 
    # Assign the wards into their relevant neighbourhood names and collapse the internal boundaries into a single area for each
    mutate(area_name = case_when(
        area_name %in% c("Ashton upon Mersey", "Brooklands", "Manor", "Sale Central", "Sale Moor") ~ "Central",
        area_name %in% c("Gorse Hill & Cornbrook", "Longford", "Lostock & Barton", "Old Trafford", "Stretford & Humphrey Park") ~ "North",
        area_name %in% c("Altrincham", "Bowdon", "Broadheath", "Hale", "Hale Barns & Timperley South", "Timperley Central", "Timperley North") ~ "South",
        area_name %in% c("Bucklow-St Martins", "Davyhulme", "Flixton", "Urmston") ~ "West")) %>% 
    group_by(area_name) %>% 
    summarise() %>%
    
    # Calculate and store the coordinates of each neighbourhood's centroid as a "lat" and "lon" property
    mutate(lon = map_dbl(geometry, ~st_centroid(.x)[[1]]),
           lat = map_dbl(geometry, ~st_centroid(.x)[[2]])) %>%
    
    # Some "artifacts" (small polygons) seem to be present within the Central and South neighbourhoods - probably loose ends when creating the ward boundaries. This removes them    
    st_remove_holes()


map_plot <- ggplot() +
                geom_sf(data = wards, fill = "#cce3aa", colour = "#757575", alpha = 1, linewidth = 0.1) +
                geom_sf(data = neighbourhoods, fill = "transparent", colour = "#ffffff", linewidth = 1.2) +
                geom_text(data = wards,
                          mapping = aes(x = lon, y = lat, label = str_wrap(area_name, width = 15), group = area_name),
                          color = "#212121", size = 2.75) +
                geom_text_repel(data = neighbourhoods, 
                                mapping = aes(x = lon, y = lat, label = area_name),
                                colour = "#ffffff", bg.color = "#636363", bg.r = 0.08, size = 5, fontface = "bold", point.size = NA, nudge_y = -0.0023) +
                labs(x = NULL, y = NULL, title = "Trafford Wards and Neighbourhoods",
                     caption = "Contains OS data © Crown copyright and database right (2023)\nTrafford Council | @traffordDataLab") +
                coord_sf(datum = NA) +
                theme_void(base_family = "Roboto") +
                theme(plot.title = element_text(size = 20, face = "bold"),
                      axis.text = element_blank(),
                      legend.position = "none",
                      plot.margin = unit(c(0.25,0,0.25,0), "cm"))


# write image files ---------------------------
ggsave("output/trafford_wards_neighbourhoods.svg", plot = map_plot, dpi = 300, scale = 1, units = "px")
ggsave("output/trafford_wards_neighbourhoods.png", plot = map_plot, dpi = 300, scale = 1, units = "px")
ggsave("output/trafford_wards_neighbourhoods.jpg", plot = map_plot, dpi = 300, scale = 1, units = "px")
