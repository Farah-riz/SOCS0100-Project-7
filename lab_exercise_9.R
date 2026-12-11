#Setup
library(pacman)
#Setup
pacman::p_load('osmdata', 'sf', 'tidyverse', 'leaflet','leaflet.extras') 

bb <- getbb ("london uk")
london_rst <- opq(bb) %>% #gets bounding box
  add_osm_feature(key = "amenity", value = "pub") %>% #searches for pubs
  osmdata_sf() #download OSM data as sf (simple features -- spatial data format in R)

head(london_rst$osm_polygons)$name

#select name and geometry for charities
rst_osm_points <- london_rst$osm_points %>% #select point data from downloaded OSM data
  select(name, geometry) #for now just selecting the name and geometry to plot

rst_osm_polygons <- london_rst$osm_polygons %>%
  select(name, geometry)

london_charities <- rbind(rst_osm_points, rst_osm_polygons)

#Mapping
leaflet() %>%
  addTiles(
    options = tileOptions(opacity = 0.4)
  ) %>%
  addPolygons(
    data = london_rst$osm_polygons,
    label = london_rst$osm_polygons$name
  ) %>%
  addCircles(
    data = london_rst$osm_points,
    label = london_rst$osm_points$name
  )

## Bonus dataviz
london_pubs <- rbind(
  rst_osm_points,
  rst_osm_polygons %>%
    st_transform(27700) %>%
    st_point_on_surface() %>%
    st_transform(4326)
)

london_pubs <- london_pubs %>%
  filter(!st_is_empty(geometry))


leaflet(london_pubs) %>%
  addTiles(options = tileOptions(opacity = 0.5)) %>%
  addHeatmap(
    radius = 18,
    blur = 25,
    max = 1
  ) %>%
  addControl(
    html = "<b>The Geography of London's Pubs</b>",
    position = "topright"
  ) %>%
  setView(lng = -0.1276, lat = 51.5072, zoom = 11)


pub_names <- london_pubs %>%
  st_drop_geometry() %>%
  filter(!is.na(name), name != "") %>%
  count(name, sort = TRUE) %>%
  slice_head(n = 30)

ggplot(
  pub_names,
  aes(x = reorder(name, n), y = n)
) +
  geom_col(
    fill = "#C58B39",
    width = 0.7
  ) +
  geom_text(
    aes(label = n),
    hjust = -0.3,
    size = 4
  ) +
  coord_flip() +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "What's in a Pub Name?",
    subtitle = "The 30 most common pub names in London",
    x = NULL,
    y = "Number of pubs",
    caption = "Source: OpenStreetMap contributors"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 22),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  )