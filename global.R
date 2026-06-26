library(readxl)
library(tidyverse)
theme_set(theme_classic())

# soortenlijst
soorten <- read_excel("soorten.xlsx")

# Read berm surveys
p_list <- list.files("Data", full.names = TRUE)
# p_list <- c("df2019_floron.xlsx",
#             "df2020_floron.xlsx",
#             "df2021_floron.xlsx")
df <- bind_rows(lapply(p_list, read_excel)) %>% 
  arrange(desc(jaar))

# soortnamen toevoegen
df <- left_join(df, 
                soorten %>% 
                  select(Code_Floron, `Nederlandse naam`))

# Read locations
locations <- read_excel("locations_wgs84.xlsx")

# Ellenberg etc. toevoegen
ellenberg <- read_excel("metadata.xlsx")
ellenberg <- left_join(df, ellenberg, 
                       by = c("Code_Floron" = "species_nr")) %>% 
  group_by(bermcode, jaar) %>% 
  summarise(voedselrijkdom = mean(mean_ell_nitrogen/100, na.rm = TRUE),
            pH = mean(mean_ell_ph/100, na.rm = TRUE),
            licht = mean(mean_ell_light/100, na.rm = TRUE),
            temperatuur = mean(mean_ell_temperature/100, na.rm = TRUE),
            vochtgehalte = mean(mean_ell_moisture/100, na.rm = TRUE),
            zoutgehalte = mean(mean_ell_salt/100, na.rm = TRUE),
            maaitolerantie = mean(mean_ell_mowing/100, na.rm = TRUE))



# Functions for maps

berm_map <- function(sub_loc) {
  leaflet() %>% 
    addTiles() %>%
    setView(mean(locations$lon), mean(locations$lat), zoom = 12) %>% 
    addCircleMarkers(lng = locations$lon, 
                     lat = locations$lat, 
                     color = "grey") %>% 
    addCircleMarkers(lng = sub_loc$lon,
                     lat = sub_loc$lat,
                     color= "blue")
}

num_map <- function(el, cat) {
  if (cat == "vochtgehalte") {
    domain <- c(1,12)
  }
  if (cat == "zoutgehalte") {
    domain <- c(0,9)
  }
  else {
    domain = c(1,9)
  }
  pal <- colorBin(
    palette = "RdYlBu",
    domain =domain
  )
  
  leaflet() %>% 
    addTiles() %>%
    setView(mean(locations$lon), mean(locations$lat), zoom = 12) %>% 
    addCircleMarkers(lng = locations$lon,
                     lat = locations$lat,
                     color = "grey") %>%
    addCircleMarkers(lng = el$lon,
                     lat = el$lat,
                     color= pal(el$numvar),
                     fillOpacity = 1) %>% 
    addLegend("bottomright", pal = pal, values = el$numvar)
}  

location_map <- function(jaar) {
  year <- as.character(jaar)
  jaar_loc <- locations %>% filter(!is.na(!!sym(year)))
  return(berm_map(jaar_loc))
}

species_map <- function(soort) {
  location_list <- df %>% 
    filter(df$`Nederlandse naam` == soort) %>% 
    distinct(bermcode)
  sub_loc <- locations %>% filter(bermcode %in% location_list$bermcode)
  return(berm_map(sub_loc))
}

ellenberg_map <- function(cat) {
  df_ellenberg <- left_join(locations, ellenberg) %>% 
    mutate(numvar = get(cat)) %>% 
    filter(!is.na(numvar))
  
  
  return(num_map(df_ellenberg, cat))
}
