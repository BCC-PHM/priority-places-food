library(BSol.mapR)
library(sf)
library(tmap)
library(dplyr)
library(bcctheme)

# Load priority places food data
ppfi_data <- read.csv("data/hasp_ppfi_v2.1.csv")

# Load Birmingham LSOAs and join
brum_lsoas <- st_as_sf(LSOA21) %>%
  filter(Area == "Birmingham") %>%
  left_join(
    ppfi_data,
    by = join_by("LSOA21" == "lsoa21cd")
  )


brum_const_shape <- sf::st_as_sf(Constituency) %>%
  filter(
    Area == "Birmingham"
  ) %>%
  mutate(
    xmod = case_when(
      Cnsttnc == "Sutton Coldfield" ~ -0.6,
      TRUE ~ 0
    )
  )

brum_shape <- sf::st_union(brum_const_shape)

map <- tm_shape(brum_lsoas) +
  tm_fill(
    "pp_dec_combined",
    fill.scale = tm_scale_continuous(
      values = bcc_pal("purple")(10),
      ticks = 1:10,
      labels = c("1 - Greatest vulnerability","2","3","4",  "5","6","7","8","9","10 - Lowest vulnerability")
    ),
    fill.legend = tmap::tm_legend(
      title = "",
    )
    ) +
  tm_shape(brum_const_shape) +
  tm_borders(lwd=1) +
  tm_text(
    "Cnsttnc", 
    col = bcc_cols("white"),
    size = 1,
    xmod = "xmod"
  ) +
  tm_shape(brum_shape) +
  tm_borders(lwd=2) +
  tm_title(
    "Priority Places Index for Food",
    size = 0.9) +
  tm_layout(
    legend.position = c("LEFT", "top"),
    scale = 1.4,
    legend.height = 9,
    legend.frame.alpha = 0,
    legend.frame.lwd = 0,
    legend.bg.alpha = 0.0,
    inner.margins = 0.08,
    frame = FALSE) +
  tm_credits(
    stringr::str_wrap(
      "Source: Priority Places for Food Index (v2.1), Pontin et al. (2024), Healthy & Sustainable Places Data Service.",
      80),
    position = c("LEFT", "BOTTOM"),
    color = "darkgray"
    ) +
  tm_compass(
    type = "8star",
    size = 4,
    position = c(0.75, 0.25),
    color.light = "white"
  )

map

tmap_save(tm = map, filename = "output/priority-places-food-birmingham.png")
tmap_save(tm = map, filename = "output/priority-places-food-birmingham.svg")