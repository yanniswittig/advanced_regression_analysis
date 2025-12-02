### read data

# geographic data
plr_geo <- st_read(dsn = data, layer = "lor_plr")
bzr_geo <- st_read(dsn = "data/lor_shp_2021(korrekt)", layer = "lor_bzr")
plz_geo <- st_read(dsn = "data/plz", layer = "plz")
ort_geo <- st_read(dsn = "data/ortsteile", layer = "lor_ortsteile")
ort_geo <- st_transform(ort_geo, crs = 25833)
prec_geo <- st_read(dsn = "data/Wahlbezirke2017", layer = "RBS_OD_UWB")
berlin_geo <- st_read(dsn = "data/Bundesländer", layer = "VG2500_LAN")
berlin_geo <- st_transform(berlin_geo, crs = 25833)
bezirke_geo <- st_read(dsn = "data/bezirke", layer = "bezirksgrenzen")

### demographic data
#plr_demo <- read_excel("data/Status_2021(2018).xlsx")
prec_demo <- read_excel("data/Demographic2017.xlsx", sheet = 3)

# electoral behavior data
prec_elect <- read_excel("data/Election2017.xlsx", sheet = 4)

### create neighborhoods

prec_centroids <- st_centroid(prec_geo) 

neighborhood.bzr <- st_join(prec_centroids, bzr_geo, join = st_within)

neighborhood <- neighborhood.bzr 

count.bzr <- neighborhood.bzr %>% group_by(BZR_ID) %>% count()

### Merge Dataframe

# Merge Election & Demographics
Social <- full_join(prec_elect, prec_demo, by = "Adresse")

# Only keep UWB
Social <-  filter(Social, Wahlbezirksart == "W")

# remove redundant W (indicating Urnenbezirk) to attain UWB-Nr
Social$Adresse <- gsub("[A-Z]", "", Social$Adresse)

# link indicators with geo features
df.LOR <- full_join(LOR, status, by = c("PLR_ID" = "Nummer")) df.C <-
full_join(Consituency, Social, by = c("UWB" = "Adresse"))

# assign const to neighborhood
df <- full_join(Social, neighborhood, by = c("Adresse" = "UWB"))

df <- full_join(Social, select(neighborhood, c(UWB, BZR_ID, BZR_NAME) ), by = c("Adresse" = "UWB"), keep = T)
