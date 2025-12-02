### Geographic Variables

berlin_geo <- filter(berlin_geo, GEN == "Berlin") 
berlin_centroid <- st_centroid(berlin_geo)


prec_geo <- prec_geo %>% 
  mutate(Area = as.numeric(st_area(prec_geo))/1e6,
         Distance = as.numeric(st_distance(prec_geo, berlin_centroid))
  )
df <- full_join(df, select(prec_geo, c(UWB, Area, Distance)), by = "UWB") 

# drop na precinct
df <- df %>% filter(Adresse != "08522")

### Electoral variables
df <- df %>%
  rename("Unemployment" = "Einwohner unter 65 in SGB II 2015 Prozent",
         "Votes" = "Gültige Stimmen",
         "Population" = `Einwohner Anzahl`,
         "Migrant.Share" = `Ausländer Prozent`,
         "Working.Share" = `Einwohner 18 - 65 Prozent`,
         "Women.Share" = `Deutsche 18 + weiblich Prozent`,
         "Population.Growth" = `Deutsche 18+ Entwicklung über 3 Jahre Prozent`,
         "Old" = `Einwohner 65 und älter Prozent`,
         "OstWest"= OstWest.x,
         "Borough" = Bezirksname.x
         
  )

df <- df %>%
  mutate(AfD.Share = round(((AfD)/Votes) * 100, 0),
         LINKE.Share = round(`DIE LINKE`/Votes * 100, 0),
         Pop.Share = LINKE.Share + AfD.Share,
         Left.Share = round(LINKE.Share + (GRÜNE / Votes + SPD/Votes) * 100, 0),
         East = OstWest == "O",
         MiddleAged.Share = `Deutsche 35 - 45 Prozent`,
         Unemployment.round = round(Unemployment, 2),
         Migrant.Share.round = round(Migrant.Share, 2),
         Density = Population/Area
  ) %>%
  group_by(BZR_ID) %>%
  mutate(Population.L2 = sum(Population),
         Unemployment.L2 = sum(`Einwohner unter 65 in SGB II 2015 Anzahl`)/ sum(Population) * 100,
         Migrant.Share.L2 = sum(`Ausländer Anzahl`)/ sum(Population) * 100,
         Women.Share.L2 = sum(`Deutsche 18 + weiblich Anzahl`) / sum(Population) * 100,
         Working.Share.L2 = sum(`Einwohner 18 - 65 Anzahl`)/ sum(Population) * 100,
         MiddleAged.Share.L2 = sum(`Deutsche 35 - 45 Anzahl`) / sum(Population) * 100,
         Density.L2 = sum(Population) / sum(Area),
         Population.Growth.L2 = mean(Population.Growth),
         Population.Weight = Population/Population.L2
         
  ) %>% ungroup()



df <- df %>% group_by(BZR_ID) %>% mutate(n.bzr = n()) # n const in plr  

### Inequality

# continous

df <- df.reduced %>%
  group_by(BZR_ID) %>% mutate(Inequality.gini = Gini(Unemployment),
                              Inequality.gini.adj = n.bzr/n.bzr-1 * Gini(Unemployment)
  )

# Theil index

df<- df %>% group_by(BZR_ID) %>% mutate(Inequality.theil = round(theil(Unemployment), 2))

# Population weighted coefficient of variance (PW-CW)

df <- df %>%  group_by(BZR_ID) %>% mutate(Inequality.williamson = williamson(x = Unemployment, weighting = Population),
                                          Inequality.williamson.norm = williamson(x = Unemployment, weighting = Population, coefnorm = T),
                                          Inequality.williamson.adj = (1 + 4/(1*n.bzr)) * williamson(x = Unemployment, weighting = Population
                                          ))

### Regression Analysis

# H1
m1.base <- lmer(Pop.Share ~  Unemployment.L2 + Density.L2 + Migrant.Share.L2 + Women.Share.L2 + Working.Share.L2 +  Population.Growth.L2 + East + (1|BZR_ID), dat = df )

m1.base2 <- lmer(Pop.Share ~  Unemployment.L2  +Unemployment.round + Women.Share + Working.Share  +   Migrant.Share + East +  Density.L2 + Migrant.Share.L2 + Women.Share.L2 + Working.Share.L2 +  Population.Growth.L2 +  (1|BZR_ID), dat = df)

m1 <- lmer(Pop.Share ~  Unemployment.L2  +Unemployment.round + Women.Share + Working.Share  +   Migrant.Share + East +  Density.L2 + Migrant.Share.L2 + Women.Share.L2 + Working.Share.L2 +  Population.Growth.L2 + as.factor(Borough) + (1|BZR_ID), dat = df )


# H2
m2.base <- lmer(Pop.Share ~ Inequality.williamson + Density.L2 + Migrant.Share.L2 + Women.Share.L2 + Working.Share.L2 +  Population.Growth.L2 + East + (1|BZR_ID), dat = df )

m2.base2 <- lmer(Pop.Share ~ Inequality.williamson + Unemployment.round + Women.Share + Working.Share  +   Migrant.Share + East +  Density.L2 + Migrant.Share.L2 + Women.Share.L2 + Working.Share.L2 +  Population.Growth.L2 + (1|BZR_ID), dat = df )

m2 <- lmer(Pop.Share ~ Inequality.williamson +Unemployment.round  + Women.Share + Working.Share +  Migrant.Share + East +  Density.L2 + Migrant.Share.L2 + Women.Share.L2 + Working.Share.L2 + Population.Growth.L2  + as.factor(Borough)+  (1|BZR_ID), dat = df )

m2.adj <- lmer(Pop.Share ~ Inequality.williamson.adj +Unemployment.round  + Women.Share + Working.Share +  Migrant.Share + East +  Density.L2 + Migrant.Share.L2 + Women.Share.L2 + Working.Share.L2 + Population.Growth.L2  + as.factor(Borough)+  (1|BZR_ID), dat = df)

m2.2.adj <- lmer(LINKE.Share ~ Inequality.williamson.adj * Unemployment.round  + Women.Share + Working.Share +  Migrant.Share + East +  Density.L2 + Migrant.Share.L2 + Women.Share.L2 + Working.Share.L2 + Population.Growth.L2 + as.factor(Borough) + (1|BZR_ID), dat = df)

m2.2.adj2 <- lmer(LINKE.Share ~ Inequality.williamson.adj * Unemployment.round  + Women.Share + Working.Share +  Migrant.Share + East +  Density.L2 + Migrant.Share.L2 + Women.Share.L2 + Working.Share.L2 + Population.Growth.L2 + as.factor(Borough) + (1|BZR_ID), dat = df.large )