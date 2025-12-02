### Maps
# Overview Unemployment.L2

unemployment.L2.geo <- full_join(bzr_geo,  select(df, c(BZR_ID, Unemployment.L2 )), by = "BZR_ID")

ggplot()+
  geom_sf(data = unemployment.L2.geo, aes(fill = Unemployment.L2) , color = rgb(0, 0, 0, alpha = 0.3)) +
  geom_sf(data = bzr_geo, linewidth = 0.7 , color = "black" ,fill = NA) +
  geom_sf(data = bezirke_geo, linewidth = 1.7 , color = "black" ,fill = NA) +
  scale_fill_viridis_c(option = "viridis") +
  annotation_scale(location = "bl", width_hint = 0.5) + # with the ggspatial package we can add a scale bar
  ggtitle("Distribution of Neighborhood Status") +
  theme(plot.title = element_text(hjust = 0.5)) +
  labs(fill = "Unemployment\nRate in Percent")

# Overview Inequality

inequality.geo <- full_join(bzr_geo, inequality, by = "BZR_ID")

ggplot()+
  geom_sf(data = inequality.geo, aes(fill = Inequality.williamson) , color = rgb(0, 0, 0, alpha = 0.3)) +
  geom_sf(data = bzr_geo, linewidth = 0.7 , color = "black" ,fill = NA) +
  geom_sf(data = bezirke_geo, linewidth = 1.7 , color = "black" ,fill = NA) +
  scale_fill_viridis_c(option = "viridis") +
  annotation_scale(location = "bl", width_hint = 0.5) + # with the ggspatial package we can add a scale bar
  ggtitle("Distribution of Neighborhood Inequality") +
  theme(plot.title = element_text(hjust = 0.5)) +
  labs(fill = "Williamson\nIndex")

# Overview Populist Voting

pop.geo <- full_join(prec_geo,  select(df, c(UWB, Pop.Share)), by = "UWB") 

ggplot() +
  geom_sf(data = pop.geo, aes(fill = Pop.Share) , color = rgb(0, 0, 0, alpha = 0.3)) +
  geom_sf(data = bzr_geo, linewidth = 0.7 , color = "black" ,fill = NA) +
  geom_sf(data = bezirke_geo, linewidth = 1.2 , color = "black" ,fill = NA) +
  scale_fill_viridis_c(option = "viridis") +
  annotation_scale(location = "bl", width_hint = 0.5) + # with the ggspatial package we can add a scale bar
  ggtitle("Distribution of Populist Voting") +
  theme(plot.title = element_text(hjust = 0.5)) +
  labs(fill = "Vote Share\nPopulists")

# Overview LINKE Voting

left.geo <- full_join(prec_geo,  select(df, c(UWB, LINKE.Share)), by = "UWB") 

ggplot() +
  geom_sf(data = left.geo, aes(fill = LINKE.Share) , color = rgb(0, 0, 0, alpha = 0.3)) +
  geom_sf(data = bzr_geo, linewidth = 0.7 , color = "black" ,fill = NA) +
  geom_sf(data = bezirke_geo, linewidth = 1.2 , color = "black" ,fill = NA) +
  scale_fill_viridis_c(option = "viridis") +
  annotation_scale(location = "bl", width_hint = 0.5) + # with the ggspatial package we can add a scale bar
  ggtitle("Distribution of Left-Wing Populist Voting") +
  theme(plot.title = element_text(hjust = 0.5)) +
  labs(fill = "Vote Share\nLINKE")

### Marginal Effects

plot_slopes(model = m2.2, variables = "Inequality.williamson", condition = "Unemployment.round") +
  ggtitle("Marginal Effects of Neighborhood Williamson Index for Values of Precinct Unemployment") +
  ylab("Marginal Effect Williamson Index") +
  xlab("Unemployment Rate Precinct") +
  theme(plot.title = element_text(hjust = 0.4, size = 11)) 

plot_slopes(model = m2.2.adj, variables = "Inequality.williamson.adj", condition = "Unemployment.round")+
  ggtitle("Marginal Effects of Neighborhood Williamson Index (Adjusted) for Values of Precinct Unemployment") +
  ylab("Marginal Effect Adjusted Williamson Index") +
  xlab("Unemployment Rate Precinct") +
  theme(plot.title = element_text(hjust = 0.4, size = 11)) 

plot_slopes(model = m2.2, variables = "Inequality.williamson", condition = "Unemployment.round", conf_level = 0.90) +
  ggtitle("Marginal Effects of Neighborhood Williamson Index for Values of Precinct Unemployment") +
  ylab("Marginal Effect Williamson Index") +
  xlab("Unemployment Rate Precinct") +
  theme(plot.title = element_text(hjust = 0.4, size = 11)) 

plot_slopes(model = m2.2.adj, variables = "Inequality.williamson.adj", condition = "Unemployment.round", conf_level = 0.90)+
  ggtitle("Marginal Effects of Neighborhood Williamson Index (Adjusted) for Values of Precinct Unemployment") +
  ylab("Marginal Effect Adjusted Williamson Index") +
  xlab("Unemployment Rate Precinct") +
  theme(plot.title = element_text(hjust = 0.4, size = 11)) 