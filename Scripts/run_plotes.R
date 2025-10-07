#' @title EDA
#' @details Dependente do {run_model}, pois usa como input a base de dados limpa: db_model
#' @author Luiz Paulo Tavares Gonçalves 

options(scipen = 999)

# EDA \* =======================================================================

# Estatísticas Resumos \* 

get_table_stats <- function(db, time){
  
  table_stats = db %>% 
                filter(ano == time) %>% 
                dplyr::group_by(mesos) %>% 
                dplyr::summarise(n = n(),
                                 "Média" = mean(y), 
                                 "Mediana" = median(y_real), 
                                 "Desvio" = sd(y_real), 
                                 "CV" = Média/Desvio) %>% 
                dplyr::ungroup() %>% 
                dplyr::rename("Mesorregiões" = "mesos")
  
  
  return(table_stats)
  
  
}


ano_2011 = get_table_stats(db = db_model, time = 2011)
ano_2019 = get_table_stats(db = db_model, time = 2019)

knitr::kable(ano_2011,
             # format = "latex",
             caption = "2011: Estatística Descritiva: PIB per Capita (R$ 2010)")

knitr::kable(ano_2019,
             # format = "latex",
             caption = "2019: Estatística Descritiva: PIB per Capita (R$ 2010)")


# Histograma \* ----------------------------------------------------------------
 
get_hist <- function(db, time, ano_title){
  
  plot_hist = db %>%
              dplyr::filter(ano == time) %>%
              ggplot() +
              aes(x = y_real, fill = mesos)+
              geom_density(alpha = .5) +
              labs(x = "",
                   y = "Densidade", fill = "")+
              ggtitle(ano_title)+
              theme_bw()+
              theme(legend.position = "bottom")
  
}


hist_2011 = get_hist(db = db_model, time = 2011, ano_title = "2011")
hist_2019 = get_hist(db = db_model, time = 2019, ano_title = "2019")


cowplot::plot_grid(hist_2011, hist_2019, nrow = 2)

# geom_density_ridges \* 

library(ggridges)

get_hist_ridges <- function(db, time, ano_title, x_title){
  
 plot_hist_ridges = db %>% 
                    filter(ano == time) %>% 
                    ggplot(aes(x = y_real, y = fct_rev(mesos))) +
                    geom_density_ridges_gradient(quantile_lines = TRUE, quantiles = 2) +
                    labs(title = ano_title,
                         x = x_title,
                         y = "")+
                         theme_bw()
  
 
 return(plot_hist_ridges)
  
}


ano_2011 = get_hist_ridges(db = db_model, time = 2011, ano_title = "2011", x_title = "")
ano_2012 = get_hist_ridges(db = db_model, time = 2012, ano_title = "2012", x_title = "")
ano_2013 = get_hist_ridges(db = db_model, time = 2013, ano_title = "2013", x_title = "")
ano_2014 = get_hist_ridges(db = db_model, time = 2014, ano_title = "2014", x_title = "")
ano_2015 = get_hist_ridges(db = db_model, time = 2015, ano_title = "2015", x_title = "")
ano_2016 = get_hist_ridges(db = db_model, time = 2016, ano_title = "2016", x_title = "")
ano_2017 = get_hist_ridges(db = db_model, time = 2017, ano_title = "2017", x_title = "")
ano_2018 = get_hist_ridges(db = db_model, time = 2018, ano_title = "2018", x_title = "")
ano_2019 = get_hist_ridges(db = db_model, time = 2019, ano_title = "2019", x_title = "PIB per Capita")


cowplot::plot_grid(ano_2011, ano_2013,
                   ano_2015, ano_2017,
                   ano_2019, nrow = 5, ncol = 1)+
          patchwork::plot_annotation(
                                     caption = "Fonte: elaboração do autor com base nos dados do Instituto Mauro Borges.",
                     theme = theme(
                      plot.caption = element_text(hjust = 0)  
  )
)

# Boxplot \* -------------------------------------------------------------------
# db_model

db_model %>% 
  filter(ano %in% c(2011, 2019)) %>% 
  ggplot2::ggplot() +
           aes(x = y_real, y = mesos) +
           geom_boxplot(outlier.colour = "red",
                        outlier.shape = 16,
                        outlier.size = 2.0) +
           theme_bw() +
           facet_wrap(vars(ano))+
           labs(y = "",x = "", 
                caption = "Fonte: elaboração do autor com base nos dados do Instituto Mauro Borges.")+
           theme(plot.caption = element_text(hjust = 0))

# Maps \* 
# Adicionando as coordenadas de longitude e latitude 

geo_mesos = geobr::read_municipality(code_muni = "GO") %>%
  rename(local = name_muni) %>%
  mutate(local = stri_trans_general(local, "Latin-ASCII"),
         local = tolower(local),
         local = trimws(local))

data_model <- data_model %>%
  mutate(local = stri_trans_general(local, "Latin-ASCII"),
         local = tolower(local),
         local = trimws(local), 
         y_real_1 = lag(y_real))

data_model %>% glimpse()

data_maps <- merge(geo_mesos, data_model, by = "local")

# Maps: 

maps_2010 = data_maps %>%
  filter(time == 2010) %>%
  mutate(y_real = y_real/1000) %>% 
  ggplot(aes(geometry = geometry)) +
  geom_sf(aes(fill = y_real), color = "grey80", size = 0.1) +
  scale_fill_gradientn(
    colors = brewer.pal(9, "Reds"),  
    limits = c(0, 200),
    na.value = "grey95",
    name = "Mil (Em R$ 2010)",
    labels = scales::comma
  ) +
  labs(
    title = "2010",
  ) +
  annotation_north_arrow(
    location = "br",
    which_north = "true",
    height = unit(1, "cm"),
    width = unit(1, "cm"),
    pad_x = unit(0.1, "in"),
    pad_y = unit(0.1, "in"),
    style = north_arrow_fancy_orienteering
  ) +
  ggspatial::annotation_scale(location = "bl", width_hint = 0.3) +
  theme_light()+
  theme(legend.position = "bottom")




maps_2019 = data_maps %>%
  filter(time == 2019) %>%
  mutate(y_real = y_real/1000) %>% 
  ggplot(aes(geometry = geometry)) +
  geom_sf(aes(fill = y_real), color = "grey80", size = 0.1) +
  scale_fill_gradientn(
    colors = brewer.pal(9, "Reds"), 
    limits = c(0, 200),
    na.value = "grey95",
    name = "Mil (Em R$ 2010)",
    labels = scales::comma
  ) +
  labs(
    title = "2019",
  ) +
  annotation_north_arrow(
    location = "br",
    which_north = "true",
    height = unit(1, "cm"),
    width = unit(1, "cm"),
    pad_x = unit(0.1, "in"),
    pad_y = unit(0.1, "in"),
    style = north_arrow_fancy_orienteering
  ) +
  ggspatial::annotation_scale(location = "bl", width_hint = 0.3) +
  theme_light()+
  theme(legend.position = "bottom")

cowplot::plot_grid(maps_2010, maps_2019)

# EDA: TMC \* ==================================================================

tmc_medio <- data_model %>%
  dplyr::arrange(local, time) %>%
  dplyr::group_by(local) %>%
  dplyr::summarise(tmc = (last(y_real) / first(y_real))^(1/(n() - 1)) - 1)


data_plot = data_model %>%
  dplyr::filter(time == 2010) %>%
  base::merge(tmc_medio, by = "local")


ggplot2::ggplot(data = data_plot)+
  aes(y = tmc, x = log(y_real), colour = mesos)+
  geom_point()+
  geom_smooth(method = lm, colour = "black")+
  labs(title = "",
       y = "TMC anual",
       x = "Ln do PIB per capita de 2010")+
  theme_bw()+
  theme(legend.position = "bottom")

# Modelagem \* 

model_test = lm(formula = log(y_real) ~ log(y_real_1) + log(K) + log(L) + log(h) +
                  as.factor(mesos), data = data_model)
summary(model_test)


# library(plm)
# # install.packages("plm")
# 
# # Criar painel
# 
# data_panel <- pdata.frame(data_model, index = c("local", "time"))
# 
# # Modelo de convergência absoluta
# model_abs <- plm(log(y_real) - lag(log(y_real)) ~ lag(log(y_real)), 
#                  data = data_panel, model = "within")
# 
# # Modelo de convergência condicional
# model_cond <- plm(log(y_real) - lag(log(y_real)) ~ lag(log(y_real)) + log(K) + log(L) + log(h),
#                   data = data_panel, model = "within")
# 
# summary(model_abs)
# summary(model_cond)
# 
# ####
# 
# library(plm)
# 
# # GMM dinâmico
# model_gmm <- pgmm(
#   log(y_real) ~ lag(log(y_real), 1) + log(K) + log(L) + log(h) | lag(log(y_real), 2:99),
#   data = data_panel,
#   effect = "twoways",
#   model = "twosteps",
#   transformation = "ld"
# )
# 
# summary(model_gmm)
# 
########################################################


# Pacotes necessários
library(plm)
library(lmtest)
library(spdep)
library(splm)
library(geobr)
library(dplyr)
library(stringi)

# install.packages("spdep")
# install.packages("splm")
# Seus dados já carregados:
# data_model com vars: local, time, h, gdp, K, L, financing, y_real, y_real_1
# geo_mesos: shapefile dos municípios

# Transformar em painel
data_model <- pdata.frame(data_model, index = c("local","time"))

model_gmm <- pgmm(
  log(y_real) ~ lag(log(y_real), 1) + log(K) + log(L) + log(h) + log(financing) |
    lag(log(y_real), 2:5),
  data = data_model,
  effect = "twoways",
  model = "twosteps",
  transformation = "ld",
  collapse = TRUE
)

summary(model_gmm)

# Modelo within para resíduos
mod_within <- plm(log(y_real) ~ lag(log(y_real),1) + log(K)+log(L)+log(h)+log(financing),
                  data = data_model, model="within", effect="twoways")

pcdtest(mod_within, test="cd")   # Pesaran CD Test


### 

# Usando shapefile dos municípios
muni_shp <- geo_mesos   # já carregado via geobr
library(spdep)
# Criar vizinhança por contiguidade (queen)
nb <- poly2nb(muni_shp, queen=TRUE)
listw <- nb2listw(nb, style="W")



# Moran's I Global na média do PIB per capita
mean_y <- data_model %>% 
  as.data.frame() %>%
  group_by(local) %>%
  summarise(mean_y = mean(log(y_real), na.rm=TRUE))

muni_shp$mean_y <- mean_y$mean_y[match(muni_shp$local, mean_y$local)]

moran.test(muni_shp$mean_y, listw)   # Moran Global


