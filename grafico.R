library(dplyr)
library(ggplot2)
library(scales)
library(ggforce)
library(pointblank)
library(patchwork)
library(camcorder)
library(ggimage)
library(ggpubr)

number_options(big.mark = ".", decimal.mark = ",")

camcorder::gg_record(
  dir = "grabacion",
  device = "png",
  width = 8,
  height = 5.5,
  units = "in",
  dpi = 300
)

# datos ----
archivo <- "datos.xlsx"

pob <- readxl::read_xlsx(archivo) |> 
  janitor::clean_names()

pob |> 
  pointblank::expect_col_vals_not_null(c(cut, comuna, clasificacion))

agua <- readxl::read_xlsx(archivo, sheet = 2) |> 
  janitor::clean_names() |> 
  mutate(cut = as.numeric(cut)) |> 
  select(cut, agua = indicador_lb)

calles <- readxl::read_xlsx(archivo, sheet = 3) |> 
  janitor::clean_names() |> 
  filter(indicador_lb != "Sin datos") |> 
  mutate(cut = as.numeric(cut),
         calles = as.numeric(indicador_lb)) |> 
  select(cut, calles)

calles |>
  filter(is.na(calles))

datos <- pob |> 
  left_join(agua) |> 
  left_join(calles) |> 
  filter(!is.na(calles)) |> 
  # invertir agua
  mutate(agua = 100-agua)

datos |> 
  pointblank::expect_col_vals_not_null(c(agua, calles))


# gráficos ----
colores <- c("Urbana" = "#2D2D83",
             "Mixta" = "#F29100",
             "Rural" = "#94C01E")




promedios <- datos |> 
  group_by(clasificacion) |> 
  summarize(agua = mean(agua),
            calles = mean(calles),
            n = n())



# simple ----
grafico_a <- datos |> 
  group_by(clasificacion) |> 
  mutate(prom_calles = mean(calles),
         prom_agua = mean(agua)) |>
  ungroup() |> 
  ggplot() +
  aes(x = calles, y = agua,
      color = clasificacion,
      fill = clasificacion) +
  # rayos hacia el promedio
  geom_segment(aes(xend = prom_calles, yend = prom_agua), 
               alpha = 0.3, linewidth = 0.2, show.legend = F) +
  # punto central
  geom_point(data = promedios, 
             size = 8, alpha = .8, shape = 15, 
             show.legend = FALSE) +
  geom_point(data = promedios, 
             size = 8, shape = 15, 
             color = "white", alpha = .4,
             show.legend = FALSE) +
  # cuadrados
  geom_point(data = ~filter(.x, clasificacion == "Urbana"),
             aes(size = tot_pers_res_2024),
             shape = 0, alpha = .8, stroke = .6) +
  # cuadrados
  geom_point(data = ~filter(.x, clasificacion != "Urbana"),
             aes(size = tot_pers_res_2024),
             shape = 0, alpha = .8, stroke = .6) +
  # logo
  geom_image(data = tibble(calles = 88, agua = 90),
             aes(calles, agua), size = 0.3, image = "logo.png",
             inherit.aes = FALSE) +
  # escalas
  scale_y_continuous(transform = "log1p",
                     breaks = c(0, 10, 50, 100),
                     labels = c(100, 90, 50, 0),
                     expand = expansion(c(0.03, 0.02))
                     ) +
  scale_x_continuous(expand = expansion(c(0.02, 0.02))) +
  scale_size_continuous(labels = scales::number,
                        range = c(2, 6),
                        breaks = c(10000, 100000, 200000, 300000, 400000, 500000),
                        limits = c(0, 600000),
                        name = "Población") +
  scale_color_manual(values = colores,
                     name = "Clasificación",
                     breaks = c("Urbana", "Mixta", "Rural"),
                     aesthetics = c("color", "fill")) +
  theme_classic() +
  guides(size = guide_legend(position = "right", order = 1),
         color = guide_legend(position = "right",
                              override.aes = list(size = 5, shape = 15, alpha = .8))) +
  theme(text = element_text(family = "IBM Plex Sans"),
        axis.line = element_line(linewidth = .7),
        axis.text = element_text(color = "black"),
        axis.title.y = element_text(margin = margin(r = -1))) +
  labs(y = "Viviendas particulares no conectadas a la red de agua potable (%)",
       x = "Porcentaje de la red vial con kilómetros pavimentados (%)")

grafico_a

# ggsave("graficos/grafico_simple_b.png",
#        width = 8,
#        height = 5.5,
#        dpi = 300)
# 
# ggsave("graficos/grafico_simple_b.svg",
#        width = 8,
#        height = 5.5,
#        dpi = 300)


camcorder::gg_playback(
  name = "graficos/grafico.gif",
  first_image_duration = .08,
  last_image_duration = 48,
  frame_duration = .08,
  image_resize = 1200,
  # width = 1200, height = 825, units = "px",
  background = "white",
  last_as_first = FALSE,
)

# triple ----

library(gghighlight)


grafico_b <-
  datos |> 
  group_by(clasificacion) |> 
  mutate(prom_calles = mean(calles),
         prom_agua = mean(agua)) |>
  ungroup() |> 
  ggplot() +
  aes(x = calles, y = agua,
      color = clasificacion,
      fill = clasificacion) +
  # rayos hacia el promedio
  geom_segment(aes(xend = prom_calles, yend = prom_agua), 
               alpha = 0.3, linewidth = 0.2, show.legend = F) +
  # punto central
  geom_point(data = promedios, 
             size = 4, alpha = .7, shape = 15, 
             show.legend = FALSE) +
  geom_point(data = promedios,
             size = 6, shape = 15,
             color = "white", alpha = .3,
             show.legend = FALSE) +
  # cuadrados
  geom_point(shape = 15, size = 1.3, alpha = .7) +
  # # logo
  # geom_image(data = tibble(calles = 88, agua = 90),
  #            aes(calles, agua), size = 0.3, image = "logo.png",
  #            inherit.aes = FALSE) +
  # escalas
  scale_y_continuous(transform = "log1p",
                     breaks = c(0, 1, 10, 50, 100),
                     expand = expansion(c(0.022, 0))
                     # labels = c(100, 90, 50, 0)
  ) +
  scale_x_continuous(expand = expansion(c(0.02, 0.02))) +
  scale_size_continuous(labels = scales::number,
                        range = c(2, 6),
                        breaks = c(10000, 100000, 300000, 500000),
                        limits = c(0, 600000),
                        name = "Población") +
  scale_color_manual(values = colores,
                     name = "Clasificación",
                     breaks = c("Urbana", "Mixta", "Rural"),
                     aesthetics = c("color", "fill")) +
  theme_classic() +
  coord_cartesian(clip = "off") +
  guides(size = guide_legend(position = "top", order = 1),
         color = guide_legend(position = "top",
                              override.aes = list(size = 5, shape = 15, alpha = .8))) +
  theme(text = element_text(family = "IBM Plex Sans"),
        axis.line = element_line(linewidth = .5),
        axis.text = element_text(color = "black"),
        legend.title = element_text(face = "bold"),
        axis.title.y = element_text(margin = margin(r = 2))) +
  labs(y = "Viviendas particulares no conectadas a la red de agua potable (%)",
       x = "Porcentaje de la red vial con kilómetros pavimentados (%)") +
  # ajustes leyenda
  theme(legend.title = element_text(hjust = 0, margin = margin(r = 2)),
        legend.text = element_text(margin = margin(l = 2)))

# grafico_b

color_gris = "grey85"

grafico_urbana <- grafico_b +
  gghighlight(clasificacion == "Urbana",
              use_direct_label = F,
              unhighlighted_params = list(color = color_gris)) +
  theme(legend.position = "none")

grafico_mixta <- grafico_b +
  gghighlight(clasificacion == "Mixta",
              use_direct_label = F,
              unhighlighted_params = list(color = color_gris)) +
  theme(legend.position = "none")

grafico_rural <- grafico_b +
  gghighlight(clasificacion == "Rural",
              use_direct_label = F, #keep_scales = T,
              unhighlighted_params = list(color = color_gris)) +
  theme(legend.position = "none")

logo <- ggplot() +
  geom_image(data = tibble(calles = 88, agua = 90),
             aes(calles, agua), size = 1, image = "logo.png") +
  theme_void()


leyenda <- grafico_b |> 
  get_legend() |>
  as_ggplot()

combinados <- grafico_urbana + grafico_mixta + grafico_rural +
  plot_layout(axes = "collect")

combinados_2 <- leyenda / combinados +
  plot_layout(heights = c(.1, 1))

triple <- combinados_2 +
  inset_element(logo,
              top = 1.21, bottom = 0.92,
              left = 0, right = 0.18)

camcorder::gg_stop_recording()

ggsave(plot = triple,
       "graficos/grafico_triple_b.png",
       width = 8,
       height = 5.5,
       dpi = 300)

ggsave(plot = triple,
       "graficos/grafico_triple_b.svg",
       width = 8,
       height = 5.5,
       dpi = 300)
