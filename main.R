library(tidyverse)
library(maps)

samples <- readr::read_tsv(file = "igsr_samples (1).tsv")

pops <- readr::read_tsv(file = "igsr_populations.tsv")

samples_ju <- readr::read_lines(file = "sample_list_ju.txt")

samples_ju[!(samples_ju %in% samples$`Sample name`)]


total <- 
  samples %>% 
  filter(`Sample name` %in% samples_ju) %>% 
  left_join(pops, by = join_by(`Population code`))

df_counts <-
  total %>% 
  group_by(`Population code`,
           `Population latitude`,
           `Population longitude`,
           `Superpopulation code.x`) %>%
  summarise(total_amostras = n(), .groups = 'drop')


world_map <- map_data("world")

ggplot() +
  # Camada 1: O desenho dos países (cinza claro)
  geom_polygon(data = world_map, 
               aes(x = long, y = lat, group = group), 
               fill = "#CFC8C9", color = "white", size = 0.1) +
  
  # Camada 2: As bolinhas (amostras)
  geom_jitter(data = df_counts, 
              aes(x = `Population longitude`, 
                  y = `Population latitude`, 
                  size = total_amostras, 
                  color = `Superpopulation code.x`), 
              alpha = 0.8, 
              width = 1.5,   # Ajuste conforme necessário
              height = 1.5) +
  
  # Ajustes de estética
  scale_size_continuous(range = c(4, 15)) + # Tamanho das bolhas
  guides(
    color = guide_legend(
      title = "Superpopulação",
      override.aes = list(size = 6), # Aumenta a bolinha colorida na legenda
      order = 1
    ),
    size = guide_legend(
      title = "Nº Amostras",
      order = 2
    )
  ) +
  theme_void() + # Remove eixos e grades para parecer um mapa limpo
  labs(
    title = "Distribuição Geográfica das Amostras",
    #subtitle = "O tamanho da bolha representa o número de amostras na região",
    size = "Nº de Amostras",
    color = "Superpopulação"
  ) +
  theme(
    #legend.position = "bottom",
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5),
    legend.position = "bottom",      # Força todas as legendas para a direita
    legend.box = "vertical",        # Empilha uma legenda sobre a outra
    legend.justification = "top",   # Alinha o topo das legendas
    legend.spacing.y = unit(0.5, "cm") # Dá um respiro entre as duas legendas
  ) +
  # Garante que o mapa não fique deformado
  coord_fixed(1.3)

ggsave(filename = "maps_samples.png",
       scale = 2,dpi = 600,bg = "white")
