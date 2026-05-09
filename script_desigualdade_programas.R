library(tidyverse)
library(sidrar)

# Fonte plot
sysfonts::font_add_google("Roboto", "Roboto", bold.wt = 900, regular.wt = 300)
sysfonts::font_add_google("Roboto", "Roboto Bold", regular.wt = 900)
sysfonts::font_add_google("Roboto", "Roboto Bold Medio", regular.wt = 400)
showtext::showtext_auto()

# Define questões estéticas
tema <- theme_minimal(base_size = 11) +
  theme(
    plot.title.position = "plot",
    plot.title = element_text(face = "bold", family = "Roboto", size = 22, hjust = 0.5),
    plot.subtitle = element_text(family = "Roboto", size = 17, hjust = 0.5, 
                                 lineheight = 0.75),
    legend.position = "top",
    strip.text = element_text(face = "bold", family = "Roboto", size = 16,
                              vjust = 0, lineheight = 0.65),
    axis.text.y = element_text(family = "Roboto", size = 14, color = "black"),
    axis.text.x = element_text(family = "Roboto", size = 14, color = "black",
                               angle = 90, hjust = 1, vjust = 0.5),
    axis.title = element_blank(),
    plot.caption = element_text(family = "Roboto", size = 14),
    legend.text = element_text(family = "Roboto", size = 15),
    panel.grid.minor = element_blank()
  )

# Importa dados
bd_domicilios_programa <- sidrar::get_sidra(api = "/t/7457/n1/all/n2/all/v/9784/p/all/c1035/82225/d/v9784%201") %>% 
  select(ano = Ano, valor = Valor, regiao = "Brasil e Grande Região") %>% 
  mutate(variavel = "prop_domicilios") %>% 
  mutate(ano = as.numeric(ano))

bd_dist_renda <- sidrar::get_sidra(api = "/t/7527/n1/all/v/10826/p/all/c1019/49246,49247,49248,49249,49250,49251,49252,49253,49254,49256,49257,49258/d/v10826%201") %>%
  select(ano = Ano, valor = Valor, percentil = last_col()) %>% 
  mutate(ano = as.numeric(ano))

bd_dist_renda_agr <- bd_dist_renda %>% 
  mutate(percentil = case_when(
    percentil %in% c("Até o P10", 
                     "Maior que o P10 até o P20",
                     "Maior que o P20 até o P30",
                     "Maior que o P30 até o P40",
                     "Maior que o P40 até o P50") ~ "50% mais pobre",
    percentil %in% c("Maior que o P50 até o P60", 
                     "Maior que o P60 até o P70",
                     "Maior que o P70 até o P80", 
                     "Maior que o P80 até o P90") ~ "40% do meio",
    percentil %in% c("Maior que o P90 até o P95", 
                     "Maior que o P95 até o P99", 
                     "Maior que o P99") ~ "10% mais rico"
  )) %>% 
  group_by(ano, percentil) %>% 
  summarise(valor = sum(valor)) %>% 
  mutate(percentil = factor(percentil,
                            levels = rev(c("50% mais pobre",
                                           "40% do meio",
                                           "10% mais rico")))) %>% 
  ungroup()

bd_gini_regional <- sidrar::get_sidra(api = "/t/7435/n2/all/v/10681/p/all/d/v10681%203") %>% 
  select(ano = Ano, valor = Valor, regiao = "Grande Região") %>% 
  mutate(variavel = "gini_regional") %>% 
  mutate(ano = as.numeric(ano))

# Plot - Distribuição de renda
ggplot(bd_dist_renda_agr) +
  aes(x = ano, y = valor, group = percentil, fill = percentil) +
  geom_col() +
  scale_fill_manual(
    values = c("50% mais pobre" = "firebrick3",
               "40% do meio" = "forestgreen",
               "10% mais rico" = "darkblue")
  ) +
  scale_x_continuous(
    breaks = seq(2012, 2025, 1)
  ) +
  geom_text(aes(label = paste0(valor, "%")),
            position = position_stack(vjust = 0.5),
            family = "Roboto Bold", size = 5, 
            color = "white", show.legend = FALSE) +
  labs(
    title = "Distribuição da renda no Brasil",
    subtitle = "Rendimento mensal real domiciliar per capita",
    caption = "\nFonte: Pesquisa Nacional por Amostra de Domicílios (IBGE)\nFeito por: Artur Vidaurre de Almeida"
  ) +
  tema +
  theme(
    legend.position = "top",
    axis.text.y = element_blank(),
    legend.title = element_blank(),
    axis.text.x = element_text(family = "Roboto", size = 14, 
                               color = "black", angle = 0, hjust = 0.5)
  )

ggsave(here::here("outputs/plot_distribuicao_renda_barras.png"),
       last_plot(), width = 8, height = 5, dpi = 150)

ggplot(bd_dist_renda_agr) +
  aes(x = ano, y = valor, group = percentil, color = percentil) +
  geom_line(size = 1.2) +
  scale_color_manual(
    values = c("50% mais pobre" = "firebrick3",
               "40% do meio" = "forestgreen",
               "10% mais rico" = "darkblue")
  ) +
  geom_text(data = bd_dist_renda_agr %>% filter(ano == max(ano)),
            aes(label = paste0(valor, "%"),
                x = max(bd_dist_renda_agr$ano) + 0.5,
                y = valor), family = "Roboto Bold", size = 5,
            show.legend = FALSE) +
  labs(
    title = "Distribuição da renda no Brasil",
    subtitle = "Rendimento mensal real domiciliar per capita",
    caption = "\nFonte: Pesquisa Nacional por Amostra de Domicílios (IBGE)\nFeito por: Artur Vidaurre de Almeida"
  ) +
  tema +
  scale_y_continuous(
    limits = c(0, 45),
    breaks = seq(0, 100, 5),
    labels = function(x) {paste0(x, "%")}
  ) +
  scale_x_continuous(
    limits = c(2012, 2025.8),
    breaks = seq(2012, 2025, 1)
  ) +
  theme(
    legend.position = "top",
    # axis.text.y = element_blank(),
    legend.title = element_blank(),
    axis.text.x = element_text(family = "Roboto", size = 14, 
                               color = "black", angle = 0, hjust = 0.5)
  )

ggsave(here::here("outputs/plot_distribuicao_renda_linhas.png"),
       last_plot(), width = 8, height = 5, dpi = 150)

bd_dist_renda_1pct <- bd_dist_renda %>% 
  filter(percentil == "Maior que o P99") 
  
ggplot(bd_dist_renda_1pct) +
  aes(x = ano, y = valor) +
  geom_point(color = "darkblue", size = 1.5) +
  geom_line(aes(group = 1), color = "darkblue", size = 0.8) +
  geom_text(aes(label = paste0(valor, "%")),
            vjust = -0.8, size = 6, family = "Roboto Bold Medio", color = "black") +
  scale_y_continuous(breaks = seq(0,100,3),
                     limits = c(0,
                                max(bd_dist_renda_1pct$valor + 2)),
                     labels = function(x) {paste0(x, "%")}) +
  scale_x_continuous(breaks = seq(2000,3000,1)) +
  labs(
    title = "Concentração de renda do 1% mais rico",
    subtitle = "Rendimento mensal real domiciliar per capita",
    caption = "\nFonte: Pesquisa Nacional por Amostra de Domicílios (IBGE)\nFeito por: Artur Vidaurre de Almeida"
  ) +
  tema 

ggsave(here::here("outputs/plot_concentracao_1pct_linhas.png"),
       last_plot(), width = 8, height = 5, dpi = 150)

# Plot - Gini Regional
ggplot(bd_gini_regional) +
  aes(x = ano, y = valor, group = regiao, color = regiao) +
  geom_line(size = 1.2) +
  scale_color_manual(
    values = c("Centro-Oeste" = "purple",
               "Nordeste" = "firebrick3",
               "Sudeste" = "forestgreen",
               "Norte" = "yellow4",
               "Sul" = "darkblue")
  ) +
  scale_x_continuous(
    breaks = seq(2012, 2025, 1),
    limits = c(2012, 2026)
  ) +
  scale_y_continuous(
    breaks = seq(0, 1, 0.02)
  ) +
  geom_text(data = bd_gini_regional %>% filter(ano == max(ano)),
            aes(label = regiao,
                x = max(bd_dist_renda_agr$ano) + 0.1,
                y = valor), family = "Roboto Bold", size = 5, hjust = 0,
            show.legend = FALSE) +
  labs(
    title = "Desigualdade de renda pelas regiões do Brasil",
    subtitle = "Índice de Gini regional",
    caption = "\nFonte: Pesquisa Nacional por Amostra de Domicílios (IBGE)\nFeito por: Artur Vidaurre de Almeida",
    y = "Índice de Gini\n"
  ) +
  tema +
  theme(
    legend.position = "none",
    axis.title.y = element_text(size = 16, family = "Roboto"),
    legend.title = element_blank(),
    axis.text.x = element_text(family = "Roboto", size = 14, 
                               color = "black", angle = 0, hjust = 0.5)
  )

ggsave(here::here("outputs/plot_gini_regional.png"),
       last_plot(), width = 8.5, height = 5.5, dpi = 150)

# Plot - Domicílios com Programa Social
bd_domicilios_programa %>% 
  filter(regiao == "Brasil") %>% 
  ggplot() +
  aes(x = ano, y = valor) +
  geom_point(color = "darkblue", size = 1.5) +
  geom_line(aes(group = 1), color = "darkblue", size = 0.8) +
  geom_text(data = bd_domicilios_programa %>% 
              filter(regiao == "Brasil" & !ano %in% c(2019, 2021, 2022)), 
            aes(label = paste0(valor, "%")),
            vjust = -0.8, size = 6, family = "Roboto Bold Medio", color = "black") +
  geom_text(data = bd_domicilios_programa %>% 
              filter(regiao == "Brasil" & ano %in% c(2019)), 
            aes(label = paste0(valor, "%")),
            vjust = -0.8, hjust = 0.85, 
            size = 6, family = "Roboto Bold Medio", color = "black") +
  geom_text(data = bd_domicilios_programa %>% 
              filter(regiao == "Brasil" & ano %in% c(2021)), 
            aes(label = paste0(valor, "%")),
            vjust = -0.8, hjust = 0.2, 
            size = 6, family = "Roboto Bold Medio", color = "black") +
  geom_text(data = bd_domicilios_programa %>% 
              filter(regiao == "Brasil" & ano %in% c(2022)), 
            aes(label = paste0(valor, "%")),
            vjust = -1, hjust = 0.3, 
            size = 6, family = "Roboto Bold Medio", color = "black") +
  scale_y_continuous(breaks = seq(0,100,5),
                     limits = c(0, 35),
                     labels = function(x) {paste0(x, "%")}) +
  scale_x_continuous(breaks = seq(2000,3000,1)) +
  labs(
    title = "Proporção de domicílios que recebem Programa Social no Brasil",
    subtitle = "Bolsa Família, BPC ou outros programas",
    caption = "\nFonte: Pesquisa Nacional por Amostra de Domicílios (IBGE)\nFeito por: Artur Vidaurre de Almeida"
  ) +
  tema 

ggsave(here::here("outputs/plot_proporcao_domicilios_programa_brasil.png"),
       last_plot(), width = 8, height = 5, dpi = 150)

bd_domicilios_programa %>% 
  filter(regiao != "Brasil") %>% 
  ggplot() +
  aes(x = ano, y = valor, group = regiao, color = regiao) +
  geom_line(size = 1.2) +
  scale_color_manual(
    values = c("Centro-Oeste" = "purple",
               "Nordeste" = "firebrick3",
               "Sudeste" = "forestgreen",
               "Norte" = "yellow4",
               "Sul" = "darkblue")
  ) +
  geom_text(data = bd_domicilios_programa %>% filter(ano == max(ano) & regiao != "Brasil"),
            aes(label = paste0(valor, "%"),
                x = max(bd_domicilios_programa$ano) + 1,
                y = valor + 2), family = "Roboto Bold", size = 5,
            show.legend = FALSE) +
  scale_y_continuous(breaks = seq(0,100,10),
                     limits = c(0, 50),
                     labels = function(x) {paste0(x, "%")}) +
  scale_x_continuous(breaks = seq(2000,2025,1),
                     limits = c(2012, 2027)) +
  labs(
    title = "Proporção de domicílios que recebem Programa Social - Regional",
    subtitle = "Bolsa Família, BPC ou outros programas",
    caption = "\nFonte: Pesquisa Nacional por Amostra de Domicílios (IBGE)\nFeito por: Artur Vidaurre de Almeida"
  ) +
  facet_wrap(~factor(regiao,
                     levels = c("Nordeste",
                                "Norte",
                                "Centro-Oeste",
                                "Sudeste",
                                "Sul")), nrow = 1) +
  tema +
  theme(
    legend.position = "none",
    axis.text.x = element_text(family = "Roboto", size = 13, color = "black",
                               angle = 90, hjust = 1, vjust = 0.5),
    
  )

ggsave(here::here("outputs/plot_proporcao_domicilios_programa_regional.png"),
       last_plot(), width = 9.5, height = 5, dpi = 150)
