#-------------------------------------------------------------------------------#
# SCRIP: PROCESSAMENTO ATRIBUTO REPRESENTATIVIDADE                              #
# Autor: Sandro Figueira Moreira         Ambiente: TESTE                        #
# Projeto: Doutorado em Saúde Pública (DASPAM)                                  #
# Laboratório: LABDATA/FMT                                                      #
# Cidade: Manaus/AM                                                             #
#-------------------------------------------------------------------------------#
#################################################################################

# Carregando Bibliotecas
if(!require(tidyverse)) install.packages("tidyverse");library(tidyverse)
if(!require(foreign)) install.packages("foreign");library(foreign)

#====>  SINAN [40.028, 151]
DB_SINAN_1_PDR <- read_csv2("temp/DB_SINAN_2_FILT.VF_RO.csv",locale = locale(encoding = "latin1")) 
# 1º Ponto de Conversão da base SINAN
casos_novos <- DB_SINAN_1_PDR

# ========================================== REPRESENTATIVIDADE ===========================================================
# 1. Criação da variável de faixa etária e extração do ano da notificação
casos_novos <- casos_novos %>%
  mutate(
    faixa_etaria = cut(VIDAD_ANO,
                       breaks = c(0, 19, 39, 59, Inf),
                       labels = c("0-19", "20-39", "40-59", "60+"),
                       right = FALSE),
    ano = year(VDTNOT)
  ) %>%
  filter(ano >= 2007, ano <= 2021)

# 2. Agrupamento por ano e faixa etária e sumarização do número de casos
dist_idade_ano <- casos_novos %>%
  group_by(ano, faixa_etaria) %>%
  summarise(n = n(), .groups = "drop")
dist_idade_ano %>% print(n=60)

# <<<<<<<<<<<<<<<<<<<<<<<Distribuição ano por sexo - grafico 01>>>>>>>>>>>>>>>>>>>>>>>>
dist_sexo_ano <- casos_novos %>%
  group_by(NU_ANO, VSEX) %>%  # Agrupar por ano e sexo
  summarise(n = n(), .groups = "drop") %>%
  group_by(NU_ANO) %>%        # Para cada ano, calcular a porcentagem
  mutate(percentual = round(n / sum(n) * 100, 1)) %>%
  ungroup()

print(dist_sexo_ano,n=30)

ggplot(dist_sexo_ano, aes(x = factor(NU_ANO), y = n, fill = VSEX)) +
  geom_bar(stat = "identity") +  # posição empilhada (padrão)
  geom_text(aes(label = n),
            position = position_stack(vjust = 0.5),  # centraliza o texto dentro da barra
            size = 3.5, color = "white") +
  labs(x = "Ano", y = "Número de casos", fill = "Sexo",
       title = "Distribuição de Casos Novos de TB por Sexo (2007 a 2021)") +
  theme_classic()

# <<<<<<<<<<<<<<<<<<<Distribuição por faixa etária (definindo categorias) - grafico 2>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
# Reordenar os níveis da faixa etária (do mais jovem para o mais velho)
dist_idade_ano$faixa_etaria <- factor(dist_idade_ano$faixa_etaria,
                                      levels = c("60+", "40-59" ,"20-39","0-19" ))

# Gráfico com barras empilhadas, agora com a ordem ajustada
ggplot(dist_idade_ano, aes(x = factor(ano), y = n, fill = faixa_etaria)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = n),
            position = position_stack(vjust = 0.5),
            size = 3.2, color = "white") +
  labs(
    title = "Distribuição dos Casos por Faixa Etária (2007–2021)",
    x = "Ano",
    y = "Número de Casos",
    fill = "Faixa Etária"
  ) +
  theme_classic() +
  theme(
    plot.title = element_text(hjust = 0.5)
  )

# <<<<<<<<<<<<<<<<<<< INCIDENCIA POR ANOS cOMPARAR WHO - grafico 3>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
# Criação da tabela de incidência com os dados convertidos para formato numérico
incidencia <- tibble(
  ANO = c(2016, 2014, 2013, 2012, 2008, 2017, 2011, 2018, 2021, 2007, 2009, 2019, 2020, 2015, 2010),
  INCIDENCIA = c('273.31', '207.19', '201.20', '175.37', '154.10',
                 '148.13', '135.09', '133.88', '132.74', '132.47',
                 '127.22', '118.63', '106.09', '102.61', '94.28')
)

# Ordenar a tabela por ANO de forma crescente e converter INCIDENCIA para numérico
incidencia <- incidencia %>%
  arrange(ANO) %>%
  mutate(INCIDENCIA = as.numeric(INCIDENCIA))

# Criar o gráfico de linha
ggplot(incidencia, aes(x = ANO, y = INCIDENCIA)) +
  geom_line(color = "blue", size = 1) +
  labs(
    title = "Incidência por Ano",
    x = "Ano",
    y = "Incidência"
  ) +
  scale_x_continuous(breaks = seq(2007, 2021, by = 1)) +
  scale_y_continuous(limits = c(0, 400)) +
  theme_classic()

#>>>>>>>>>>>>>>>> grafico Brasil vs Amazonas 
# 1. Criar o data frame com os dados
tb_data <- tibble::tibble(
  Year = c(2007, 2008, 2009, 2010, 2011, 2012, 2013, 2014, 2015, 2016, 2017, 2018, 2019, 2020, 2021), #anos
  Incidence = c(NA, NA, NA, 44.2, 44.4, 44.1, 44.3, 43.1, 42.5, 42.6, 44.4, 45.7, 45.5, 45.5, 48.5),# incidencia
  Low = c(38.0,  38.0,  38.0, 38.0, 38.1, 38.0, 38.1, 37.2, 36.8, 36.8, 38.1, 39.1, 39.0, 38.1, 40.8),# Intervalo inferior
  High = c(50.8, 50.8, 50.8,50.8, 51.1, 50.8, 51.0, 49.4, 48.7, 48.7, 51.1, 52.8, 52.6, 52.5, 55.9), # Intervalo superior
  Amazonas   = c(132.4, 154.1, 127.2, 94.2, 135.0, 175.3, 201.2, 207.1, 102.6, 273.3, 148.1, 133.8, 118.6, 106.0, 132.7)   # incidencia TB cases amazonas
)

# 2. Criar o gráfico
ggplot(tb_data, aes(x = Year)) +
  # Faixa de incerteza (intervalo mínimo e máximo)
  geom_ribbon(aes(ymin = Low, ymax = High),
              fill = "forestgreen", alpha = 0.2) +
  # Linha da incidência estimada (em verde)
  geom_line(aes(y = Incidence),
            color = "forestgreen", size = 1.2) +
  # Linha dos casos notificados (em preto tracejado)
  geom_line(aes(y = Amazonas),
            color = "blue", size = 1.2) +
  labs(
    title = "Taxa de incidencia estimada Brasil vs Amazonas",
    x = "Ano",
    y = "Casos por 100 mil hab."
  ) +
  scale_x_continuous(breaks = seq(2007, 2023, by = 1)) +
  scale_y_continuous(limits = c(0, 400)) +
  theme_classic() +
  theme(
    plot.title = element_text(hjust = 0.5)
  )

# <<<<<<<<<<<<<<<<<<< Dados do Texto >>>>>>>>>>>>>>>>>>>>>>>>>>>>>
# <<<< 01 >>>>> # porcentagem geral do grupo de 20-39 anos em comparação ao total de 40.028 casos novos
frequencia <- casos_novos %>%   filter(faixa_etaria == "20-39")
casos_novos %>% group_by(faixa_etaria) %>% summarise(n=n()) %>% print()

# Exibe o número de registros inconsitentes
cat("Número de registros droga resistene, com situação encerramento diferente de TB-DR:", nrow(frequencia), "\n")
cat("R: ", ((nrow(frequencia)*100)/40028), "%\n")


# <<<< 02 >>>>> #  porcentagem geral do sexo masculino em comparação ao total de 40.028 casos novos
frequencia <- casos_novos %>%   filter(VSEX == "M")
casos_novos %>% group_by(VSEX) %>% summarise(n=n()) %>% print()

# Exibe o número de registros inconsistentes
cat("Número de registros droga resistene, com situação encerramento diferente de TB-DR:", nrow(frequencia), "\n")
cat("R: ", ((nrow(frequencia)*100)/40028), "%\n")


