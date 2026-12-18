#-------------------------------------------------------------------------------#
# SCRIP: PROCESSAMENTO SINAN                                                    #
# Autor: Sandro Figueira Moreira         Ambiente: TESTE                        #
# Projeto: Doutorado em Saúde Pública (DASPAM)                                  #
# Laboratório: LABDATA/FMT                                                      #
# Cidade: Manaus/AM                                                             #
#-------------------------------------------------------------------------------#
#################################################################################

# Carregando Bibliotecas
if(!require(tidyverse)) install.packages("tidyverse");library(tidyverse)
if(!require(foreign)) install.packages("foreign");library(foreign)

# Carregando Funções de Padronização
source("biblioteca/10.02-Script_Func_Padron_Var-AmbTeste.R")
source("biblioteca/10.03-Script_Func_Prepa_Var-AmbTeste.R")
source("biblioteca/10.05-Script_Func_Dedup_Linkage-AmbTeste.R")

# #################### CAP I - FILTRAGEM DO BANCO SINAN #######################
# Carregando Funções de Filtragem
source("biblioteca/Artigo01_00_funcoes.R")

# SINAN  - [Registros: 48.981 Variáveis: 149]
####### PASSO 01 #######  - Carregadno o banco 
DB_SINAN_1_PDR <- read_csv("temp/DB_SINAN_2_FILT.VF_CCD.csv",locale = locale(encoding = "latin1")) 
DB_SINAN_2_FIL <- DB_SINAN_1_PDR

# # Vamos criar a variável "VAR_KEY_DB" que será uma chave/identificador único para cada registro deste banco
DB_SINAN_2_FIL <- FPRE020_DBQQ_GerarKey(DB_SINAN_2_FIL, TRUE)

# Criar a variável idade
DB_SINAN_2_FIL <- DB_SINAN_2_FIL %>%
  filter(!is.na(VDTNOT) & !is.na(VDTNASC)) %>%
  mutate(
    VDTNOT = as.Date(VDTNOT),
    VDTNASC = as.Date(VDTNASC)
  ) %>% mutate(VIDAD_ANO = floor(time_length(interval(VDTNASC, VDTNOT), "years"))) 

FANL005_SINAN_CasosTB(DB_SINAN_2_FIL, T)

#>>>>>>>>>>>>> RESULTADO GERAL: A maioria dos casos ocorreu no sexo masculino (30.195 / 48.981 (61,64%))
DB_SINAN_2_FIL %>% group_by(VSEX) %>% summarise(n=n()) %>% print()
cat("Percentagem: ", ((30195*100)/48981), "%\n")

#>>>>>>>>>>>>> RESULTADO GERAL: a média de idade foi de 38,74 anos, dp = 18,57 anos
DB_SINAN_2_FIL %>% group_by(VIDAD_ANO) %>% summarise(n=n()) %>% print(n=107)

# Criar os vetores com as idades e suas frequências
VIDAD_ANO <- c(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29,
               30, 31, 32, 33, 34, 35, 36, 37, 38, 39, 40, 41, 42, 43, 44, 45, 46, 47, 48, 49, 50, 51, 52, 53, 54, 55, 56, 57, 58, 59,
               60, 61, 62, 63, 64, 65, 66, 67, 68, 69, 70, 71, 72, 73, 74, 75, 76, 77, 78, 79, 80, 81, 82, 83, 84, 85, 86, 87, 88, 89,
               90, 91, 92, 93, 94, 95, 96, 97, 98, 99, 100, 101, 103, 104)

frequencias <- c(292, 207, 165, 128, 141, 122, 125, 102, 108, 122, 119, 136, 166, 245, 356, 490, 636, 750, 860, 1022,
                 1087, 1132, 1191, 1221, 1232, 1180, 1169, 1116, 1147, 1155,1087, 1044, 1010, 999, 1008, 935, 917, 889, 939, 923,
                 854, 795, 802, 721, 756, 752, 715, 718, 703, 634, 667, 589, 583, 672, 607, 576, 560, 545, 553, 544,
                 510, 455, 420, 410, 455, 411, 336, 332, 341, 319, 278, 286, 285, 245, 227, 255, 223, 188, 182, 184,
                 152, 149, 128, 98, 108, 94, 77, 58, 57, 46, 7, 30, 27, 14, 19, 12, 8, 6, 2, 4, 4, 2, 3, 3)

# Calcular a média ponderada
media <- weighted.mean(VIDAD_ANO, frequencias)

# Calcular o desvio padrão ponderado manualmente
desvio_padrao <- sqrt( sum(frequencias * (VIDAD_ANO - media)^2) / (sum(frequencias) - 1) )

# Exibir resultados
cat("Média:", round(media, 2), "\n")
cat("Desvio padrão:", round(desvio_padrao, 2), "\n")

#>>>>>>>>>>>>> RESULTADO GERAL: E em relação à raça/cor da pele, [38043 / 48.981 (77,66%)]
DB_SINAN_2_FIL %>% group_by(VRACA) %>% summarise(n=n()) %>% print()
cat("Percentagem: ", ((338043*100)/48981), "%\n")

#>>>>>>>>>>>>> RESULTADO GERAL: E em relação à forma, [40.488/48.981 (82.66%)]
DB_SINAN_2_FIL %>% group_by(FORMA) %>% summarise(n=n()) %>% print()
cat("Percentagem: ", ((40488*100)/48981), "%\n")

#>>>>>>>>>>>>> RESULTADO GERAL: E em relação à VESCOL, [40.488/48.981 (82.66%)]
DB_SINAN_2_FIL %>% group_by(VESCOL) %>% summarise(n=n()) %>% print()
cat("Percentagem: ", ((40488*100)/48981), "%\n")
VESCOL

# ============== VERIFICAÇÃO do percentual de casos de notificados em municipios diferentes do municipio de residencia
# municipio de residencia
sinan %>% group_by(ID_MN_RESI, VCMUN ) %>% summarise(n=n()) %>% print(n=30)
ID_MN_RESI  
# municipio de notificação
VCMUN 
ID_MUNIC_A

sinan %>% select(ID_MN_RESI, VCMUN, NU_ANO) %>% print(n=100)

# Calcular o percentual de casos notificados em municípios diferentes do de residência
percentual_municipio_diferente <- sinan %>%
  mutate(municipio_diferente = if_else(ID_MN_RESI != VCMUN, 1, 0)) %>%
  summarise(
    total_registros = n(),
    registros_diferentes = sum(municipio_diferente),
    percentual_diferentes = round((registros_diferentes / total_registros) * 100, 2)
  )

print(percentual_municipio_diferente)


# Calcular o percentual de notificações em município diferente por ano
percentual_municipio_diferente_ano <- sinan %>%
  mutate(municipio_diferente = if_else(ID_MN_RESI != VCMUN, 1, 0)) %>%
  group_by(NU_ANO) %>%
  summarise(
    total_registros = n(),
    registros_diferentes = sum(municipio_diferente),
    percentual_diferentes = round((registros_diferentes / total_registros) * 100, 2)
  ) %>%
  arrange(NU_ANO)

print(percentual_municipio_diferente_ano)


# Calcular o percentual de notificações em município diferente por município de residência
percentual_municipio_diferente_residencia <- sinan %>%
  mutate(municipio_diferente = if_else(ID_MN_RESI != VCMUN, 1, 0)) %>%
  group_by(ID_MN_RESI) %>%
  summarise(
    total_registros = n(),
    registros_diferentes = sum(municipio_diferente),
    percentual_diferentes = round((registros_diferentes / total_registros) * 100, 2)
  ) %>%
  arrange(desc(percentual_diferentes))  # Se quiser, pode mudar para arrange(ID_MN_RESI)

print(percentual_municipio_diferente_residencia, n=62)

# Calcular o percentual de notificações em município diferente por ano e por município de residência
percentual_municipio_diferente_ano_municipio <- sinan %>%
  mutate(municipio_diferente = if_else(ID_MN_RESI != VCMUN, 1, 0)) %>%
  group_by(NU_ANO, ID_MN_RESI) %>%
  summarise(
    total_registros = n(),
    registros_diferentes = sum(municipio_diferente),
    percentual_diferentes = round((registros_diferentes / total_registros) * 100, 2),
    .groups = "drop"
  ) %>%
  arrange(NU_ANO, ID_MN_RESI)

print(percentual_municipio_diferente_ano_municipio, n=62)

# Definir o filtro como uma lista de anos e municípios
filtros <- tribble(
  ~NU_ANO, ~ID_MN_RESI,
  2007, 130068,
  2007, 130115,
  2007, 130165,
  2007, 130210,
  2008, 130210,
  2008, 130400,
  2009, 130200,
  2009, 130210,
  2010, 130210,
  2010, 130220,
  2010, 130350,
  2011, 130195,
  2011, 130210,
  2012, 130200,
  2012, 130210,
  2012, 130280,
  2012, 130350,
  2013, 130165,
  2013, 130220,
  2014, 130165,
  2014, 130210,
  2014, 130220,
  2014, 130400,
  2015, 130165,
  2016, 130165,
  2017, 130014,
  2017, 130165,
  2017, 130195,
  2017, 130426,
  2019, 130165,
  2020, 130165,
  2020, 130210,
  2020, 130426,
  2021, 130165
)

# Aplicar o filtro
percentual_filtrado <- percentual_municipio_diferente_ano_municipio %>%
  inner_join(filtros, by = c("NU_ANO", "ID_MN_RESI")) %>%
  arrange(NU_ANO, ID_MN_RESI)

print(percentual_filtrado)

# Primeiro, gerar a lista de filtros como antes
filtros <- tribble(
  ~NU_ANO, ~ID_MN_RESI,
  2007, 130068,
  2007, 130115,
  2007, 130165,
  2007, 130210,
  2008, 130210,
  2008, 130400,
  2009, 130200,
  2009, 130210,
  2010, 130210,
  2010, 130220,
  2010, 130350,
  2011, 130195,
  2011, 130210,
  2012, 130200,
  2012, 130210,
  2012, 130280,
  2012, 130350,
  2013, 130165,
  2013, 130220,
  2014, 130165,
  2014, 130210,
  2014, 130220,
  2014, 130400,
  2015, 130165,
  2016, 130165,
  2017, 130014,
  2017, 130165,
  2017, 130195,
  2017, 130426,
  2019, 130165,
  2020, 130165,
  2020, 130210,
  2020, 130426,
  2021, 130165
)

# Agora filtrar os registros da base original, pegando também VCMUN
sinan_filtrado <- sinan %>%
  inner_join(filtros, by = c("NU_ANO", "ID_MN_RESI")) %>%
  select(NU_ANO, ID_MN_RESI, ID_MUNIC_A)

# Ver a tabela com VCMUN
print(sinan_filtrado, n = 100)

# Se quiser juntar com os dados de percentual:
percentual_final <- sinan_filtrado %>%
  left_join(percentual_filtrado, by = c("NU_ANO", "ID_MN_RESI")) %>%
  relocate(ID_MUNIC_A, .after = ID_MN_RESI)

print(percentual_final)
