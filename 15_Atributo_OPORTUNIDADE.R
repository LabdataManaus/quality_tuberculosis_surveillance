#-------------------------------------------------------------------------------#
# SCRIP: PROCESSAMENTO ATRIBUTO OPORTUNIDADE                                    #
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
df <- DB_SINAN_1_PDR

# #################### CAP I - PADRONIZACAO DO BANCO SINAN #####################
# df %>%  names()  %>% sort()
df <- df %>%   filter(!is.na(VDTNOT) | VDTNOT != "")
df <- df %>%   filter(!is.na(VDTDIAG) | VDTDIAG != "")
df <- df %>%   filter(!is.na(VDTINI_TR) | VDTINI_TR != "")
df <- df %>%   filter(!is.na(VDTENC) | VDTENC != "")
# Converter as colunas de datas para o formato Date
df <- df %>%
  mutate(
    data_notificacao = VDTNOT,              # VDTNOT
    data_diagnostico = VDTDIAG,              # VDTNOT
    data_inicio_tratamento = VDTINI_TR,  # VDTINI_TR
    data_encerramento = VDTENC           # VDTENC
  ) %>% filter(VTRAT == 1 )

# Calcular o intervalo (em dias) entre data de inicio dos sintomas e data da notificaçãoo
dfv1 <- df %>% mutate(intervalo_notificacao_tratamento = as.numeric(difftime(data_inicio_tratamento, data_notificacao, units = "days")))

#>>>>>>>>>>>>>>>> b) Tratamento Oportuno: intervalo entre data de diganostico e data de inicio de tratamento
# calcular o intervalo
dfv1 <- dfv1 %>% mutate(intervalo_tratamento_oportuno = as.numeric(difftime(data_diagnostico, data_inicio_tratamento, units = "days")))
# calcular o tratamento oportuno
tratamento_oportuno <- dfv1 %>% filter(intervalo_tratamento_oportuno >= 0 & intervalo_tratamento_oportuno <= 30) %>%
  summarise(percentual = (n() / nrow(dfv1)) * 100)
dfv1 <- dfv1 %>% mutate(tratamento_oportuno = (intervalo_tratamento_oportuno >= 0 & intervalo_tratamento_oportuno <= 30))
# print(notificacao_oportuna)
cat("\nPercentual de Tratamento Oportuno:\n")
print(tratamento_oportuno)

# filtrando os bancos df(tratamento oportuno)
contagens_ano_trat_opt <- dfv1 %>%
  # filtra apenas os casos em que encerramento aconteceu no prazo
  filter(tratamento_oportuno == TRUE) %>%  
  # conta quantos registros em cada ano
  count(NU_ANO, name = "n") %>%           
  # renomeia coluna para facilitar leitura
  rename(ano = NU_ANO) 

# criando o banco com total de casos por ano
dist_casos_ano_N <- df %>%  group_by(NU_ANO) %>%  
  summarise(N = n(), .groups = "drop") %>% rename(ano = NU_ANO)
# unindo os dois bancos:dist_casos_ano_N e contagens_ano
contagens_ano_trat_opt_joined <- dist_casos_ano_N %>%
  left_join(contagens_ano_trat_opt, by = "ano")
porcentagem_ano_trat_oportuno <- contagens_ano_trat_opt_joined %>% mutate(percentual = as.character((n*100)/N))
porcentagem_ano_trat_oportuno <- porcentagem_ano_trat_oportuno %>%
  mutate(
    percentual = paste0( substr(percentual, 1, 4), "%" )
  )

# Gerar o gráfico com barras agrupadas por ano e sexo
ggplot(porcentagem_ano_trat_oportuno, aes(x = factor(ano), y = percentual)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
  # Adiciona os rótulos com o valor de n no topo de cada barra
  geom_text(aes(label = percentual),
            position = position_dodge(width = 0.9),
            vjust = -0.5, size = 3.5) +
  labs(x = "Ano", y = "tratamento oportuno", fill = "tratamento oportuno",
       title = "Distribuição de tratamento oportuno de TB por ano 2007-2021") +
  theme_classic()

porcentagem_ano_trat_oportuno 
porcentagem_ano_trat_oportuno %>% select(percentual) %>% print()

#>>>>>>>>>>>>>>> c) Encerramento Oportuno: intervalo entre iniciio do tratamento e encerramento
# Filtrar casos diagnosticados no período de 2007 a 2020.
dfv2 <- df %>%  filter(year(data_notificacao) >= 2007, year(data_notificacao) <= 2020) %>%
  mutate(intervalo_encerramento_oportuno = as.numeric(difftime(data_encerramento, data_inicio_tratamento, units = "days")))

# Considerando 12 meses aproximadamente 365 dias, calcular o percentual de encerramento oportuno
encerramento_oportuno <- dfv2 %>% filter(intervalo_encerramento_oportuno <= 365) %>%  summarise(percentual = (n() / nrow(dfv2)) * 100)
dfv2 <- dfv2 %>% mutate(encerramento_oportuno = (intervalo_encerramento_oportuno <= 365))

# Exibir os resultados
cat("\nPercentual de Encerramento Oportuno:\n")
print(encerramento_oportuno)

# filtrando os bancos  e df2(encerramento oportuno)
DB_ENCERRAMENTO_OPORTUNO <- df2 %>% filter(encerramento_oportuno == TRUE)

# CRIAÇÃO DO GRÁFICO
contagens_ano_enc_opt <- DB_ENCERRAMENTO_OPORTUNO %>%
  # filtra apenas os casos em que encerramento aconteceu no prazo
  filter(encerramento_oportuno == TRUE) %>%  
  # conta quantos registros em cada ano
  count(NU_ANO, name = "n") %>%           
  # renomeia coluna para facilitar leitura
  rename(ano = NU_ANO)                    

# criando o banco com total de casos por ano
dist_casos_ano_N <- df %>% filter(NU_ANO < 2021) %>% 
  group_by(NU_ANO) %>%  # Agrupar por ano e sexo
  summarise(N = n(), .groups = "drop") %>% rename(ano = NU_ANO)

# unindo os dois bancos:dist_casos_ano_N e contagens_ano
contagens_ano_enc_opt_joined <- dist_casos_ano_N %>%
  left_join(contagens_ano_enc_opt, by = "ano")

porcentagem_ano_enc_oportuno <- contagens_ano_enc_opt_joined %>% mutate(percentual = as.character((n*100)/N))
porcentagem_ano_enc_oportuno <- porcentagem_ano_enc_oportuno %>%
  mutate(
    percentual = paste0( substr(percentual, 1, 4), "%" )
  )

# Gerar o gráfico com barras agrupadas por ano e sexo
ggplot(porcentagem_ano_enc_oportuno, aes(x = factor(ano), y = percentual)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
  # Adiciona os rótulos com o valor de n no topo de cada barra
  geom_text(aes(label = percentual),
            position = position_dodge(width = 0.9),
            vjust = -0.5, size = 3.5) +
  labs(x = "Ano", y = "encerramento oportuno", fill = "encerraemnto oportuno",
       title = "Distribuição de encerramento oportuno de TB por ano 2007-2021") +
  theme_classic()

porcentagem_ano_enc_oportuno 
porcentagem_ano_enc_oportuno %>% select(percentual) %>% print()
