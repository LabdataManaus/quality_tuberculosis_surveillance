#-------------------------------------------------------------------------------#
# SCRIP: REPRESENTATIVIDADE TABELA ESPACIAL                                     #
# Autor: Sandro Figueira Moreira         Ambiente: TESTE                        #
# Projeto: Doutorado em Saúde Pública (DASPAM)                                  #
# Laboratório: LABDATA/FMT                                                      #
# Cidade: Manaus/AM                                                             #
#-------------------------------------------------------------------------------#
#################################################################################

# Carregando Bibliotecas
if(!require(tidyverse)) install.packages("tidyverse");library(tidyverse)
if(!require(foreign)) install.packages("foreign");library(foreign)

# #################### 9 - Banco para fazer o Gráfico espacial #####################
#====>  SINAN [40.028, 151]
DB_SINAN_2_FIL <- read_csv2("temp/DB_SINAN_2_FILT.VF_RO.csv",locale = locale(encoding = "latin1")) 

# ------------------------------ 01 - BAIXAR E TRABALHAR OS BANCOS DE POPULAÇÃO MUNICIPIOS AMAZONAS -----------------------
# bancos de dados demograficos baixados de: https://datasus.saude.gov.br/transferencia-de-arquivos/#
# 1) carregando os banco de dados demograficos 
POP_BR_2007 <- read.dbf(file = 'biblioteca/banco_incidencia_grafico/POPTBR07.DBF', as.is = T)
POP_BR_2008 <- read.dbf(file = 'biblioteca/banco_incidencia_grafico/POPTBR08.DBF', as.is = T)
POP_BR_2009 <- read.dbf(file = 'biblioteca/banco_incidencia_grafico/POPTBR09.DBF', as.is = T)
POP_BR_2010 <- read.dbf(file = 'biblioteca/banco_incidencia_grafico/POPTBR10.DBF', as.is = T)
POP_BR_2011 <- read.dbf(file = 'biblioteca/banco_incidencia_grafico/POPTBR11.DBF', as.is = T)
POP_BR_2012 <- read.dbf(file = 'biblioteca/banco_incidencia_grafico/POPTBR12.DBF', as.is = T)
POP_BR_2013 <- read.dbf(file = 'biblioteca/banco_incidencia_grafico/POPTBR13.DBF', as.is = T)
POP_BR_2014 <- read.dbf(file = 'biblioteca/banco_incidencia_grafico/POPTBR14.DBF', as.is = T)
POP_BR_2015 <- read.dbf(file = 'biblioteca/banco_incidencia_grafico/POPTBR15.DBF', as.is = T)
POP_BR_2016 <- read.dbf(file = 'biblioteca/banco_incidencia_grafico/POPTBR16.DBF', as.is = T)
POP_BR_2017 <- read.dbf(file = 'biblioteca/banco_incidencia_grafico/POPTBR17.dbf', as.is = T)
POP_BR_2018 <- read.dbf(file = 'biblioteca/banco_incidencia_grafico/POPTBR18.dbf', as.is = T)
POP_BR_2019 <- read.dbf(file = 'biblioteca/banco_incidencia_grafico/POPTBR19.dbf', as.is = T)
POP_BR_2020 <- read.dbf(file = 'biblioteca/banco_incidencia_grafico/POPTBR20.dbf', as.is = T)
POP_BR_2021 <- read.dbf(file = 'biblioteca/banco_incidencia_grafico/POPTBR21.dbf', as.is = T)

# 2) FILTAR PARA CIDADES DO AMAZONAS
POP_AM_2007 <- POP_BR_2007 %>% filter(str_starts(MUNIC_RES, "130"))%>% mutate(ID_MN_RESI = substr(MUNIC_RES, 1, 6)) %>% select(ID_MN_RESI, ANO, POPULACAO)
POP_AM_2008 <- POP_BR_2008 %>% filter(str_starts(MUNIC_RES, "130"))%>% mutate(ID_MN_RESI = substr(MUNIC_RES, 1, 6)) %>% select(ID_MN_RESI, ANO, POPULACAO)
POP_AM_2009 <- POP_BR_2009 %>% filter(str_starts(MUNIC_RES, "130"))%>% mutate(ID_MN_RESI = substr(MUNIC_RES, 1, 6)) %>% select(ID_MN_RESI, ANO, POPULACAO)
POP_AM_2010 <- POP_BR_2010 %>% filter(str_starts(MUNIC_RES, "130"))%>% mutate(ID_MN_RESI = substr(MUNIC_RES, 1, 6)) %>% select(ID_MN_RESI, ANO, POPULACAO)
POP_AM_2011 <- POP_BR_2011 %>% filter(str_starts(MUNIC_RES, "130"))%>% mutate(ID_MN_RESI = substr(MUNIC_RES, 1, 6)) %>% select(ID_MN_RESI, ANO, POPULACAO)
POP_AM_2012 <- POP_BR_2012 %>% filter(str_starts(MUNIC_RES, "130"))%>% mutate(ID_MN_RESI = substr(MUNIC_RES, 1, 6)) %>% select(ID_MN_RESI, ANO, POPULACAO)
POP_AM_2013 <- POP_BR_2013 %>% filter(str_starts(MUNIC_RES, "130"))%>% mutate(ID_MN_RESI = substr(MUNIC_RES, 1, 6)) %>% select(ID_MN_RESI, ANO, POPULACAO)
POP_AM_2014 <- POP_BR_2014 %>% filter(str_starts(MUNIC_RES, "130"))%>% mutate(ID_MN_RESI = substr(MUNIC_RES, 1, 6)) %>% select(ID_MN_RESI, ANO, POPULACAO)
POP_AM_2015 <- POP_BR_2015 %>% filter(str_starts(MUNIC_RES, "130"))%>% mutate(ID_MN_RESI = substr(MUNIC_RES, 1, 6)) %>% select(ID_MN_RESI, ANO, POPULACAO)
POP_AM_2016 <- POP_BR_2016 %>% filter(str_starts(MUNIC_RES, "130"))%>% mutate(ID_MN_RESI = substr(MUNIC_RES, 1, 6)) %>% select(ID_MN_RESI, ANO, POPULACAO)
POP_AM_2017 <- POP_BR_2017 %>% filter(str_starts(MUNIC_RES, "130"))%>% mutate(ID_MN_RESI = substr(MUNIC_RES, 1, 6)) %>% select(ID_MN_RESI, ANO, POPULACAO)
POP_AM_2018 <- POP_BR_2018 %>% filter(str_starts(MUNIC_RES, "130"))%>% mutate(ID_MN_RESI = substr(MUNIC_RES, 1, 6)) %>% select(ID_MN_RESI, ANO, POPULACAO)
POP_AM_2019 <- POP_BR_2019 %>% filter(str_starts(MUNIC_RES, "130"))%>% mutate(ID_MN_RESI = substr(MUNIC_RES, 1, 6)) %>% select(ID_MN_RESI, ANO, POPULACAO)
POP_AM_2020 <- POP_BR_2020 %>% filter(str_starts(MUNIC_RES, "130"))%>% mutate(ID_MN_RESI = substr(MUNIC_RES, 1, 6)) %>% select(ID_MN_RESI, ANO, POPULACAO)
POP_AM_2021 <- POP_BR_2021 %>% filter(str_starts(MUNIC_RES, "130"))%>% mutate(ID_MN_RESI = substr(MUNIC_RES, 1, 6)) %>% select(ID_MN_RESI, ANO, POPULACAO)

# ------------------------------ 02 - FILTRAR BANCOS DO SINAN  -----------------------
# 1) FILTRAR POR NOVO CASO: 
DB_SINAN_INCIDENCIA_2007_2021 <- DB_SINAN_2_FIL %>% filter(VTRAT == 1)

# 2) remover NA dos municipios 
DB_SINAN_INCIDENCIA_2007_2021 <- DB_SINAN_INCIDENCIA_2007_2021 %>% filter(!is.na(ID_MN_RESI) & ID_MN_RESI != "")

# 3) remover residentes de outros estados e selecionar as variáveis municipio de residencia e ano de notificacao
DB_SINAN_INCIDENCIA_2007_2021 <- DB_SINAN_INCIDENCIA_2007_2021 %>% filter(str_starts(ID_MN_RESI, "130")) %>% select(c( "ID_MN_RESI","VDTNOT_ANO"))

# 4) separar por ano e a frequencia de novos casos por ano
DB_SINAN_INCIDENCIA_2007 <- DB_SINAN_INCIDENCIA_2007_2021 %>% filter(VDTNOT_ANO == 2007) %>%  count(ID_MN_RESI) %>% mutate(ID_MN_RESI = as.character(ID_MN_RESI))
DB_SINAN_INCIDENCIA_2008 <- DB_SINAN_INCIDENCIA_2007_2021 %>% filter(VDTNOT_ANO == 2008) %>%  count(ID_MN_RESI) %>% mutate(ID_MN_RESI = as.character(ID_MN_RESI))
DB_SINAN_INCIDENCIA_2009 <- DB_SINAN_INCIDENCIA_2007_2021 %>% filter(VDTNOT_ANO == 2009) %>%  count(ID_MN_RESI) %>% mutate(ID_MN_RESI = as.character(ID_MN_RESI))
DB_SINAN_INCIDENCIA_2010 <- DB_SINAN_INCIDENCIA_2007_2021 %>% filter(VDTNOT_ANO == 2010) %>%  count(ID_MN_RESI) %>% mutate(ID_MN_RESI = as.character(ID_MN_RESI))
DB_SINAN_INCIDENCIA_2011 <- DB_SINAN_INCIDENCIA_2007_2021 %>% filter(VDTNOT_ANO == 2011) %>%  count(ID_MN_RESI) %>% mutate(ID_MN_RESI = as.character(ID_MN_RESI))
DB_SINAN_INCIDENCIA_2012 <- DB_SINAN_INCIDENCIA_2007_2021 %>% filter(VDTNOT_ANO == 2012) %>%  count(ID_MN_RESI) %>% mutate(ID_MN_RESI = as.character(ID_MN_RESI))
DB_SINAN_INCIDENCIA_2013 <- DB_SINAN_INCIDENCIA_2007_2021 %>% filter(VDTNOT_ANO == 2013) %>%  count(ID_MN_RESI) %>% mutate(ID_MN_RESI = as.character(ID_MN_RESI))
DB_SINAN_INCIDENCIA_2014 <- DB_SINAN_INCIDENCIA_2007_2021 %>% filter(VDTNOT_ANO == 2014) %>%  count(ID_MN_RESI) %>% mutate(ID_MN_RESI = as.character(ID_MN_RESI))
DB_SINAN_INCIDENCIA_2015 <- DB_SINAN_INCIDENCIA_2007_2021 %>% filter(VDTNOT_ANO == 2015) %>%  count(ID_MN_RESI) %>% mutate(ID_MN_RESI = as.character(ID_MN_RESI))
DB_SINAN_INCIDENCIA_2016 <- DB_SINAN_INCIDENCIA_2007_2021 %>% filter(VDTNOT_ANO == 2016) %>%  count(ID_MN_RESI) %>% mutate(ID_MN_RESI = as.character(ID_MN_RESI))
DB_SINAN_INCIDENCIA_2017 <- DB_SINAN_INCIDENCIA_2007_2021 %>% filter(VDTNOT_ANO == 2017) %>%  count(ID_MN_RESI) %>% mutate(ID_MN_RESI = as.character(ID_MN_RESI))
DB_SINAN_INCIDENCIA_2018 <- DB_SINAN_INCIDENCIA_2007_2021 %>% filter(VDTNOT_ANO == 2018) %>%  count(ID_MN_RESI) %>% mutate(ID_MN_RESI = as.character(ID_MN_RESI))
DB_SINAN_INCIDENCIA_2019 <- DB_SINAN_INCIDENCIA_2007_2021 %>% filter(VDTNOT_ANO == 2019) %>%  count(ID_MN_RESI) %>% mutate(ID_MN_RESI = as.character(ID_MN_RESI))
DB_SINAN_INCIDENCIA_2020 <- DB_SINAN_INCIDENCIA_2007_2021 %>% filter(VDTNOT_ANO == 2020) %>%  count(ID_MN_RESI) %>% mutate(ID_MN_RESI = as.character(ID_MN_RESI))
DB_SINAN_INCIDENCIA_2021 <- DB_SINAN_INCIDENCIA_2007_2021 %>% filter(VDTNOT_ANO == 2021) %>%  count(ID_MN_RESI) %>% mutate(ID_MN_RESI = as.character(ID_MN_RESI))

# 5) gerando a tabela completa com os 62 municipios
total_codigos_62 <- POP_AM_2021 %>% select(ID_MN_RESI) #%>% mutate(across(everything(), as.double))

# 6) completar os municipios faltantes com zero, fazendo uso de leftjoin
DB_SINAN_INCIDENCIA_2007 <- total_codigos_62 %>% left_join(DB_SINAN_INCIDENCIA_2007, by = "ID_MN_RESI") %>%  mutate(n = ifelse(is.na(n), 0, n))
DB_SINAN_INCIDENCIA_2008 <- total_codigos_62 %>% left_join(DB_SINAN_INCIDENCIA_2008, by = "ID_MN_RESI") %>%  mutate(n = ifelse(is.na(n), 0, n))
DB_SINAN_INCIDENCIA_2009 <- total_codigos_62 %>% left_join(DB_SINAN_INCIDENCIA_2009, by = "ID_MN_RESI") %>%  mutate(n = ifelse(is.na(n), 0, n))
DB_SINAN_INCIDENCIA_2010 <- total_codigos_62 %>% left_join(DB_SINAN_INCIDENCIA_2010, by = "ID_MN_RESI") %>%  mutate(n = ifelse(is.na(n), 0, n))
DB_SINAN_INCIDENCIA_2011 <- total_codigos_62 %>% left_join(DB_SINAN_INCIDENCIA_2011, by = "ID_MN_RESI") %>%  mutate(n = ifelse(is.na(n), 0, n))
DB_SINAN_INCIDENCIA_2012 <- total_codigos_62 %>% left_join(DB_SINAN_INCIDENCIA_2012, by = "ID_MN_RESI") %>%  mutate(n = ifelse(is.na(n), 0, n))
DB_SINAN_INCIDENCIA_2013 <- total_codigos_62 %>% left_join(DB_SINAN_INCIDENCIA_2013, by = "ID_MN_RESI") %>%  mutate(n = ifelse(is.na(n), 0, n))
DB_SINAN_INCIDENCIA_2014 <- total_codigos_62 %>% left_join(DB_SINAN_INCIDENCIA_2014, by = "ID_MN_RESI") %>%  mutate(n = ifelse(is.na(n), 0, n))
DB_SINAN_INCIDENCIA_2015 <- total_codigos_62 %>% left_join(DB_SINAN_INCIDENCIA_2015, by = "ID_MN_RESI") %>%  mutate(n = ifelse(is.na(n), 0, n))
DB_SINAN_INCIDENCIA_2016 <- total_codigos_62 %>% left_join(DB_SINAN_INCIDENCIA_2016, by = "ID_MN_RESI") %>%  mutate(n = ifelse(is.na(n), 0, n))
DB_SINAN_INCIDENCIA_2017 <- total_codigos_62 %>% left_join(DB_SINAN_INCIDENCIA_2017, by = "ID_MN_RESI") %>%  mutate(n = ifelse(is.na(n), 0, n))
DB_SINAN_INCIDENCIA_2018 <- total_codigos_62 %>% left_join(DB_SINAN_INCIDENCIA_2018, by = "ID_MN_RESI") %>%  mutate(n = ifelse(is.na(n), 0, n))
DB_SINAN_INCIDENCIA_2019 <- total_codigos_62 %>% left_join(DB_SINAN_INCIDENCIA_2019, by = "ID_MN_RESI") %>%  mutate(n = ifelse(is.na(n), 0, n))
DB_SINAN_INCIDENCIA_2020 <- total_codigos_62 %>% left_join(DB_SINAN_INCIDENCIA_2020, by = "ID_MN_RESI") %>%  mutate(n = ifelse(is.na(n), 0, n))
DB_SINAN_INCIDENCIA_2021 <- total_codigos_62 %>% left_join(DB_SINAN_INCIDENCIA_2021, by = "ID_MN_RESI") %>%  mutate(n = ifelse(is.na(n), 0, n))

# 7) unir os banco para gerar a tabela municipios, anos, população n. Fazendo uso de leftjoin
DB_SINAN_INCIDENCIA_2007 <- POP_AM_2007 %>% left_join(DB_SINAN_INCIDENCIA_2007, by = "ID_MN_RESI") 
DB_SINAN_INCIDENCIA_2008 <- POP_AM_2008 %>% left_join(DB_SINAN_INCIDENCIA_2008, by = "ID_MN_RESI") 
DB_SINAN_INCIDENCIA_2009 <- POP_AM_2009 %>% left_join(DB_SINAN_INCIDENCIA_2009, by = "ID_MN_RESI") 
DB_SINAN_INCIDENCIA_2010 <- POP_AM_2010 %>% left_join(DB_SINAN_INCIDENCIA_2010, by = "ID_MN_RESI") 
DB_SINAN_INCIDENCIA_2011 <- POP_AM_2011 %>% left_join(DB_SINAN_INCIDENCIA_2011, by = "ID_MN_RESI") 
DB_SINAN_INCIDENCIA_2012 <- POP_AM_2012 %>% left_join(DB_SINAN_INCIDENCIA_2012, by = "ID_MN_RESI") 
DB_SINAN_INCIDENCIA_2013 <- POP_AM_2013 %>% left_join(DB_SINAN_INCIDENCIA_2013, by = "ID_MN_RESI") 
DB_SINAN_INCIDENCIA_2014 <- POP_AM_2014 %>% left_join(DB_SINAN_INCIDENCIA_2014, by = "ID_MN_RESI") 
DB_SINAN_INCIDENCIA_2015 <- POP_AM_2015 %>% left_join(DB_SINAN_INCIDENCIA_2015, by = "ID_MN_RESI") 
DB_SINAN_INCIDENCIA_2016 <- POP_AM_2016 %>% left_join(DB_SINAN_INCIDENCIA_2016, by = "ID_MN_RESI") 
DB_SINAN_INCIDENCIA_2017 <- POP_AM_2017 %>% left_join(DB_SINAN_INCIDENCIA_2017, by = "ID_MN_RESI") 
DB_SINAN_INCIDENCIA_2018 <- POP_AM_2018 %>% left_join(DB_SINAN_INCIDENCIA_2018, by = "ID_MN_RESI") 
DB_SINAN_INCIDENCIA_2019 <- POP_AM_2019 %>% left_join(DB_SINAN_INCIDENCIA_2019, by = "ID_MN_RESI") 
DB_SINAN_INCIDENCIA_2020 <- POP_AM_2020 %>% left_join(DB_SINAN_INCIDENCIA_2020, by = "ID_MN_RESI") 
DB_SINAN_INCIDENCIA_2021 <- POP_AM_2021 %>% left_join(DB_SINAN_INCIDENCIA_2021, by = "ID_MN_RESI") 

# 8) criando a variável incidencia e cria a variavel ID "...1". E ordenar e converter tipos para double:
DB_SINAN_INCIDENCIA_2007<- DB_SINAN_INCIDENCIA_2007 %>% mutate(incidencia = (n / POPULACAO) * 100000) %>%  mutate("...1" := row_number()) %>% relocate(`...1`, .before = 1) %>% rename(COD_MUN = ID_MN_RESI, POP = POPULACAO, registro = n) %>% mutate(across(everything(), as.double))
DB_SINAN_INCIDENCIA_2008<- DB_SINAN_INCIDENCIA_2008 %>% mutate(incidencia = (n / POPULACAO) * 100000) %>%  mutate("...1" := row_number()) %>% relocate(`...1`, .before = 1) %>% rename(COD_MUN = ID_MN_RESI, POP = POPULACAO, registro = n) %>% mutate(across(everything(), as.double))
DB_SINAN_INCIDENCIA_2009<- DB_SINAN_INCIDENCIA_2009 %>% mutate(incidencia = (n / POPULACAO) * 100000) %>%  mutate("...1" := row_number()) %>% relocate(`...1`, .before = 1) %>% rename(COD_MUN = ID_MN_RESI, POP = POPULACAO, registro = n) %>% mutate(across(everything(), as.double))
DB_SINAN_INCIDENCIA_2010<- DB_SINAN_INCIDENCIA_2010 %>% mutate(incidencia = (n / POPULACAO) * 100000) %>%  mutate("...1" := row_number()) %>% relocate(`...1`, .before = 1) %>% rename(COD_MUN = ID_MN_RESI, POP = POPULACAO, registro = n) %>% mutate(across(everything(), as.double))
DB_SINAN_INCIDENCIA_2011<- DB_SINAN_INCIDENCIA_2011 %>% mutate(incidencia = (n / POPULACAO) * 100000) %>%  mutate("...1" := row_number()) %>% relocate(`...1`, .before = 1) %>% rename(COD_MUN = ID_MN_RESI, POP = POPULACAO, registro = n) %>% mutate(across(everything(), as.double))
DB_SINAN_INCIDENCIA_2012<- DB_SINAN_INCIDENCIA_2012 %>% mutate(incidencia = (n / POPULACAO) * 100000) %>%  mutate("...1" := row_number()) %>% relocate(`...1`, .before = 1) %>% rename(COD_MUN = ID_MN_RESI, POP = POPULACAO, registro = n) %>% mutate(across(everything(), as.double))
DB_SINAN_INCIDENCIA_2013<- DB_SINAN_INCIDENCIA_2013 %>% mutate(incidencia = (n / POPULACAO) * 100000) %>%  mutate("...1" := row_number()) %>% relocate(`...1`, .before = 1) %>% rename(COD_MUN = ID_MN_RESI, POP = POPULACAO, registro = n) %>% mutate(across(everything(), as.double))
DB_SINAN_INCIDENCIA_2014<- DB_SINAN_INCIDENCIA_2014 %>% mutate(incidencia = (n / POPULACAO) * 100000) %>%  mutate("...1" := row_number()) %>% relocate(`...1`, .before = 1) %>% rename(COD_MUN = ID_MN_RESI, POP = POPULACAO, registro = n) %>% mutate(across(everything(), as.double))
DB_SINAN_INCIDENCIA_2015<- DB_SINAN_INCIDENCIA_2015 %>% mutate(incidencia = (n / POPULACAO) * 100000) %>%  mutate("...1" := row_number()) %>% relocate(`...1`, .before = 1) %>% rename(COD_MUN = ID_MN_RESI, POP = POPULACAO, registro = n) %>% mutate(across(everything(), as.double))
DB_SINAN_INCIDENCIA_2016<- DB_SINAN_INCIDENCIA_2016 %>% mutate(incidencia = (n / POPULACAO) * 100000) %>%  mutate("...1" := row_number()) %>% relocate(`...1`, .before = 1) %>% rename(COD_MUN = ID_MN_RESI, POP = POPULACAO, registro = n) %>% mutate(across(everything(), as.double))
DB_SINAN_INCIDENCIA_2017<- DB_SINAN_INCIDENCIA_2017 %>% mutate(incidencia = (n / POPULACAO) * 100000) %>%  mutate("...1" := row_number()) %>% relocate(`...1`, .before = 1) %>% rename(COD_MUN = ID_MN_RESI, POP = POPULACAO, registro = n) %>% mutate(across(everything(), as.double))
DB_SINAN_INCIDENCIA_2018<- DB_SINAN_INCIDENCIA_2018 %>% mutate(incidencia = (n / POPULACAO) * 100000) %>%  mutate("...1" := row_number()) %>% relocate(`...1`, .before = 1) %>% rename(COD_MUN = ID_MN_RESI, POP = POPULACAO, registro = n) %>% mutate(across(everything(), as.double))
DB_SINAN_INCIDENCIA_2019<- DB_SINAN_INCIDENCIA_2019 %>% mutate(incidencia = (n / POPULACAO) * 100000) %>%  mutate("...1" := row_number()) %>% relocate(`...1`, .before = 1) %>% rename(COD_MUN = ID_MN_RESI, POP = POPULACAO, registro = n) %>% mutate(across(everything(), as.double))
DB_SINAN_INCIDENCIA_2020<- DB_SINAN_INCIDENCIA_2020 %>% mutate(incidencia = (n / POPULACAO) * 100000) %>%  mutate("...1" := row_number()) %>% relocate(`...1`, .before = 1) %>% rename(COD_MUN = ID_MN_RESI, POP = POPULACAO, registro = n) %>% mutate(across(everything(), as.double))
DB_SINAN_INCIDENCIA_2021<- DB_SINAN_INCIDENCIA_2021 %>% mutate(incidencia = (n / POPULACAO) * 100000) %>%  mutate("...1" := row_number()) %>% relocate(`...1`, .before = 1) %>% rename(COD_MUN = ID_MN_RESI, POP = POPULACAO, registro = n) %>% mutate(across(everything(), as.double))

# 9) Escrever em csv.
write.csv(DB_SINAN_INCIDENCIA_2007,'temp/san_2007.incidencia.csv',row.names=FALSE)
write.csv(DB_SINAN_INCIDENCIA_2008,'temp/san_2008.incidencia.csv',row.names=FALSE)
write.csv(DB_SINAN_INCIDENCIA_2009,'temp/san_2009.incidencia.csv',row.names=FALSE)
write.csv(DB_SINAN_INCIDENCIA_2010,'temp/san_2010.incidencia.csv',row.names=FALSE)
write.csv(DB_SINAN_INCIDENCIA_2011,'temp/san_2011.incidencia.csv',row.names=FALSE)
write.csv(DB_SINAN_INCIDENCIA_2012,'temp/san_2012.incidencia.csv',row.names=FALSE)
write.csv(DB_SINAN_INCIDENCIA_2013,'temp/san_2013.incidencia.csv',row.names=FALSE)
write.csv(DB_SINAN_INCIDENCIA_2014,'temp/san_2014.incidencia.csv',row.names=FALSE)
write.csv(DB_SINAN_INCIDENCIA_2015,'temp/san_2015.incidencia.csv',row.names=FALSE)
write.csv(DB_SINAN_INCIDENCIA_2016,'temp/san_2016.incidencia.csv',row.names=FALSE)
write.csv(DB_SINAN_INCIDENCIA_2017,'temp/san_2017.incidencia.csv',row.names=FALSE)
write.csv(DB_SINAN_INCIDENCIA_2018,'temp/san_2018.incidencia.csv',row.names=FALSE)
write.csv(DB_SINAN_INCIDENCIA_2019,'temp/san_2019.incidencia.csv',row.names=FALSE)
write.csv(DB_SINAN_INCIDENCIA_2020,'temp/san_2020.incidencia.csv',row.names=FALSE)
write.csv(DB_SINAN_INCIDENCIA_2021,'temp/san_2021.incidencia.csv',row.names=FALSE)


# 10) unindo todos os bancos 
DB_SINAN_INCID_VF2007_2021 <- bind_rows(DB_SINAN_INCIDENCIA_2007, DB_SINAN_INCIDENCIA_2008, DB_SINAN_INCIDENCIA_2009, DB_SINAN_INCIDENCIA_2010,
                      DB_SINAN_INCIDENCIA_2011, DB_SINAN_INCIDENCIA_2012, DB_SINAN_INCIDENCIA_2013, DB_SINAN_INCIDENCIA_2014,
                      DB_SINAN_INCIDENCIA_2015, DB_SINAN_INCIDENCIA_2016, DB_SINAN_INCIDENCIA_2017, DB_SINAN_INCIDENCIA_2018,
                      DB_SINAN_INCIDENCIA_2019, DB_SINAN_INCIDENCIA_2020, DB_SINAN_INCIDENCIA_2021)

write.csv(DB_SINAN_INCID_VF2007_2021,'temp/san_2007-2021.incidencia.csv',row.names=FALSE)

# carregar o banco de municipios am
mun_am <- read_csv("biblioteca/municipios_am.csv",locale = locale(encoding = "latin1")) 
mun_am <- mun_am %>% rename(COD_MUN = VCMUN)

# UNINDO OS BANCOS
DB_SINAN_INCID_VF2_2007_2021 <- DB_SINAN_INCID_VF2007_2021 %>% left_join(mun_am, by = "COD_MUN") 

# PEGANDO APENAS OS MUNICIPIOS EM BRANCO
DB_SINAN_INCID_VF2007_2021_BRANCOS <- DB_SINAN_INCID_VF2_2007_2021 %>% filter(registro == 0) 

DB_SINAN_INCID_VF2007_2021_BRANCOS %>% group_by(municipios) %>% summarise(n=n()) %>% view()

view(DB_SINAN_INCID_VF2007_2021_BRANCOS)

DB_SINAN_INCID_VF2007_2021_BRANCOS %>% group_by(ANO) %>% summarise(n=n()) %>% view()

