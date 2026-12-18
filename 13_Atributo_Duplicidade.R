#-------------------------------------------------------------------------------#
# SCRIP: PROCESSAMENTO ATRIBUTO DUPLICIDADE                                     #
# Autor: Sandro Figueira Moreira         Ambiente: TESTE                        #
# Projeto: Doutorado em Saúde Pública (DASPAM)                                  #
# Laboratório: LABDATA/FMT                                                      #
# Cidade: Manaus/AM                                                             #
#-------------------------------------------------------------------------------#
#################################################################################


# Carregando Bibliotecas
if(!require(tidyverse)) install.packages("tidyverse");library(tidyverse)
if(!require(foreign)) install.packages("foreign");library(foreign)
if(!require(RecordLinkage)) install.packages("RecordLinkage");library(RecordLinkage)


# Carregando Funções de Padronização
source("biblioteca/10.02-Script_Func_Padron_Var-AmbTeste.R")
source("biblioteca/10.03-Script_Func_Prepa_Var-AmbTeste.R")
source("biblioteca/10.05-Script_Func_Dedup_Linkage-AmbTeste.R")

####### PASSO 01 #######  - Carregadno o banco 
#====>  SINAN [48.981, 148]
DB_SINAN_2_FIL <- read_csv2("temp/DB_SINAN_2_FILT.VF_CCD.csv",locale = locale(encoding = "latin1")) 

# #################### CAP I - FILTRAGEM DO BANCO SINAN #######################
#====>  SINAN [48.981, 148]
####### PASSO 10 #######  - ACHAR ERROS E REGISTROS MAL FORMATADOS OU DIGITADOS
# 1º Ponto de Conversão da base SINAN
DB_SINAN_3_FILT <- DB_SINAN_2_FIL

# VAR VNMIND remoção de NA ---------------------------------- removeu 0 registros
sum(is.na(DB_SINAN_3_FILT$VNMIND))
DB_SINAN_3_FILT <- DB_SINAN_3_FILT %>% filter(!is.na(VNMIND)) 

# VAR VNMAE remoção de NA ---------------------------------- removeu 316 registros
sum(is.na(DB_SINAN_3_FILT$VNMMAE))
DB_SINAN_3_FILT <- DB_SINAN_3_FILT %>% filter(!is.na(VNMMAE)) 

# VAR VDTNASC remoção de NA ---------------------------------- removeu 449 registros
sum(is.na(DB_SINAN_3_FILT$VDTNASC))
DB_SINAN_3_FILT <- DB_SINAN_3_FILT %>% filter(!is.na(VDTNASC)) 

# VAR VNMIND remoção de ruidos e campos mal escritos -------- removeu 0 registros
DB_SINAN_3_FILT %>% group_by(VNMIND) %>% summarise(n=n()) %>% print()

# VAR VNMAE remoção de ruidos e campos mal escritos -------- removeu 22 registros
DB_SINAN_3_FILT %>% group_by(VNMMAE) %>% summarise(n=n()) %>% print()
DB_SINAN_3_FILT <- DB_SINAN_3_FILT %>%  filter(!VNMMAE %in% c("INFORMADO", "IGNORADO", "FALECIDA"))

# SINAN [48.194, 148]
# Vamos criar a variável "VAR_KEY_DB" que será uma chave/identificador único para cada registro deste banco
DB_SINAN_3_FILT <- FPRE020_DBQQ_GerarKey(DB_SINAN_3_FILT, TRUE)

# ####################  CAP II - DEDUPLICAÇÃO DO BANCO SINAN ##########################
#====>   SINAN [48.194, 148]
# 3º Ponto de Conversão da base SINAN
DB_SINAN_4_DDP <- DB_SINAN_3_FILT  # usado na fase incial da deduplicação
DB_SINAN_4_DDPF <- DB_SINAN_3_FILT # usado na fase final da deduplicação

####### PASSO 05 #######  - Vamos selecionar as variáveis do banco
DB_SINAN_4_DDP <- FPRE023_DBQQ_SelecinaVariaveis(DB_SINAN_4_DDP, TRUE)
THRESHOLD = 0.7
#### 1
DB_SINAN_4_DDP_MATCH <- DB_SINAN_4_DDP %>% 
  RLBigDataDedup(blockfld=list(2,5), #blocando SEXO e ANO NASCIMENTO, data notificação
                 exclude=c(1,6),
                 strcmp=c(3,4),
                 strcmpfun = "levenshtein") %>% 
  epiWeights() %>% 
  epiClassify(THRESHOLD) %>% 
  getPairs(filter.link = "link", single.rows = TRUE)


# >>>>>>>>>>>>>>>> VERFICAR OS PARES VERDADEIROS <<<<<<<<<<<<<<<<<<<<<<<<<<<<
# verificação manual dos pares para definir o ponto de corte e a remoção de pares falsos positivos
####### PASSO 02 ####### Fazer o corte observando a maior quantidade de matchs positivos
DB_SINAN_4_DDP_MATCH <- DB_SINAN_4_DDP_MATCH %>% filter(Weight>=0.8) 
view(DB_SINAN_4_DDP_MATCH)

# REVISÃO HUMANA dos pares falso negativo, e falso positivo: removendo os registros de pares falsos verdadeiros

linhas_remover <- c( 9200:9221, 9223:9225, 9229:9232, 9234:9237, 9239:9259, 9260:9268, 9270:9280, 9281:9289, 9290:9302,
                     9100:9199, 9100:9101, 9103:9108, 9110:9119, 9120:9169, 9172:9174, 9176:9193, 9195:9199,
                     8600:8603, 8605:8799, 8400:8520, 8523:8529, 8534:8551, 8553:8559, 8561:8574, 8575:8583, 8585:8599,
                     8200:8205, 8215:8225, 8229:8296, 8299:8398, 8000:8199, 7800:7999, 7600:7799, 7400:7599,
                     7200:7248, 7250:7254, 7257:7293, 7296:7312, 7314:7320, 7322:7327, 7329:7329, 7333:7359, 7361:7363, 7365:7399,
                     7000:7199, 6800:6858, 6860:6862, 6878:6880, 6882:6889, 6893:6893, 6912:6930, 6932:6941, 6943:6948, 6952:6963, 
                     6966:6999, 6600:6666, 6667, 6669:6673, 6675, 6677:6680, 6681:6696, 6698:6709, 6710:6748, 
                     6750, 6752:6757, 6759:6799, 6400:6433, 6436:6599, 6201:6202,6208,6259,6265,6270,6275,6332,
                     6372,6381,6384,6391,6398, 6000:6003, 6006:6007, 6009:6013, 6015:6018, 6020:6027, 6029:6030, 
                     6034:6037, 6039:6051, 6053:6055, 6057, 6063, 6068, 6078, 6101:6104, 6106, 6108:6109, 6123, 6125, 
                     6132:6142, 6147:6151, 6159:6160, 6162, 6168, 6184, 6193, 5844:5850, 5855, 5874, 5881:5895, 5973, 
                     5994:5995, 5998, 5617, 5643, 5690:5699, 5403:5405, 5467, 5471, 5477, 5479:5481, 5483:5484, 5486:5487, 
                     5490, 5553:5556, 5560, 5566:5573, 5577:5578, 5586, 5597)

DB_SINAN_4_DDP_MATCH <- DB_SINAN_4_DDP_MATCH %>% filter(!row_number() %in% linhas_remover)

# 4º Ponto de Conversão da base SINAN REVISADA
DB_SINAN_4_DDP_MATCH_REVISADO <- DB_SINAN_4_DDP_MATCH

####### PASSO 03 ####### criando o recorde id unico no comando abaixo (codigo do Tonho)
DB_SINAN_4_DDP_MATCH_REVISADO <- left_join(mutate(DB_SINAN_4_DDPF, ID=1:nrow(DB_SINAN_4_DDPF)), 
                                 select(DB_SINAN_4_DDP_MATCH_REVISADO, id.1, id.2) %>% 
                                 arrange(id.1) %>% filter(!duplicated(id.2)), by=c("ID"="id.2")) %>% 
                                 mutate(ID=ifelse(is.na(id.1), ID, id.1)) %>% select(-id.1)

DB_SINAN_4_DDPF$ID <- DB_SINAN_4_DDP_MATCH_REVISADO$ID

#====>  SINAN [48.194, 150]
# salvar banco pré-processado
write.csv2(DB_SINAN_4_DDPF,'temp/DB_SINAN_4_DDPF.VF_R.csv',row.names=FALSE)

#===================================== 01 (VERIFICAR REGISTROS DUPLICADOS) =================================#
# trabalhando com o banco deduplicado, com filtro de remoção de NAs do nome da mae, do nome do individuo e da data de nascimento.
# 5º Ponto de Conversão da base SINAN
db_sinan <- DB_SINAN_4_DDPF

# 1º) Remove os registros com IDs unico, que não se repetem
db_sinan_filtrados <- db_sinan %>%
  group_by(ID) %>%        # Agrupa pela variável ID
  filter(n() > 1) %>%     # Mantém apenas os grupos com mais de 1 registro
  ungroup()               # Desagrupa para continuar trabalhando normalmente

# 2º) Agrupar todos os registros por ID repetidos
db_sinan_ordenados <- db_sinan_filtrados %>%
  group_by(ID) %>%
  mutate(freq = n()) %>%  # Conta quantas vezes cada ID aparece
  ungroup() %>%
  arrange(desc(freq), ID) # Ordena do maior para o menor número de repetições

# 3º) remover entradas VTRAT que não se repetem
db_sinan_ordenados_fitrado <- db_sinan_ordenados %>%
  group_by(ID, VTRAT) %>%   # Agrupa por ID e pelo código de tratamento
  filter(n() > 1) %>%       # Mantém somente os grupos onde VTRAT se repete (mais de 1 ocorrência)
  ungroup()   

# 4º) remover entradas ID_UNID_AT que não se repetem
db_sinan_ordenados_fitrado2 <- db_sinan_ordenados_fitrado %>%
  group_by(ID, ID_UNID_AT) %>%  # Agrupa pela combinação de ID e ID_UNID_AT
  filter(n() > 1) %>%           # Mantém apenas os grupos em que o ID_UNID_AT aparece mais de uma vez dentro do mesmo ID
  ungroup()

teste <- db_sinan_ordenados_fitrado2 %>% select(c("VDTNOT","VCMUN","ID_MN_RESI", "VIDAD","VNMIND","VNMMAE","VDTNASC", "VTRAT", "ID_UNID_AT", "VKEY", "ID")) %>%  view()
print(as_tibble(teste), n = 50)

# <<<<<<<<<<<<<<<<<<<<<<< Gráfico de Distribuição de duplicidades por ano >>>>>>>>>>>>>>>>>>>>>>>>
# criando o banco com total de casos por ano
dist_duplicidade_ano_N <- db_sinan %>%
  group_by(NU_ANO) %>%  # Agrupar por ano e sexo
  summarise(N = n(), .groups = "drop") 

print(dist_duplicidade_ano_N)
# criando o banco com o total de registros duplicidades verdadeiro por ano
dist_duplicidade_ano <- db_sinan_ordenados_fitrado2 %>%
  group_by(NU_ANO) %>%  # Agrupar por ano e sexo
  summarise(n = n(), .groups = "drop") 

print(dist_duplicidade_ano)

# unindo os dois bancos:dist_duplicidade_ano_N e dist_duplicidade_ano
dist_duplicidade_ano_joined <- dist_duplicidade_ano_N %>%
  left_join(dist_duplicidade_ano, by = "NU_ANO")

# Visualiza o resultado
print(dist_duplicidade_ano_joined)

porcentagem_ano_duplicidade <- dist_duplicidade_ano_joined %>% mutate(percentual = as.character((n*100)/N))
porcentagem_ano_duplicidade <- porcentagem_ano_duplicidade %>%
  mutate(
    percentual = paste0( substr(percentual, 1, 4), "%" )
  )

# Gerar o gráfico com barras agrupadas por ano e sexo
ggplot(porcentagem_ano_duplicidade, aes(x = factor(NU_ANO), y = percentual)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
  # Adiciona os rótulos com o valor de n no topo de cada barra
  geom_text(aes(label = percentual),
            position = position_dodge(width = 0.9),
            vjust = -0.5, size = 3.5) +
  labs(x = "Ano", y = "duplicidades verdadeira", fill = "duplicidade",
       title = "Distribuição de duplicidades de TB por ano 2007-2021") +
  theme_classic()


#===================================== 02 (VERIFICAR REGISTROS DUPLICADOS DE CASOS NOVOS) =================================#
# 1º) Filtra os registros com VTRAT == 1 
db_sinan_ordenados_fitrado3 <- db_sinan_ordenados_fitrado2 %>%
  group_by(ID) %>%          # Agrupa os registros por ID
  filter(VTRAT == 1) %>%    # Dentro de cada grupo, mantém somente os registros com VTRAT igual a 1
  ungroup()                 # Remove o agrupamento

# 2º) manter os registros com VDTNOT se repete
db_sinan_ordenados_fitrado4 <- db_sinan_ordenados_fitrado3 %>%
  group_by(ID, VDTNOT) %>%  # Agrupa por ID e VDTNOT
  filter(n() > 1) %>%       # Mantém somente os grupos onde a data de notificação se repete (aparece mais de uma vez)
  ungroup()                 # Remove o agrupamento

teste <- db_sinan_ordenados_fitrado4 %>% select(c("VDTNOT","VCMUN", "VIDAD","VNMIND","VNMMAE","VDTNASC", "VTRAT", "ID_UNID_AT", "VKEY", "ID")) %>%  view()
print(as_tibble(teste), n = 50)