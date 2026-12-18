#-------------------------------------------------------------------------------#
# SCRIP: PROCESSAMENTO INICIAL DAS BASES DE DADOS                               #
# Autor: Sandro Figueira Moreira         Ambiente: TESTE                        #         
# Projeto: Doutorado em Saúde Pública (DASPAM)                                  #
# Laboratório: LABDATA/FMT                                                      #
# Cidade: Manaus/AM                                                             #
#-------------------------------------------------------------------------------#
#################################################################################


# Carregando Bibliotecas
if(!require(tidyverse)) install.packages("tidyverse");library(tidyverse)
if(!require(foreign)) install.packages("foreign");library(foreign)

# #################### CAP I - PADRONIZACAO DO BANCO SINAN #####################
# Carregando Funções de Padronização
source("biblioteca/10.02-Script_Func_Padron_Var-AmbTeste.R")
source("biblioteca/10.03-Script_Func_Prepa_Var-AmbTeste.R")
source("biblioteca/10.05-Script_Func_Dedup_Linkage-AmbTeste.R")

# SINAN  - [Registros: 49.262 Variáveis: 130]
####### PASSO 01 #######  - Carregadno o banco 
DB_SINAN_0_ORG <- read.dbf(file = 'banco/banco_sinan.dbf', as.is = T)

# 1º Ponto de Conversão da base SINAN
DB_SINAN_1_PDR <- DB_SINAN_0_ORG

####### PASSO 02 #######  - Padronizar no nome das variáveis
DB_SINAN_1_PDR <- FPDR001_DBQQ_PadronizarNomeVariaveis(DB_SINAN_1_PDR, ID_MUNICIP, CS_SEXO, NM_PACIENT, NM_MAE_PAC, DT_NASC,NU_IDADE_N, CS_RACA, CS_ESCOL_N, xxxxxx, xxxxxxx, TRUE)
DB_SINAN_1_PDR <- FPDR011_DBSINAN_PadronizarNomeVariaveis(DB_SINAN_1_PDR, TRATAMENTO, POP_LIBER, POP_IMIG, POP_RUA, POP_SAUDE, BENEF_GOV, BACILOSC_E, BACILOS_E2, BACILOSC_0, BACILOSC_1, BACILOSC_2, 
                                                          BACILOSC_3, BACILOSC_4, BACILOSC_5, BACILOSC_6, HISTOPATOL, CULTURA_ES, CULTURA_OU, TESTE_TUBE, TEST_MOLEC, TEST_SENSI, HIV,
                                                          DT_NOTIFIC,DT_DIAG,DT_DIGITA,DT_TRANSUS, DT_TRANSDM, DT_TRANSSM, DT_INIC_TR, DT_NOTI_AT, DT_ENCERRA, TRUE)

####### PASSO 03 #######  - Padronizar o tipo das variáveis
DB_SINAN_1_PDR <- FPDR002_DBQQ_PadronizarTiposVariveis(DB_SINAN_1_PDR, TRUE)

####### PASSO 04 #######  - Define a faixa de tempo correta para este estudo
DB_SINAN_1_PDR <- FPDR004_DBQQ_DefinieFaixaTempo(DB_SINAN_1_PDR, TRUE)

####### PASSO 05 #######  - Vamos limpar o nome dos indivíduos  e da mãe a nível de registro
DB_SINAN_1_PDR <- FPRE021_DBQQ_ExecutarLimpezaNome(DB_SINAN_1_PDR, VNMIND, TRUE)
DB_SINAN_1_PDR <- FPRE021_DBQQ_ExecutarLimpezaNome(DB_SINAN_1_PDR, VNMMAE, TRUE)

####### PASSO 06 #######  - Criar variaveis de data separadas nascimento
DB_SINAN_1_PDR <- FPDR003_DBQQ_CriaDiaMesAnoNascimento(DB_SINAN_1_PDR, TRUE)

####### PASSO 07 #######  - Cria 1 variáveis (VHIV_POSITIVO) para identificar os casos de HIVs positivos
DB_SINAN_1_PDR <- FPDR012_DBSINAN_IdentificarTodasVHIVs(DB_SINAN_1_PDR, TRUE) 

####### PASSO 08 #######  - Cria 3 variáveis ("VOBT_TOTAL" "VOBT_TB" "VOBT_OUTRAS") para identificar os casos de óbitos
DB_SINAN_1_PDR <- FPDR013_DBSINAN_IdentificarObitosTBeOutros(DB_SINAN_1_PDR, TRUE) 

####### PASSO 09 #######  - Vamos extrarir o primeiro nome, segundo nome e ultimo sobrenome do individuo e mae
DB_SINAN_1_PDR <- FPRE022_DBQQ_SeparaNomeSobrenome(DB_SINAN_1_PDR, VNMIND, TRUE)
DB_SINAN_1_PDR <- FPRE022_DBQQ_SeparaNomeSobrenome(DB_SINAN_1_PDR, VNMMAE, TRUE)

# #################### CAP II - BASE DADOS PARA ANALISE DE COMPLETUDE, CONSISTENCIA E DUPLICIDADE #######################

# Carregando Funções de Filtragem
source("biblioteca/Artigo01_00_funcoes.R")

#====>  SINAN [49.262, 148]
# 2º Ponto de Conversão da base SINAN
DB_SINAN_2_FIL <- DB_SINAN_1_PDR

#====>  SINAN [49.262, 148] Remoção Não Residentes [registros -281]  ====>   SINAN [48.981, 148]
# remover não residentes no estado, os que apresentaram mudança de diagnostico no decorrer da investigação
DB_SINAN_2_FIL <- FANL003_SINAN_FiltroNaoResidentes(DB_SINAN_2_FIL, T)

# BASE DE DADOS PARA AVALIAÇÃO DOS ATRIBUTOS DE COMPLETUDE, CONSISTÊNCIA e DUPLICIDADE
#====>  SINAN [48.981, 148]
# salvar banco pré-processado
write.csv2(DB_SINAN_2_FIL,'temp/DB_SINAN_2_FILT.VF_CCD.csv',row.names=FALSE)

# #################### CAP III - BASE DADOS PARA ANALISE DE REPRESENTATIVIDADE E OPORTUNIDADE #######################
#====>  SINAN [40.448, 148]
# Filtrar apenas os casos novos de TB
DB_SINAN_2_FIL <- DB_SINAN_2_FIL %>%
  filter(VTRAT == 1 & VSEX != "I")

#====>  SINAN [40.028, 151]
# Removendo datas de notificação e nascimento com NA ou não preenchidos
DB_SINAN_2_FIL <- DB_SINAN_2_FIL %>%
  # Remove registros onde VDTNOT ou VDTNASC são NA ou não preenchidos
  filter(!is.na(VDTNOT) & !is.na(VDTNASC)) %>%
  # Converte as colunas de datas para o formato Date (se já não estiverem)
  mutate(
    VDTNOT = as.Date(VDTNOT),
    VDTNASC = as.Date(VDTNASC)
  ) %>%
  # Calcula a idade em anos usando a função interval do lubridate
  mutate(VIDAD_ANO = floor(time_length(interval(VDTNASC, VDTNOT), "years"))) 

# BASE DE DADOS PARA AVALIAÇÃO DOS ATRIBUTOS DE RERESENTATIVIDADE E OPORTUNIDADE
#====>  SINAN [40.028, 151]
# salvar banco pré-processado
write.csv2(DB_SINAN_2_FIL,'temp/DB_SINAN_2_FILT.VF_RO.csv',row.names=FALSE)



