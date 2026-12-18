#-------------------------------------------------------------------------------#
# SCRIP: PROCESSAMENTO ATRIBUTO CONSISTÊNCIA                                    #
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

####### PASSO 01 #######  - Carregadno o banco 
#====>  SINAN [48.981, 148]
DB_SINAN_1_PDR <- read_csv2("temp/DB_SINAN_2_FILT.VF_CCD.csv",locale = locale(encoding = "latin1")) 

# 1º Ponto de Conversão da base SINAN
DB_SINAN_6_PP <- DB_SINAN_1_PDR

#=====================================  ORDENACAO 05 (VERIFICAR INCOSISTENCIAS NA VARIÁVEL HIV) =================================#
# Converter os campos relevantes para numérico (caso estejam como caractere)
DB_SINAN_6_PP <- DB_SINAN_6_PP %>%
  mutate(
    VHIV = as.numeric(VHIV),
    AGRAVAIDS = as.numeric(AGRAVAIDS),
    SITUA_ENCE = as.numeric(SITUA_ENCE)
  )

# 1. Verifica se há inconsistência na regra: 
#    Se AGRAVAIDS = 1 (Sim), então tp_hiv deve ser 1 (Positivo)
inconsistencias_aids <- DB_SINAN_6_PP %>%
  filter(AGRAVAIDS == 1 & VHIV != 1)

# 2. Verifica se há inconsistência na regra de HIV "Em andamento":
#    Se tp_hiv = 3 (Em andamento) e tp_situacao_encerramento está em {1,2,3,4,6,10},
#    então, conforme regra, o valor deveria ser alterado para 4 (Não realizado)
inconsistencias_hiv <- DB_SINAN_6_PP %>%
  filter(VHIV == 3 & SITUA_ENCE %in% c(1, 2, 3, 4, 6, 10))

# 3. Verifica se o campo tp_hiv contém valores fora do conjunto permitido {1,2,3,4}
inconsistencias_valores <- DB_SINAN_6_PP %>%
  filter(!(VHIV %in% c(1, 2, 3, 4)))

# Exibe um resumo das inconsistências encontradas
cat("Resumo de inconsistências no campo 'HIV':\n")
cat("1. Registros com AGRAVAIDS = 1 e VHIV != 1: ", nrow(inconsistencias_aids), "\n")
cat("2. Registros com VHIV = 3 e situação de encerramento em {1,2,3,4,6,10}: ", nrow(inconsistencias_hiv), "\n")
cat("2. Resultado em porcentagem: ", 100-((nrow(inconsistencias_hiv)*100)/48981), "%\n")
cat("3. Registros com VHIV fora dos valores permitidos (1,2,3,4): ", nrow(inconsistencias_valores), "\n")

#=====================================  ORDENACAO 06 (VERIFICAR INCOSISTENCIAS QUANTO A FORMA DA TB ) =================================#
# Filtra os registros com forma extrapulmonar exclusiva e baciloscopia positiva
inconsistentes <- DB_SINAN_6_PP %>%   filter(FORMA == 2, VBCLOSC_E == 1)

# Exibe o número de registros inconsistentes
cat("Número de registros com forma extrapulmonar e baciloscopia positiva:", nrow(inconsistentes), "\n")
cat("R: ", 100-((nrow(inconsistentes)*100)/48981), "%\n")
# Visualiza um resumo dos registros inconsistentes (opcional)
print(inconsistentes)
DB_SINAN_6_PP %>% group_by(FORMA) %>% summarise(n=n()) %>% print()
DB_SINAN_6_PP %>% group_by(VBCLOSC_E) %>% summarise(n=n()) %>% print()

#===================================== ORDENACAO 01 (VERIFICAR INCOSISTENCIAS TESTE DE SENSIBILIDADE) =================================#
# Filtra os registros com TESTE DE SENSIBILIDADE = 1, 2, 3 e situação de encerramento != 7
inconsistentes <- DB_SINAN_6_PP %>%   filter(VTEST_SEN == 1 | VTEST_SEN == 2 | VTEST_SEN==3, SITUA_ENCE !=7)
inconsistentes %>%  select(c("VNMIND","VTEST_SEN", "SITUA_ENCE")) %>%  print()
# Exibe o número de registros inconsistentes
cat("Número de registros droga resistene, com situação encerramento diferente de TB-DR:", nrow(inconsistentes), "\n")
cat("R: ", 100-((nrow(inconsistentes)*100)/48981), "%\n")

#===================================== ORDENACAO 02 (VERIFICAR INCOSISTENCIAS cultura) =================================#
# Filtra os registros de cultura diferente de 4, quando a situação de encerramento deu codigo 1,2,3,4,6,10
DB_SINAN_6_PP %>%  names()  %>% sort()
inconsistentes %>% group_by(VCULTE) %>% summarise(n=n()) %>% print()
inconsistentes <- DB_SINAN_6_PP %>%   filter(VCULTE == 3,  SITUA_ENCE == 1 | SITUA_ENCE==2 | SITUA_ENCE ==3 | SITUA_ENCE == 4 | SITUA_ENCE==6 | SITUA_ENCE ==10)
inconsistentes %>%  select(c("VNMIND","VCULTE", "SITUA_ENCE")) %>%  print()
# Exibe o número de registros inconsistentes
cat("Número de registros de cultura = 3 para situaçao encerramento:", nrow(inconsistentes), "\n")
cat("R: ", 100-((nrow(inconsistentes)*100)/48981), "%\n")

#===================================== ORDENACAO 03 (VERIFICAR INCOSISTENCIAS agravo aids hiv) =================================#
# Filtra os registros quando o campo agravoaids for positivo então o campo HIV assume positivo
DB_SINAN_6_PP %>%  names()  %>% sort()
inconsistentes %>% group_by(VCULTE) %>% summarise(n=n()) %>% print()
inconsistentes <- DB_SINAN_6_PP %>%   filter(AGRAVAIDS == 1,  VHIV !=1)
inconsistentes %>%  select(c("VNMIND","AGRAVAIDS", "VHIV")) %>%  print()
# Exibe o número de registros inconsistentes
cat("Número de registros de cultura = 3 para situaçao encerramento:", nrow(inconsistentes), "\n")
cat("R: ", 100-((nrow(inconsistentes)*100)/48981), "%\n")

#===================================== ORDENACAO 04 (VERIFICAR INCOSISTENCIAS tratamento) =================================#
# Filtra os registros quando o campo tratamento apresenta TB pos-óbito, então situação de encerramento tem que ser diferente de 3 e 4
DB_SINAN_6_PP %>%  names()  %>% sort()
inconsistentes %>% group_by(SITUA_ENCE) %>% summarise(n=n()) %>% print()
inconsistentes <- DB_SINAN_6_PP %>%   filter(VTRAT == 6,  SITUA_ENCE !=3 | SITUA_ENCE !=4)
inconsistentes %>%  select(c("VNMIND","VTRAT", "SITUA_ENCE")) %>%  print()
# Exibe o número de registros inconsistentes
cat("Número de registros:", nrow(inconsistentes), "\n")
cat("R: ", 100-((nrow(inconsistentes)*100)/48981), "%\n")

#===================================== ORDENACAO 07 (VERIFICAR INCOSISTENCIAS data de encerramento e notificacao) =================================#
# Filtra os registros quando a data de encerramento VDTENC tem que ser maior ou igual a data de notificação VDTNOT
DB_SINAN_6_PP %>%  names()  %>% sort()
DB_SINAN_6_PP %>% group_by(VDTENC) %>% summarise(n=n()) %>% print()
inconsistentes %>% group_by(SITUA_ENCE) %>% summarise(n=n()) %>% print()
inconsistentes <- DB_SINAN_6_PP %>%   filter(VDTENC < VDTNOT)
inconsistentes %>%  select(c("VNMIND","VDTENC", "VDTNOT")) %>%  print(n=120)
# Exibe o número de registros inconsistentes
cat("Número de registros:", nrow(inconsistentes), "\n")
cat("R: ", 100-((nrow(inconsistentes)*100)/48981), "%\n")

#==================================== ORDENACAO 08 (VERIFICAR INCOSISTENCIAS data de inicio de tratamento e diagnóstico) =================================#
# Filtra os registros quando a data de inicio de tratamento VDTINI_TR tem que ser maior ou igual a data de diagnóstico VDTDIAG
DB_SINAN_6_PP %>%  names()  %>% sort()
DB_SINAN_6_PP %>% group_by(VDTDIAG) %>% summarise(n=n()) %>% print()
inconsistentes %>% group_by(SITUA_ENCE) %>% summarise(n=n()) %>% print()
inconsistentes <- DB_SINAN_6_PP %>%   filter(VDTINI_TR < VDTDIAG)
inconsistentes %>%  select(c("VNMIND","VDTINI_TR", "VDTDIAG")) %>%  print(n=120)
# Exibe o número de registros inconsistentes
cat("Número de registros:", nrow(inconsistentes), "\n")
cat("R: ", 100-((nrow(inconsistentes)*100)/48981), "%\n")


DB_SINAN_6_PP %>%  select("VNMIND", "VTRAT", "SITUA_ENCE", "VHIV", "AGRAVAIDS", "FORMA", "VBCLOSC_E", "VTEST_SEN", "VCULTE", "VDTENC", "VDTNOT","VDTINI_TR", "VDTDIAG") %>%  print()

