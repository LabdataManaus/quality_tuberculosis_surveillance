#-------------------------------------------------------------------------------#
# SCRIP: PROCESSAMENTO ATRIBUTO COMPLETUDE                                      #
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

####### PASSO 01 #######  - Carregadno o banco 
#====>  SINAN [48.981, 148]
DB_SINAN_1_PDR <- read_csv2("temp/DB_SINAN_2_FILT.VF_CCD.csv",locale = locale(encoding = "latin1")) 

# 1º Ponto de Conversão da base SINAN
DB_SINAN_ART1 <- DB_SINAN_1_PDR

#===================================== (VERIFICAR A COMPLETITUDE DOS CAMPOS OBRIGATORIOS) =================================#
# Calcular a completude para cada campo
completitude_obrigatorios <- DB_SINAN_ART1 %>%
  summarise(
    total_registros = n(),
    sexo_completo = sum(!is.na(VSEX) & VSEX != ""),
    forma_completa = sum(!is.na(FORMA) & FORMA != ""),
    baciloscopia_completa = sum(!is.na(VBCLOSC_E) & VBCLOSC_E != ""), #variavel baciloscopia_e
    cultura_completa = sum(!is.na(VCULTE) & VCULTE != ""), # variavel cultura escarro
    hiv_completo = sum(!is.na(VHIV) & VHIV != ""),   # variavel hiv
    tratamento_completo = sum(!is.na(VTRAT) & VTRAT != "") #variável tratamento ou tipo de entrada
  ) %>%
  mutate(
    sexo_percent = round(sexo_completo / total_registros * 100, 2),
    forma_percent = round(forma_completa / total_registros * 100, 2),
    baciloscopia_percent = round(baciloscopia_completa / total_registros * 100, 2),
    cultura_percent = round(cultura_completa / total_registros * 100, 2),
    hiv_percent = round(hiv_completo / total_registros * 100, 2),
    tratamento_percent = round(tratamento_completo / total_registros * 100, 2)
  )
print(completitude_obrigatorios)


#===================================== (VERIFICAR A COMPLETITUDE DOS CAMPOS ESSENCIAIS) =================================#
# Supondo que o dataframe se chame 'sinan'
completitude_essenciais <- DB_SINAN_ART1 %>%
  summarise(
    total_registros = n(),
    VRACA_completo = sum(!is.na(VRACA) & VRACA != ""),                         # completude da variável raça
    VESCOL_completo = sum(!is.na(VESCOL) & VESCOL != ""),                     # completude da variável escolaridade
    AGRAVALCOO_completo = sum(!is.na(AGRAVALCOO) & AGRAVALCOO != ""),         # completude da variável agravo alcolismo
    SITUA_ENCE_completo = sum(!is.na(SITUA_ENCE) & SITUA_ENCE != ""),         # completude da variável situação de encerramento
    AGRAVAIDS_completo = sum(!is.na(AGRAVAIDS) & AGRAVAIDS != ""),         # completude da variável agravo aids
    AGRAVDIABE_completo = sum(!is.na(AGRAVDIABE) & AGRAVDIABE != ""),         # completude da variável agravo diabetes
    AGRAVDOENC_completo = sum(!is.na(AGRAVDOENC) & AGRAVDOENC != ""),         # completude da variável agravo doenças mental
    AGRAVDROGA_completo = sum(!is.na(AGRAVDROGA) & AGRAVDROGA != ""),         # completude da variável agravo drogas ilícitas
    AGRAVOUTDE_completo = sum(!is.na(AGRAVOUTDE) & AGRAVOUTDE != ""),         # completude da variável agravo outros (especificar)
    AGRAVOUTRA_completo = sum(!is.na(AGRAVOUTRA) & AGRAVOUTRA != ""),         # completude da variável agravo outros
    AGRAVTABAC_completo = sum(!is.na(AGRAVTABAC) & AGRAVTABAC != "")         # completude da variável agravo tabagismo
  ) %>%
  mutate(
    VRACA_percent = round(VRACA_completo / total_registros * 100, 2),
    VESCOL_percent = round(VESCOL_completo / total_registros * 100, 2),
    AGRAVALCOO_percent = round(AGRAVALCOO_completo / total_registros * 100, 2),
    SITUA_ENCE_percent = round(SITUA_ENCE_completo / total_registros * 100, 2),
    AGRAVAIDS_percent = round(AGRAVAIDS_completo / total_registros * 100, 2),
    AGRAVDIABE_percent = round(AGRAVDIABE_completo / total_registros * 100, 2),
    AGRAVDOENC_percent = round(AGRAVDOENC_completo / total_registros * 100, 2),
    AGRAVDROGA_percent = round(AGRAVDROGA_completo / total_registros * 100, 2),
    AGRAVOUTDE_percent = round(AGRAVOUTDE_completo / total_registros * 100, 2),
    AGRAVOUTRA_percent = round(AGRAVOUTRA_completo / total_registros * 100, 2),
    AGRAVTABAC_percent = round(AGRAVTABAC_completo / total_registros * 100, 2)
  )

print(completitude_essenciais)
print(as.data.frame(completitude_essenciais))


#=====================================  (VERIFICAR A COMPLETITUDE DOS CAMPOS OBRIGATORIOS E  ESSENCIAIS POR MUNICÍPIO) =================================#
#  FILTRAR POR REGISTROS NO ESTADO DO AMAZONAS CODIGO 13
DB_SINAN_ART1 <- DB_SINAN_ART1 %>% filter(SG_UF_NOT == 13)

# COMPLETITUDE POR MUNICIPIO
obrigatorios <- DB_SINAN_ART1 %>%
  group_by(VCMUN) %>% 
  summarise(
    total_registros = n(),
    sexo_completo = sum(!is.na(VSEX) & VSEX != ""),
    forma_completa = sum(!is.na(FORMA) & FORMA != ""),
    baciloscopia_completa = sum(!is.na(VBCLOSC_E) & VBCLOSC_E != ""),
    cultura_completa = sum(!is.na(VCULTE) & VCULTE != ""),
    hiv_completo = sum(!is.na(VHIV) & VHIV != "")
  ) %>%
  mutate(
    sexo_percent = round(sexo_completo / total_registros * 100, 2),
    forma_percent = round(forma_completa / total_registros * 100, 2),
    baciloscopia_percent = round(baciloscopia_completa / total_registros * 100, 2),
    cultura_percent = round(cultura_completa / total_registros * 100, 2),
    hiv_percent = round(hiv_completo / total_registros * 100, 2)
  )
# IMPRIMIR O RESULTADO
print(obrigatorios, n = Inf, width = Inf)


essenciais <- DB_SINAN_ART1 %>%
  group_by(VCMUN) %>%
  summarise(
    total_registros = n(),
    VRACA_completo = sum(!is.na(VRACA) & VRACA != ""),
    VESCOL_completo = sum(!is.na(VESCOL) & VESCOL != ""),
    AGRAVALCOO_completo = sum(!is.na(AGRAVALCOO) & AGRAVALCOO != ""),
    SITUA_ENCE_completo = sum(!is.na(SITUA_ENCE) & SITUA_ENCE != ""),
    AGRAVAIDS_completo = sum(!is.na(AGRAVAIDS) & AGRAVAIDS != ""),
    AGRAVDIABE_completo = sum(!is.na(AGRAVDIABE) & AGRAVDIABE != ""),
    AGRAVDOENC_completo = sum(!is.na(AGRAVDOENC) & AGRAVDOENC != ""),
    AGRAVDROGA_completo = sum(!is.na(AGRAVDROGA) & AGRAVDROGA != ""),
    AGRAVOUTDE_completo = sum(!is.na(AGRAVOUTDE) & AGRAVOUTDE != ""),
    AGRAVOUTRA_completo = sum(!is.na(AGRAVOUTRA) & AGRAVOUTRA != ""),
    AGRAVTABAC_completo = sum(!is.na(AGRAVTABAC) & AGRAVTABAC != "")
  ) %>%
  mutate(
    VRACA_percent = round(VRACA_completo / total_registros * 100, 2),
    VESCOL_percent = round(VESCOL_completo / total_registros * 100, 2),
    AGRAVALCOO_percent = round(AGRAVALCOO_completo / total_registros * 100, 2),
    SITUA_ENCE_percent = round(SITUA_ENCE_completo / total_registros * 100, 2),
    AGRAVAIDS_percent = round(AGRAVAIDS_completo / total_registros * 100, 2),
    AGRAVDIABE_percent = round(AGRAVDIABE_completo / total_registros * 100, 2),
    AGRAVDOENC_percent = round(AGRAVDOENC_completo / total_registros * 100, 2),
    AGRAVDROGA_percent = round(AGRAVDROGA_completo / total_registros * 100, 2),
    AGRAVOUTDE_percent = round(AGRAVOUTDE_completo / total_registros * 100, 2),
    AGRAVOUTRA_percent = round(AGRAVOUTRA_completo / total_registros * 100, 2),
    AGRAVTABAC_percent = round(AGRAVTABAC_completo / total_registros * 100, 2)
  )

# 4. Imprime os resultados no console sem truncamento
print(essenciais, n = Inf, width = Inf)


#============== (VERIFICAR A COMPLETITUDE DOS CAMPOS OBRIGATORIOS DE MANAUS E TODOS MENOS MANAUS) =================#
manaus <- DB_SINAN_ART1 %>% 
  filter(VCMUN == 130260)

manaus_completeness <- manaus %>%
  summarise(
    total_registros = n(),
    sexo_completo = sum(!is.na(VSEX) & VSEX != ""),
    forma_completa = sum(!is.na(FORMA) & FORMA != ""),
    baciloscopia_completa = sum(!is.na(VBCLOSC_E) & VBCLOSC_E != ""),
    cultura_completa = sum(!is.na(VCULTE) & VCULTE != ""),
    hiv_completo = sum(!is.na(VHIV) & VHIV != "")
  ) %>%
  mutate(
    sexo_percent = round(sexo_completo / total_registros * 100, 2),
    forma_percent = round(forma_completa / total_registros * 100, 2),
    baciloscopia_percent = round(baciloscopia_completa / total_registros * 100, 2),
    cultura_percent = round(cultura_completa / total_registros * 100, 2),
    hiv_percent = round(hiv_completo / total_registros * 100, 2)
  )

cat("Completude dos campos obrigatórios para Manaus (VCMUN = 130260):\n")
print(manaus_completeness, n = Inf, width = Inf)



non_manaus <- DB_SINAN_ART1 %>% 
  filter(VCMUN != 130260)

non_manaus_completeness <- non_manaus %>%
  summarise(
    total_registros = n(),
    sexo_completo = sum(!is.na(VSEX) & VSEX != ""),
    forma_completa = sum(!is.na(FORMA) & FORMA != ""),
    baciloscopia_completa = sum(!is.na(VBCLOSC_E) & VBCLOSC_E != ""),
    cultura_completa = sum(!is.na(VCULTE) & VCULTE != ""),
    hiv_completo = sum(!is.na(VHIV) & VHIV != "")
  ) %>%
  mutate(
    sexo_percent = round(sexo_completo / total_registros * 100, 2),
    forma_percent = round(forma_completa / total_registros * 100, 2),
    baciloscopia_percent = round(baciloscopia_completa / total_registros * 100, 2),
    cultura_percent = round(cultura_completa / total_registros * 100, 2),
    hiv_percent = round(hiv_completo / total_registros * 100, 2)
  )

cat("\nCompletude dos campos obrigatórios para cidades diferentes de Manaus:\n")
print(non_manaus_completeness, n = Inf, width = Inf)

#============== (VERIFICAR A COMPLETITUDE DOS CAMPOS ESSENCIAIS DE MANAUS E TODOS MENOS MANAUS) =================#
# ACHANDO O CONJUNTO UNIVERSO RELATIVO A TODOS MUNICIPIOS
manaus_essenciais <- DB_SINAN_ART1 %>%
  summarise(
    total_registros = n(),
    VRACA_UNI = sum(!is.na(VRACA) & VRACA != ""),                         # completude da variável raça
    VESCOL_UNI = sum(!is.na(VESCOL) & VESCOL != ""),                     # completude da variável escolaridade
    AGRAVALCOO_UNI = sum(!is.na(AGRAVALCOO) & AGRAVALCOO != ""),         # completude da variável agravo alcolismo
    SITUA_ENCE_UNI = sum(!is.na(SITUA_ENCE) & SITUA_ENCE != ""),         # completude da variável situação de encerramento
    AGRAVAIDS_UNI = sum(!is.na(AGRAVAIDS) & AGRAVAIDS != ""),         # completude da variável agravo aids
    AGRAVDIABE_UNI = sum(!is.na(AGRAVDIABE) & AGRAVDIABE != ""),         # completude da variável agravo diabetes
    AGRAVDOENC_UNI = sum(!is.na(AGRAVDOENC) & AGRAVDOENC != ""),         # completude da variável agravo doenças mental
    AGRAVDROGA_UNI = sum(!is.na(AGRAVDROGA) & AGRAVDROGA != ""),         # completude da variável agravo drogas ilícitas
    AGRAVOUTDE_UNI = sum(!is.na(AGRAVOUTDE) & AGRAVOUTDE != ""),         # completude da variável agravo outros (especificar)
    AGRAVOUTRA_UNI = sum(!is.na(AGRAVOUTRA) & AGRAVOUTRA != ""),         # completude da variável agravo outros
    AGRAVTABAC_UNI = sum(!is.na(AGRAVTABAC) & AGRAVTABAC != "")         # completude da variável agravo tabagismo
  ) 
cat("Completude dos campos ESSENCIAIS para Manaus (VCMUN = 130260):\n")
print(manaus_essenciais, n = Inf, width = Inf)

manaus_essenciais <- DB_SINAN_ART1 %>%
  group_by(VCMUN) %>%
  summarise(
    total_registros = n(),
    VRACA_completo         = sum(!is.na(VRACA) & VRACA != ""),
    VESCOL_completo        = sum(!is.na(VESCOL) & VESCOL != ""),
    AGRAVALCOO_completo    = sum(!is.na(AGRAVALCOO) & AGRAVALCOO != ""),
    SITUA_ENCE_completo    = sum(!is.na(SITUA_ENCE) & SITUA_ENCE != ""),
    AGRAVAIDS_completo     = sum(!is.na(AGRAVAIDS) & AGRAVAIDS != ""),
    AGRAVDIABE_completo    = sum(!is.na(AGRAVDIABE) & AGRAVDIABE != ""),
    AGRAVDOENC_completo    = sum(!is.na(AGRAVDOENC) & AGRAVDOENC != ""),
    AGRAVDROGA_completo    = sum(!is.na(AGRAVDROGA) & AGRAVDROGA != ""),
    AGRAVOUTDE_completo    = sum(!is.na(AGRAVOUTDE) & AGRAVOUTDE != ""),
    AGRAVOUTRA_completo    = sum(!is.na(AGRAVOUTRA) & AGRAVOUTRA != ""),
    AGRAVTABAC_completo    = sum(!is.na(AGRAVTABAC) & AGRAVTABAC != "")
  ) %>%
  mutate(
    VRACA_percent      = round(VRACA_completo* 100 / 43709 , 2),
    VESCOL_percent     = round(VESCOL_completo* 100 / 40758 , 2),
    AGRAVALCOO_percent = round(AGRAVALCOO_completo* 100 / 43339 , 2),
    SITUA_ENCE_percent = round(SITUA_ENCE_completo* 100 / 44024, 2),
    AGRAVAIDS_percent  = round(AGRAVAIDS_completo* 100 / 43238, 2),
    AGRAVDIABE_percent = round(AGRAVDIABE_completo* 100 / 43314, 2),
    AGRAVDOENC_percent = round(AGRAVDOENC_completo* 100 / 43134, 2),
    AGRAVDROGA_percent = round(AGRAVDROGA_completo* 100 / 24386, 2),
    AGRAVOUTDE_percent = round(AGRAVOUTDE_completo* 100 / 2743, 2),
    AGRAVOUTRA_percent = round(AGRAVOUTRA_completo* 100 / 38077, 2),
    AGRAVTABAC_percent = round(AGRAVTABAC_completo* 100 / 24342, 2)
  )

cat("Completude dos campos ESSENCIAIS para Manaus (VCMUN = 130260):\n")
print(manaus_essenciais, n = Inf, width = Inf)


#============== (VERIFICAR A O PERCENTUAL STATUS "EM ANDAMENTO" VARIÁVEIS CULTURA ESCARRO E HIV, SITUA_ENCE 1 CURA) =================#
DB_SINAN_6_PP %>%  names()  %>% sort()
DB_SINAN_0_ORG %>%  names()  %>% sort()

DB_SINAN_6_PP %>% group_by(VHIV) %>% summarise(n=n()) %>% print()
DB_SINAN_6_PP %>% group_by(VCULTE) %>% summarise(n=n()) %>% print()

porcentagem_hiv_3 = (999 * 100)/44099
porcentagem_cult_3 = (2417 * 100)/44099

situacao_encerrada_cura <- DB_SINAN_6_PP %>% filter(SITUA_ENCE == 1)
situacao_encerrada_cura %>% group_by(SITUA_ENCE) %>% summarise(n=n()) %>% print()

situacao_encerrada_cura %>% group_by(VHIV) %>% summarise(n=n()) %>% print()
porcentagem_hiv_3 = (665 * 100)/44099

situacao_encerrada_cura %>% group_by(VCULTE) %>% summarise(n=n()) %>% print()

porcentagem_cult_3 = (1483 * 100)/44099
porcentagem_cult_3


#============== (VERIFICAR A COMPLETITUDO DA BACILOSCOPIA 1 2 3 4 5 6) =================#
DB_SINAN_6_PP %>% group_by(VBCLOSC1) %>% summarise(n=n()) %>% print()
DB_SINAN_6_PP %>% group_by(VBCLOSC2) %>% summarise(n=n()) %>% print()
DB_SINAN_6_PP %>% group_by(VBCLOSC3) %>% summarise(n=n()) %>% print()
DB_SINAN_6_PP %>% group_by(VBCLOSC4) %>% summarise(n=n()) %>% print()
DB_SINAN_6_PP %>% group_by(VBCLOSC5) %>% summarise(n=n()) %>% print()
DB_SINAN_6_PP %>% group_by(VBCLOSC6) %>% summarise(n=n()) %>% print()


baciloscopias <- DB_SINAN_6_PP %>%
  summarise(
    total_registros = n(),
    VBCLOSC1_completo = sum(!is.na(VBCLOSC1) & VBCLOSC1 != ""),
    VBCLOSC2_completo = sum(!is.na(VBCLOSC2) & VBCLOSC2 != ""),
    VBCLOSC3_completo = sum(!is.na(VBCLOSC3) & VBCLOSC3 != ""),
    VBCLOSC4_completo = sum(!is.na(VBCLOSC4) & VBCLOSC4 != ""),
    VBCLOSC5_completo = sum(!is.na(VBCLOSC5) & VBCLOSC5 != ""),
    VBCLOSC6_completo = sum(!is.na(VBCLOSC6) & VBCLOSC6 != "")
  ) %>%
  mutate(
    VBCLOSC1_percent = round((VBCLOSC1_completo* 100) / total_registros , 2),
    VBCLOSC2_percent = round((VBCLOSC2_completo* 100) / total_registros , 2),
    VBCLOSC3_percent = round((VBCLOSC3_completo* 100) / total_registros , 2),
    VBCLOSC4_percent = round((VBCLOSC4_completo* 100) / total_registros , 2),
    VBCLOSC5_percent = round((VBCLOSC5_completo* 100) / total_registros , 2),
    VBCLOSC6_percent = round((VBCLOSC6_completo* 100) / total_registros , 2)
  )

# 4. Imprime os resultados no console sem truncamento
print(baciloscopias, n = Inf, width = Inf)


#============== (CALCULAR DIFERENÇA ENTRE DATA NOTIF E DATA DIAG) =================#

DB_SINAN_6_PP %>%  names()  %>% sort()
DB_SINAN_0_ORG %>%  names()  %>% sort()
DB_SINAN_6_PP %>% group_by(VDTNOT) %>% summarise(n=n()) %>% print()    #Data de Notificação
DB_SINAN_6_PP %>% group_by(VDTDIAG) %>% summarise(n=n()) %>% print()   #Data de diagnostico

# Calcular a diferença de dias entre a notificação e o diagnóstico
DB_SINAN_6_PP <- DB_SINAN_6_PP %>%
  mutate(DIAS_ATRASO = as.numeric(VDTNOT - VDTDIAG))

DB_SINAN_6_PP %>% group_by(DIAS_ATRASO) %>% summarise(n=n()) %>% view()   

# Calcular as estatísticas:
# 1. Percentual de casos notificados em até 7 dias após o diagnóstico
perc_ate7 <- mean(DB_SINAN_6_PP$DIAS_ATRASO <= 7, na.rm = TRUE) * 100

# 2. Mediana dos dias de atraso
mediana_atraso <- median(DB_SINAN_6_PP$DIAS_ATRASO, na.rm = TRUE)
media_dias_atraso <- mean(DB_SINAN_6_PP$DIAS_ATRASO, na.rm = TRUE)

# 3. Percentual de casos notificados no mesmo dia (dias_atraso == 0)
perc_0 <- mean(DB_SINAN_6_PP$DIAS_ATRASO == 0, na.rm = TRUE) * 100

# Imprimir os resultados
cat("No período estudado, as notificações foram realizadas em até 7 dias após a data do diagnóstico em",
    round(perc_ate7, 1), "% dos casos.\n")
cat("O número mediano de dias de atraso da notificação foi", mediana_atraso,
    ", demonstrando que metade dos casos foram notificados no mesmo dia (", round(perc_0, 1), "%).\n")


#============== (CALCULAR o Intervalo interquartílico IQR) =================#

# Calcular o primeiro e o terceiro quartil
quartis <- quantile(DB_SINAN_6_PP$DIAS_ATRASO, probs = c(0.25, 0.75), na.rm = TRUE)
Q1 <- quartis[1]
Q3 <- quartis[2]

# Calcular o intervalo interquartílico (IQR)
iqr <- Q3 - Q1   # ou, alternativamente:
iqr2 <- IQR(dias, na.rm = TRUE)

# Imprimir os resultados
cat("Q1 =", Q1, "\n")
cat("Q3 =", Q3, "\n")
cat("Intervalo interquartílico =", iqr, "\n")

#============== (CALCULAR A OPORTUNIDADE DE NOTIFICAÇÃO POR TIPO DE ENTRADA) =================#
oportunidade <- DB_SINAN_6_PP %>%
  mutate(tipo_entrada = ifelse(VTRAT == 1, "Caso novo", "Demais")) %>%
  group_by(tipo_entrada) %>%
  summarise(
    total = n(),
    notif_ate7 = sum(DIAS_ATRASO <= 7, na.rm = TRUE),
    perc_notif_ate7 = round((notif_ate7 / total) * 100, 1)
  )

cat("Oportunidade da Notificação por Tipo de Entrada:\n")
print(oportunidade, n = Inf, width = Inf)
# Espera-se obter cerca de 74,6% para "Caso novo" e 49,5% para "Demais".

#================================ 13 (Municípios sem Notificações) ================================#
notif_por_mun <- DB_SINAN_6_PP %>%
  group_by(VCMUN) %>%
  summarise(casos = n())

view(notif_por_mun)

# carregar o banco de municipios do amazonas
municipios_am <- read_csv("biblioteca/municipios_am.csv",locale = locale(encoding = "latin1")) 

# Em seguida, realizamos um left join com a lista completa:
todos_mun <- municipios_am %>%
  left_join(notif_por_mun, by = "VCMUN") %>%
  mutate(casos = ifelse(is.na(casos), 0, casos))

# Agora, quantos municípios tiveram zero casos:
mun_sem_notif <- todos_mun %>% filter(casos <= 50)
qtd_mun_sem <- nrow(mun_sem_notif)
total_mun   <- nrow(todos_mun)
perc_mun_sem <- round((qtd_mun_sem / total_mun) * 100, 1)

cat("\nMunicípios abaixo de 50 Notificações:\n")
cat("Número de municípios abaixo de 50 notificações:", qtd_mun_sem, "\n")
cat("Percentual de municípios abaixo de 50 notificações:", perc_mun_sem, "%\n")

#================================ 14 (Notificações realizadas nos Municípios de residencia) ================================#
DB_SINAN_6_PP %>% group_by(VCMUN) %>% summarise(n=n()) %>% view()   #Data de diagnostico

notif_res <- DB_SINAN_6_PP %>%
  mutate(notif_no_res = (VCMUN == ID_MUNIC_2)) %>%
  summarise(
    total = n(),
    notif_no_res_count = sum(notif_no_res, na.rm = TRUE),
    perc_notif_no_res = round((notif_no_res_count / total) * 100, 1)
  )

cat("\nNotificação realizada no Município de Residência:\n")
print(notif_res, n = Inf, width = Inf)
