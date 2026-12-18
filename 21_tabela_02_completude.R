#-------------------------------------------------------------------------------#
# SCRIP: TABELA COMPLETUDE                                                      #
# Autor: Sandro Figueira Moreira         Ambiente: TESTE                        #
# Projeto: Doutorado em Saúde Pública (DASPAM)                                  #
# Laboratório: LABDATA/FMT                                                      #
# Cidade: Manaus/AM                                                             #
#-------------------------------------------------------------------------------#
#################################################################################

# ========================== tabela 01 ======================================================================
# Carregar os pacotes necessários
if(!require(tidyverse)) install.packages("tidyverse");library(tidyverse)
if(!require(reshape2)) install.packages("reshape2");library(reshape2)
if(!require(viridis)) install.packages("viridis");library(viridis)
if(!require(lmtest)) install.packages("lmtest");library(lmtest)
if(!require(broom)) install.packages("broom");library(broom)
if(!require(knitr)) install.packages("knitr");library(knitr)
if(!require(kableExtra)) install.packages("kableExtra");library(kableExtra)

####### PASSO 01 #######  - Carregadno o banco 
#====>  SINAN [48.981, 148]
DB_SINAN_2_FIL <- read_csv2("temp/DB_SINAN_2_FILT.VF_CCD.csv",locale = locale(encoding = "latin1")) 

# 1º Ponto de Conversão da base SINAN
DB_SINAN_ART1 <- DB_SINAN_1_PDR

# Criar a variável VIDADE_ANO Supondo que o seu data frame se chame DB_SINAN_2_FIL
DB_SINAN_ART1 <- DB_SINAN_ART1 %>%
  # Remove registros onde VDTNOT ou VDTNASC são NA ou não preenchidos
  filter(!is.na(VDTNOT) & !is.na(VDTNASC)) %>%
  # Converte as colunas de datas para o formato Date (se já não estiverem)
  mutate(
    VDTNOT = as.Date(VDTNOT),
    VDTNASC = as.Date(VDTNASC)
  ) %>%
  # Calcula a idade em anos usando a função interval do lubridate
  mutate(VIDAD_ANO = floor(time_length(interval(VDTNASC, VDTNOT), "years"))) 

# 1. Definir os campos essenciais (variáveis de interesse)
vars <- c("VTRAT", "FORMA", "VBCLOSC_E", "VCULTE", "VHIV", "VSEX", 
          "VRACA", "VESCOL", "VIDAD_ANO", "ID_MN_RESI", "ID_OCUPA_N", 
          "SITUA_ENCE",  "VHSTPATOL","VTEST_MOL", "AGRAVALCOO", "AGRAVDIABE",  "AGRAVAIDS", 
          "AGRAVDOENC", "AGRAVOUTRA", "AGRAVDROGA",  "AGRAVTABAC", "AGRAVOUTDE",
          "VPOP_ENC", "VPOP_IMG", "VPOP_RUA", "VPROF_SAUDE" ,
          "VBCLOSC1", "VBCLOSC2", "VBCLOSC4", "VBCLOSC6", "BAC_APOS_6")

# 2. Ler o arquivo CSV e filtrar o período de 2007 a 2021
# sinan <- read.csv("DB SINAN 4 DDPF PRE-PROCESSADO.csv", stringsAsFactors = FALSE)
DB_SINAN_ART1$NU_ANO <- as.numeric(DB_SINAN_ART1$NU_ANO)  # Certifique-se de que o ano esteja numérico

DB_SINAN_ART1 <- DB_SINAN_ART1 %>% 
  filter(NU_ANO >= 2007 & NU_ANO <= 2021)

# 3. Calcular a completude (percentual de preenchimento) para cada variável por ano  
completeness_long <- DB_SINAN_ART1 %>%
  group_by(NU_ANO) %>%
  summarise(across(all_of(vars), ~ mean(!is.na(.) & . != "", na.rm = TRUE) * 100)) %>%
  pivot_longer(cols = -NU_ANO, names_to = "var_essencial", values_to = "pct")

# 4. Transformar para formato wide: cada linha é uma variável e cada coluna é um ano
completeness_wide <- completeness_long %>% pivot_wider(names_from = NU_ANO, values_from = pct)
# completeness_wide %>% print(n=31)

# colocando NA onde não há informações de dados estatísticos (C)
# Vetores com linhas e colunas alvo
linhas_alvo <- c(14, 20, 21, 23, 24, 25, 26)
colunas_alvo <- as.character(2007:2014)
completeness_wide[linhas_alvo, colunas_alvo] <- NA

# 5. Calcular a média de completude no período 2007-2021 para cada variável
completeness_wide <- completeness_wide %>%
  rowwise() %>%
  mutate(`2007-2021` = mean(c_across(`2007`:`2021`), na.rm = TRUE)) %>%
  ungroup()

# 7. Juntar as informações de completude com as estatísticas de regressão
final_table <- completeness_wide 

# 8. Reordenar as linhas conforme a ordem desejada
order_vars <-  c("VTRAT", "FORMA", "VBCLOSC_E", "VCULTE", "VHIV", "VSEX", 
                 "SITUA_ENCE",  "VHSTPATOL","VTEST_MOL", "AGRAVALCOO", "AGRAVDIABE",  "AGRAVAIDS",
                 "AGRAVDOENC", "AGRAVOUTRA", "AGRAVDROGA",  "AGRAVTABAC", "AGRAVOUTDE",
                 "VPOP_ENC", "VPOP_IMG", "VPOP_RUA", "VPROF_SAUDE" ,
                 "VBCLOSC1", "VBCLOSC2", "VBCLOSC4", "VBCLOSC6", "BAC_APOS_6",
                 "VRACA", "VESCOL", "VIDAD_ANO", "ID_MN_RESI", "ID_OCUPA_N")

final_table <- final_table %>%
  mutate(var_essencial = factor(var_essencial, levels = order_vars)) %>%
  arrange(var_essencial)

final_table <- final_table %>%
  mutate(resultado = case_when(
    `2007-2021` >= 95             ~ "excelente",
    `2007-2021` >= 90 & `2007-2021` <= 94 ~ "boa",
    `2007-2021` >= 70 & `2007-2021` <= 89 ~ "regular",
    `2007-2021` >= 50 & `2007-2021` <= 69 ~ "ruim",
    `2007-2021` <= 49             ~ "muito ruim"
  ))

# Exibir a tabela final
print(final_table, n = Inf, width = Inf)

tabela_formatada <- final_table %>%
  rename(
    `Variável Essencial`       = var_essencial,
    `2007`                     = `2007`,
    `2008`                     = `2008`,
    `2009`                     = `2009`,
    `2010`                     = `2010`,
    `2011`                     = `2011`,
    `2012`                     = `2012`,
    `2013`                     = `2013`,
    `2014`                     = `2014`,
    `2015`                     = `2015`,
    `2016`                     = `2016`,
    `2017`                     = `2017`,
    `2018`                     = `2018`,
    `2019`                     = `2019`,
    `2020`                     = `2020`,
    `2021`                     = `2021`,
    # Aqui renomeamos a coluna "Média (2007-2021)" para "2007-2021"
    `2007-2021`                = `2007-2021`,
    `Classificação`            = resultado) %>%
  # (Opcional) Arredondar demais colunas numéricas
  mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
  # Selecionar e reordenar as colunas, removendo as que foram unificadas
  select(
    `Variável Essencial`,
    `2007`, `2008`, `2009`, `2010`, `2011`, `2012`, `2013`, `2014`, `2015`, 
    `2016`, `2017`, `2018`, `2019`, `2020`, `2021`,
    `2007-2021`,       # antes "Média (2007-2021)"
    `Classificação`  )

# Exibir a tabela em HTML com kableExtra
tabela_formatada %>%
  kable(
    format = "html",
    caption = "Completude dos campos de notificação de tuberculose por município – Amazonas (2007–2021)"
  ) %>%
  kable_styling(
    bootstrap_options = c("striped", "hover", "condensed", "responsive"),
    full_width = FALSE,
    position = "center"
  ) %>%
  # Ajustar o cabeçalho agrupado:
  # onde estava "Média do Período", agora será "Média"
  add_header_above(
    c(
      " " = 1,                       # 'Variável Essencial'
      "Completude (%) por Ano" = 15, # colunas de 2007 a 2021
      "Média" = 1,                   # "2007-2021"
      " " = 1                      # 'Classificação'
    )
  )

tabela_formatada %>% print(n=31)
tabela_formatada <- tabela_formatada %>% rename('2022'= `2007-2021`)

#>>>>>>>>>>>>>>> PLOTAR O HEATMAP <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# Reestruturar a tabela em formato longo
tabela_long <- tabela_formatada %>%
  pivot_longer(cols = `2007`:`2022`, names_to = "Ano", values_to = "Valor")

# Reverter ordem dos fatores para melhor visualização no eixo y
tabela_long <- tabela_long %>%
  mutate(`Variável Essencial` = fct_rev(`Variável Essencial`))

# Heatmap com classificação e percentuais ajustados
ggplot(tabela_long, aes(x = Ano, y = `Variável Essencial`, fill = Valor)) +
  geom_tile(color = "white") +
  
  # Percentual dentro das células um pouco à direita
  geom_text(aes(label = round(Valor, 1)), hjust = 0.5, size = 2.8) +
  
  # scale_fill_distiller(palette = "Reds", direction = 1, na.value = "grey90", name = "Percentual") +
  scale_fill_gradientn(
    # colours = c("#FFFFFF", "#FBCFC0", "#F7A18B", "#F2715F", "#FF0000"),
    # colours = c("#FFFFFF", "#FDC67E", "#F58C63", "#F2715F", "#fa0a0a"),
    colours = c("#fa0a0a", "#F58C63","#BFD7CB", "#99CE88",  "#00A859"  ),
    values = scales::rescale(c(0,  25,  50,  75,  100)),  # opcional: controla distribuição
    na.value = "grey80",
    name = "Percentual"
  )
  
  labs(
    title = "Heatmap de Completude por Variável e Ano (2007–2021)",
    x = "Ano",
    y = "Variável Essencial"
  ) +
  
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.text.y = element_text(size = 7),
    plot.margin = margin(5.5, 40, 5.5, 90),  # espaço à esquerda
    legend.position = "right"
  ) +
  
  coord_cartesian(clip = "off")  # permite escrever fora da área do gráfico