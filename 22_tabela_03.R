#-------------------------------------------------------------------------------#
# SCRIP: TABELA 03                                                              #
# Autor: Sandro Figueira Moreira         Ambiente: TESTE                        #
# Projeto: Doutorado em Saúde Pública (DASPAM)                                  #
# Laboratório: LABDATA/FMT                                                      #
# Cidade: Manaus/AM                                                             #
#-------------------------------------------------------------------------------#
#################################################################################

# Carregando Bibliotecas
if(!require(tidyverse)) install.packages("tidyverse");library(tidyverse)
if(!require(foreign)) install.packages("foreign");library(foreign)
if(!require(broom)) install.packages("broom");library(broom)
if(!require(lmtest)) install.packages("lmtest");library(lmtest)
if(!require(knitr)) install.packages("knitr");library(knitr)
if(!require(kableExtra)) install.packages("kableExtra");library(kableExtra)

# ####### PASSO 01 #######  - Carregadno o banco 
#====>  SINAN [48.194, 150]
DB_SINAN_5_PP <- read_csv2("temp/DB_SINAN_4_DDPF.VF_R.csv",locale = locale(encoding = "latin1")) 

# # carregar o banco de municipios do amazonas
municipios_am <- read_csv("biblioteca/municipios_am.csv",locale = locale(encoding = "latin1")) 

sinan <- DB_SINAN_5_PP
mun <- municipios_am

## Garantir que os códigos dos municípios sejam caracteres para facilitar a junção
sinan$VCMUN <- as.character(sinan$VCMUN)
mun$VCMUN <- as.character(mun$VCMUN)

# 2. Definir o mapeamento das variáveis para os rótulos desejados
# A coluna da tabela final "municipios" virá do arquivo mun (não deve ser modificada)
var_map <- c(
  "Sexo (%)"            = "VSEX",
  "Tratamento (%)"      = "VTRAT",
  "Forma (%)"           = "FORMA",
  "Bacilosc. Diagn. (%)"= "VBCLOSC_E",
  "Cultura (%)"         = "VCULTE",
  "HIV (%)"             = "VHIV",
  "Raça/Cor (%)"        = "VRACA",
  "Escolaridade (%)"    = "VESCOL",
  "Alcoolismo (%)"      = "AGRAVALCOO",
  "Diabetes (%)"        = "AGRAVDIABE",
  "Aids (%)"            = "AGRAVAIDS",
  "Bacilosc.2 (%)"      = "VBCLOSC2",
  "Bacilosc.4 (%)"      = "VBCLOSC4",
  "Bacilosc.6 (%)"      = "VBCLOSC6"
)

# 3. Função para calcular a completude de um vetor, retornando uma string no formato "XX.X% (n/total)"
fmt_pct <- function(x) {
  total <- length(x)
  filled <- sum(!is.na(x) & x != "")
  pct <- round((filled / total) * 100, 1)
  paste0(pct, "% (", filled, "/", total, ")")
}

# 4. Para cada município, calcular a completude de cada variável de interesse
# Agrupa o SINAN pelo código do município (VCMUN) e aplica a função a cada variável listada em var_map
completeness_by_mun <- sinan %>%
  group_by(VCMUN) %>%
  summarise(across(all_of(unname(var_map)), ~ fmt_pct(.x))) %>%
  ungroup()

# 5. Juntar as informações de completude com a lista de municípios (mun)
# O arquivo "mun" já contém a coluna "municipios" e o código "VCMUN"
final_table <- mun %>%
  left_join(completeness_by_mun, by = "VCMUN") %>%
  # Se algum município não tiver registros, preenche com "0% (0/0)"
  mutate(across(all_of(unname(var_map)), ~ ifelse(is.na(.), "0% (0/0)", .))) %>%
  # Renomear as colunas de completude: as colunas que têm os nomes originais (ex.: "VSEX") serão renomeadas
  rename_at(vars(all_of(unname(var_map))), ~ names(var_map)) %>%
  # Seleciona as colunas na ordem desejada: a primeira coluna "municipios" e, em seguida, as variáveis na ordem do var_map
  select(municipios, all_of(names(var_map)))

# escrever o resultado
write.csv2(final_table,'temp/tabela02.1.csv',row.names=FALSE)

# 6. Exibir a tabela completa final utilizando kableExtra
final_table %>%
  kable("html", caption = "Completude dos campos de notificação de tuberculose por município – Amazonas") %>%
  kable_styling(bootstrap_options = c("striped", "hover", "condensed", "responsive"),
                full_width = FALSE, position = "center")

# CRIAÇÃO DA TABELA APENAS DOS MUNICIPIOS DE INTERESSE: 
# Lista de municípios de interesse
municipios_interesse <- c("Manaus", "Manacapuru", "Parintins", "Tabatinga", 
                          "Itacoatiara", "Tefe", "Sao Gabriel da Cachoeira", 
                          "Coari", "Maues")

# 5. Juntar as informações de completude com a lista de municípios (mun)
final_table <- mun %>%
  left_join(completeness_by_mun, by = "VCMUN") %>%
  # Se algum município não tiver registros, preenche com "0% (0/0)"
  mutate(across(all_of(unname(var_map)), ~ ifelse(is.na(.), "0% (0/0)", .))) %>%
  # Renomear as colunas de completude: as colunas que têm os nomes originais (ex.: "VSEX") serão renomeadas
  rename_at(vars(all_of(unname(var_map))), ~ names(var_map)) %>%
  # Seleciona as colunas na ordem desejada: a primeira coluna "municipios" e, em seguida, as variáveis na ordem do var_map
  select(municipios, all_of(names(var_map))) %>%
  # Filtrar apenas os municípios de interesse
  filter(municipios %in% municipios_interesse)

# Escrever o resultado
write.csv2(final_table, 'temp/tabela02.1.csv', row.names = FALSE)

# Exibir a tabela final utilizando kableExtra
final_table %>%
  kable("html", caption = "Completude dos município com mais notificações do Amazonas") %>%
  kable_styling(bootstrap_options = c("striped", "hover", "condensed", "responsive"),
                full_width = FALSE, position = "center")
