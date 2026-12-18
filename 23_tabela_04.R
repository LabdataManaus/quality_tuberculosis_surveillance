#-------------------------------------------------------------------------------#
# SCRIP: TABELA 4                                                               #
# ATIVIDADES:                                                                   #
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
if(!require(officer)) install.packages("officer");library(officer)
if(!require(systemfonts)) install.packages("systemfonts");library(systemfonts)

# #################### CAP I - PADRONIZACAO DO BANCO SINAN #####################
#====>  SINAN [48.981, 148]
DB_SINAN_5_PP <- read_csv2("temp/DB_SINAN_2_FILT.VF_CCD.csv",locale = locale(encoding = "latin1")) 

# 1º Ponto de Conversão da base SINAN
DB_SINAN_6_PP <- DB_SINAN_5_PP

vars_bacilo <- c(
  diag = "VBCLOSC_E",
  diag_e2 = "VBCLOSC_E2",
  mes0 = "BACILOSC_O",
  mes1 = "VBCLOSC1",
  mes2 = "VBCLOSC2",
  mes3 = "VBCLOSC3",
  mes4 = "VBCLOSC4",
  mes5 = "VBCLOSC5",
  mes6 = "VBCLOSC6",
  apos6 = "BAC_APOS_6"
)

# 3. Função para resumir as categorias de baciloscopia:
#    Supondo:
#      1 = Positivo, 2 = Negativo, 3 = Não realizado, 4 = Não se aplica
#    "Não preenchido" = resto (NA, vazio ou fora desses códigos).
resumir_bacilo <- function(vec) {
  vec <- as.numeric(vec)  # Se necessário, converta para numérico
  total <- length(vec)
  
  pos <- sum(vec == 1, na.rm = TRUE)
  neg <- sum(vec == 2, na.rm = TRUE)
  nao_aplica <- sum(vec == 4, na.rm = TRUE)
  nao_real <- sum(vec == 3, na.rm = TRUE)
  
  nao_preench <- total - (pos + neg + nao_aplica + nao_real)
  
  dplyr::tibble(
    Positivo = pos,
    Negativo = neg,
    `Não se aplica` = nao_aplica,
    `Não realizado` = nao_real,
    `Não preenchido` = nao_preench,
    Total = total
  )
}

# 4. Para formatar cada contagem como "xx,x% (n/Total)"
fmt_pct <- function(n, total) {
  if (total == 0) {
    return("0,0% (0/0)")
  }
  pct <- round((n / total) * 100, 1)
  paste0(pct, "% (", n, "/", total, ")")
}

# 5. Função para montar uma linha da tabela (uma "variável") em formato tibble
montar_linha <- function(nome_var, df_cat) {
  total <- df_cat$Total[1]
  tibble::tibble(
    Variavel = nome_var,
    Positivo = fmt_pct(df_cat$Positivo, total),
    Negativo = fmt_pct(df_cat$Negativo, total),
    `Não se aplica` = fmt_pct(df_cat$`Não se aplica`, total),
    `Não realizado` = fmt_pct(df_cat$`Não realizado`, total),
    `Não preenchido` = fmt_pct(df_cat$`Não preenchido`, total)
  )
}

# 6. Gerar os resumos e montar a tabela final
#    Cada linha será uma das 7 variáveis (diagnóstico, 2º mês, 3º mês, etc.).
df_final_list <- list()


# Baciloscopia - diagnóstico
bac_diag <- resumir_bacilo(DB_SINAN_6_PP[[vars_bacilo["diag"]]])
df_final_list[[1]] <- montar_linha("Baciloscopia - diagnóstico", bac_diag)

# Baciloscopia - VBCLOSC_E2 (queremos saber que variável é essa)
bac_diag_e2 <- resumir_bacilo(DB_SINAN_6_PP[[vars_bacilo["diag_e2"]]])
df_final_list[[2]] <- montar_linha("Baciloscopia - VBCLOSC_E2", bac_diag_e2)

# Baciloscopia no 1º mês
bac_0 <- resumir_bacilo(DB_SINAN_6_PP[[vars_bacilo["mes0"]]])
df_final_list[[3]] <- montar_linha("Baciloscopia no 0º mês", bac_0)

# Baciloscopia no 1º mês
bac_1 <- resumir_bacilo(DB_SINAN_6_PP[[vars_bacilo["mes1"]]])
df_final_list[[4]] <- montar_linha("Baciloscopia no 1º mês", bac_1)

# Baciloscopia no 2º mês
bac_2 <- resumir_bacilo(DB_SINAN_6_PP[[vars_bacilo["mes2"]]])
df_final_list[[5]] <- montar_linha("Baciloscopia no 2º mês", bac_2)

# Baciloscopia no 3º mês
bac_3 <- resumir_bacilo(DB_SINAN_6_PP[[vars_bacilo["mes3"]]])
df_final_list[[6]] <- montar_linha("Baciloscopia no 3º mês", bac_3)

# Baciloscopia no 4º mês
bac_4 <- resumir_bacilo(DB_SINAN_6_PP[[vars_bacilo["mes4"]]])
df_final_list[[7]] <- montar_linha("Baciloscopia no 4º mês", bac_4)

# Baciloscopia no 5º mês
bac_5 <- resumir_bacilo(DB_SINAN_6_PP[[vars_bacilo["mes5"]]])
df_final_list[[8]] <- montar_linha("Baciloscopia no 5º mês", bac_5)

# Baciloscopia no 6º mês
bac_6 <- resumir_bacilo(DB_SINAN_6_PP[[vars_bacilo["mes6"]]])
df_final_list[[9]] <- montar_linha("Baciloscopia no 6º mês", bac_6)

# Baciloscopia após 6º mês
bac_apos6 <- resumir_bacilo(DB_SINAN_6_PP[[vars_bacilo["apos6"]]])
df_final_list[[10]] <- montar_linha("Baciloscopia após 6º mês", bac_apos6)

tabela_final <- dplyr::bind_rows(df_final_list)

# 7. Exibir a tabela final no console
print(tabela_final, n = Inf, width = Inf)

# 8. (Opcional) Exportar para Excel ou formatação adicional

write.csv2(tabela_final,'temp/tabela03.1.csv',row.names=FALSE)

# Exibir a tabela final utilizando kableExtra
tabela_final %>%
  kable("html", caption = "Completude dos município com mais notificações do Amazonas") %>%
  kable_styling(bootstrap_options = c("striped", "hover", "condensed", "responsive"),
                full_width = FALSE, position = "center")

