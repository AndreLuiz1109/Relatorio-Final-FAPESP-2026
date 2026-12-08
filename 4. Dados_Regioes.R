# ==============================================================================
# DADOS DA BALANÇA COMERCIAL BRASILEIRA (COM HIERARQUIA CRUZADA: NCM x REGIÃO)
# Objetivo: 
# 1. Download de Exportações/Importações e do Dicionário de Países
# 2. Agrupamento dos países em 5 Macrorregiões Econômicas
# 3. Transformação para formato Wide cruzando NCM e Região
# 4. Extração do Focus e Consolidação da Âncora Macro (Nível 0)
# ==============================================================================

# 1. PACOTES NECESSÁRIOS
library(tidyverse)
library(openxlsx)
library(stringr)
library(rbcb)
library(writexl)
library(lubridate)
library(stringi)
library(dplyr)

# ==============================================================================
# PARTE I: CONFIGURAÇÕES E DICIONÁRIO DE PAÍSES
# ==============================================================================

anos_analise <- 1997:2026
url_base <- "https://balanca.economia.gov.br/balanca/bd/comexstat-bd/ncm/"
url_pais <- "https://balanca.economia.gov.br/balanca/bd/tabelas/PAIS.csv"

pasta_base <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Dados_Regioes"
pasta_exp <- file.path(pasta_base, "Exportação")
pasta_imp <- file.path(pasta_base, "Importação")

if (!dir.exists(pasta_exp)) dir.create(pasta_exp, recursive = TRUE)
if (!dir.exists(pasta_imp)) dir.create(pasta_imp, recursive = TRUE)

# Download e Classificação do Dicionário de Países
caminho_pais <- file.path(pasta_base, "PAIS.csv")
if (!file.exists(caminho_pais)) {
  message("Baixando Dicionário de Países...")
  download.file(url = url_pais, destfile = caminho_pais, mode = "wb", quiet = TRUE)
}

# Lê o dicionário e cria as Regiões
df_dic_pais <- read_csv2(caminho_pais, locale = locale(encoding = "Latin1"), show_col_types = FALSE) %>%
  mutate(
    NO_PAIS_UPPER = toupper(stri_trans_general(NO_PAIS, "Latin-ASCII")),
    REGIAO = case_when(
      # AMÉRICA DO NORTE: EUA e Canadá
      str_detect(NO_PAIS_UPPER, "ESTADOS UNIDOS|CANADA") ~ "AM_NORTE",
      
      # AMÉRICA LATINA E CARIBE (inclui o México)
      str_detect(NO_PAIS_UPPER, "ARGENTINA|CHILE|URUGUAI|PARAGUAI|MEXICO|COLOMBIA|PERU|BOLIVIA|EQUADOR|VENEZUELA|PANAMA|COSTA RICA|CUBA|HONDURAS|GUATEMALA|EL SALVADOR|NICARAGUA|REPUBLICA DOMINICANA|BAHAMAS|JAMAICA") ~ "AM_LATINA",
      
      # EUROPA (inclui o Leste Europeu e a Rússia)
      str_detect(NO_PAIS_UPPER, "ALEMANHA|PAISES BAIXOS|HOLANDA|FRANCA|ITALIA|ESPANHA|REINO UNIDO|INGLATERRA|BELGICA|SUIÇA|PORTUGAL|SUECIA|RUSSIA|DINAMARCA|IRLANDA|AUSTRIA|POLONIA|FINLANDIA|NORUEGA|GRECIA|HUNGRIA|REPUBLICA TCHECA|TCHECA|UCRANIA|ROMENIA|BULGARIA|CROACIA") ~ "EUROPA",
      
      # ÁSIA E ORIENTE MÉDIO
      str_detect(NO_PAIS_UPPER, "CHINA|JAPAO|COREIA|INDIA|TAIWAN|HONG KONG|VIETNA|CINGAPURA|SINGAPURA|THAILANDIA|TAILANDIA|MALASIA|INDONESIA|FILIPINAS|PAQUISTAO|BANGLADESH|EMIRADOS|ARABIA SAUDITA|CATAR|KOWEIT|COVEITE|IRA|IRAQUE|ISRAEL|TURQUIA|OMAN") ~ "ASIA",
  
      # RESTO DO MUNDO: África, Oceania e demais códigos não classificados acima
      TRUE ~ "RESTO_MUNDO"
    )
  ) %>%
  select(CO_PAIS, REGIAO)

# Função Auxiliar: Exportação para o OxMetrics (.DAT)
salvar_em_dat <- function(df, caminho_dat) {
  if("Data" %in% names(df)) df <- df %>% select(-Data)
  
  file_conn <- file(caminho_dat, open = "w")
  writeLines(paste(nrow(df), ncol(df)), file_conn)
  writeLines("1997 1 12", file_conn) 
  writeLines(paste(names(df), collapse = " "), file_conn)
  close(file_conn)
  
  write.table(df, file = caminho_dat, append = TRUE, quote = FALSE, sep = " ", 
              row.names = FALSE, col.names = FALSE)
}

# ==============================================================================
# PARTE II: COMEX STAT (CRUZAMENTO NCM x REGIÃO)
# ==============================================================================

processar_fluxo_regional <- function(tipo_op, pasta_trabalho) {
  
  cat("\n======================================================\n")
  cat("PROCESSANDO COMEX STAT (NCM x REGIÃO):", tipo_op, "\n")
  cat("======================================================\n")
  
  lista_dados <- list()
  
  for (ano in anos_analise) {
    arquivo_nome <- paste0(tipo_op, "_", ano, ".csv")
    url_completa <- paste0(url_base, arquivo_nome)
    caminho_local <- file.path(pasta_trabalho, arquivo_nome)
    
    if (!file.exists(caminho_local)) {
      tryCatch({
        message("Baixando arquivo ausente: ", arquivo_nome)
        download.file(url = url_completa, destfile = caminho_local, mode = "wb", quiet = TRUE)
      }, error = function(e) message("[Aviso] Falha ao baixar ", arquivo_nome))
    }
    
    if (file.exists(caminho_local)) {
      message("Lendo e empilhando: ", arquivo_nome)
      # CO_PAIS é lido para o cruzamento com o dicionário de regiões
      dados_ano <- read_csv2(caminho_local, 
                             col_select = c(CO_NCM, CO_ANO, CO_MES, CO_PAIS, VL_FOB), 
                             col_types = cols(CO_NCM = col_character(), CO_ANO = col_double(),
                                              CO_MES = col_double(), CO_PAIS = col_character(), 
                                              VL_FOB = col_double()),
                             show_col_types = FALSE)
      lista_dados[[as.character(ano)]] <- dados_ano
    }
  }
  
  if (length(lista_dados) == 0) return(message("Nenhum dado encontrado."))
  
  # Empilha, junta com o dicionário de regiões e ajusta escala para bilhões
  df_bruto <- bind_rows(lista_dados) %>%
    left_join(df_dic_pais, by = "CO_PAIS") %>%
    mutate(
      REGIAO = replace_na(REGIAO, "RESTO_MUNDO"),
      VL_FOB = VL_FOB / 1000000000
    )
  
  cat("\nAgregando dados por NCM e REGIÃO...\n")
  
  abas_excel <- list()
  df_wide_list <- list()
  niveis <- 1:2 
  
  for (n in niveis) {
    nome_nivel <- paste0("NCM_", n)
    
    # Agrupamento Cruzado: NCM_Nivel + REGIAO
    df_agregado <- df_bruto %>%
      mutate(NCM_Nivel = substr(CO_NCM, 1, n)) %>% 
      group_by(CO_ANO, CO_MES, NCM_Nivel, REGIAO) %>%
      summarise(VL_FOB = sum(VL_FOB, na.rm = TRUE), .groups = 'drop') %>%
      arrange(CO_ANO, CO_MES, NCM_Nivel, REGIAO)
    
    abas_excel[[paste(n, "Digito(s)")]] <- df_agregado
    
    # Pivotagem: Cria nomes de coluna tipo "VL_FOB_10_ASIA"
    df_wide <- df_agregado %>%
      mutate(
        Mes_Formatado = str_pad(CO_MES, width = 2, pad = "0"),
        Data = paste(CO_ANO, Mes_Formatado, sep = "-")
      ) %>%
      select(-CO_ANO, -CO_MES, -Mes_Formatado) %>%
      pivot_wider(
        names_from = c(NCM_Nivel, REGIAO), 
        values_from = VL_FOB,
        names_glue = "VL_FOB_NCM_{NCM_Nivel}_{REGIAO}", 
        values_fill = 0
      ) %>%
      arrange(Data)
    
    df_wide_list[[nome_nivel]] <- df_wide
  }
  
  cat("Exportando arquivos finais...\n")
  caminho_excel <- file.path(pasta_trabalho, paste0("Agregado_Regiao_", tipo_op, ".xlsx"))
  write.xlsx(abas_excel, file = caminho_excel, overwrite = TRUE)
  
  for (n in niveis) {
    nome_nivel <- paste0("NCM_", n)
    df_w <- df_wide_list[[nome_nivel]]
    
    write_csv(df_w, file.path(pasta_trabalho, paste0(tipo_op, "_", nome_nivel, "_Regiao_Wide.csv")))
    # Salva o DAT para as previsões desagregadas (AR12 / Autometrics)
    salvar_em_dat(df_w, file.path(pasta_trabalho, paste0(tipo_op, "_", nome_nivel, "_Regiao.dat")))
  }
  
  # Calcula o Total Mensal Consolidado (Nível 0) para o VECM e STAMP 
  df_total_mensal <- df_bruto %>%
    group_by(CO_ANO, CO_MES) %>%
    summarise(TOTAL = sum(VL_FOB, na.rm = TRUE), .groups = 'drop') %>%
    mutate(
      Mes_Formatado = str_pad(CO_MES, width = 2, pad = "0"),
      Data = paste(CO_ANO, Mes_Formatado, sep = "-")
    ) %>%
    select(Data, TOTAL) %>%
    arrange(Data)
  
  return(df_total_mensal)
}

# ==============================================================================
# PARTE III: BOLETIM FOCUS
# ==============================================================================

executar_pipeline_focus <- function() {
  cat("\nProcessando FOCUS...\n")
  pasta_focus <- file.path(pasta_base, "Focus")
  if (!dir.exists(pasta_focus)) dir.create(pasta_focus, recursive = TRUE)
  
  trade_balance <- get_annual_market_expectations(indic = 'Balança comercial', start_date = '2001-01-01', end_date = '2025-12-31')
  
  processar_focus <- function(df_completo, indicador_nome) {
    df_completo %>% filter(indic_detail == indicador_nome, base == 0) %>%
      select(date, reference_date, median) %>%
      mutate(year_month = format(as.Date(date), "%Y-%m")) %>%
      group_by(year_month, reference_date) %>%
      slice_max(order_by = date, n = 1, with_ties = FALSE) %>%
      ungroup() %>% arrange(date) %>%
      mutate(ano_atual = ifelse(year(date) == reference_date, 1, 0), ano_subsequente = ifelse(year(date) + 1 == reference_date, 1, 0)) %>%
      select(date, reference_date, median, ano_atual, ano_subsequente)
  }
  
  write_xlsx(processar_focus(trade_balance, "Exportações"), file.path(pasta_focus, "exp-focus.xlsx"))
  write_xlsx(processar_focus(trade_balance, "Importações"), file.path(pasta_focus, "imp-focus.xlsx"))
  write_xlsx(processar_focus(trade_balance, "Saldo"), file.path(pasta_focus, "saldo_focus.xlsx"))
}

# ==============================================================================
# EXECUÇÃO CENTRALIZADA
# ==============================================================================

# 1. Processa cruzamento NCM x REGIÃO
df_exp_total <- processar_fluxo_regional("EXP", pasta_exp)
df_imp_total <- processar_fluxo_regional("IMP", pasta_imp)

# 2. Consolidação do Nível 0 (totais usados pelas âncoras VECM e STAMP)
cat("\n======================================================\n")
cat("CONSOLIDANDO NÍVEL 0 PARA O VECM/STAMP\n")
cat("======================================================\n")
df_cointegra <- full_join(df_exp_total, df_imp_total, by = "Data", suffix = c("_EXP", "_IMP")) %>%
  rename(EXP_TOTAL = TOTAL_EXP, IMP_TOTAL = TOTAL_IMP) %>%
  arrange(Data) %>%
  mutate(across(c(EXP_TOTAL, IMP_TOTAL), ~replace_na(., 0)))

salvar_em_dat(df_cointegra, file.path(pasta_base, "BALANCA_TOTAL_COINTEGRACAO.dat"))
cat(" -> Arquivo de totais (Nível 0) gerado.\n")

executar_pipeline_focus()
