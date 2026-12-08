# ==============================================================================
# DADOS DA BALANÇA COMERCIAL BRASILEIRA
# Objetivo: 
# 1. Download, Agregação e Transformação NCM do Comex Stat (Exportações e Importações)
# 2. Extração do Boletim Focus via API do BCB (Expectativas de Mercado)
# 3. Consolidação do Nível 0 (Totais) para Teste de Cointegração no OxMetrics
# ==============================================================================

# 1. PACOTES NECESSÁRIOS
# install.packages(c("tidyverse", "openxlsx", "stringr", "rbcb", "writexl", "lubridate"))
library(tidyverse)
library(openxlsx)
library(stringr)
library(rbcb)
library(writexl)
library(lubridate)

# ==============================================================================
# PARTE I: COMEX STAT (FLUXO OBSERVADO)
# ==============================================================================

# CONFIGURAÇÕES GERAIS COMEX
anos_analise <- 1997:2026
url_base <- "https://balanca.economia.gov.br/balanca/bd/comexstat-bd/ncm/"

pasta_base <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Dados"
pasta_exp <- file.path(pasta_base, "Exportação")
pasta_imp <- file.path(pasta_base, "Importação")

if (!dir.exists(pasta_exp)) dir.create(pasta_exp, recursive = TRUE)
if (!dir.exists(pasta_imp)) dir.create(pasta_imp, recursive = TRUE)

# Exportação para o OxMetrics (.DAT): dimensões, início da série (1997m1, mensal) e nomes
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

# Download anual do Comex Stat, agregação por nível da NCM e gravação dos .dat
processar_fluxo <- function(tipo_op, pasta_trabalho) {
  
  cat("\n======================================================\n")
  cat("INICIANDO PROCESSAMENTO COMEX STAT:", tipo_op, "\n")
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
      dados_ano <- read_csv2(caminho_local, 
                             col_select = c(CO_NCM, CO_ANO, CO_MES, VL_FOB), 
                             col_types = cols(CO_NCM = col_character(), CO_ANO = col_double(),
                                              CO_MES = col_double(), VL_FOB = col_double()),
                             show_col_types = FALSE)
      lista_dados[[as.character(ano)]] <- dados_ano
    }
  }
  
  if (length(lista_dados) == 0) return(message("Nenhum dado encontrado para ", tipo_op))
  
  # Empilha os dados e divide por 10^9 (bilhão) para igualar a escala do Focus
  df_bruto <- bind_rows(lista_dados) %>%
    mutate(VL_FOB = VL_FOB / 1000000000)
  
  cat("\nAgregando dados por NCM (1, 2, 3 e 4 Dígitos)...\n")
  
  abas_excel <- list()
  df_wide_list <- list()
  niveis <- 1:4
  
  for (n in niveis) {
    nome_nivel <- paste0("NCM_", n)
    
    df_agregado <- df_bruto %>%
      mutate(NCM_Nivel = substr(CO_NCM, 1, n)) %>% 
      group_by(CO_ANO, CO_MES, NCM_Nivel) %>%
      summarise(VL_FOB = sum(VL_FOB, na.rm = TRUE), .groups = 'drop') %>%
      arrange(CO_ANO, CO_MES, NCM_Nivel)
    
    abas_excel[[paste(n, "Digito(s)")]] <- df_agregado
    
    df_wide <- df_agregado %>%
      mutate(
        Mes_Formatado = str_pad(CO_MES, width = 2, pad = "0"),
        Data = paste(CO_ANO, Mes_Formatado, sep = "-")
      ) %>%
      select(-CO_ANO, -CO_MES, -Mes_Formatado) %>%
      pivot_wider(names_from = NCM_Nivel, values_from = VL_FOB,
                  names_glue = "VL_FOB_NCM_{.name}", values_fill = 0) %>%
      arrange(Data)
    
    df_wide_list[[nome_nivel]] <- df_wide
  }
  
  cat("Exportando arquivos finais...\n")
  caminho_excel <- file.path(pasta_trabalho, paste0("Agregado_", tipo_op, ".xlsx"))
  write.xlsx(abas_excel, file = caminho_excel, overwrite = TRUE)
  
  for (n in niveis) {
    nome_nivel <- paste0("NCM_", n)
    df_w <- df_wide_list[[nome_nivel]]
    
    write_csv(df_w, file.path(pasta_trabalho, paste0(tipo_op, "_", nome_nivel, "_Wide.csv")))
    salvar_em_dat(df_w, file.path(pasta_trabalho, paste0(tipo_op, "_", nome_nivel, ".dat")))
  }
  cat(" -> Arquivos gerados na pasta", pasta_trabalho, "\n")
  
  # Calcula o Total Mensal Consolidado (Nível 0) 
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
# PARTE II: BOLETIM FOCUS (EXPECTATIVAS DE MERCADO)
# ==============================================================================

executar_pipeline_focus <- function() {
  
  cat("\n======================================================\n")
  cat("INICIANDO PROCESSAMENTO FOCUS (EXPECTATIVAS)\n")
  cat("======================================================\n")
  
  pasta_focus <- file.path(pasta_base, "Focus")
  if (!dir.exists(pasta_focus)) dir.create(pasta_focus, recursive = TRUE)
  
  cat("Baixando dados do Boletim Focus via API do BCB...\n")
  trade_balance <- get_annual_market_expectations(
    indic = 'Balança comercial',
    start_date = '2001-01-01',
    end_date = '2025-12-31'
  )
  
  processar_focus <- function(df_completo, indicador_nome) {
    df_final <- df_completo %>%
      filter(indic_detail == indicador_nome, base == 0) %>%
      select(date, reference_date, median) %>%
      mutate(year_month = format(as.Date(date), "%Y-%m")) %>%
      group_by(year_month, reference_date) %>%
      slice_max(order_by = date, n = 1, with_ties = FALSE) %>% # Pega a última divulgação do mês
      ungroup() %>%
      arrange(date) %>%
      mutate(
        ano_atual = ifelse(year(date) == reference_date, 1, 0),
        ano_subsequente = ifelse(year(date) + 1 == reference_date, 1, 0)
      ) %>%
      select(date, reference_date, median, ano_atual, ano_subsequente)
    
    return(df_final)
  }
  
  cat("Processando Exportações, Importações e Saldo...\n")
  exports_focus <- processar_focus(trade_balance, "Exportações")
  imports_focus <- processar_focus(trade_balance, "Importações")
  saldo_focus <- processar_focus(trade_balance, "Saldo")
  
  cat("Salvando planilhas na pasta de destino...\n")
  write_xlsx(exports_focus, file.path(pasta_focus, "exp-focus.xlsx"))
  write_xlsx(imports_focus, file.path(pasta_focus, "imp-focus.xlsx"))
  write_xlsx(saldo_focus, file.path(pasta_focus, "saldo_focus.xlsx"))
  
  cat(" -> Arquivos do Focus gerados na pasta", pasta_focus, "\n")
}

# ==============================================================================
# EXECUÇÃO CENTRALIZADA
# ==============================================================================

# 1. Processa a árvore de Exportações e captura o Total Mensal
df_exp_total <- processar_fluxo(tipo_op = "EXP", pasta_trabalho = pasta_exp)

# 2. Processa a árvore de Importações e captura o Total Mensal
df_imp_total <- processar_fluxo(tipo_op = "IMP", pasta_trabalho = pasta_imp)

# 3. Consolidação das duas séries e gravação do .DAT para Cointegração
cat("\n======================================================\n")
cat("CONSOLIDANDO NÍVEL 0 PARA O TESTE DE COINTEGRAÇÃO\n")
cat("======================================================\n")

df_cointegra <- full_join(df_exp_total, df_imp_total, by = "Data", suffix = c("_EXP", "_IMP")) %>%
  rename(EXP_TOTAL = TOTAL_EXP, IMP_TOTAL = TOTAL_IMP) %>%
  arrange(Data) %>%
  mutate(across(c(EXP_TOTAL, IMP_TOTAL), ~replace_na(., 0)))

caminho_cointegra_dat <- file.path(pasta_base, "BALANCA_TOTAL_COINTEGRACAO.dat")
salvar_em_dat(df_cointegra, caminho_cointegra_dat)

cat(" -> Arquivo para o teste de Johansen gerado em:\n")
cat("   ", caminho_cointegra_dat, "\n")

# 4. Processa o Benchmark (Focus)
executar_pipeline_focus()
