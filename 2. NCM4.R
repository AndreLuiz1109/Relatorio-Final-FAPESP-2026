# ===============================================================================================
# PROJETO: PREVISÃO HIERÁRQUICA DA BALANÇA COMERCIAL BRASILEIRA (ÂNCORAS VAR, VECM E STAMP; NCM1 E NCM2)
# ===============================================================================================

library(dplyr)
library(hts)
library(Matrix)
library(readxl) 
library(doParallel)
library(foreach)
library(parallel)

pasta_resultados <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Resultados"

# ==============================================================================
# ETAPA 1: PREPARAÇÃO DAS ÂNCORAS MACROECONÔMICAS (NÍVEL 0 - VAR)
# ==============================================================================
cat("\n[Etapa 1: Carregando âncoras do VAR com limite dinâmico...]\n")

caminho_base_var <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/VAR_NIVEL"
caminho_exp_xlsx <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Dados/Exportação/Agregado_EXP.xlsx"
caminho_imp_xlsx <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Dados/Importação/Agregado_IMP.xlsx"

# Definir caminhos do Histórico (usando a aba de 1 dígito para extrair a série total/macro)
df_hist_exp_ncm1_macro <- as.data.frame(read_excel(caminho_exp_xlsx, sheet = "1 Digito(s)"))
df_hist_imp_ncm1_macro <- as.data.frame(read_excel(caminho_imp_xlsx, sheet = "1 Digito(s)"))

formatar_ancora_var_dinamica <- function(df_previsao, df_historico_ncm1) {
  
  # 1. Lê a previsão macro (log-nível) e converte para nível
  df <- df_previsao
  df <- df[, -1]
  colnames(df)[1:2] <- c("Ano_Treino", "Mes_Treino")
  colnames(df)[3:26] <- paste0("h", 1:24) 
  df[, 3:26] <- exp(df[, 3:26]) 
  
  # 2. Prepara o histórico para criar a âncora dinâmica
  df_hist <- df_historico_ncm1 %>%
    group_by(CO_ANO, CO_MES) %>%
    summarise(Total_Macro = sum(VL_FOB, na.rm = TRUE), .groups = "drop") %>%
    mutate(Data = sprintf("%04d-%02d", CO_ANO, CO_MES))
  
  # 3. Teto: 1,6 x a média dos últimos 12 meses observados
  margem_crescimento <- 1.60 
  
  for (i in 1:nrow(df)) {
    ano <- df$Ano_Treino[i]
    mes <- df$Mes_Treino[i]
    data_str <- sprintf("%04d-%02d", ano, mes)
    
    idx_atual <- max(which(df_hist$Data <= data_str))
    
    if(is.infinite(idx_atual) || length(idx_atual) == 0) {
      limite_dinamico <- 45 
    } else {
      idx_inicio <- max(1, idx_atual - 11)
      historico_12m <- df_hist$Total_Macro[idx_inicio:idx_atual]
      media_12m <- mean(historico_12m, na.rm = TRUE)
      limite_dinamico <- media_12m * margem_crescimento
    }
    
    valores_linha <- as.numeric(df[i, 3:26])
    if (any(valores_linha > limite_dinamico | is.infinite(valores_linha), na.rm = TRUE)) {
      valores_linha[valores_linha > limite_dinamico | is.infinite(valores_linha)] <- limite_dinamico
      df[i, 3:26] <- as.list(valores_linha)
    }
  }
  
  return(df)
}

df_var_exp <- read.csv(file.path(caminho_base_var, "TOTAL_VAR_NIVEL_EXP.csv"))
df_var_imp <- read.csv(file.path(caminho_base_var, "TOTAL_VAR_NIVEL_IMP.csv"))

matriz_ancora_exp <- formatar_ancora_var_dinamica(df_var_exp, df_hist_exp_ncm1_macro)
matriz_ancora_imp <- formatar_ancora_var_dinamica(df_var_imp, df_hist_imp_ncm1_macro)

# ==============================================================================
# ETAPA 2: CONSTRUÇÃO DOS DICIONÁRIOS
# ==============================================================================
cat("[Etapa 2: Mapeando a árvore NCM a partir do Excel...]\n")

# Níveis NCM3 e NCM4 desativados (não usados no trabalho)
# --- Exportações ---
# df_hist_exp_ncm4 <- as.data.frame(read_excel(caminho_exp_xlsx, sheet = "4 Digito(s)"))
# df_hist_exp_ncm3 <- as.data.frame(read_excel(caminho_exp_xlsx, sheet = "3 Digito(s)"))
df_hist_exp_ncm2 <- as.data.frame(read_excel(caminho_exp_xlsx, sheet = "2 Digito(s)"))
df_hist_exp_ncm1 <- as.data.frame(read_excel(caminho_exp_xlsx, sheet = "1 Digito(s)"))

# df_hist_exp_ncm4$NCM_Nivel <- sprintf("%04d", as.numeric(df_hist_exp_ncm4$NCM_Nivel))
# df_hist_exp_ncm3$NCM_Nivel <- sprintf("%03d", as.numeric(df_hist_exp_ncm3$NCM_Nivel))
df_hist_exp_ncm2$NCM_Nivel <- sprintf("%02d", as.numeric(df_hist_exp_ncm2$NCM_Nivel))
df_hist_exp_ncm1$NCM_Nivel <- sprintf("%01d", as.numeric(df_hist_exp_ncm1$NCM_Nivel))

# Dicionários EXP
# dic_exp_ncm4 <- data.frame(NCM4 = sort(unique(df_hist_exp_ncm4$NCM_Nivel)))
# dic_exp_ncm4$NCM3 <- substr(dic_exp_ncm4$NCM4, 1, 3)
# dic_exp_ncm4$NCM2 <- substr(dic_exp_ncm4$NCM4, 1, 2)
# dic_exp_ncm4$NCM1 <- substr(dic_exp_ncm4$NCM4, 1, 1)

# dic_exp_ncm3 <- data.frame(NCM3 = sort(unique(df_hist_exp_ncm3$NCM_Nivel)))
# dic_exp_ncm3$NCM2 <- substr(dic_exp_ncm3$NCM3, 1, 2)
# dic_exp_ncm3$NCM1 <- substr(dic_exp_ncm3$NCM3, 1, 1)

dic_exp_ncm2 <- data.frame(NCM2 = sort(unique(df_hist_exp_ncm2$NCM_Nivel)))
dic_exp_ncm2$NCM1 <- substr(dic_exp_ncm2$NCM2, 1, 1)

dic_exp_ncm1 <- data.frame(NCM1 = sort(unique(df_hist_exp_ncm1$NCM_Nivel)))

# --- Importações ---
# df_hist_imp_ncm4 <- as.data.frame(read_excel(caminho_imp_xlsx, sheet = "4 Digito(s)"))
# df_hist_imp_ncm3 <- as.data.frame(read_excel(caminho_imp_xlsx, sheet = "3 Digito(s)"))
df_hist_imp_ncm2 <- as.data.frame(read_excel(caminho_imp_xlsx, sheet = "2 Digito(s)"))
df_hist_imp_ncm1 <- as.data.frame(read_excel(caminho_imp_xlsx, sheet = "1 Digito(s)"))

# df_hist_imp_ncm4$NCM_Nivel <- sprintf("%04d", as.numeric(df_hist_imp_ncm4$NCM_Nivel))
# df_hist_imp_ncm3$NCM_Nivel <- sprintf("%03d", as.numeric(df_hist_imp_ncm3$NCM_Nivel))
df_hist_imp_ncm2$NCM_Nivel <- sprintf("%02d", as.numeric(df_hist_imp_ncm2$NCM_Nivel))
df_hist_imp_ncm1$NCM_Nivel <- sprintf("%01d", as.numeric(df_hist_imp_ncm1$NCM_Nivel))

# Dicionários IMP
# dic_imp_ncm4 <- data.frame(NCM4 = sort(unique(df_hist_imp_ncm4$NCM_Nivel)))
# dic_imp_ncm4$NCM3 <- substr(dic_imp_ncm4$NCM4, 1, 3)
# dic_imp_ncm4$NCM2 <- substr(dic_imp_ncm4$NCM4, 1, 2)
# dic_imp_ncm4$NCM1 <- substr(dic_imp_ncm4$NCM4, 1, 1)

# dic_imp_ncm3 <- data.frame(NCM3 = sort(unique(df_hist_imp_ncm3$NCM_Nivel)))
# dic_imp_ncm3$NCM2 <- substr(dic_imp_ncm3$NCM3, 1, 2)
# dic_imp_ncm3$NCM1 <- substr(dic_imp_ncm3$NCM3, 1, 1)

dic_imp_ncm2 <- data.frame(NCM2 = sort(unique(df_hist_imp_ncm2$NCM_Nivel)))
dic_imp_ncm2$NCM1 <- substr(dic_imp_ncm2$NCM2, 1, 1)

dic_imp_ncm1 <- data.frame(NCM1 = sort(unique(df_hist_imp_ncm1$NCM_Nivel)))


# ==============================================================================
# LIGANDO O CLUSTER PARA PARALELISMO
# ==============================================================================
num_cores <- detectCores() - 1 
cat("\n[Iniciando processamento paralelo com", num_cores, "núcleos...]\n")
cl <- makeCluster(num_cores)
registerDoParallel(cl)


# ==============================================================================
# ETAPA 3 e 4: FUNÇÕES DE EMPILHAMENTO E INTEGRAÇÃO (PARALELIZADAS)
# ==============================================================================
cat("[Etapas 3 e 4: Integrando o DLog para nível em US$...]\n")

empilhar_dlog <- function(caminho_pasta) {
  lista_temp <- list()
  for (ano in 2000:2025) {
    for (mes in 1:12) {
      if (ano == 2000 && mes < 12) next
      nome_ficheiro <- paste0("Prev_", ano, "_", mes, ".csv")
      caminho_completo <- file.path(caminho_pasta, nome_ficheiro)
      if (file.exists(caminho_completo)) {
        df_prev <- read.csv(caminho_completo)
        df_prev <- df_prev[, -1] 
        df_prev$Horizonte <- 1:nrow(df_prev)
        df_prev$Ano_Treino <- ano
        df_prev$Mes_Treino <- mes
        cols_id <- c("Ano_Treino", "Mes_Treino", "Horizonte")
        df_prev <- df_prev[, c(cols_id, setdiff(names(df_prev), cols_id))]
        lista_temp[[length(lista_temp) + 1]] <- df_prev
      }
    }
  }
  return(bind_rows(lista_temp))
}

integrar_agregado_para_nivel <- function(df_dlog, historico_longo, dicionario, nivel_coluna) {
  janelas_unicas <- unique(df_dlog[, c("Ano_Treino", "Mes_Treino")])
  largura_nivel <- nchar(dicionario[1, nivel_coluna])
  historico_formatado <- historico_longo %>%
    mutate(
      NCM_Nivel = sprintf(paste0("%0", largura_nivel, "d"), as.numeric(NCM_Nivel)),
      Data_Num = CO_ANO * 100 + CO_MES
    )
  
  # LOOP PARALELIZADO
  lista_niveis <- foreach(i = 1:nrow(janelas_unicas), .packages = c("dplyr")) %dopar% {
    ano <- janelas_unicas$Ano_Treino[i]
    mes <- janelas_unicas$Mes_Treino[i]
    
    df_janela <- subset(df_dlog, Ano_Treino == ano & Mes_Treino == mes)
    matriz_dlog_janela <- as.matrix(df_janela[, -c(1:3)])
    
    data_janela <- ano * 100 + mes
    
    ancoras_ordenadas <- sapply(dicionario[[nivel_coluna]], function(cod_ncm) {
      historico_ncm <- historico_formatado %>%
        filter(NCM_Nivel == cod_ncm, Data_Num <= data_janela, VL_FOB > 0) %>%
        arrange(desc(Data_Num))
      
      if (nrow(historico_ncm) == 0) return(NA_real_)
      historico_ncm$VL_FOB[1]
    })
    
    ancoras_ordenadas[is.na(ancoras_ordenadas)] <- 0.00000001
    y_t_log <- log(ancoras_ordenadas)
    
    # Integra o DLog a partir do último valor positivo observado de cada nó
    matriz_integrada <- apply(matriz_dlog_janela, 2, cumsum)
    matriz_log_futuro <- sweep(matriz_integrada, 2, y_t_log, "+")
    matriz_niveis_futuro <- exp(matriz_log_futuro)
    
    # Trajetória explosiva (> US$ 15 bi em algum mês): substituída pela média dos últimos 12 meses observados
    limite_explosao <- 15 # 15 bilhões de dólares
    
    for (col_idx in 1:ncol(matriz_niveis_futuro)) {
      if (any(matriz_niveis_futuro[, col_idx] > limite_explosao | is.infinite(matriz_niveis_futuro[, col_idx]), na.rm = TRUE)) {
        
        cod_ncm <- dicionario[[nivel_coluna]][col_idx]
        
        historico_recente <- historico_formatado %>%
          filter(NCM_Nivel == cod_ncm, Data_Num <= data_janela) %>%
          arrange(desc(Data_Num)) %>%
          head(12) 
        
        media_12m <- mean(historico_recente$VL_FOB, na.rm = TRUE)
        if (is.nan(media_12m) || is.na(media_12m)) media_12m <- 0.00000001
        
        matriz_niveis_futuro[, col_idx] <- media_12m
      }
    }
    
    df_niv <- as.data.frame(matriz_niveis_futuro)
    colnames(df_niv) <- dicionario[[nivel_coluna]]
    df_niv$Ano_Treino <- ano
    df_niv$Mes_Treino <- mes
    df_niv$Horizonte <- df_janela$Horizonte
    cols_id <- c("Ano_Treino", "Mes_Treino", "Horizonte")
    
    df_niv[, c(cols_id, setdiff(names(df_niv), cols_id))]
  }
  
  return(bind_rows(lista_niveis))
}

# Processamento Exportações
matriz_dlog_exp_ncm1 <- empilhar_dlog("C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/EXP_NCM1/AR12_Puro/")
matriz_dlog_exp_ncm2 <- empilhar_dlog("C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/EXP_NCM2/AR12_Puro/")

base_exp_ncm1_nivel <- integrar_agregado_para_nivel(matriz_dlog_exp_ncm1, df_hist_exp_ncm1, dic_exp_ncm1, "NCM1")
base_exp_ncm2_nivel <- integrar_agregado_para_nivel(matriz_dlog_exp_ncm2, df_hist_exp_ncm2, dic_exp_ncm2, "NCM2")

# Processamento Importações
matriz_dlog_imp_ncm1 <- empilhar_dlog("C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/IMP_NCM1/AR12_Puro/")
matriz_dlog_imp_ncm2 <- empilhar_dlog("C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/IMP_NCM2/AR12_Puro/")

base_imp_ncm1_nivel <- integrar_agregado_para_nivel(matriz_dlog_imp_ncm1, df_hist_imp_ncm1, dic_imp_ncm1, "NCM1")
base_imp_ncm2_nivel <- integrar_agregado_para_nivel(matriz_dlog_imp_ncm2, df_hist_imp_ncm2, dic_imp_ncm2, "NCM2")


# ==============================================================================
# ETAPA 5: RECONCILIAÇÃO POR MQO (PARALELIZADA)
# ==============================================================================
cat("\n[Etapa 5: Reconciliação por MQO (NCM1 e NCM2)]\n")

aplicar_reconciliacao_ncm2 <- function(base_ncm2, base_ncm1, 
                                       ancora_macro, dic_ncm2, dic_ncm1, 
                                       nome_ancora, caminho_saida) {
  
  # 1. Matriz S e projeção MQO: P = S (S'S)^-1 S'
  n_bottom <- nrow(dic_ncm2)
  S_ncm2 <- diag(n_bottom)
  rownames(S_ncm2) <- dic_ncm2$NCM2
  
  S_total <- matrix(1, nrow = 1, ncol = n_bottom)
  rownames(S_total) <- "Total"
  
  niveis_ncm1 <- unique(dic_ncm2$NCM1)
  S_ncm1 <- matrix(0, nrow = length(niveis_ncm1), ncol = n_bottom)
  rownames(S_ncm1) <- niveis_ncm1
  for(i in 1:length(niveis_ncm1)) S_ncm1[i, ] <- ifelse(dic_ncm2$NCM1 == niveis_ncm1[i], 1, 0)
  
  stopifnot(all(colSums(S_ncm1) == 1))
  
  S_matrix <- as.matrix(rbind(S_total, S_ncm1, S_ncm2))
  
  pasta_destino <- dirname(caminho_saida)
  if (!dir.exists(pasta_destino)) dir.create(pasta_destino, recursive = TRUE)
  
  sufixo_modelo <- sub("\\.[^-_.]+$", "", basename(caminho_saida))
  caminho_matriz_s <- file.path(pasta_destino, paste0("Matriz_S_", sufixo_modelo, ".csv"))
  
  write.csv(as.data.frame(S_matrix), caminho_matriz_s, row.names = TRUE)
  cat("-> Matriz S (", sufixo_modelo, ") exportada.\n")
  
  S_transp_S_inv <- solve(t(S_matrix) %*% S_matrix)
  Matriz_P <- S_matrix %*% S_transp_S_inv %*% t(S_matrix)
  
  # 2. Reconciliação: y_til = P y_hat em cada origem e horizonte
  nomes_ncm2 <- dic_ncm2$NCM2
  nomes_ncm1 <- dic_ncm1$NCM1
  
  cat("Reconciliação:", basename(caminho_saida), "\n")
  
  # LOOP PARALELIZADO
  matriz_reconciliada <- foreach(i = 1:nrow(base_ncm2), .combine = 'rbind') %dopar% {
    ano_atual <- base_ncm2$Ano_Treino[i]
    mes_atual <- base_ncm2$Mes_Treino[i]
    h_atual   <- base_ncm2$Horizonte[i]
    
    linha_var <- ancora_macro[ancora_macro$Ano_Treino == ano_atual & ancora_macro$Mes_Treino == mes_atual, ]
    y_hat_topo <- as.numeric(linha_var[1, paste0("h", h_atual)])
    
    y_hat_ncm1 <- as.numeric(base_ncm1[i, nomes_ncm1])
    y_hat_ncm2 <- as.numeric(base_ncm2[i, nomes_ncm2])
    
    y_hat_arvore <- c(y_hat_topo, y_hat_ncm1, y_hat_ncm2)
    y_tilde_reconciliado <- Matriz_P %*% y_hat_arvore
    
    y_tilde_reconciliado[, 1]
  }
  
  colnames(matriz_reconciliada) <- rownames(S_matrix)
  df_final <- cbind(base_ncm2[, c("Ano_Treino", "Mes_Treino", "Horizonte")], as.data.frame(matriz_reconciliada))
  write.csv(df_final, caminho_saida, row.names = FALSE)
  cat("-> Arquivo de reconciliação salvo.\n\n")
}

aplicar_reconciliacao_ncm1 <- function(base_ncm1, ancora_macro, dic_ncm1, 
                                       nome_ancora, caminho_saida) {
  # 1. Matriz S e projeção MQO: P = S (S'S)^-1 S'
  n_bottom <- nrow(dic_ncm1)
  S_ncm1 <- diag(n_bottom)
  rownames(S_ncm1) <- dic_ncm1$NCM1
  
  S_total <- matrix(1, nrow = 1, ncol = n_bottom)
  rownames(S_total) <- "Total"
  
  S_matrix <- as.matrix(rbind(S_total, S_ncm1))
  
  pasta_destino <- dirname(caminho_saida)
  if (!dir.exists(pasta_destino)) dir.create(pasta_destino, recursive = TRUE)
  
  sufixo_modelo <- sub("\\.[^-_.]+$", "", basename(caminho_saida))
  caminho_matriz_s <- file.path(pasta_destino, paste0("Matriz_S_", sufixo_modelo, ".csv"))
  
  write.csv(as.data.frame(S_matrix), caminho_matriz_s, row.names = TRUE)
  cat("-> Matriz S (", sufixo_modelo, ") exportada.\n")
  
  S_transp_S_inv <- solve(t(S_matrix) %*% S_matrix)
  Matriz_P <- S_matrix %*% S_transp_S_inv %*% t(S_matrix)
  
  # 2. Reconciliação: y_til = P y_hat em cada origem e horizonte
  nomes_ncm1 <- dic_ncm1$NCM1
  
  cat("Reconciliação:", basename(caminho_saida), "\n")
  
  # LOOP PARALELIZADO
  matriz_reconciliada <- foreach(i = 1:nrow(base_ncm1), .combine = 'rbind') %dopar% {
    ano_atual <- base_ncm1$Ano_Treino[i]
    mes_atual <- base_ncm1$Mes_Treino[i]
    h_atual   <- base_ncm1$Horizonte[i]
    
    linha_var <- ancora_macro[ancora_macro$Ano_Treino == ano_atual & ancora_macro$Mes_Treino == mes_atual, ]
    y_hat_topo <- as.numeric(linha_var[1, paste0("h", h_atual)])
    
    y_hat_ncm1 <- as.numeric(base_ncm1[i, nomes_ncm1])
    
    y_hat_arvore <- c(y_hat_topo, y_hat_ncm1)
    y_tilde_reconciliado <- Matriz_P %*% y_hat_arvore
    
    y_tilde_reconciliado[, 1]
  }
  
  colnames(matriz_reconciliada) <- rownames(S_matrix)
  df_final <- cbind(base_ncm1[, c("Ano_Treino", "Mes_Treino", "Horizonte")], as.data.frame(matriz_reconciliada))
  write.csv(df_final, caminho_saida, row.names = FALSE)
  cat("-> Arquivo de reconciliação salvo.\n\n")
}

# ==============================================================================
# EXECUÇÃO - ÂNCORA VAR, NÓS AR(12)
# ==============================================================================

aplicar_reconciliacao_ncm2(
  base_exp_ncm2_nivel, base_exp_ncm1_nivel, 
  matriz_ancora_exp, dic_exp_ncm2, dic_exp_ncm1, 
  "EXP_TOTAL", file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AR12_EXP.csv")
)

aplicar_reconciliacao_ncm2(
  base_imp_ncm2_nivel, base_imp_ncm1_nivel, 
  matriz_ancora_imp, dic_imp_ncm2, dic_imp_ncm1, 
  "IMP_TOTAL", file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AR12_IMP.csv")
)

aplicar_reconciliacao_ncm1(
  base_exp_ncm1_nivel, 
  matriz_ancora_exp, dic_exp_ncm1, 
  "EXP_TOTAL", file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AR12_EXP.csv")
)

aplicar_reconciliacao_ncm1(
  base_imp_ncm1_nivel, 
  matriz_ancora_imp, dic_imp_ncm1, 
  "IMP_TOTAL", file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AR12_IMP.csv")
)

# ==============================================================================
# EXECUÇÃO - ÂNCORA VAR, NÓS AUTOMETRICS
# ==============================================================================
cat("\n[Processamento: Âncora VAR + nós Autometrics]\n")

matriz_dlog_exp_ncm1_auto <- empilhar_dlog("C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/EXP_NCM1/Autometrics_No_IIS/")
matriz_dlog_exp_ncm2_auto <- empilhar_dlog("C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/EXP_NCM2/Autometrics_No_IIS/")

base_exp_ncm1_nivel_auto <- integrar_agregado_para_nivel(matriz_dlog_exp_ncm1_auto, df_hist_exp_ncm1, dic_exp_ncm1, "NCM1")
base_exp_ncm2_nivel_auto <- integrar_agregado_para_nivel(matriz_dlog_exp_ncm2_auto, df_hist_exp_ncm2, dic_exp_ncm2, "NCM2")

matriz_dlog_imp_ncm1_auto <- empilhar_dlog("C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/IMP_NCM1/Autometrics_No_IIS/")
matriz_dlog_imp_ncm2_auto <- empilhar_dlog("C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/IMP_NCM2/Autometrics_No_IIS/")

base_imp_ncm1_nivel_auto <- integrar_agregado_para_nivel(matriz_dlog_imp_ncm1_auto, df_hist_imp_ncm1, dic_imp_ncm1, "NCM1")
base_imp_ncm2_nivel_auto <- integrar_agregado_para_nivel(matriz_dlog_imp_ncm2_auto, df_hist_imp_ncm2, dic_imp_ncm2, "NCM2")

aplicar_reconciliacao_ncm2(
  base_exp_ncm2_nivel_auto, base_exp_ncm1_nivel_auto, 
  matriz_ancora_exp, dic_exp_ncm2, dic_exp_ncm1, 
  "EXP_TOTAL_AUTOMETRICS", file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AUTOMETRICS_EXP.csv")
)

aplicar_reconciliacao_ncm2(
  base_imp_ncm2_nivel_auto, base_imp_ncm1_nivel_auto, 
  matriz_ancora_imp, dic_imp_ncm2, dic_imp_ncm1, 
  "IMP_TOTAL_AUTOMETRICS", file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AUTOMETRICS_IMP.csv")
)

aplicar_reconciliacao_ncm1(
  base_exp_ncm1_nivel_auto, 
  matriz_ancora_exp, dic_exp_ncm1, 
  "EXP_TOTAL_AUTOMETRICS", file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AUTOMETRICS_EXP.csv")
)

aplicar_reconciliacao_ncm1(
  base_imp_ncm1_nivel_auto, 
  matriz_ancora_imp, dic_imp_ncm1, 
  "IMP_TOTAL_AUTOMETRICS", file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AUTOMETRICS_IMP.csv")
)

# ==============================================================================
# EXECUÇÃO - ÂNCORA VECM (NÓS AR(12) E AUTOMETRICS)
# ==============================================================================
cat("\n[Carregando as âncoras do VECM...]\n")

caminho_base_vecm <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/VECM_TOTAL"

df_vecm_exp <- read.csv(file.path(caminho_base_vecm, "TOTAL_VECM_NIVEL_EXP.csv"))
df_vecm_imp <- read.csv(file.path(caminho_base_vecm, "TOTAL_VECM_NIVEL_IMP.csv"))

matriz_ancora_exp_vecm <- formatar_ancora_var_dinamica(df_vecm_exp, df_hist_exp_ncm1_macro)
matriz_ancora_imp_vecm <- formatar_ancora_var_dinamica(df_vecm_imp, df_hist_imp_ncm1_macro)

cat("\n[Processamento: Âncora VECM + nós AR(12)]\n")

aplicar_reconciliacao_ncm2(
  base_exp_ncm2_nivel, base_exp_ncm1_nivel, 
  matriz_ancora_exp_vecm, dic_exp_ncm2, dic_exp_ncm1, 
  "EXP_TOTAL_VECM", file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AR12_EXP_VECM.csv")
)

aplicar_reconciliacao_ncm2(
  base_imp_ncm2_nivel, base_imp_ncm1_nivel, 
  matriz_ancora_imp_vecm, dic_imp_ncm2, dic_imp_ncm1, 
  "IMP_TOTAL_VECM", file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AR12_IMP_VECM.csv")
)

aplicar_reconciliacao_ncm1(
  base_exp_ncm1_nivel, 
  matriz_ancora_exp_vecm, dic_exp_ncm1, 
  "EXP_TOTAL_VECM", file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AR12_EXP_VECM.csv")
)

aplicar_reconciliacao_ncm1(
  base_imp_ncm1_nivel, 
  matriz_ancora_imp_vecm, dic_imp_ncm1, 
  "IMP_TOTAL_VECM", file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AR12_IMP_VECM.csv")
)

cat("\n[Processamento: Âncora VECM + nós Autometrics]\n")

aplicar_reconciliacao_ncm2(
  base_exp_ncm2_nivel_auto, base_exp_ncm1_nivel_auto, 
  matriz_ancora_exp_vecm, dic_exp_ncm2, dic_exp_ncm1, 
  "EXP_TOTAL_VECM_AUTO", file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AUTOMETRICS_EXP_VECM.csv")
)

aplicar_reconciliacao_ncm2(
  base_imp_ncm2_nivel_auto, base_imp_ncm1_nivel_auto, 
  matriz_ancora_imp_vecm, dic_imp_ncm2, dic_imp_ncm1, 
  "IMP_TOTAL_VECM_AUTO", file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AUTOMETRICS_IMP_VECM.csv")
)

aplicar_reconciliacao_ncm1(
  base_exp_ncm1_nivel_auto, 
  matriz_ancora_exp_vecm, dic_exp_ncm1, 
  "EXP_TOTAL_VECM_AUTO", file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AUTOMETRICS_EXP_VECM.csv")
)

aplicar_reconciliacao_ncm1(
  base_imp_ncm1_nivel_auto, 
  matriz_ancora_imp_vecm, dic_imp_ncm1, 
  "IMP_TOTAL_VECM_AUTO", file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AUTOMETRICS_IMP_VECM.csv")
)

# ==============================================================================
# EXECUÇÃO - ÂNCORA STAMP (NÓS AR(12) E AUTOMETRICS)
# ==============================================================================
cat("\n[Carregando as âncoras do STAMP...]\n")

caminho_base_stamp <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/STATE_SPACE_TOTAL"

df_stamp_exp <- read.csv(file.path(caminho_base_stamp, "TOTAL_STAMP_LOG_EXP.csv"))
df_stamp_imp <- read.csv(file.path(caminho_base_stamp, "TOTAL_STAMP_LOG_IMP.csv"))

matriz_ancora_exp_stamp <- formatar_ancora_var_dinamica(df_stamp_exp, df_hist_exp_ncm1_macro)
matriz_ancora_imp_stamp <- formatar_ancora_var_dinamica(df_stamp_imp, df_hist_imp_ncm1_macro)

cat("\n[Processamento: Âncora STAMP + nós AR(12)]\n")

aplicar_reconciliacao_ncm2(
  base_exp_ncm2_nivel, base_exp_ncm1_nivel, 
  matriz_ancora_exp_stamp, dic_exp_ncm2, dic_exp_ncm1, 
  "EXP_TOTAL_STAMP", file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AR12_EXP_STAMP.csv")
)

aplicar_reconciliacao_ncm2(
  base_imp_ncm2_nivel, base_imp_ncm1_nivel, 
  matriz_ancora_imp_stamp, dic_imp_ncm2, dic_imp_ncm1, 
  "IMP_TOTAL_STAMP", file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AR12_IMP_STAMP.csv")
)

aplicar_reconciliacao_ncm1(
  base_exp_ncm1_nivel, 
  matriz_ancora_exp_stamp, dic_exp_ncm1, 
  "EXP_TOTAL_STAMP", file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AR12_EXP_STAMP.csv")
)

aplicar_reconciliacao_ncm1(
  base_imp_ncm1_nivel, 
  matriz_ancora_imp_stamp, dic_imp_ncm1, 
  "IMP_TOTAL_STAMP", file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AR12_IMP_STAMP.csv")
)

cat("\n[Processamento: Âncora STAMP + nós Autometrics]\n")

aplicar_reconciliacao_ncm2(
  base_exp_ncm2_nivel_auto, base_exp_ncm1_nivel_auto, 
  matriz_ancora_exp_stamp, dic_exp_ncm2, dic_exp_ncm1, 
  "EXP_TOTAL_STAMP_AUTO", file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AUTOMETRICS_EXP_STAMP.csv")
)

aplicar_reconciliacao_ncm2(
  base_imp_ncm2_nivel_auto, base_imp_ncm1_nivel_auto, 
  matriz_ancora_imp_stamp, dic_imp_ncm2, dic_imp_ncm1, 
  "IMP_TOTAL_STAMP_AUTO", file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AUTOMETRICS_IMP_STAMP.csv")
)

aplicar_reconciliacao_ncm1(
  base_exp_ncm1_nivel_auto, 
  matriz_ancora_exp_stamp, dic_exp_ncm1, 
  "EXP_TOTAL_STAMP_AUTO", file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AUTOMETRICS_EXP_STAMP.csv")
)

aplicar_reconciliacao_ncm1(
  base_imp_ncm1_nivel_auto, 
  matriz_ancora_imp_stamp, dic_imp_ncm1, 
  "IMP_TOTAL_STAMP_AUTO", file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AUTOMETRICS_IMP_STAMP.csv")
)

# ==============================================================================
# DESLIGAR CLUSTER
# ==============================================================================
stopCluster(cl)
cat("\n[Processamento Finalizado. Cluster desligado.]\n")