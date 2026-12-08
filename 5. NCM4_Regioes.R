# ===============================================================================================
# PROJETO: PREVISÃO HIERÁRQUICA DA BALANÇA COMERCIAL BRASILEIRA (HIERARQUIA CRUZADA NCM x REGIÃO)
# Âncoras: VECM e STAMP
# ===============================================================================================

library(dplyr)
library(Matrix)
library(readxl)
library(doParallel)
library(foreach)
library(parallel)
# ------------------------------

pasta_dados <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Dados_Regioes"
pasta_forecasts_micro <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24 Regioes"
pasta_forecasts_macro <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24"
pasta_resultados <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Resultados_Regioes"

if (!dir.exists(pasta_resultados)) dir.create(pasta_resultados, recursive = TRUE)

# ==============================================================================
# ETAPA 1: PREPARAÇÃO DAS ÂNCORAS MACROECONÔMICAS (NÍVEL 0)
# ==============================================================================
cat("\n[Etapa 1: Carregando âncoras agregadas com limite dinâmico...]\n")

# Caminhos do histórico macro real 
caminho_exp_xlsx_macro <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Dados/Exportação/Agregado_EXP.xlsx"
caminho_imp_xlsx_macro <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Dados/Importação/Agregado_IMP.xlsx"

df_hist_exp_ncm1_macro <- as.data.frame(read_excel(caminho_exp_xlsx_macro, sheet = "1 Digito(s)"))
df_hist_imp_ncm1_macro <- as.data.frame(read_excel(caminho_imp_xlsx_macro, sheet = "1 Digito(s)"))

formatar_ancora_var_dinamica <- function(caminho_arquivo, df_historico_ncm1) {
  df <- read.csv(caminho_arquivo)
  df <- df[, -1]
  colnames(df)[1:2] <- c("Ano_Treino", "Mes_Treino")
  colnames(df)[3:26] <- paste0("h", 1:24) 
  df[, 3:26] <- exp(df[, 3:26]) 
  
  df_hist <- df_historico_ncm1 %>%
    group_by(CO_ANO, CO_MES) %>%
    summarise(Total_Macro = sum(VL_FOB, na.rm = TRUE), .groups = "drop") %>%
    mutate(Data = sprintf("%04d-%02d", CO_ANO, CO_MES))
  
  # Teto: 1,6 x a média dos últimos 12 meses observados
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

matriz_ancora_exp_vecm <- formatar_ancora_var_dinamica(file.path(pasta_forecasts_macro, "VECM_TOTAL/TOTAL_VECM_NIVEL_EXP.csv"), df_hist_exp_ncm1_macro)
matriz_ancora_imp_vecm <- formatar_ancora_var_dinamica(file.path(pasta_forecasts_macro, "VECM_TOTAL/TOTAL_VECM_NIVEL_IMP.csv"), df_hist_imp_ncm1_macro)
matriz_ancora_exp_stamp <- formatar_ancora_var_dinamica(file.path(pasta_forecasts_macro, "STATE_SPACE_TOTAL/TOTAL_STAMP_LOG_EXP.csv"), df_hist_exp_ncm1_macro)
matriz_ancora_imp_stamp <- formatar_ancora_var_dinamica(file.path(pasta_forecasts_macro, "STATE_SPACE_TOTAL/TOTAL_STAMP_LOG_IMP.csv"), df_hist_imp_ncm1_macro)


# ==============================================================================
# LIGANDO O CLUSTER PARA PARALELISMO
# ==============================================================================
num_cores <- detectCores() - 1 
cat("\n[Iniciando processamento paralelo com", num_cores, "núcleos...]\n")
cl <- makeCluster(num_cores)
registerDoParallel(cl)


# ==============================================================================
# ETAPA 2 e 3: FUNÇÕES DE EMPILHAMENTO E INTEGRAÇÃO (WIDE - PARALELIZADAS)
# ==============================================================================
cat("[Etapas 2 e 3: Integrando o DLog para nível em US$ FOB (NCM x região)...]\n")

empilhar_dlog <- function(caminho_pasta, cols_target) {
  lista_temp <- list()
  for (ano in 2000:2025) {
    for (mes in 1:12) {
      if (ano == 2000 && mes < 12) next
      nome_ficheiro <- paste0("Prev_", ano, "_", mes, ".csv")
      caminho_completo <- file.path(caminho_pasta, nome_ficheiro)
      if (file.exists(caminho_completo)) {
        df_prev <- read.csv(caminho_completo, check.names = FALSE)
        df_prev <- df_prev[, -1, drop = FALSE] 
        colnames(df_prev) <- cols_target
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

integrar_agregado_wide <- function(caminho_dlog, caminho_historico_wide) {
  df_hist <- read.csv(caminho_historico_wide, check.names = FALSE)
  cols_target <- setdiff(colnames(df_hist), "Data")
  
  df_dlog <- empilhar_dlog(caminho_dlog, cols_target)
  if(is.null(df_dlog) || nrow(df_dlog) == 0) return(NULL)
  
  janelas_unicas <- unique(df_dlog[, c("Ano_Treino", "Mes_Treino")])
  
  # LOOP PARALELIZADO
  lista_niveis <- foreach(i = 1:nrow(janelas_unicas), .packages = c("dplyr")) %dopar% {
    ano <- janelas_unicas$Ano_Treino[i]
    mes <- janelas_unicas$Mes_Treino[i]
    data_str <- sprintf("%04d-%02d", ano, mes)
    
    df_janela <- subset(df_dlog, Ano_Treino == ano & Mes_Treino == mes)
    matriz_dlog <- as.matrix(df_janela[, cols_target])
    
    linha_hist <- df_hist[df_hist$Data == data_str, cols_target]
    
    if(nrow(linha_hist) == 0) { ancoras <- rep(1e-8, length(cols_target))
    } else { ancoras <- as.numeric(linha_hist[1, ]); ancoras[is.na(ancoras) | ancoras <= 0] <- 1e-8 }
    
    y_t_log <- log(ancoras)
    matriz_integrada <- apply(matriz_dlog, 2, cumsum)
    matriz_niveis_futuro <- exp(sweep(matriz_integrada, 2, y_t_log, "+"))
    
    # Trajetória explosiva (> US$ 15 bi em algum mês): substituída pela média dos últimos 12 meses observados
    limite_explosao <- 15 # 15 bilhões de dólares
    
    for (col_idx in 1:ncol(matriz_niveis_futuro)) {
      if (any(matriz_niveis_futuro[, col_idx] > limite_explosao | is.infinite(matriz_niveis_futuro[, col_idx]), na.rm = TRUE)) {
        
        idx_atual <- max(which(df_hist$Data <= data_str))
        
        if(is.infinite(idx_atual) || length(idx_atual) == 0) {
          media_12m <- 0.00000001
        } else {
          idx_inicio <- max(1, idx_atual - 11)
          historico_12m <- df_hist[idx_inicio:idx_atual, cols_target[col_idx]]
          media_12m <- mean(as.numeric(historico_12m), na.rm = TRUE)
        }
        
        if(is.na(media_12m) || is.nan(media_12m)) media_12m <- 0.00000001
        
        matriz_niveis_futuro[, col_idx] <- media_12m
      }
    }
    
    df_niv <- as.data.frame(matriz_niveis_futuro)
    colnames(df_niv) <- cols_target; df_niv$Ano_Treino <- ano; df_niv$Mes_Treino <- mes; df_niv$Horizonte <- df_janela$Horizonte
    cols_id <- c("Ano_Treino", "Mes_Treino", "Horizonte")
    
    df_niv[, c(cols_id, cols_target)]
  }
  return(bind_rows(lista_niveis))
}

hist_exp_ncm1 <- file.path(pasta_dados, "Exportação/EXP_NCM_1_Regiao_Wide.csv")
hist_exp_ncm2 <- file.path(pasta_dados, "Exportação/EXP_NCM_2_Regiao_Wide.csv")
hist_imp_ncm1 <- file.path(pasta_dados, "Importação/IMP_NCM_1_Regiao_Wide.csv")
hist_imp_ncm2 <- file.path(pasta_dados, "Importação/IMP_NCM_2_Regiao_Wide.csv")

cat(" -> Integrando Exportações...\n")
base_exp_ncm1_ar12 <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "EXP_NCM1_Regiao/AR12_Puro/"), hist_exp_ncm1)
base_exp_ncm2_ar12 <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "EXP_NCM2_Regiao/AR12_Puro/"), hist_exp_ncm2)
base_exp_ncm1_auto <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "EXP_NCM1_Regiao/Autometrics_No_IIS/"), hist_exp_ncm1)
base_exp_ncm2_auto <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "EXP_NCM2_Regiao/Autometrics_No_IIS/"), hist_exp_ncm2)

cat(" -> Integrando Importações...\n")
base_imp_ncm1_ar12 <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "IMP_NCM1_Regiao/AR12_Puro/"), hist_imp_ncm1)
base_imp_ncm2_ar12 <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "IMP_NCM2_Regiao/AR12_Puro/"), hist_imp_ncm2)
base_imp_ncm1_auto <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "IMP_NCM1_Regiao/Autometrics_No_IIS/"), hist_imp_ncm1)
base_imp_ncm2_auto <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "IMP_NCM2_Regiao/Autometrics_No_IIS/"), hist_imp_ncm2)


# ==============================================================================
# ETAPA 4: RECONCILIAÇÃO POR MQO DA HIERARQUIA NCM x REGIÃO (PARALELIZADA)
# ==============================================================================
cat("\n[Etapa 4: Reconciliação por MQO (NCM x região)]\n")

# A) FUNÇÃO PARA NCM2
aplicar_reconciliacao_regional <- function(base_ncm2, base_ncm1, ancora_macro, nome_ancora, caminho_saida) {
  cols_ncm2 <- setdiff(colnames(base_ncm2), c("Ano_Treino", "Mes_Treino", "Horizonte"))
  cols_ncm1 <- setdiff(colnames(base_ncm1), c("Ano_Treino", "Mes_Treino", "Horizonte"))
  n_bottom <- length(cols_ncm2)
  S_ncm2 <- diag(n_bottom); rownames(S_ncm2) <- cols_ncm2
  S_total <- matrix(1, nrow = 1, ncol = n_bottom); rownames(S_total) <- "Total"
  S_ncm1 <- matrix(0, nrow = length(cols_ncm1), ncol = n_bottom)
  rownames(S_ncm1) <- cols_ncm1; colnames(S_ncm1) <- cols_ncm2
  
  for(c2 in cols_ncm2) {
    # Pai do nó NCM2-região: mesmo primeiro dígito e mesma região
    parent <- sub("VL_FOB_NCM_([0-9])[0-9]_(.*)", "VL_FOB_NCM_\\1_\\2", c2)
    if(parent %in% cols_ncm1) S_ncm1[parent, c2] <- 1
  }
  
  stopifnot(all(colSums(S_ncm1) == 1))
  
  S_matrix <- as.matrix(rbind(S_total, S_ncm1, S_ncm2))
  
  pasta_destino <- dirname(caminho_saida)
  if (!dir.exists(pasta_destino)) dir.create(pasta_destino, recursive = TRUE)
  
  sufixo_modelo <- sub("\\.[^-_.]+$", "", basename(caminho_saida))
  caminho_matriz_s <- file.path(pasta_destino, paste0("Matriz_S_", sufixo_modelo, ".csv"))
  write.csv(as.data.frame(S_matrix), caminho_matriz_s, row.names = TRUE)
  cat("-> Matriz S (", sufixo_modelo, ") exportada.\n")
  
  # Projeção MQO: P = S (S'S)^-1 S'
  S_transp_S_inv <- solve(t(S_matrix) %*% S_matrix)
  Matriz_P <- S_matrix %*% S_transp_S_inv %*% t(S_matrix)
  
  # LOOP PARALELIZADO COM FOREACH E RBIND
  matriz_reconciliada <- foreach(i = 1:nrow(base_ncm2), .combine = 'rbind') %dopar% {
    ano_atual <- base_ncm2$Ano_Treino[i]; mes_atual <- base_ncm2$Mes_Treino[i]; h_atual   <- base_ncm2$Horizonte[i]
    linha_var <- ancora_macro[ancora_macro$Ano_Treino == ano_atual & ancora_macro$Mes_Treino == mes_atual, ]
    y_hat_topo <- as.numeric(linha_var[1, paste0("h", h_atual)])
    y_hat_ncm1 <- as.numeric(base_ncm1[i, cols_ncm1])
    y_hat_ncm2 <- as.numeric(base_ncm2[i, cols_ncm2])
    y_tilde_reconciliado <- Matriz_P %*% c(y_hat_topo, y_hat_ncm1, y_hat_ncm2)
    
    y_tilde_reconciliado[, 1]
  }
  
  colnames(matriz_reconciliada) <- rownames(S_matrix)
  df_final <- cbind(base_ncm2[, c("Ano_Treino", "Mes_Treino", "Horizonte")], as.data.frame(matriz_reconciliada))
  write.csv(df_final, caminho_saida, row.names = FALSE)
}

# B) FUNÇÃO PARA NCM1 ISOLADO
aplicar_reconciliacao_regional_ncm1 <- function(base_ncm1, ancora_macro, nome_ancora, caminho_saida) {
  cols_ncm1 <- setdiff(colnames(base_ncm1), c("Ano_Treino", "Mes_Treino", "Horizonte"))
  n_bottom <- length(cols_ncm1)
  S_ncm1 <- diag(n_bottom); rownames(S_ncm1) <- cols_ncm1
  S_total <- matrix(1, nrow = 1, ncol = n_bottom); rownames(S_total) <- "Total"
  
  S_matrix <- as.matrix(rbind(S_total, S_ncm1))
  
  pasta_destino <- dirname(caminho_saida)
  if (!dir.exists(pasta_destino)) dir.create(pasta_destino, recursive = TRUE)
  
  sufixo_modelo <- sub("\\.[^-_.]+$", "", basename(caminho_saida))
  caminho_matriz_s <- file.path(pasta_destino, paste0("Matriz_S_", sufixo_modelo, ".csv"))
  write.csv(as.data.frame(S_matrix), caminho_matriz_s, row.names = TRUE)
  cat("-> Matriz S (", sufixo_modelo, ") exportada.\n")
  
  # Projeção MQO: P = S (S'S)^-1 S'
  S_transp_S_inv <- solve(t(S_matrix) %*% S_matrix)
  Matriz_P <- S_matrix %*% S_transp_S_inv %*% t(S_matrix)
  
  # LOOP PARALELIZADO COM FOREACH E RBIND
  matriz_reconciliada <- foreach(i = 1:nrow(base_ncm1), .combine = 'rbind') %dopar% {
    ano_atual <- base_ncm1$Ano_Treino[i]; mes_atual <- base_ncm1$Mes_Treino[i]; h_atual   <- base_ncm1$Horizonte[i]
    linha_var <- ancora_macro[ancora_macro$Ano_Treino == ano_atual & ancora_macro$Mes_Treino == mes_atual, ]
    y_hat_topo <- as.numeric(linha_var[1, paste0("h", h_atual)])
    y_hat_ncm1 <- as.numeric(base_ncm1[i, cols_ncm1])
    y_tilde_reconciliado <- Matriz_P %*% c(y_hat_topo, y_hat_ncm1)
    
    y_tilde_reconciliado[, 1]
  }
  
  colnames(matriz_reconciliada) <- rownames(S_matrix)
  df_final <- cbind(base_ncm1[, c("Ano_Treino", "Mes_Treino", "Horizonte")], as.data.frame(matriz_reconciliada))
  write.csv(df_final, caminho_saida, row.names = FALSE)
}

# ==============================================================================
# EXECUÇÃO - ÂNCORA VECM (REGIÕES)
# ==============================================================================
cat("\n[Processamento: Âncora VECM + Regiões]\n")

# NCM2
aplicar_reconciliacao_regional(base_exp_ncm2_ar12, base_exp_ncm1_ar12, matriz_ancora_exp_vecm, "EXP_TOTAL_VECM_REG", file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_Regiao_AR12_EXP_VECM.csv"))
aplicar_reconciliacao_regional(base_imp_ncm2_ar12, base_imp_ncm1_ar12, matriz_ancora_imp_vecm, "IMP_TOTAL_VECM_REG", file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_Regiao_AR12_IMP_VECM.csv"))
aplicar_reconciliacao_regional(base_exp_ncm2_auto, base_exp_ncm1_auto, matriz_ancora_exp_vecm, "EXP_TOTAL_VECM_AUTO_REG", file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_Regiao_AUTOMETRICS_EXP_VECM.csv"))
aplicar_reconciliacao_regional(base_imp_ncm2_auto, base_imp_ncm1_auto, matriz_ancora_imp_vecm, "IMP_TOTAL_VECM_AUTO_REG", file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_Regiao_AUTOMETRICS_IMP_VECM.csv"))

# NCM1
aplicar_reconciliacao_regional_ncm1(base_exp_ncm1_ar12, matriz_ancora_exp_vecm, "EXP_NCM1_VECM_REG", file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_Regiao_AR12_EXP_VECM.csv"))
aplicar_reconciliacao_regional_ncm1(base_imp_ncm1_ar12, matriz_ancora_imp_vecm, "IMP_NCM1_VECM_REG", file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_Regiao_AR12_IMP_VECM.csv"))
aplicar_reconciliacao_regional_ncm1(base_exp_ncm1_auto, matriz_ancora_exp_vecm, "EXP_NCM1_VECM_AUTO_REG", file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_Regiao_AUTOMETRICS_EXP_VECM.csv"))
aplicar_reconciliacao_regional_ncm1(base_imp_ncm1_auto, matriz_ancora_imp_vecm, "IMP_NCM1_VECM_AUTO_REG", file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_Regiao_AUTOMETRICS_IMP_VECM.csv"))

# ==============================================================================
# EXECUÇÃO - ÂNCORA STAMP (REGIÕES)
# ==============================================================================
cat("\n[Processamento: Âncora STAMP + Regiões]\n")

# NCM2
aplicar_reconciliacao_regional(base_exp_ncm2_ar12, base_exp_ncm1_ar12, matriz_ancora_exp_stamp, "EXP_TOTAL_STAMP_REG", file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_Regiao_AR12_EXP_STAMP.csv"))
aplicar_reconciliacao_regional(base_imp_ncm2_ar12, base_imp_ncm1_ar12, matriz_ancora_imp_stamp, "IMP_TOTAL_STAMP_REG", file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_Regiao_AR12_IMP_STAMP.csv"))
aplicar_reconciliacao_regional(base_exp_ncm2_auto, base_exp_ncm1_auto, matriz_ancora_exp_stamp, "EXP_TOTAL_STAMP_AUTO_REG", file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_Regiao_AUTOMETRICS_EXP_STAMP.csv"))
aplicar_reconciliacao_regional(base_imp_ncm2_auto, base_imp_ncm1_auto, matriz_ancora_imp_stamp, "IMP_TOTAL_STAMP_AUTO_REG", file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_Regiao_AUTOMETRICS_IMP_STAMP.csv"))

# NCM1
aplicar_reconciliacao_regional_ncm1(base_exp_ncm1_ar12, matriz_ancora_exp_stamp, "EXP_NCM1_STAMP_REG", file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_Regiao_AR12_EXP_STAMP.csv"))
aplicar_reconciliacao_regional_ncm1(base_imp_ncm1_ar12, matriz_ancora_imp_stamp, "IMP_NCM1_STAMP_REG", file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_Regiao_AR12_IMP_STAMP.csv"))
aplicar_reconciliacao_regional_ncm1(base_exp_ncm1_auto, matriz_ancora_exp_stamp, "EXP_NCM1_STAMP_AUTO_REG", file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_Regiao_AUTOMETRICS_EXP_STAMP.csv"))
aplicar_reconciliacao_regional_ncm1(base_imp_ncm1_auto, matriz_ancora_imp_stamp, "IMP_NCM1_STAMP_AUTO_REG", file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_Regiao_AUTOMETRICS_IMP_STAMP.csv"))

# ==============================================================================
# DESLIGAR CLUSTER
# ==============================================================================
stopCluster(cl)
cat("\n[Processamento Finalizado. Cluster desligado.]\n")