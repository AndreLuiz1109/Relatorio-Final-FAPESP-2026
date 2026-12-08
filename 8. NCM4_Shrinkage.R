# ===============================================================================================
# PROJETO: PREVISÃO HIERÁRQUICA DA BALANÇA COMERCIAL BRASILEIRA 
# MÉTODO: MinT-shrinkage fora da amostra (janela expansiva)
# ESCOPO: TOTAL, NCM1 E NCM2
# ===============================================================================================

library(dplyr)
library(Matrix)
library(readxl) 
library(doParallel)
library(foreach)
library(parallel)
library(tidyr)
library(corpcor)

pasta_resultados <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Resultados_Shrinkage"
if (!dir.exists(pasta_resultados)) dir.create(pasta_resultados, recursive = TRUE)

# Log das origens em que o MinT recorre ao MQO (menos de 12 erros passados)
arquivo_log <- file.path(pasta_resultados, "log_auditoria_nacional.txt")
write("=== LOG DE ATIVAÇÃO DO FALLBACK OLS (Nacional) ===", file = arquivo_log)

# ==============================================================================
# ETAPA 1: PREPARAÇÃO DAS ÂNCORAS MACROECONÔMICAS E HISTÓRICO
# ==============================================================================
cat("\n[Etapa 1: Carregando âncoras e histórico observado...]\n")

caminho_base_var <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/VAR_NIVEL"
caminho_exp_xlsx <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Dados/Exportação/Agregado_EXP.xlsx"
caminho_imp_xlsx <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Dados/Importação/Agregado_IMP.xlsx"

df_hist_exp_ncm1 <- as.data.frame(read_excel(caminho_exp_xlsx, sheet = "1 Digito(s)"))
df_hist_exp_ncm2 <- as.data.frame(read_excel(caminho_exp_xlsx, sheet = "2 Digito(s)"))
df_hist_imp_ncm1 <- as.data.frame(read_excel(caminho_imp_xlsx, sheet = "1 Digito(s)"))
df_hist_imp_ncm2 <- as.data.frame(read_excel(caminho_imp_xlsx, sheet = "2 Digito(s)"))

df_hist_exp_ncm1$NCM_Nivel <- sprintf("%01d", as.numeric(df_hist_exp_ncm1$NCM_Nivel))
df_hist_exp_ncm2$NCM_Nivel <- sprintf("%02d", as.numeric(df_hist_exp_ncm2$NCM_Nivel))
df_hist_exp_ncm1$Data_Num <- df_hist_exp_ncm1$CO_ANO * 100 + df_hist_exp_ncm1$CO_MES
df_hist_exp_ncm2$Data_Num <- df_hist_exp_ncm2$CO_ANO * 100 + df_hist_exp_ncm2$CO_MES

df_hist_imp_ncm1$NCM_Nivel <- sprintf("%01d", as.numeric(df_hist_imp_ncm1$NCM_Nivel))
df_hist_imp_ncm2$NCM_Nivel <- sprintf("%02d", as.numeric(df_hist_imp_ncm2$NCM_Nivel))
df_hist_imp_ncm1$Data_Num <- df_hist_imp_ncm1$CO_ANO * 100 + df_hist_imp_ncm1$CO_MES
df_hist_imp_ncm2$Data_Num <- df_hist_imp_ncm2$CO_ANO * 100 + df_hist_imp_ncm2$CO_MES

preparar_historico_wide <- function(hist_ncm1, hist_ncm2) {
  macro <- hist_ncm1 %>% group_by(Data_Num) %>% summarise(Total = sum(VL_FOB, na.rm=TRUE), .groups = "drop")
  wide_1 <- hist_ncm1 %>% select(Data_Num, NCM_Nivel, VL_FOB) %>% pivot_wider(names_from = NCM_Nivel, values_from = VL_FOB, values_fill = 0)
  wide_2 <- hist_ncm2 %>% select(Data_Num, NCM_Nivel, VL_FOB) %>% pivot_wider(names_from = NCM_Nivel, values_from = VL_FOB, values_fill = 0)
  
  wide_final <- macro %>% left_join(wide_1, by = "Data_Num") %>% left_join(wide_2, by = "Data_Num")
  return(wide_final)
}

hist_wide_real_exp <- preparar_historico_wide(df_hist_exp_ncm1, df_hist_exp_ncm2)
hist_wide_real_imp <- preparar_historico_wide(df_hist_imp_ncm1, df_hist_imp_ncm2)

dic_exp_ncm2 <- data.frame(NCM2 = sort(unique(df_hist_exp_ncm2$NCM_Nivel)))
dic_exp_ncm2$NCM1 <- substr(dic_exp_ncm2$NCM2, 1, 1)
dic_exp_ncm1 <- data.frame(NCM1 = sort(unique(df_hist_exp_ncm1$NCM_Nivel)))

dic_imp_ncm2 <- data.frame(NCM2 = sort(unique(df_hist_imp_ncm2$NCM_Nivel)))
dic_imp_ncm2$NCM1 <- substr(dic_imp_ncm2$NCM2, 1, 1)
dic_imp_ncm1 <- data.frame(NCM1 = sort(unique(df_hist_imp_ncm1$NCM_Nivel)))

# Âncora: log-nível -> nível, com teto de 1,6 x a média dos últimos 12 meses observados
formatar_ancora_var_dinamica <- function(df_previsao, df_historico_ncm1) {
  df <- df_previsao
  df <- df[, -1]
  colnames(df)[1:2] <- c("Ano_Treino", "Mes_Treino")
  colnames(df)[3:26] <- paste0("h", 1:24) 
  df[, 3:26] <- exp(df[, 3:26]) 
  
  df_hist <- df_historico_ncm1 %>% group_by(CO_ANO, CO_MES) %>% summarise(Total_Macro = sum(VL_FOB, na.rm = TRUE), .groups = "drop") %>% mutate(Data = sprintf("%04d-%02d", CO_ANO, CO_MES))
  margem_crescimento <- 1.60 
  
  for (i in 1:nrow(df)) {
    data_str <- sprintf("%04d-%02d", df$Ano_Treino[i], df$Mes_Treino[i])
    idx_atual <- max(which(df_hist$Data <= data_str))
    
    if(is.infinite(idx_atual) || length(idx_atual) == 0) {
      limite_dinamico <- 45 
    } else {
      media_12m <- mean(df_hist$Total_Macro[max(1, idx_atual - 11):idx_atual], na.rm = TRUE)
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

matriz_ancora_exp <- formatar_ancora_var_dinamica(df_var_exp, df_hist_exp_ncm1)
matriz_ancora_imp <- formatar_ancora_var_dinamica(df_var_imp, df_hist_imp_ncm1)

# ==============================================================================
# LIGANDO O CLUSTER PARA PARALELISMO
# ==============================================================================
num_cores <- detectCores() - 1 
cat("\n[Iniciando processamento paralelo com", num_cores, "núcleos...]\n")
cl <- makeCluster(num_cores); registerDoParallel(cl)

# ==============================================================================
# ETAPA 2: FUNÇÕES DE EMPILHAMENTO E INTEGRAÇÃO (DLOG PARA NÍVEL)
# ==============================================================================
cat("[Etapa 2: Integrando o DLog para nível em US$...]\n")

empilhar_dlog <- function(caminho_pasta) {
  lista_temp <- list()
  for (ano in 2000:2025) {
    for (mes in 1:12) {
      if (ano == 2000 && mes < 12) next
      caminho_completo <- file.path(caminho_pasta, paste0("Prev_", ano, "_", mes, ".csv"))
      if (file.exists(caminho_completo)) {
        df_prev <- read.csv(caminho_completo)[, -1] 
        df_prev$Horizonte <- 1:nrow(df_prev); df_prev$Ano_Treino <- ano; df_prev$Mes_Treino <- mes
        lista_temp[[length(lista_temp) + 1]] <- df_prev[, c("Ano_Treino", "Mes_Treino", "Horizonte", setdiff(names(df_prev), c("Ano_Treino", "Mes_Treino", "Horizonte")))]
      }
    }
  }
  return(bind_rows(lista_temp))
}

integrar_agregado_para_nivel <- function(df_dlog, historico_longo, dicionario, nivel_coluna) {
  janelas_unicas <- unique(df_dlog[, c("Ano_Treino", "Mes_Treino")])
  
  lista_niveis <- foreach(i = 1:nrow(janelas_unicas), .packages = c("dplyr")) %dopar% {
    ano <- janelas_unicas$Ano_Treino[i]; mes <- janelas_unicas$Mes_Treino[i]; data_janela <- ano * 100 + mes
    df_janela <- subset(df_dlog, Ano_Treino == ano & Mes_Treino == mes)
    matriz_dlog_janela <- as.matrix(df_janela[, -c(1:3)])
    
    ancoras_ordenadas <- sapply(dicionario[[nivel_coluna]], function(cod_ncm) {
      hist <- historico_longo %>% filter(NCM_Nivel == cod_ncm, Data_Num <= data_janela, VL_FOB > 0) %>% arrange(desc(Data_Num))
      if (nrow(hist) == 0) return(NA_real_) else return(hist$VL_FOB[1])
    })
    
    ancoras_ordenadas[is.na(ancoras_ordenadas)] <- 0.00000001
    # Integra o DLog a partir do último valor positivo observado de cada nó
    matriz_niveis_futuro <- exp(sweep(apply(matriz_dlog_janela, 2, cumsum), 2, log(ancoras_ordenadas), "+"))
    
    # Trajetória explosiva (> US$ 15 bi em algum mês): substituída pela média dos últimos 12 meses observados
    for (col_idx in 1:ncol(matriz_niveis_futuro)) {
      if (any(matriz_niveis_futuro[, col_idx] > 15 | is.infinite(matriz_niveis_futuro[, col_idx]), na.rm = TRUE)) {
        cod_ncm <- dicionario[[nivel_coluna]][col_idx]
        hist_recente <- historico_longo %>% filter(NCM_Nivel == cod_ncm, Data_Num <= data_janela) %>% arrange(desc(Data_Num)) %>% head(12) 
        media_12m <- mean(hist_recente$VL_FOB, na.rm = TRUE)
        matriz_niveis_futuro[, col_idx] <- if(is.nan(media_12m) || is.na(media_12m)) 0.00000001 else media_12m
      }
    }
    df_niv <- as.data.frame(matriz_niveis_futuro)
    colnames(df_niv) <- dicionario[[nivel_coluna]]; df_niv$Ano_Treino <- ano; df_niv$Mes_Treino <- mes; df_niv$Horizonte <- df_janela$Horizonte
    df_niv[, c("Ano_Treino", "Mes_Treino", "Horizonte", setdiff(names(df_niv), c("Ano_Treino", "Mes_Treino", "Horizonte")))]
  }
  return(bind_rows(lista_niveis))
}

matriz_dlog_exp_ncm1 <- empilhar_dlog("C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/EXP_NCM1/AR12_Puro/")
matriz_dlog_exp_ncm2 <- empilhar_dlog("C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/EXP_NCM2/AR12_Puro/")
base_exp_ncm1_nivel <- integrar_agregado_para_nivel(matriz_dlog_exp_ncm1, df_hist_exp_ncm1, dic_exp_ncm1, "NCM1")
base_exp_ncm2_nivel <- integrar_agregado_para_nivel(matriz_dlog_exp_ncm2, df_hist_exp_ncm2, dic_exp_ncm2, "NCM2")

matriz_dlog_imp_ncm1 <- empilhar_dlog("C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/IMP_NCM1/AR12_Puro/")
matriz_dlog_imp_ncm2 <- empilhar_dlog("C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/IMP_NCM2/AR12_Puro/")
base_imp_ncm1_nivel <- integrar_agregado_para_nivel(matriz_dlog_imp_ncm1, df_hist_imp_ncm1, dic_imp_ncm1, "NCM1")
base_imp_ncm2_nivel <- integrar_agregado_para_nivel(matriz_dlog_imp_ncm2, df_hist_imp_ncm2, dic_imp_ncm2, "NCM2")

# ==============================================================================
# ETAPA 3: RECONCILIAÇÃO MinT-SHRINKAGE FORA DA AMOSTRA
# ==============================================================================
cat("\n[Etapa 3: Reconciliação MinT-shrinkage em janela expansiva]\n")

aplicar_reconciliacao_ncm2 <- function(base_ncm2, base_ncm1, ancora_macro, dic_ncm2, dic_ncm1, hist_real_wide, caminho_saida, arquivo_log) {
  n_bottom <- nrow(dic_ncm2); S_ncm2 <- diag(n_bottom); rownames(S_ncm2) <- dic_ncm2$NCM2
  S_total <- matrix(1, nrow = 1, ncol = n_bottom); rownames(S_total) <- "Total"
  
  niveis_ncm1 <- unique(dic_ncm2$NCM1)
  S_ncm1 <- matrix(0, nrow = length(niveis_ncm1), ncol = n_bottom); rownames(S_ncm1) <- niveis_ncm1
  for(i in 1:length(niveis_ncm1)) S_ncm1[i, ] <- ifelse(dic_ncm2$NCM1 == niveis_ncm1[i], 1, 0)
  
  # Cada capítulo NCM2 pertence a exatamente um grupo NCM1
  stopifnot(all(colSums(S_ncm1) == 1))
  
  S_matrix <- as.matrix(rbind(S_total, S_ncm1, S_ncm2)); todas_vars <- rownames(S_matrix)
  
  nomes_ncm1 <- dic_ncm1$NCM1; nomes_ncm2 <- dic_ncm2$NCM2
  ancora_long <- ancora_macro %>% tidyr::pivot_longer(cols = starts_with("h"), names_to = "Horizonte", names_prefix = "h", values_to = "Total") %>% dplyr::mutate(Horizonte = as.integer(Horizonte))
  
  base_unida <- base_ncm2[, c("Ano_Treino", "Mes_Treino", "Horizonte")] %>%
    dplyr::left_join(ancora_long[, c("Ano_Treino", "Mes_Treino", "Horizonte", "Total")], by = c("Ano_Treino", "Mes_Treino", "Horizonte")) %>%
    dplyr::left_join(base_ncm1[, c("Ano_Treino", "Mes_Treino", "Horizonte", nomes_ncm1)], by = c("Ano_Treino", "Mes_Treino", "Horizonte")) %>%
    dplyr::left_join(base_ncm2[, c("Ano_Treino", "Mes_Treino", "Horizonte", nomes_ncm2)], by = c("Ano_Treino", "Mes_Treino", "Horizonte"))
  
  base_unida$Data_Num_Origem <- base_unida$Ano_Treino * 100 + base_unida$Mes_Treino
  base_unida$Mes_Alvo <- (base_unida$Mes_Treino + base_unida$Horizonte - 1) %% 12 + 1
  base_unida$Ano_Alvo <- base_unida$Ano_Treino + floor((base_unida$Mes_Treino + base_unida$Horizonte - 1) / 12)
  base_unida$Data_Num_Alvo <- base_unida$Ano_Alvo * 100 + base_unida$Mes_Alvo
  
  Y_hat_full <- as.matrix(base_unida[, todas_vars])
  Y_real_full <- dplyr::left_join(base_unida[, "Data_Num_Alvo", drop=FALSE], hist_real_wide, by = c("Data_Num_Alvo" = "Data_Num"))[, todas_vars]
  
  # NAs de datas já observadas viram 0 (fluxo inexistente); datas futuras ficam NA
  max_data_real <- max(hist_real_wide$Data_Num, na.rm = TRUE)
  Y_real_full[is.na(Y_real_full) & base_unida$Data_Num_Alvo <= max_data_real] <- 0
  
  base_unida_erros <- cbind(base_unida[, c("Data_Num_Origem", "Data_Num_Alvo", "Horizonte")], as.data.frame(as.matrix(Y_real_full - Y_hat_full)))
  janelas_origem <- sort(unique(base_unida$Data_Num_Origem))
  
  cat("Reconciliação em janela expansiva:", basename(caminho_saida), "\n")
  
  matriz_reconciliada <- foreach(origem_atual = janelas_origem, .combine = 'rbind', .packages = c("dplyr", "corpcor", "Matrix")) %dopar% {
    
    # Covariância estimada só com erros a 1 passo de alvos já observados na origem (sem vazamento)
    erros_passados <- base_unida_erros %>% filter(Horizonte == 1, Data_Num_Alvo <= origem_atual) %>% select(all_of(todas_vars)) 
    
    if (nrow(erros_passados) < 12) {
      msg <- sprintf("[%s] Origem %d tem historico insuficiente (%d obs). OLS Fallback.", basename(caminho_saida), origem_atual, nrow(erros_passados))
      write(msg, file = arquivo_log, append = TRUE)
      # Menos de 12 erros: W = I (equivale ao MQO)
      W_inv <- diag(length(todas_vars))
    } else {
      # Inversa da covariância com shrinkage (Schäfer e Strimmer, 2005)
      W_inv <- as.matrix(corpcor::invcov.shrink(as.matrix(erros_passados), verbose = FALSE))
    }
    
    S_transp_W_inv_S <- t(S_matrix) %*% W_inv %*% S_matrix
    # Projeção MinT: P = S (S'W^-1 S)^-1 S'W^-1
    Matriz_P <- S_matrix %*% solve(S_transp_W_inv_S) %*% t(S_matrix) %*% W_inv
    
    dados_janela <- base_unida[base_unida$Data_Num_Origem == origem_atual, ]
    cbind(dados_janela[, c("Ano_Treino", "Mes_Treino", "Horizonte")], as.data.frame(t(Matriz_P %*% t(as.matrix(dados_janela[, todas_vars])))))
  }
  write.csv(matriz_reconciliada, caminho_saida, row.names = FALSE)
  cat("-> Arquivo de reconciliação salvo.\n\n")
}

aplicar_reconciliacao_ncm1 <- function(base_ncm1, ancora_macro, dic_ncm1, hist_real_wide, caminho_saida, arquivo_log) {
  n_bottom <- nrow(dic_ncm1); S_ncm1 <- diag(n_bottom); rownames(S_ncm1) <- dic_ncm1$NCM1
  S_total <- matrix(1, nrow = 1, ncol = n_bottom); rownames(S_total) <- "Total"
  S_matrix <- as.matrix(rbind(S_total, S_ncm1)); todas_vars <- rownames(S_matrix)
  
  nomes_ncm1 <- dic_ncm1$NCM1
  ancora_long <- ancora_macro %>% tidyr::pivot_longer(cols = starts_with("h"), names_to = "Horizonte", names_prefix = "h", values_to = "Total") %>% dplyr::mutate(Horizonte = as.integer(Horizonte))
  
  base_unida <- base_ncm1[, c("Ano_Treino", "Mes_Treino", "Horizonte")] %>%
    dplyr::left_join(ancora_long[, c("Ano_Treino", "Mes_Treino", "Horizonte", "Total")], by = c("Ano_Treino", "Mes_Treino", "Horizonte")) %>%
    dplyr::left_join(base_ncm1[, c("Ano_Treino", "Mes_Treino", "Horizonte", nomes_ncm1)], by = c("Ano_Treino", "Mes_Treino", "Horizonte"))
  
  base_unida$Data_Num_Origem <- base_unida$Ano_Treino * 100 + base_unida$Mes_Treino
  base_unida$Mes_Alvo <- (base_unida$Mes_Treino + base_unida$Horizonte - 1) %% 12 + 1
  base_unida$Ano_Alvo <- base_unida$Ano_Treino + floor((base_unida$Mes_Treino + base_unida$Horizonte - 1) / 12)
  base_unida$Data_Num_Alvo <- base_unida$Ano_Alvo * 100 + base_unida$Mes_Alvo
  
  Y_hat_full <- as.matrix(base_unida[, todas_vars])
  Y_real_full <- dplyr::left_join(base_unida[, "Data_Num_Alvo", drop=FALSE], hist_real_wide, by = c("Data_Num_Alvo" = "Data_Num"))[, todas_vars]
  
  # NAs de datas já observadas viram 0 (fluxo inexistente); datas futuras ficam NA
  max_data_real <- max(hist_real_wide$Data_Num, na.rm = TRUE)
  Y_real_full[is.na(Y_real_full) & base_unida$Data_Num_Alvo <= max_data_real] <- 0
  
  base_unida_erros <- cbind(base_unida[, c("Data_Num_Origem", "Data_Num_Alvo", "Horizonte")], as.data.frame(as.matrix(Y_real_full - Y_hat_full)))
  janelas_origem <- sort(unique(base_unida$Data_Num_Origem))
  
  cat("Reconciliação em janela expansiva:", basename(caminho_saida), "\n")
  
  matriz_reconciliada <- foreach(origem_atual = janelas_origem, .combine = 'rbind', .packages = c("dplyr", "corpcor", "Matrix")) %dopar% {
    
    # Covariância estimada só com erros a 1 passo de alvos já observados na origem (sem vazamento)
    erros_passados <- base_unida_erros %>% filter(Horizonte == 1, Data_Num_Alvo <= origem_atual) %>% select(all_of(todas_vars)) 
    
    if (nrow(erros_passados) < 12) { 
      msg <- sprintf("[%s] Origem %d tem historico insuficiente (%d obs). OLS Fallback.", basename(caminho_saida), origem_atual, nrow(erros_passados))
      write(msg, file = arquivo_log, append = TRUE)
      # Menos de 12 erros: W = I (equivale ao MQO)
      W_inv <- diag(length(todas_vars))
    } else {
      # Inversa da covariância com shrinkage (Schäfer e Strimmer, 2005)
      W_inv <- as.matrix(corpcor::invcov.shrink(as.matrix(erros_passados), verbose = FALSE))
    }
    
    S_transp_W_inv_S <- t(S_matrix) %*% W_inv %*% S_matrix
    # Projeção MinT: P = S (S'W^-1 S)^-1 S'W^-1
    Matriz_P <- S_matrix %*% solve(S_transp_W_inv_S) %*% t(S_matrix) %*% W_inv
    
    dados_janela <- base_unida[base_unida$Data_Num_Origem == origem_atual, ]
    cbind(dados_janela[, c("Ano_Treino", "Mes_Treino", "Horizonte")], as.data.frame(t(Matriz_P %*% t(as.matrix(dados_janela[, todas_vars])))))
  }
  write.csv(matriz_reconciliada, caminho_saida, row.names = FALSE)
  cat("-> Arquivo de reconciliação salvo.\n\n")
}

# ==============================================================================
# EXECUÇÃO - ÂNCORA VAR, NÓS AR(12)
# ==============================================================================
cat("\n[Processamento: Âncora VAR + nós AR(12)]\n")
aplicar_reconciliacao_ncm2(base_exp_ncm2_nivel, base_exp_ncm1_nivel, matriz_ancora_exp, dic_exp_ncm2, dic_exp_ncm1, hist_wide_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AR12_EXP.csv"), arquivo_log)
aplicar_reconciliacao_ncm2(base_imp_ncm2_nivel, base_imp_ncm1_nivel, matriz_ancora_imp, dic_imp_ncm2, dic_imp_ncm1, hist_wide_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AR12_IMP.csv"), arquivo_log)
aplicar_reconciliacao_ncm1(base_exp_ncm1_nivel, matriz_ancora_exp, dic_exp_ncm1, hist_wide_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AR12_EXP.csv"), arquivo_log)
aplicar_reconciliacao_ncm1(base_imp_ncm1_nivel, matriz_ancora_imp, dic_imp_ncm1, hist_wide_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AR12_IMP.csv"), arquivo_log)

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

aplicar_reconciliacao_ncm2(base_exp_ncm2_nivel_auto, base_exp_ncm1_nivel_auto, matriz_ancora_exp, dic_exp_ncm2, dic_exp_ncm1, hist_wide_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AUTOMETRICS_EXP.csv"), arquivo_log)
aplicar_reconciliacao_ncm2(base_imp_ncm2_nivel_auto, base_imp_ncm1_nivel_auto, matriz_ancora_imp, dic_imp_ncm2, dic_imp_ncm1, hist_wide_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AUTOMETRICS_IMP.csv"), arquivo_log)
aplicar_reconciliacao_ncm1(base_exp_ncm1_nivel_auto, matriz_ancora_exp, dic_exp_ncm1, hist_wide_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AUTOMETRICS_EXP.csv"), arquivo_log)
aplicar_reconciliacao_ncm1(base_imp_ncm1_nivel_auto, matriz_ancora_imp, dic_imp_ncm1, hist_wide_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AUTOMETRICS_IMP.csv"), arquivo_log)

# ==============================================================================
# EXECUÇÃO - ÂNCORA VECM (NÓS AR(12) E AUTOMETRICS)
# ==============================================================================
cat("\n[Carregando as âncoras do VECM...]\n")
caminho_base_vecm <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/VECM_TOTAL"
df_vecm_exp <- read.csv(file.path(caminho_base_vecm, "TOTAL_VECM_NIVEL_EXP.csv"))
df_vecm_imp <- read.csv(file.path(caminho_base_vecm, "TOTAL_VECM_NIVEL_IMP.csv"))
matriz_ancora_exp_vecm <- formatar_ancora_var_dinamica(df_vecm_exp, df_hist_exp_ncm1)
matriz_ancora_imp_vecm <- formatar_ancora_var_dinamica(df_vecm_imp, df_hist_imp_ncm1)

cat("\n[Processamento: Âncora VECM + nós AR(12)]\n")
aplicar_reconciliacao_ncm2(base_exp_ncm2_nivel, base_exp_ncm1_nivel, matriz_ancora_exp_vecm, dic_exp_ncm2, dic_exp_ncm1, hist_wide_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AR12_EXP_VECM.csv"), arquivo_log)
aplicar_reconciliacao_ncm2(base_imp_ncm2_nivel, base_imp_ncm1_nivel, matriz_ancora_imp_vecm, dic_imp_ncm2, dic_imp_ncm1, hist_wide_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AR12_IMP_VECM.csv"), arquivo_log)
aplicar_reconciliacao_ncm1(base_exp_ncm1_nivel, matriz_ancora_exp_vecm, dic_exp_ncm1, hist_wide_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AR12_EXP_VECM.csv"), arquivo_log)
aplicar_reconciliacao_ncm1(base_imp_ncm1_nivel, matriz_ancora_imp_vecm, dic_imp_ncm1, hist_wide_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AR12_IMP_VECM.csv"), arquivo_log)

cat("\n[Processamento: Âncora VECM + nós Autometrics]\n")
aplicar_reconciliacao_ncm2(base_exp_ncm2_nivel_auto, base_exp_ncm1_nivel_auto, matriz_ancora_exp_vecm, dic_exp_ncm2, dic_exp_ncm1, hist_wide_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AUTOMETRICS_EXP_VECM.csv"), arquivo_log)
aplicar_reconciliacao_ncm2(base_imp_ncm2_nivel_auto, base_imp_ncm1_nivel_auto, matriz_ancora_imp_vecm, dic_imp_ncm2, dic_imp_ncm1, hist_wide_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AUTOMETRICS_IMP_VECM.csv"), arquivo_log)
aplicar_reconciliacao_ncm1(base_exp_ncm1_nivel_auto, matriz_ancora_exp_vecm, dic_exp_ncm1, hist_wide_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AUTOMETRICS_EXP_VECM.csv"), arquivo_log)
aplicar_reconciliacao_ncm1(base_imp_ncm1_nivel_auto, matriz_ancora_imp_vecm, dic_imp_ncm1, hist_wide_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AUTOMETRICS_IMP_VECM.csv"), arquivo_log)

# ==============================================================================
# EXECUÇÃO - ÂNCORA STAMP (NÓS AR(12) E AUTOMETRICS)
# ==============================================================================
cat("\n[Carregando as âncoras do STAMP...]\n")
caminho_base_stamp <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/STATE_SPACE_TOTAL"
df_stamp_exp <- read.csv(file.path(caminho_base_stamp, "TOTAL_STAMP_LOG_EXP.csv"))
df_stamp_imp <- read.csv(file.path(caminho_base_stamp, "TOTAL_STAMP_LOG_IMP.csv"))
matriz_ancora_exp_stamp <- formatar_ancora_var_dinamica(df_stamp_exp, df_hist_exp_ncm1)
matriz_ancora_imp_stamp <- formatar_ancora_var_dinamica(df_stamp_imp, df_hist_imp_ncm1)

cat("\n[Processamento: Âncora STAMP + nós AR(12)]\n")
aplicar_reconciliacao_ncm2(base_exp_ncm2_nivel, base_exp_ncm1_nivel, matriz_ancora_exp_stamp, dic_exp_ncm2, dic_exp_ncm1, hist_wide_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AR12_EXP_STAMP.csv"), arquivo_log)
aplicar_reconciliacao_ncm2(base_imp_ncm2_nivel, base_imp_ncm1_nivel, matriz_ancora_imp_stamp, dic_imp_ncm2, dic_imp_ncm1, hist_wide_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AR12_IMP_STAMP.csv"), arquivo_log)
aplicar_reconciliacao_ncm1(base_exp_ncm1_nivel, matriz_ancora_exp_stamp, dic_exp_ncm1, hist_wide_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AR12_EXP_STAMP.csv"), arquivo_log)
aplicar_reconciliacao_ncm1(base_imp_ncm1_nivel, matriz_ancora_imp_stamp, dic_imp_ncm1, hist_wide_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AR12_IMP_STAMP.csv"), arquivo_log)

cat("\n[Processamento: Âncora STAMP + nós Autometrics]\n")
aplicar_reconciliacao_ncm2(base_exp_ncm2_nivel_auto, base_exp_ncm1_nivel_auto, matriz_ancora_exp_stamp, dic_exp_ncm2, dic_exp_ncm1, hist_wide_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AUTOMETRICS_EXP_STAMP.csv"), arquivo_log)
aplicar_reconciliacao_ncm2(base_imp_ncm2_nivel_auto, base_imp_ncm1_nivel_auto, matriz_ancora_imp_stamp, dic_imp_ncm2, dic_imp_ncm1, hist_wide_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AUTOMETRICS_IMP_STAMP.csv"), arquivo_log)
aplicar_reconciliacao_ncm1(base_exp_ncm1_nivel_auto, matriz_ancora_exp_stamp, dic_exp_ncm1, hist_wide_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AUTOMETRICS_EXP_STAMP.csv"), arquivo_log)
aplicar_reconciliacao_ncm1(base_imp_ncm1_nivel_auto, matriz_ancora_imp_stamp, dic_imp_ncm1, hist_wide_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AUTOMETRICS_IMP_STAMP.csv"), arquivo_log)

# ==============================================================================
# DESLIGAR CLUSTER
# ==============================================================================
stopCluster(cl)
cat("\n[Processamento Finalizado. Cluster desligado.]\n")