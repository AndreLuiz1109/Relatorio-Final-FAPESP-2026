# ===============================================================================================
# PROJETO: PREVISÃO HIERÁRQUICA DA BALANÇA COMERCIAL BRASILEIRA (NCM1 E NCM2 x REGIÃO)
# MÉTODO: MinT-shrinkage fora da amostra (janela expansiva, sem vazamento)
# ===============================================================================================

library(dplyr)
library(Matrix)
library(doParallel)
library(foreach)
library(parallel)
library(tidyr)
library(corpcor) 

# --- CONFIGURAÇÕES DE CAMINHOS ---
pasta_dados <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Dados_Regioes"
pasta_forecasts_micro <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24 Regioes"
pasta_forecasts_macro <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24"
pasta_resultados <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Resultados_Shrinkage_Regioes"

if (!dir.exists(pasta_resultados)) dir.create(pasta_resultados, recursive = TRUE)

# Log das origens em que o MinT recorre ao MQO (os workers paralelos não imprimem no console)
arquivo_log <- file.path(pasta_resultados, "log_auditoria_regioes.txt")
write("=== LOG DE ATIVAÇÃO DO FALLBACK OLS (Regiões) ===", file = arquivo_log)

# ==============================================================================
# ETAPA 1: PREPARAÇÃO DAS ÂNCORAS MACROECONÔMICAS (NÍVEL 0) E HISTÓRICO WIDE
# ==============================================================================
cat("\n[Etapa 1: Carregando histórico e âncoras agregadas...]\n")

df_hist_exp_macro <- as.data.frame(readxl::read_excel("C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Dados/Exportação/Agregado_EXP.xlsx", sheet = "1 Digito(s)"))
df_hist_imp_macro <- as.data.frame(readxl::read_excel("C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Dados/Importação/Agregado_IMP.xlsx", sheet = "1 Digito(s)"))

# Âncora: log-nível -> nível, com teto de 1,6 x a média dos últimos 12 meses observados
formatar_ancora_var_dinamica <- function(caminho_arquivo, df_historico) {
  df <- read.csv(caminho_arquivo)[, -1]
  colnames(df)[1:2] <- c("Ano_Treino", "Mes_Treino")
  colnames(df)[3:26] <- paste0("h", 1:24) 
  df[, 3:26] <- exp(df[, 3:26]) 
  
  df_hist <- df_historico %>% group_by(CO_ANO, CO_MES) %>% summarise(Total = sum(VL_FOB, na.rm = TRUE), .groups = "drop") %>% mutate(Data = sprintf("%04d-%02d", CO_ANO, CO_MES))
  
  for (i in 1:nrow(df)) {
    data_str <- sprintf("%04d-%02d", df$Ano_Treino[i], df$Mes_Treino[i])
    idx_atual <- max(which(df_hist$Data <= data_str))
    lim <- if(is.infinite(idx_atual) || length(idx_atual) == 0) 45 else mean(df_hist$Total[max(1, idx_atual - 11):idx_atual], na.rm = TRUE) * 1.60
    
    v <- as.numeric(df[i, 3:26])
    v[v > lim | is.infinite(v)] <- lim
    df[i, 3:26] <- as.list(v)
  }
  return(df)
}

ancora_exp_var   <- formatar_ancora_var_dinamica(file.path(pasta_forecasts_macro, "VAR_NIVEL/TOTAL_VAR_NIVEL_EXP.csv"), df_hist_exp_macro)
ancora_imp_var   <- formatar_ancora_var_dinamica(file.path(pasta_forecasts_macro, "VAR_NIVEL/TOTAL_VAR_NIVEL_IMP.csv"), df_hist_imp_macro)
ancora_exp_vecm  <- formatar_ancora_var_dinamica(file.path(pasta_forecasts_macro, "VECM_TOTAL/TOTAL_VECM_NIVEL_EXP.csv"), df_hist_exp_macro)
ancora_imp_vecm  <- formatar_ancora_var_dinamica(file.path(pasta_forecasts_macro, "VECM_TOTAL/TOTAL_VECM_NIVEL_IMP.csv"), df_hist_imp_macro)
ancora_exp_stamp <- formatar_ancora_var_dinamica(file.path(pasta_forecasts_macro, "STATE_SPACE_TOTAL/TOTAL_STAMP_LOG_EXP.csv"), df_hist_exp_macro)
ancora_imp_stamp <- formatar_ancora_var_dinamica(file.path(pasta_forecasts_macro, "STATE_SPACE_TOTAL/TOTAL_STAMP_LOG_IMP.csv"), df_hist_imp_macro)

# --- HISTÓRICO REAL WIDE PARA CALCULAR OS ERROS DO SHRINKAGE ---
preparar_historico_wide_regiao <- function(c1, c2) {
  fmt <- function(df) { df$Data_Num <- as.numeric(gsub("-", "", df$Data)); df$Data <- NULL; return(df) }
  h1 <- fmt(read.csv(c1, check.names=FALSE))
  h2 <- fmt(read.csv(c2, check.names=FALSE))
  
  wide <- h1 %>% left_join(h2, by="Data_Num")
  
  cols_ncm1 <- setdiff(colnames(h1), "Data_Num")
  wide$Total <- rowSums(wide[, cols_ncm1], na.rm=TRUE)
  return(wide)
}

hist_real_exp <- preparar_historico_wide_regiao(file.path(pasta_dados, "Exportação/EXP_NCM_1_Regiao_Wide.csv"), file.path(pasta_dados, "Exportação/EXP_NCM_2_Regiao_Wide.csv"))
hist_real_imp <- preparar_historico_wide_regiao(file.path(pasta_dados, "Importação/IMP_NCM_1_Regiao_Wide.csv"), file.path(pasta_dados, "Importação/IMP_NCM_2_Regiao_Wide.csv"))


# ==============================================================================
# LIGANDO O CLUSTER PARA PARALELISMO
# ==============================================================================
num_cores <- detectCores() - 1 
cat("\n[Iniciando processamento paralelo com", num_cores, "núcleos...]\n")
cl <- makeCluster(num_cores); registerDoParallel(cl)


# ==============================================================================
# ETAPA 2: FUNÇÕES DE EMPILHAMENTO E INTEGRAÇÃO (DLOG PARA NÍVEL)
# ==============================================================================
cat("[Etapa 2: Integrando o DLog para nível em US$ FOB (NCM x região)...]\n")

empilhar_dlog <- function(pasta, cols) {
  lst <- list()
  for (ano in 2000:2025) {
    for (mes in 1:12) {
      if (ano == 2000 && mes < 12) next
      arq <- file.path(pasta, paste0("Prev_", ano, "_", mes, ".csv"))
      if (file.exists(arq)) {
        df <- read.csv(arq, check.names = FALSE)[, -1, drop = FALSE]
        colnames(df) <- cols; df$Horizonte <- 1:nrow(df); df$Ano_Treino <- ano; df$Mes_Treino <- mes
        lst[[length(lst) + 1]] <- df[, c("Ano_Treino", "Mes_Treino", "Horizonte", setdiff(names(df), c("Ano_Treino", "Mes_Treino", "Horizonte")))]
      }
    }
  }
  return(bind_rows(lst))
}

integrar_agregado_wide <- function(pasta, hist_csv) {
  df_h <- read.csv(hist_csv, check.names = FALSE)
  cols <- setdiff(colnames(df_h), "Data")
  df_dlog <- empilhar_dlog(pasta, cols)
  if(is.null(df_dlog) || nrow(df_dlog) == 0) return(NULL)
  
  janelas <- unique(df_dlog[, c("Ano_Treino", "Mes_Treino")])
  
  bind_rows(foreach(i = 1:nrow(janelas), .packages = "dplyr") %dopar% {
    a <- janelas$Ano_Treino[i]; m <- janelas$Mes_Treino[i]; d_str <- sprintf("%04d-%02d", a, m)
    dlog <- as.matrix(subset(df_dlog, Ano_Treino == a & Mes_Treino == m)[, cols])
    lh <- df_h[df_h$Data == d_str, cols]
    
    anc <- if(nrow(lh) == 0) rep(1e-8, length(cols)) else as.numeric(lh[1, ])
    anc[is.na(anc) | anc <= 0] <- 1e-8
    
    # Integra o DLog a partir do último valor positivo observado de cada nó
    niv <- exp(sweep(apply(dlog, 2, cumsum), 2, log(anc), "+"))
    
    # Trajetória explosiva (> US$ 15 bi em algum mês): substituída pela média dos últimos 12 meses observados
    for (c_idx in 1:ncol(niv)) {
      if (any(niv[, c_idx] > 15 | is.infinite(niv[, c_idx]), na.rm=TRUE)) {
        ix <- max(which(df_h$Data <= d_str))
        if(is.infinite(ix) || length(ix) == 0) {
          niv[, c_idx] <- 1e-8
        } else {
          # Nó sem histórico nos últimos 12 meses: valor residual em vez de NaN
          media_12m <- mean(as.numeric(df_h[max(1, ix-11):ix, cols[c_idx]]), na.rm=TRUE)
          niv[, c_idx] <- if(is.nan(media_12m) || is.na(media_12m)) 1e-8 else media_12m
        }
      }
    }
    
    res <- as.data.frame(niv); colnames(res) <- cols; res$Ano_Treino <- a; res$Mes_Treino <- m; res$Horizonte <- 1:nrow(res)
    res[, c("Ano_Treino", "Mes_Treino", "Horizonte", cols)]
  })
}

# --- AR12 ---
cat(" -> Integrando Exportações (AR12)...\n")
base_exp_ncm1_ar12 <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "EXP_NCM1_Regiao/AR12_Puro/"), file.path(pasta_dados, "Exportação/EXP_NCM_1_Regiao_Wide.csv"))
base_exp_ncm2_ar12 <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "EXP_NCM2_Regiao/AR12_Puro/"), file.path(pasta_dados, "Exportação/EXP_NCM_2_Regiao_Wide.csv"))

cat(" -> Integrando Importações (AR12)...\n")
base_imp_ncm1_ar12 <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "IMP_NCM1_Regiao/AR12_Puro/"), file.path(pasta_dados, "Importação/IMP_NCM_1_Regiao_Wide.csv"))
base_imp_ncm2_ar12 <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "IMP_NCM2_Regiao/AR12_Puro/"), file.path(pasta_dados, "Importação/IMP_NCM_2_Regiao_Wide.csv"))

# --- AUTOMETRICS ---
cat(" -> Integrando Exportações (Autometrics)...\n")
base_exp_ncm1_auto <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "EXP_NCM1_Regiao/Autometrics_No_IIS/"), file.path(pasta_dados, "Exportação/EXP_NCM_1_Regiao_Wide.csv"))
base_exp_ncm2_auto <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "EXP_NCM2_Regiao/Autometrics_No_IIS/"), file.path(pasta_dados, "Exportação/EXP_NCM_2_Regiao_Wide.csv"))

cat(" -> Integrando Importações (Autometrics)...\n")
base_imp_ncm1_auto <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "IMP_NCM1_Regiao/Autometrics_No_IIS/"), file.path(pasta_dados, "Importação/IMP_NCM_1_Regiao_Wide.csv"))
base_imp_ncm2_auto <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "IMP_NCM2_Regiao/Autometrics_No_IIS/"), file.path(pasta_dados, "Importação/IMP_NCM_2_Regiao_Wide.csv"))


# ==============================================================================
# ETAPA 3: RECONCILIAÇÃO MinT-SHRINKAGE FORA DA AMOSTRA (NCM1 E NCM2 x REGIÃO)
# ==============================================================================
cat("\n[Etapa 3: Reconciliação MinT-shrinkage (NCM1 e NCM2 x região)]\n")

aplicar_reconciliacao_regional_ncm2 <- function(base_ncm2, base_ncm1, ancora_macro, hist_real_wide, caminho_saida, arquivo_log) {
  cols_ncm2 <- setdiff(colnames(base_ncm2), c("Ano_Treino", "Mes_Treino", "Horizonte"))
  cols_ncm1 <- setdiff(colnames(base_ncm1), c("Ano_Treino", "Mes_Treino", "Horizonte"))
  n_bottom <- length(cols_ncm2)
  
  # 1. Matriz S via Expressão Regular (Regional)
  S_ncm2 <- diag(n_bottom); rownames(S_ncm2) <- cols_ncm2
  S_tot <- matrix(1, nrow = 1, ncol = n_bottom); rownames(S_tot) <- "Total"
  
  S_ncm1 <- matrix(0, nrow = length(cols_ncm1), ncol = n_bottom)
  rownames(S_ncm1) <- cols_ncm1; colnames(S_ncm1) <- cols_ncm2
  
  for(c2 in cols_ncm2) {
    # Pai do nó NCM2-região: mesmo primeiro dígito e mesma região
    parent <- sub("VL_FOB_NCM_([0-9])[0-9]_(.*)", "VL_FOB_NCM_\\1_\\2", c2)
    if(parent %in% cols_ncm1) S_ncm1[parent, c2] <- 1
  }
  
  stopifnot(all(colSums(S_ncm1) == 1))
  
  S_matrix <- as.matrix(rbind(S_tot, S_ncm1, S_ncm2))
  todas_vars <- rownames(S_matrix)
  
  # 2. Alinha previsões e realizados por data-alvo para calcular os erros
  anc_long <- ancora_macro %>% 
    pivot_longer(cols=starts_with("h"), names_to="Horizonte", names_prefix="h", values_to="Total") %>% 
    mutate(Horizonte=as.integer(Horizonte))
  
  base_unida <- base_ncm2[, c("Ano_Treino", "Mes_Treino", "Horizonte")] %>%
    left_join(anc_long[, c("Ano_Treino", "Mes_Treino", "Horizonte", "Total")], by = c("Ano_Treino", "Mes_Treino", "Horizonte")) %>%
    left_join(base_ncm1, by = c("Ano_Treino", "Mes_Treino", "Horizonte")) %>%
    left_join(base_ncm2, by = c("Ano_Treino", "Mes_Treino", "Horizonte"))
  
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
      # NCM2 x região: nós (531) acima do número de erros; W diagonal com variâncias regularizadas
      # (Schäfer e Strimmer, 2005), sem correlações, para evitar projeções instáveis
      v_shr <- as.numeric(corpcor::var.shrink(as.matrix(erros_passados), verbose = FALSE))
      v_shr[!is.finite(v_shr) | v_shr <= 0] <- median(v_shr[v_shr > 0], na.rm = TRUE)
      W_inv <- diag(1 / v_shr)
    }
    
    S_transp_W_inv_S <- t(S_matrix) %*% W_inv %*% S_matrix
    # Projeção MinT: P = S (S'W^-1 S)^-1 S'W^-1
    Matriz_P <- S_matrix %*% solve(S_transp_W_inv_S) %*% t(S_matrix) %*% W_inv
    
    dados_janela <- base_unida[base_unida$Data_Num_Origem == origem_atual, ]
    cbind(dados_janela[, c("Ano_Treino", "Mes_Treino", "Horizonte")], as.data.frame(t(Matriz_P %*% t(as.matrix(dados_janela[, todas_vars])))))
  }
  
  colnames(matriz_reconciliada) <- c("Ano_Treino", "Mes_Treino", "Horizonte", todas_vars)
  write.csv(matriz_reconciliada, caminho_saida, row.names = FALSE)
  cat("-> Arquivo de reconciliação salvo. Totais negativos:", sum(matriz_reconciliada$Total < 0),
      "| Células negativas (%):", round(100 * mean(as.matrix(matriz_reconciliada[, todas_vars]) < 0), 2), "\n\n")
}

aplicar_reconciliacao_regional_ncm1 <- function(base_ncm1, ancora_macro, hist_real_wide, caminho_saida, arquivo_log) {
  cols_ncm1 <- setdiff(colnames(base_ncm1), c("Ano_Treino", "Mes_Treino", "Horizonte"))
  n_bottom <- length(cols_ncm1)
  
  S_ncm1 <- diag(n_bottom); rownames(S_ncm1) <- cols_ncm1
  S_tot <- matrix(1, nrow = 1, ncol = n_bottom); rownames(S_tot) <- "Total"
  
  S_matrix <- as.matrix(rbind(S_tot, S_ncm1))
  todas_vars <- rownames(S_matrix)
  
  anc_long <- ancora_macro %>% 
    pivot_longer(cols=starts_with("h"), names_to="Horizonte", names_prefix="h", values_to="Total") %>% 
    mutate(Horizonte=as.integer(Horizonte))
  
  base_unida <- base_ncm1[, c("Ano_Treino", "Mes_Treino", "Horizonte")] %>%
    left_join(anc_long[, c("Ano_Treino", "Mes_Treino", "Horizonte", "Total")], by = c("Ano_Treino", "Mes_Treino", "Horizonte")) %>%
    left_join(base_ncm1, by = c("Ano_Treino", "Mes_Treino", "Horizonte"))
  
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
  
  colnames(matriz_reconciliada) <- c("Ano_Treino", "Mes_Treino", "Horizonte", todas_vars)
  write.csv(matriz_reconciliada, caminho_saida, row.names = FALSE)
  cat("-> Arquivo de reconciliação salvo. Totais negativos:", sum(matriz_reconciliada$Total < 0),
      "| Células negativas (%):", round(100 * mean(as.matrix(matriz_reconciliada[, todas_vars]) < 0), 2), "\n\n")
}


# ==============================================================================
# EXECUÇÃO - ÂNCORA VAR (AR12 E AUTOMETRICS)
# ==============================================================================
cat("\n[Processamento: Âncora VAR + Regiões]\n")

# NCM2
aplicar_reconciliacao_regional_ncm2(base_exp_ncm2_ar12, base_exp_ncm1_ar12, ancora_exp_var, hist_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_Regiao_AR12_EXP.csv"), arquivo_log)
aplicar_reconciliacao_regional_ncm2(base_imp_ncm2_ar12, base_imp_ncm1_ar12, ancora_imp_var, hist_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_Regiao_AR12_IMP.csv"), arquivo_log)
aplicar_reconciliacao_regional_ncm2(base_exp_ncm2_auto, base_exp_ncm1_auto, ancora_exp_var, hist_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_Regiao_AUTOMETRICS_EXP.csv"), arquivo_log)
aplicar_reconciliacao_regional_ncm2(base_imp_ncm2_auto, base_imp_ncm1_auto, ancora_imp_var, hist_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_Regiao_AUTOMETRICS_IMP.csv"), arquivo_log)

# NCM1
aplicar_reconciliacao_regional_ncm1(base_exp_ncm1_ar12, ancora_exp_var, hist_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_Regiao_AR12_EXP.csv"), arquivo_log)
aplicar_reconciliacao_regional_ncm1(base_imp_ncm1_ar12, ancora_imp_var, hist_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_Regiao_AR12_IMP.csv"), arquivo_log)
aplicar_reconciliacao_regional_ncm1(base_exp_ncm1_auto, ancora_exp_var, hist_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_Regiao_AUTOMETRICS_EXP.csv"), arquivo_log)
aplicar_reconciliacao_regional_ncm1(base_imp_ncm1_auto, ancora_imp_var, hist_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_Regiao_AUTOMETRICS_IMP.csv"), arquivo_log)

# ==============================================================================
# EXECUÇÃO - ÂNCORA VECM (AR12 E AUTOMETRICS)
# ==============================================================================
cat("\n[Processamento: Âncora VECM + Regiões]\n")

# NCM2
aplicar_reconciliacao_regional_ncm2(base_exp_ncm2_ar12, base_exp_ncm1_ar12, ancora_exp_vecm, hist_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_Regiao_AR12_EXP_VECM.csv"), arquivo_log)
aplicar_reconciliacao_regional_ncm2(base_imp_ncm2_ar12, base_imp_ncm1_ar12, ancora_imp_vecm, hist_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_Regiao_AR12_IMP_VECM.csv"), arquivo_log)
aplicar_reconciliacao_regional_ncm2(base_exp_ncm2_auto, base_exp_ncm1_auto, ancora_exp_vecm, hist_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_Regiao_AUTOMETRICS_EXP_VECM.csv"), arquivo_log)
aplicar_reconciliacao_regional_ncm2(base_imp_ncm2_auto, base_imp_ncm1_auto, ancora_imp_vecm, hist_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_Regiao_AUTOMETRICS_IMP_VECM.csv"), arquivo_log)

# NCM1
aplicar_reconciliacao_regional_ncm1(base_exp_ncm1_ar12, ancora_exp_vecm, hist_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_Regiao_AR12_EXP_VECM.csv"), arquivo_log)
aplicar_reconciliacao_regional_ncm1(base_imp_ncm1_ar12, ancora_imp_vecm, hist_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_Regiao_AR12_IMP_VECM.csv"), arquivo_log)
aplicar_reconciliacao_regional_ncm1(base_exp_ncm1_auto, ancora_exp_vecm, hist_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_Regiao_AUTOMETRICS_EXP_VECM.csv"), arquivo_log)
aplicar_reconciliacao_regional_ncm1(base_imp_ncm1_auto, ancora_imp_vecm, hist_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_Regiao_AUTOMETRICS_IMP_VECM.csv"), arquivo_log)

# ==============================================================================
# EXECUÇÃO - ÂNCORA STAMP (AR12 E AUTOMETRICS)
# ==============================================================================
cat("\n[Processamento: Âncora STAMP + Regiões]\n")

# NCM2
aplicar_reconciliacao_regional_ncm2(base_exp_ncm2_ar12, base_exp_ncm1_ar12, ancora_exp_stamp, hist_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_Regiao_AR12_EXP_STAMP.csv"), arquivo_log)
aplicar_reconciliacao_regional_ncm2(base_imp_ncm2_ar12, base_imp_ncm1_ar12, ancora_imp_stamp, hist_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_Regiao_AR12_IMP_STAMP.csv"), arquivo_log)
aplicar_reconciliacao_regional_ncm2(base_exp_ncm2_auto, base_exp_ncm1_auto, ancora_exp_stamp, hist_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_Regiao_AUTOMETRICS_EXP_STAMP.csv"), arquivo_log)
aplicar_reconciliacao_regional_ncm2(base_imp_ncm2_auto, base_imp_ncm1_auto, ancora_imp_stamp, hist_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_Regiao_AUTOMETRICS_IMP_STAMP.csv"), arquivo_log)

# NCM1
aplicar_reconciliacao_regional_ncm1(base_exp_ncm1_ar12, ancora_exp_stamp, hist_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_Regiao_AR12_EXP_STAMP.csv"), arquivo_log)
aplicar_reconciliacao_regional_ncm1(base_imp_ncm1_ar12, ancora_imp_stamp, hist_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_Regiao_AR12_IMP_STAMP.csv"), arquivo_log)
aplicar_reconciliacao_regional_ncm1(base_exp_ncm1_auto, ancora_exp_stamp, hist_real_exp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_Regiao_AUTOMETRICS_EXP_STAMP.csv"), arquivo_log)
aplicar_reconciliacao_regional_ncm1(base_imp_ncm1_auto, ancora_imp_stamp, hist_real_imp, file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_Regiao_AUTOMETRICS_IMP_STAMP.csv"), arquivo_log)

# ==============================================================================
# DESLIGAR CLUSTER
# ==============================================================================
stopCluster(cl)
cat("\n[Reconciliações MinT-shrinkage regionais (NCM1 e NCM2) exportadas. Processamento finalizado.]\n")