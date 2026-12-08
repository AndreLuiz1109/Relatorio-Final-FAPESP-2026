# ===============================================================================================
# PROJETO: PREVISÃO HIERÁRQUICA DA BALANÇA COMERCIAL BRASILEIRA (MODELO SEM REGIÕES)
# MÉTODO: MinT-Shrinkage CONJUNTO (covariância conjunta de exportações e importações)
# ===============================================================================================

library(dplyr)
library(Matrix)
library(doParallel)
library(foreach)
library(parallel)
library(tidyr)
library(corpcor) 

# --- CONFIGURAÇÕES DE CAMINHOS ---
pasta_dados <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Dados"
pasta_forecasts_micro <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24"
pasta_forecasts_macro <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24"
pasta_resultados <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Resultados_Shrinkage_Conjunto"

if (!dir.exists(pasta_resultados)) dir.create(pasta_resultados, recursive = TRUE)

arquivo_log <- file.path(pasta_resultados, "log_auditoria_conjunto.txt")
write("=== LOG DE ATIVAÇÃO DO FALLBACK OLS (Shrinkage Conjunto) ===", file = arquivo_log)

# ==============================================================================
# ETAPA 1: PREPARAÇÃO DAS ÂNCORAS MACROECONÔMICAS COM LIMITES DINÂMICOS
# ==============================================================================
cat("\n[Etapa 1: Carregando histórico e âncoras agregadas...]\n")

df_hist_exp_macro <- as.data.frame(readxl::read_excel(file.path(pasta_dados, "Exportação/Agregado_EXP.xlsx"), sheet = "1 Digito(s)"))
df_hist_imp_macro <- as.data.frame(readxl::read_excel(file.path(pasta_dados, "Importação/Agregado_IMP.xlsx"), sheet = "1 Digito(s)"))

# Âncora: log-nível -> nível, com teto de 1,6 x a média dos últimos 12 meses observados
formatar_ancora_var_dinamica <- function(caminho_arquivo, df_historico) {
  df <- read.csv(caminho_arquivo)[, -1]
  colnames(df)[1:2] <- c("Ano_Treino", "Mes_Treino"); colnames(df)[3:26] <- paste0("h", 1:24) 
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

ancora_exp_vecm  <- formatar_ancora_var_dinamica(file.path(pasta_forecasts_macro, "VECM_TOTAL/TOTAL_VECM_NIVEL_EXP.csv"), df_hist_exp_macro)
ancora_imp_vecm  <- formatar_ancora_var_dinamica(file.path(pasta_forecasts_macro, "VECM_TOTAL/TOTAL_VECM_NIVEL_IMP.csv"), df_hist_imp_macro)
ancora_exp_stamp <- formatar_ancora_var_dinamica(file.path(pasta_forecasts_macro, "STATE_SPACE_TOTAL/TOTAL_STAMP_LOG_EXP.csv"), df_hist_exp_macro)
ancora_imp_stamp <- formatar_ancora_var_dinamica(file.path(pasta_forecasts_macro, "STATE_SPACE_TOTAL/TOTAL_STAMP_LOG_IMP.csv"), df_hist_imp_macro)

# --- HISTÓRICO REAL WIDE PARA CALCULAR OS ERROS DO SHRINKAGE ---
preparar_historico_wide <- function(c1, c2=NULL) {
  fmt <- function(df) { df$Data_Num <- as.numeric(gsub("-", "", df$Data)); df$Data <- NULL; return(df) }
  h1 <- fmt(read.csv(c1, check.names=FALSE))
  if(!is.null(c2)) {
    h2 <- fmt(read.csv(c2, check.names=FALSE))
    wide <- h1 %>% left_join(h2, by="Data_Num")
  } else { wide <- h1 }
  cols_ncm1 <- setdiff(colnames(h1), "Data_Num")
  wide$Total <- rowSums(wide[, cols_ncm1], na.rm=TRUE)
  return(wide)
}

hist_real_exp <- preparar_historico_wide(file.path(pasta_dados, "Exportação/EXP_NCM_1_Wide.csv"), file.path(pasta_dados, "Exportação/EXP_NCM_2_Wide.csv"))
hist_real_imp <- preparar_historico_wide(file.path(pasta_dados, "Importação/IMP_NCM_1_Wide.csv"), file.path(pasta_dados, "Importação/IMP_NCM_2_Wide.csv"))

# ==============================================================================
# LIGANDO O CLUSTER PARA PARALELISMO
# ==============================================================================
num_cores <- detectCores() - 1 
cat("\n[Iniciando processamento paralelo com", num_cores, "núcleos...]\n")
cl <- makeCluster(num_cores); registerDoParallel(cl)

# ==============================================================================
# ETAPA 2: FUNÇÕES DE EMPILHAMENTO E INTEGRAÇÃO (DLOG PARA NÍVEL)
# ==============================================================================
cat("[Etapa 2: Integrando o DLog para nível em US$ FOB...]\n")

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
          media_12m <- mean(as.numeric(df_h[max(1, ix-11):ix, cols[c_idx]]), na.rm=TRUE)
          niv[, c_idx] <- if(is.nan(media_12m) || is.na(media_12m)) 1e-8 else media_12m
        }
      }
    }
    res <- as.data.frame(niv); colnames(res) <- cols; res$Ano_Treino <- a; res$Mes_Treino <- m; res$Horizonte <- 1:nrow(res)
    res[, c("Ano_Treino", "Mes_Treino", "Horizonte", cols)]
  })
}

cat(" -> Integrando Bases Micro...\n")
base_exp_ncm1_ar12 <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "EXP_NCM1/AR12_Puro/"), file.path(pasta_dados, "Exportação/EXP_NCM_1_Wide.csv"))
base_exp_ncm2_ar12 <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "EXP_NCM2/AR12_Puro/"), file.path(pasta_dados, "Exportação/EXP_NCM_2_Wide.csv"))
base_imp_ncm1_ar12 <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "IMP_NCM1/AR12_Puro/"), file.path(pasta_dados, "Importação/IMP_NCM_1_Wide.csv"))
base_imp_ncm2_ar12 <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "IMP_NCM2/AR12_Puro/"), file.path(pasta_dados, "Importação/IMP_NCM_2_Wide.csv"))

base_exp_ncm1_auto <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "EXP_NCM1/Autometrics_No_IIS/"), file.path(pasta_dados, "Exportação/EXP_NCM_1_Wide.csv"))
base_exp_ncm2_auto <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "EXP_NCM2/Autometrics_No_IIS/"), file.path(pasta_dados, "Exportação/EXP_NCM_2_Wide.csv"))
base_imp_ncm1_auto <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "IMP_NCM1/Autometrics_No_IIS/"), file.path(pasta_dados, "Importação/IMP_NCM_1_Wide.csv"))
base_imp_ncm2_auto <- integrar_agregado_wide(file.path(pasta_forecasts_micro, "IMP_NCM2/Autometrics_No_IIS/"), file.path(pasta_dados, "Importação/IMP_NCM_2_Wide.csv"))


# ==============================================================================
# ETAPA 3: RECONCILIAÇÃO MinT-SHRINKAGE CONJUNTA (EXP E IMP NA MESMA MATRIZ)
# ==============================================================================
cat("\n[Etapa 3: Reconciliação MinT-shrinkage conjunta (exportações e importações)]\n")

# Nós presentes em só um fluxo recebem valor residual: as duas árvores precisam ter a mesma estrutura
completar_colunas <- function(df, cols_alvo) {
  faltantes <- setdiff(cols_alvo, colnames(df))
  if(length(faltantes) > 0) { for(col in faltantes) df[[col]] <- 1e-8 }
  return(df)
}

aplicar_reconciliacao_conjunta_ncm2 <- function(b_e2, b_e1, anc_e, h_e_wide, b_i2, b_i1, anc_i, h_i_wide, saida_exp, saida_imp, arquivo_log) {
  
  cols_n2_e <- setdiff(colnames(b_e2), c("Ano_Treino", "Mes_Treino", "Horizonte")); cols_n2_i <- setdiff(colnames(b_i2), c("Ano_Treino", "Mes_Treino", "Horizonte"))
  cols_n2 <- sort(union(cols_n2_e, cols_n2_i))
  
  cols_n1_e <- setdiff(colnames(b_e1), c("Ano_Treino", "Mes_Treino", "Horizonte")); cols_n1_i <- setdiff(colnames(b_i1), c("Ano_Treino", "Mes_Treino", "Horizonte"))
  cols_n1 <- sort(union(cols_n1_e, cols_n1_i))
  
  b_e2 <- completar_colunas(b_e2, cols_n2); b_i2 <- completar_colunas(b_i2, cols_n2)
  b_e1 <- completar_colunas(b_e1, cols_n1); b_i1 <- completar_colunas(b_i1, cols_n1)
  h_e_wide <- completar_colunas(h_e_wide, c(cols_n1, cols_n2)); h_i_wide <- completar_colunas(h_i_wide, c(cols_n1, cols_n2))
  
  n_bottom <- length(cols_n2)
  S_n2 <- diag(n_bottom); rownames(S_n2) <- cols_n2
  S_tot <- matrix(1, nrow = 1, ncol = n_bottom); rownames(S_tot) <- "Total"
  S_n1 <- matrix(0, nrow = length(cols_n1), ncol = n_bottom)
  rownames(S_n1) <- cols_n1; colnames(S_n1) <- cols_n2
  
  for(c2 in cols_n2) {
    parent <- sub("VL_FOB_NCM_([0-9])[0-9]", "VL_FOB_NCM_\\1", c2)
    if(parent %in% cols_n1) S_n1[parent, c2] <- 1
  }
  stopifnot(all(colSums(S_n1) == 1))
  
  S_NCM <- as.matrix(rbind(S_tot, S_n1, S_n2)); vars_ncm <- rownames(S_NCM)
  
  # Árvore conjunta: blocos de exportações e importações na diagonal
  S_Conjunta <- as.matrix(bdiag(S_NCM, S_NCM))
  rownames(S_Conjunta) <- c(paste0("EXP_", vars_ncm), paste0("IMP_", vars_ncm))
  
  prep_errors <- function(b2, b1, anc, h_wide) {
    anc_long <- anc %>% pivot_longer(cols=starts_with("h"), names_to="Horizonte", names_prefix="h", values_to="Total") %>% mutate(Horizonte=as.integer(Horizonte))
    b_u <- b2[, 1:3] %>% left_join(anc_long[,c("Ano_Treino","Mes_Treino","Horizonte","Total")], by=c("Ano_Treino","Mes_Treino","Horizonte")) %>% left_join(b1, by=c("Ano_Treino","Mes_Treino","Horizonte")) %>% left_join(b2, by=c("Ano_Treino","Mes_Treino","Horizonte"))
    
    b_u$Data_Num_Origem <- b_u$Ano_Treino * 100 + b_u$Mes_Treino
    b_u$Data_Num_Alvo <- (b_u$Ano_Treino + floor((b_u$Mes_Treino + b_u$Horizonte - 1)/12)) * 100 + ((b_u$Mes_Treino + b_u$Horizonte - 1) %% 12 + 1)
    
    Y_h <- as.matrix(b_u[, vars_ncm])
    Y_r <- as.matrix(left_join(b_u[, "Data_Num_Alvo", drop=F], h_wide, by=c("Data_Num_Alvo"="Data_Num"))[, vars_ncm])
    
    # NAs de datas já observadas viram 0 (fluxo inexistente); datas futuras ficam NA
    max_data_real <- max(h_wide$Data_Num, na.rm = TRUE)
    Y_r[is.na(Y_r) & b_u$Data_Num_Alvo <= max_data_real] <- 0
    
    return(list(Y_hat=Y_h, Erros=Y_r - Y_h, base_u=b_u))
  }
  
  res_e <- prep_errors(b_e2, b_e1, anc_e, h_e_wide)
  res_i <- prep_errors(b_i2, b_i1, anc_i, h_i_wide)
  
  janelas_origem <- sort(unique(res_e$base_u$Data_Num_Origem))
  
  cat("[Shrinkage Conjunto NCM2] Janela expansiva iniciada ->", basename(saida_exp), "\n")
  
  rec_list <- foreach(origem_atual = janelas_origem, .combine='rbind', .packages = c("dplyr", "corpcor", "Matrix")) %dopar% {
    
    # Covariância estimada só com erros a 1 passo de alvos já observados na origem (sem vazamento)
    idx_passado_e <- which(res_e$base_u$Horizonte == 1 & res_e$base_u$Data_Num_Alvo <= origem_atual)
    idx_passado_i <- which(res_i$base_u$Horizonte == 1 & res_i$base_u$Data_Num_Alvo <= origem_atual)
    
    chaves <- c("Data_Num_Origem", "Data_Num_Alvo", "Horizonte")
    # EXP e IMP precisam estar alinhados nas mesmas origens, alvos e horizontes
    stopifnot(identical(
      res_e$base_u[idx_passado_e, chaves],
      res_i$base_u[idx_passado_i, chaves]
    ))
    
    if (length(idx_passado_e) < 12) {
      msg <- sprintf("[%s] Origem %d. Histórico OOS Insuficiente. OLS Fallback Conjunto.", basename(saida_exp), origem_atual)
      write(msg, file = arquivo_log, append = TRUE)
      # Menos de 12 erros: W = I (equivale ao MQO)
      W_Inv_Conjunta <- diag(nrow(S_Conjunta))
    } else {
      erros_passados_e <- res_e$Erros[idx_passado_e, vars_ncm, drop=FALSE]
      erros_passados_i <- res_i$Erros[idx_passado_i, vars_ncm, drop=FALSE]
      
      Erros_Conjuntos <- cbind(erros_passados_e, erros_passados_i)
      # Covariância conjunta com shrinkage, incluindo os blocos cruzados EXP-IMP
      W_Conjunta <- corpcor::cov.shrink(Erros_Conjuntos, verbose=FALSE) 
      W_Inv_Conjunta <- solve(W_Conjunta)
    }
    
    S_transp_W_inv_S <- t(S_Conjunta) %*% W_Inv_Conjunta %*% S_Conjunta
    # Projeção MinT: P = S (S'W^-1 S)^-1 S'W^-1
    Matriz_P_Conjunta <- S_Conjunta %*% solve(S_transp_W_inv_S) %*% t(S_Conjunta) %*% W_Inv_Conjunta
    
    idx_janela_e <- which(res_e$base_u$Data_Num_Origem == origem_atual)
    idx_janela_i <- which(res_i$base_u$Data_Num_Origem == origem_atual)
    
    # EXP e IMP precisam estar alinhados nas mesmas origens, alvos e horizontes
    stopifnot(identical(
      res_e$base_u[idx_janela_e, chaves],
      res_i$base_u[idx_janela_i, chaves]
    ))
    
    y_hat_c <- cbind(res_e$Y_hat[idx_janela_e, ], res_i$Y_hat[idx_janela_i, ])
    
    t(Matriz_P_Conjunta %*% t(y_hat_c))
  }
  
  rec_exp <- rec_list[, 1:length(vars_ncm)]; colnames(rec_exp) <- vars_ncm
  rec_imp <- rec_list[, (length(vars_ncm)+1):ncol(rec_list)]; colnames(rec_imp) <- vars_ncm
  
  write.csv(cbind(res_e$base_u[, 1:3], as.data.frame(rec_exp)), saida_exp, row.names = FALSE)
  write.csv(cbind(res_i$base_u[, 1:3], as.data.frame(rec_imp)), saida_imp, row.names = FALSE)
}

aplicar_reconciliacao_conjunta_ncm1 <- function(b_e1, anc_e, h_e_wide, b_i1, anc_i, h_i_wide, saida_exp, saida_imp, arquivo_log) {
  
  cols_n1_e <- setdiff(colnames(b_e1), c("Ano_Treino", "Mes_Treino", "Horizonte")); cols_n1_i <- setdiff(colnames(b_i1), c("Ano_Treino", "Mes_Treino", "Horizonte"))
  cols_n1 <- sort(union(cols_n1_e, cols_n1_i))
  b_e1 <- completar_colunas(b_e1, cols_n1); b_i1 <- completar_colunas(b_i1, cols_n1)
  h_e_wide <- completar_colunas(h_e_wide, cols_n1); h_i_wide <- completar_colunas(h_i_wide, cols_n1)
  
  n_bottom <- length(cols_n1)
  S_n1 <- diag(n_bottom); rownames(S_n1) <- cols_n1
  S_tot <- matrix(1, nrow = 1, ncol = n_bottom); rownames(S_tot) <- "Total"
  S_NCM <- as.matrix(rbind(S_tot, S_n1)); vars_ncm <- rownames(S_NCM)
  
  # Árvore conjunta: blocos de exportações e importações na diagonal
  S_Conjunta <- as.matrix(bdiag(S_NCM, S_NCM))
  rownames(S_Conjunta) <- c(paste0("EXP_", vars_ncm), paste0("IMP_", vars_ncm))
  
  prep_errors <- function(b1, anc, h_wide) {
    anc_long <- anc %>% pivot_longer(cols=starts_with("h"), names_to="Horizonte", names_prefix="h", values_to="Total") %>% mutate(Horizonte=as.integer(Horizonte))
    b_u <- b1[, 1:3] %>% left_join(anc_long[,c("Ano_Treino","Mes_Treino","Horizonte","Total")], by=c("Ano_Treino","Mes_Treino","Horizonte")) %>% left_join(b1, by=c("Ano_Treino","Mes_Treino","Horizonte"))
    
    b_u$Data_Num_Origem <- b_u$Ano_Treino * 100 + b_u$Mes_Treino
    b_u$Data_Num_Alvo <- (b_u$Ano_Treino + floor((b_u$Mes_Treino + b_u$Horizonte - 1)/12)) * 100 + ((b_u$Mes_Treino + b_u$Horizonte - 1) %% 12 + 1)
    
    Y_h <- as.matrix(b_u[, vars_ncm])
    Y_r <- as.matrix(left_join(b_u[, "Data_Num_Alvo", drop=F], h_wide, by=c("Data_Num_Alvo"="Data_Num"))[, vars_ncm])
    
    # NAs de datas já observadas viram 0 (fluxo inexistente); datas futuras ficam NA
    max_data_real <- max(h_wide$Data_Num, na.rm = TRUE)
    Y_r[is.na(Y_r) & b_u$Data_Num_Alvo <= max_data_real] <- 0
    
    return(list(Y_hat=Y_h, Erros=Y_r - Y_h, base_u=b_u))
  }
  
  res_e <- prep_errors(b_e1, anc_e, h_e_wide)
  res_i <- prep_errors(b_i1, anc_i, h_i_wide)
  
  janelas_origem <- sort(unique(res_e$base_u$Data_Num_Origem))
  
  cat("[Shrinkage Conjunto NCM1] Janela expansiva iniciada ->", basename(saida_exp), "\n")
  
  rec_list <- foreach(origem_atual = janelas_origem, .combine='rbind', .packages = c("dplyr", "corpcor", "Matrix")) %dopar% {
    
    # Covariância estimada só com erros a 1 passo de alvos já observados na origem (sem vazamento)
    idx_passado_e <- which(res_e$base_u$Horizonte == 1 & res_e$base_u$Data_Num_Alvo <= origem_atual)
    idx_passado_i <- which(res_i$base_u$Horizonte == 1 & res_i$base_u$Data_Num_Alvo <= origem_atual)
    
    chaves <- c("Data_Num_Origem", "Data_Num_Alvo", "Horizonte")
    # EXP e IMP precisam estar alinhados nas mesmas origens, alvos e horizontes
    stopifnot(identical(
      res_e$base_u[idx_passado_e, chaves],
      res_i$base_u[idx_passado_i, chaves]
    ))
    
    if (length(idx_passado_e) < 12) {
      msg <- sprintf("[%s] Origem %d. Histórico OOS Insuficiente. OLS Fallback Conjunto.", basename(saida_exp), origem_atual)
      write(msg, file = arquivo_log, append = TRUE)
      # Menos de 12 erros: W = I (equivale ao MQO)
      W_Inv_Conjunta <- diag(nrow(S_Conjunta))
    } else {
      erros_passados_e <- res_e$Erros[idx_passado_e, vars_ncm, drop=FALSE]
      erros_passados_i <- res_i$Erros[idx_passado_i, vars_ncm, drop=FALSE]
      
      Erros_Conjuntos <- cbind(erros_passados_e, erros_passados_i)
      # Covariância conjunta com shrinkage, incluindo os blocos cruzados EXP-IMP
      W_Conjunta <- corpcor::cov.shrink(Erros_Conjuntos, verbose=FALSE)
      W_Inv_Conjunta <- solve(W_Conjunta)
    }
    
    S_transp_W_inv_S <- t(S_Conjunta) %*% W_Inv_Conjunta %*% S_Conjunta
    # Projeção MinT: P = S (S'W^-1 S)^-1 S'W^-1
    Matriz_P_Conjunta <- S_Conjunta %*% solve(S_transp_W_inv_S) %*% t(S_Conjunta) %*% W_Inv_Conjunta
    
    idx_janela_e <- which(res_e$base_u$Data_Num_Origem == origem_atual)
    idx_janela_i <- which(res_i$base_u$Data_Num_Origem == origem_atual)
    
    # EXP e IMP precisam estar alinhados nas mesmas origens, alvos e horizontes
    stopifnot(identical(
      res_e$base_u[idx_janela_e, chaves],
      res_i$base_u[idx_janela_i, chaves]
    ))
    
    y_hat_c <- cbind(res_e$Y_hat[idx_janela_e, ], res_i$Y_hat[idx_janela_i, ])
    
    t(Matriz_P_Conjunta %*% t(y_hat_c))
  }
  
  rec_exp <- rec_list[, 1:length(vars_ncm)]; colnames(rec_exp) <- vars_ncm
  rec_imp <- rec_list[, (length(vars_ncm)+1):ncol(rec_list)]; colnames(rec_imp) <- vars_ncm
  
  write.csv(cbind(res_e$base_u[, 1:3], as.data.frame(rec_exp)), saida_exp, row.names = FALSE)
  write.csv(cbind(res_i$base_u[, 1:3], as.data.frame(rec_imp)), saida_imp, row.names = FALSE)
}


# ==============================================================================
# EXECUÇÃO - ÂNCORA VECM (AR12 E AUTOMETRICS)
# ==============================================================================
cat("\n[Processamento: Âncora VECM com MinT-shrinkage conjunto]\n")

aplicar_reconciliacao_conjunta_ncm2(
  base_exp_ncm2_ar12, base_exp_ncm1_ar12, ancora_exp_vecm, hist_real_exp,
  base_imp_ncm2_ar12, base_imp_ncm1_ar12, ancora_imp_vecm, hist_real_imp,
  file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AR12_EXP_VECM.csv"),
  file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AR12_IMP_VECM.csv"),
  arquivo_log
)

aplicar_reconciliacao_conjunta_ncm2(
  base_exp_ncm2_auto, base_exp_ncm1_auto, ancora_exp_vecm, hist_real_exp,
  base_imp_ncm2_auto, base_imp_ncm1_auto, ancora_imp_vecm, hist_real_imp,
  file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AUTOMETRICS_EXP_VECM.csv"),
  file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AUTOMETRICS_IMP_VECM.csv"),
  arquivo_log
)

aplicar_reconciliacao_conjunta_ncm1(
  base_exp_ncm1_ar12, ancora_exp_vecm, hist_real_exp,
  base_imp_ncm1_ar12, ancora_imp_vecm, hist_real_imp,
  file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AR12_EXP_VECM.csv"),
  file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AR12_IMP_VECM.csv"),
  arquivo_log
)

aplicar_reconciliacao_conjunta_ncm1(
  base_exp_ncm1_auto, ancora_exp_vecm, hist_real_exp,
  base_imp_ncm1_auto, ancora_imp_vecm, hist_real_imp,
  file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AUTOMETRICS_EXP_VECM.csv"),
  file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AUTOMETRICS_IMP_VECM.csv"),
  arquivo_log
)

# ==============================================================================
# EXECUÇÃO - ÂNCORA STAMP (AR12 E AUTOMETRICS)
# ==============================================================================
cat("\n[Processamento: Âncora STAMP com MinT-shrinkage conjunto]\n")

aplicar_reconciliacao_conjunta_ncm2(
  base_exp_ncm2_ar12, base_exp_ncm1_ar12, ancora_exp_stamp, hist_real_exp,
  base_imp_ncm2_ar12, base_imp_ncm1_ar12, ancora_imp_stamp, hist_real_imp,
  file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AR12_EXP_STAMP.csv"),
  file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AR12_IMP_STAMP.csv"),
  arquivo_log
)

aplicar_reconciliacao_conjunta_ncm2(
  base_exp_ncm2_auto, base_exp_ncm1_auto, ancora_exp_stamp, hist_real_exp,
  base_imp_ncm2_auto, base_imp_ncm1_auto, ancora_imp_stamp, hist_real_imp,
  file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AUTOMETRICS_EXP_STAMP.csv"),
  file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AUTOMETRICS_IMP_STAMP.csv"),
  arquivo_log
)

aplicar_reconciliacao_conjunta_ncm1(
  base_exp_ncm1_ar12, ancora_exp_stamp, hist_real_exp,
  base_imp_ncm1_ar12, ancora_imp_stamp, hist_real_imp,
  file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AR12_EXP_STAMP.csv"),
  file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AR12_IMP_STAMP.csv"),
  arquivo_log
)

aplicar_reconciliacao_conjunta_ncm1(
  base_exp_ncm1_auto, ancora_exp_stamp, hist_real_exp,
  base_imp_ncm1_auto, ancora_imp_stamp, hist_real_imp,
  file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AUTOMETRICS_EXP_STAMP.csv"),
  file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AUTOMETRICS_IMP_STAMP.csv"),
  arquivo_log
)

stopCluster(cl)
cat("\n[Reconciliações MinT-shrinkage conjuntas exportadas.]\n")