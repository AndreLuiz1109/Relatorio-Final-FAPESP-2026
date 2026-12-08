# ==============================================================================
# AVALIAÇÃO ANUAL - H=1 e H=2 ANOS
# BASE vs NCM1 vs NCM2 vs FOCUS (ÂNCORAS VAR, VECM E STAMP)
# ==============================================================================

library(dplyr)
library(lubridate)
library(readxl)
library(tidyr)
library(ggplot2)
library(lmtest)
library(sandwich)

# --- CONFIGURAÇÕES DE CAMINHOS ---
pasta_dados <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Dados"
pasta_resultados <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Resultados"
pasta_var_nivel <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/VAR_NIVEL"
pasta_vecm_nivel <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/VECM_TOTAL"
pasta_stamp_nivel <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/STATE_SPACE_TOTAL"

# --- FOCUS ---
caminho_focus_exp   <- file.path(pasta_dados, "Focus", "exp-focus.xlsx")
caminho_focus_imp   <- file.path(pasta_dados, "Focus", "imp-focus.xlsx")
caminho_focus_saldo <- file.path(pasta_dados, "Focus", "saldo_focus.xlsx")

processar_focus_anual <- function(caminho_excel, nome_var) {
  read_excel(caminho_excel) %>%
    mutate(
      reference_date = as.numeric(reference_date),
      Data_Pub = as.Date(date),
      Ano_Pub = year(Data_Pub),
      Mes_Pub = month(Data_Pub)
    ) %>%
    filter(Mes_Pub == 12) %>%
    mutate(H_Anos = reference_date - Ano_Pub) %>%
    filter(H_Anos %in% c(1, 2)) %>%
    mutate(Horizonte = ifelse(H_Anos == 1, "1 Ano", "2 Anos")) %>%
    group_by(Ano_Pub, reference_date, Horizonte) %>%
    slice_max(order_by = Data_Pub, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    select(Ano_Treino = Ano_Pub, Ano_Alvo = reference_date, Horizonte, !!nome_var := median)
}

focus_exp   <- processar_focus_anual(caminho_focus_exp, "Focus_EXP")
focus_imp   <- processar_focus_anual(caminho_focus_imp, "Focus_IMP")
focus_saldo <- processar_focus_anual(caminho_focus_saldo, "Focus_SALDO")

focus_anual <- focus_exp %>%
  inner_join(focus_imp, by = c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(focus_saldo, by = c("Ano_Treino", "Ano_Alvo", "Horizonte"))

# --- CAMINHOS DOS MODELOS RECONCILIADOS (VAR) ---
caminhos_ar12_exp <- list(NCM1=file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AR12_EXP.csv"),
                          NCM2=file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AR12_EXP.csv"))
caminhos_ar12_imp <- list(NCM1=file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AR12_IMP.csv"),
                          NCM2=file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AR12_IMP.csv"))

caminhos_auto_exp <- list(NCM1=file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AUTOMETRICS_EXP.csv"),
                          NCM2=file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AUTOMETRICS_EXP.csv"))
caminhos_auto_imp <- list(NCM1=file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AUTOMETRICS_IMP.csv"),
                          NCM2=file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AUTOMETRICS_IMP.csv"))

# --- CAMINHOS DOS MODELOS RECONCILIADOS (VECM) ---
caminhos_vecm_ar12_exp <- list(NCM1=file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AR12_EXP_VECM.csv"),
                               NCM2=file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AR12_EXP_VECM.csv"))
caminhos_vecm_ar12_imp <- list(NCM1=file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AR12_IMP_VECM.csv"),
                               NCM2=file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AR12_IMP_VECM.csv"))

caminhos_vecm_auto_exp <- list(NCM1=file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AUTOMETRICS_EXP_VECM.csv"),
                               NCM2=file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AUTOMETRICS_EXP_VECM.csv"))
caminhos_vecm_auto_imp <- list(NCM1=file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AUTOMETRICS_IMP_VECM.csv"),
                               NCM2=file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AUTOMETRICS_IMP_VECM.csv"))

# --- CAMINHOS DOS MODELOS RECONCILIADOS (STAMP) ---
caminhos_stamp_ar12_exp <- list(NCM1=file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AR12_EXP_STAMP.csv"),
                                NCM2=file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AR12_EXP_STAMP.csv"))
caminhos_stamp_ar12_imp <- list(NCM1=file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AR12_IMP_STAMP.csv"),
                                NCM2=file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AR12_IMP_STAMP.csv"))

caminhos_stamp_auto_exp <- list(NCM1=file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AUTOMETRICS_EXP_STAMP.csv"),
                                NCM2=file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AUTOMETRICS_EXP_STAMP.csv"))
caminhos_stamp_auto_imp <- list(NCM1=file.path(pasta_resultados, "Reconciliacao_Otima_NCM1_AUTOMETRICS_IMP_STAMP.csv"),
                                NCM2=file.path(pasta_resultados, "Reconciliacao_Otima_NCM2_AUTOMETRICS_IMP_STAMP.csv"))

# --- HISTÓRICO MACRO (1 dígito) ---
df_hist_exp_ncm1_macro <- as.data.frame(read_excel(file.path(pasta_dados, "Exportação", "Agregado_EXP.xlsx"), sheet = "1 Digito(s)"))
df_hist_imp_ncm1_macro <- as.data.frame(read_excel(file.path(pasta_dados, "Importação", "Agregado_IMP.xlsx"), sheet = "1 Digito(s)"))

formatar_ancora_var_dinamica <- function(df_previsao, df_historico_ncm1) {
  df <- df_previsao
  df <- df[, -1]
  colnames(df)[1:2] <- c("Ano_Treino", "Mes_Treino")
  colnames(df)[3:26] <- paste0("h", 1:24)
  df[, 3:26] <- exp(df[, 3:26])
  
  df_hist <- df_historico_ncm1 %>%
    group_by(CO_ANO, CO_MES) %>%
    summarise(Total_Macro = sum(VL_FOB, na.rm = TRUE), .groups = "drop") %>%
    mutate(Data = sprintf("%04d-%02d", CO_ANO, CO_MES))
  
  margem_crescimento <- 1.60
  
  for (i in 1:nrow(df)) {
    ano <- df$Ano_Treino[i]
    mes <- df$Mes_Treino[i]
    data_str <- sprintf("%04d-%02d", ano, mes)
    idx_atual <- max(which(df_hist$Data <= data_str))
    
    if (is.infinite(idx_atual) || length(idx_atual) == 0) {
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

# 1. REALIDADE OBSERVADA (Agregada por Ano)
real_exp <- as.data.frame(read_excel(file.path(pasta_dados, "Exportação", "Agregado_EXP.xlsx"), sheet = "3 Digito(s)")) %>%
  group_by(Ano_Alvo = CO_ANO) %>% summarise(Real_EXP = sum(VL_FOB, na.rm = TRUE), .groups = 'drop')
real_imp <- as.data.frame(read_excel(file.path(pasta_dados, "Importação", "Agregado_IMP.xlsx"), sheet = "3 Digito(s)")) %>%
  group_by(Ano_Alvo = CO_ANO) %>% summarise(Real_IMP = sum(VL_FOB, na.rm = TRUE), .groups = 'drop')
real_anual <- real_exp %>% inner_join(real_imp, by = "Ano_Alvo") %>% mutate(Real_SALDO = Real_EXP - Real_IMP) %>% filter(Ano_Alvo <= 2025)

# 2. PREVISÕES BASE (VAR, VECM e STAMP em Log-Níveis)
preparar_base_anual <- function(caminho_csv, nome_var, df_historico_macro) {
  df_raw <- read.csv(caminho_csv)
  df <- formatar_ancora_var_dinamica(df_raw, df_historico_macro)
  
  h1 <- df %>%
    rowwise() %>%
    mutate(!!nome_var := sum(c_across(3:14))) %>%
    ungroup() %>%
    select(Ano_Treino, Mes_Treino, !!nome_var) %>%
    mutate(Ano_Alvo = Ano_Treino + 1, Horizonte = "1 Ano")
  
  h2 <- df %>%
    rowwise() %>%
    mutate(!!nome_var := sum(c_across(15:26))) %>%
    ungroup() %>%
    select(Ano_Treino, Mes_Treino, !!nome_var) %>%
    mutate(Ano_Alvo = Ano_Treino + 2, Horizonte = "2 Anos")
  
  bind_rows(h1, h2) %>%
    filter(Mes_Treino == 12) %>%
    select(-Mes_Treino)
}

base_anual <- preparar_base_anual(file.path(pasta_var_nivel, "TOTAL_VAR_NIVEL_EXP.csv"), "Base_EXP", df_hist_exp_ncm1_macro) %>%
  inner_join(preparar_base_anual(file.path(pasta_var_nivel, "TOTAL_VAR_NIVEL_IMP.csv"), "Base_IMP", df_hist_imp_ncm1_macro), by = c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  mutate(Base_SALDO = Base_EXP - Base_IMP)

base_vecm_anual <- preparar_base_anual(file.path(pasta_vecm_nivel, "TOTAL_VECM_NIVEL_EXP.csv"), "Base_VECM_EXP", df_hist_exp_ncm1_macro) %>%
  inner_join(preparar_base_anual(file.path(pasta_vecm_nivel, "TOTAL_VECM_NIVEL_IMP.csv"), "Base_VECM_IMP", df_hist_imp_ncm1_macro), by = c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  mutate(Base_VECM_SALDO = Base_VECM_EXP - Base_VECM_IMP)

base_stamp_anual <- preparar_base_anual(file.path(pasta_stamp_nivel, "TOTAL_STAMP_LOG_EXP.csv"), "Base_STAMP_EXP", df_hist_exp_ncm1_macro) %>%
  inner_join(preparar_base_anual(file.path(pasta_stamp_nivel, "TOTAL_STAMP_LOG_IMP.csv"), "Base_STAMP_IMP", df_hist_imp_ncm1_macro), by = c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  mutate(Base_STAMP_SALDO = Base_STAMP_EXP - Base_STAMP_IMP)


# 3. PREVISÕES RECONCILIADAS (NCM1, NCM2)
agregar_modelo <- function(caminho, nome) {
  read.csv(caminho) %>% filter(Mes_Treino == 12) %>%
    group_by(Ano_Treino) %>%
    summarise(h1 = sum(Total[Horizonte <= 12]), h2 = sum(Total[Horizonte > 12 & Horizonte <= 24]), .groups = 'drop') %>%
    pivot_longer(cols = c(h1, h2), names_to = "H", values_to = nome) %>%
    mutate(Ano_Alvo = ifelse(H == "h1", Ano_Treino + 1, Ano_Treino + 2), Horizonte = ifelse(H == "h1", "1 Ano", "2 Anos")) %>% select(-H)
}

# Unificadas VAR
modelos_ar12 <- agregar_modelo(caminhos_ar12_exp$NCM1, "NCM1_EXP") %>%
  inner_join(agregar_modelo(caminhos_ar12_imp$NCM1, "NCM1_IMP"), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(agregar_modelo(caminhos_ar12_exp$NCM2, "NCM2_EXP"), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(agregar_modelo(caminhos_ar12_imp$NCM2, "NCM2_IMP"), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  mutate(NCM1_SALDO = NCM1_EXP - NCM1_IMP, NCM2_SALDO = NCM2_EXP - NCM2_IMP)

modelos_auto <- agregar_modelo(caminhos_auto_exp$NCM1, "NCM1_EXP") %>%
  inner_join(agregar_modelo(caminhos_auto_imp$NCM1, "NCM1_IMP"), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(agregar_modelo(caminhos_auto_exp$NCM2, "NCM2_EXP"), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(agregar_modelo(caminhos_auto_imp$NCM2, "NCM2_IMP"), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  mutate(NCM1_SALDO = NCM1_EXP - NCM1_IMP, NCM2_SALDO = NCM2_EXP - NCM2_IMP)

# Unificadas VECM
modelos_vecm_ar12 <- agregar_modelo(caminhos_vecm_ar12_exp$NCM1, "NCM1_VECM_EXP") %>%
  inner_join(agregar_modelo(caminhos_vecm_ar12_imp$NCM1, "NCM1_VECM_IMP"), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(agregar_modelo(caminhos_vecm_ar12_exp$NCM2, "NCM2_VECM_EXP"), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(agregar_modelo(caminhos_vecm_ar12_imp$NCM2, "NCM2_VECM_IMP"), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  mutate(NCM1_VECM_SALDO = NCM1_VECM_EXP - NCM1_VECM_IMP, NCM2_VECM_SALDO = NCM2_VECM_EXP - NCM2_VECM_IMP)

modelos_vecm_auto <- agregar_modelo(caminhos_vecm_auto_exp$NCM1, "NCM1_VECM_EXP") %>%
  inner_join(agregar_modelo(caminhos_vecm_auto_imp$NCM1, "NCM1_VECM_IMP"), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(agregar_modelo(caminhos_vecm_auto_exp$NCM2, "NCM2_VECM_EXP"), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(agregar_modelo(caminhos_vecm_auto_imp$NCM2, "NCM2_VECM_IMP"), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  mutate(NCM1_VECM_SALDO = NCM1_VECM_EXP - NCM1_VECM_IMP, NCM2_VECM_SALDO = NCM2_VECM_EXP - NCM2_VECM_IMP)

# Unificadas STAMP
modelos_stamp_ar12 <- agregar_modelo(caminhos_stamp_ar12_exp$NCM1, "NCM1_STAMP_EXP") %>%
  inner_join(agregar_modelo(caminhos_stamp_ar12_imp$NCM1, "NCM1_STAMP_IMP"), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(agregar_modelo(caminhos_stamp_ar12_exp$NCM2, "NCM2_STAMP_EXP"), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(agregar_modelo(caminhos_stamp_ar12_imp$NCM2, "NCM2_STAMP_IMP"), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  mutate(NCM1_STAMP_SALDO = NCM1_STAMP_EXP - NCM1_STAMP_IMP, NCM2_STAMP_SALDO = NCM2_STAMP_EXP - NCM2_STAMP_IMP)

modelos_stamp_auto <- agregar_modelo(caminhos_stamp_auto_exp$NCM1, "NCM1_STAMP_EXP") %>%
  inner_join(agregar_modelo(caminhos_stamp_auto_imp$NCM1, "NCM1_STAMP_IMP"), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(agregar_modelo(caminhos_stamp_auto_exp$NCM2, "NCM2_STAMP_EXP"), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(agregar_modelo(caminhos_stamp_auto_imp$NCM2, "NCM2_STAMP_IMP"), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  mutate(NCM1_STAMP_SALDO = NCM1_STAMP_EXP - NCM1_STAMP_IMP, NCM2_STAMP_SALDO = NCM2_STAMP_EXP - NCM2_STAMP_IMP)


# Combinação de Todas as Bases de Avaliação
df_final <- base_anual %>%
  inner_join(base_vecm_anual, by = c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(base_stamp_anual, by = c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(modelos_ar12, by = c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(modelos_vecm_ar12, by = c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(modelos_stamp_ar12, by = c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(focus_anual, by = c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(real_anual, by = "Ano_Alvo") %>% drop_na()

df_final_auto <- base_anual %>%
  inner_join(base_vecm_anual, by = c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(base_stamp_anual, by = c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(modelos_auto, by = c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(modelos_vecm_auto, by = c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(modelos_stamp_auto, by = c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(focus_anual, by = c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(real_anual, by = "Ano_Alvo") %>% drop_na()

# 4. CÁLCULO DAS MÉTRICAS
calcular_metricas_completas <- function(df, h_filtro) {
  df_f <- df %>% filter(Horizonte == h_filtro)
  if(nrow(df_f) == 0) return(NULL)
  
  modelos <- c("Base", "NCM1", "NCM2", "Base_VECM", "NCM1_VECM", "NCM2_VECM", "Base_STAMP", "NCM1_STAMP", "NCM2_STAMP")
  res_base <- data.frame()
  
  for(m in modelos) {
    res <- data.frame(
      Modelo = m,
      Indicador = c("Exportações", "Importações", "Saldo Comercial"),
      RMSE = c(sqrt(mean((df_f[[paste0(m, "_EXP")]] - df_f$Real_EXP)^2, na.rm=TRUE)),
               sqrt(mean((df_f[[paste0(m, "_IMP")]] - df_f$Real_IMP)^2, na.rm=TRUE)),
               sqrt(mean((df_f[[paste0(m, "_SALDO")]] - df_f$Real_SALDO)^2, na.rm=TRUE))),
      MAE = c(mean(abs(df_f[[paste0(m, "_EXP")]] - df_f$Real_EXP), na.rm=TRUE),
              mean(abs(df_f[[paste0(m, "_IMP")]] - df_f$Real_IMP), na.rm=TRUE),
              mean(abs(df_f[[paste0(m, "_SALDO")]] - df_f$Real_SALDO), na.rm=TRUE))
    )
    res_base <- bind_rows(res_base, res)
  }
  
  focus <- data.frame(
    Modelo = "Focus", Indicador = c("Exportações", "Importações", "Saldo Comercial"),
    RMSE = c(sqrt(mean((df_f$Focus_EXP - df_f$Real_EXP)^2, na.rm=TRUE)), sqrt(mean((df_f$Focus_IMP - df_f$Real_IMP)^2, na.rm=TRUE)), sqrt(mean((df_f$Focus_SALDO - df_f$Real_SALDO)^2, na.rm=TRUE))),
    MAE = c(mean(abs(df_f$Focus_EXP - df_f$Real_EXP), na.rm=TRUE), mean(abs(df_f$Focus_IMP - df_f$Real_IMP), na.rm=TRUE), mean(abs(df_f$Focus_SALDO - df_f$Real_SALDO), na.rm=TRUE))
  )
  return(bind_rows(res_base, focus))
}

# Execução e Exportação
res_h1 <- calcular_metricas_completas(df_final, "1 Ano")
res_h2 <- calcular_metricas_completas(df_final, "2 Anos")

write.csv(res_h1, file.path(pasta_resultados, "Tabela_Resultados_h1.csv"), row.names = FALSE)
write.csv(res_h2, file.path(pasta_resultados, "Tabela_Resultados_h2.csv"), row.names = FALSE)

res_auto_h1 <- calcular_metricas_completas(df_final_auto, "1 Ano")
res_auto_h2 <- calcular_metricas_completas(df_final_auto, "2 Anos")

write.csv(res_auto_h1, file.path(pasta_resultados, "Tabela_Resultados_AUTOMETRICS_h1.csv"), row.names = FALSE)
write.csv(res_auto_h2, file.path(pasta_resultados, "Tabela_Resultados_AUTOMETRICS_h2.csv"), row.names = FALSE)

cat("\n=== res_h1 (VAR, VECM e STAMP) ===\n"); print(res_h1)

# 4.1 TESTE DIEBOLD-MARIANO (CORREÇÃO HLN)
dm_manual <- function(e1, e2, horizonte_anos) {
  d <- e1^2 - e2^2
  d <- d[is.finite(d)]
  n <- length(d)
  if (n < 3) return(data.frame(DM = NA_real_, p_valor = NA_real_, n = n))
  # Variância de longo prazo com h - 1 defasagens (pesos de Bartlett)
  lag_max <- max(horizonte_anos - 1, 0)
  d_c <- d - mean(d)
  gamma0 <- sum(d_c^2) / n
  var_lp <- gamma0
  if (lag_max > 0) {
    for (lag in 1:lag_max) {
      gamma_lag <- sum(d_c[(lag + 1):n] * d_c[1:(n - lag)]) / n
      peso <- 1 - lag / (lag_max + 1)
      var_lp <- var_lp + 2 * peso * gamma_lag
    }
  }
  if (!is.finite(var_lp) || var_lp <= 0) return(data.frame(DM = NA_real_, p_valor = NA_real_, n = n))
  
  stat_normal <- mean(d) / sqrt(var_lp / n)
  
  # Correção Harvey-Leybourne-Newbold (HLN)
  h <- horizonte_anos
  hln_multiplier <- sqrt((n + 1 - 2*h + (h/n)*(h-1)) / n)
  stat_hln <- stat_normal * hln_multiplier
  
  # Teste na Distribuição t de Student
  p_valor <- 2 * pt(-abs(stat_hln), df = n - 1)
  
  data.frame(DM = stat_hln, p_valor = p_valor, n = n)
}

comp_dm <- expand.grid(Modelo = c("Base", "NCM1", "NCM2", "Base_VECM", "NCM1_VECM", "NCM2_VECM", "Base_STAMP", "NCM1_STAMP", "NCM2_STAMP"),
                       Indicador = c("EXP", "IMP", "SALDO"), stringsAsFactors = FALSE)

calcular_dm_vs_focus <- function(df, horizonte_label, horizonte_anos) {
  df_h <- df %>% filter(Horizonte == horizonte_label)
  bind_rows(lapply(seq_len(nrow(comp_dm)), function(i) {
    modelo   <- comp_dm$Modelo[i]
    ind      <- comp_dm$Indicador[i]
    erro_modelo <- df_h[[paste0(modelo, "_", ind)]] - df_h[[paste0("Real_", ind)]]
    erro_focus  <- df_h[[paste0("Focus_", ind)]] - df_h[[paste0("Real_", ind)]]
    cbind(Horizonte = horizonte_label, Comparacao = paste0(modelo, " vs Focus (", ind, ")"), dm_manual(erro_modelo, erro_focus, horizonte_anos))
  }))
}

tabela_dm_final <- bind_rows(
  calcular_dm_vs_focus(df_final, "1 Ano", 1) %>% mutate(Metodologia = "AR12"),
  calcular_dm_vs_focus(df_final, "2 Anos", 2) %>% mutate(Metodologia = "AR12"),
  calcular_dm_vs_focus(df_final_auto, "1 Ano", 1) %>% mutate(Metodologia = "Autometrics"),
  calcular_dm_vs_focus(df_final_auto, "2 Anos", 2) %>% mutate(Metodologia = "Autometrics")
)
write.csv(tabela_dm_final, file.path(pasta_resultados, "Tabela_DM_Completa.csv"), row.names = FALSE)


# 5. GRÁFICOS
cat("\n[Gerando gráficos de trajetória e de barras...]\n")

obter_textos_grafico <- function(modelo_escolhido, metodo_nome) {
  ancora <- if(grepl("VECM", modelo_escolhido)) "VECM" else if(grepl("STAMP", modelo_escolhido)) "STAMP" else "VAR"
  nivel <- if(grepl("NCM1", modelo_escolhido)) "NCM 1-Dígito" else if(grepl("NCM2", modelo_escolhido)) "NCM 2-Dígitos" else "Agregado"
  
  if(nivel == "Agregado") {
    nome_legenda <- paste0(ancora, " (Puro/Sem Reconciliação)")
    subtitulo <- paste0("Modelo Macro: ", ancora, " | Nível: Agregado (Sem Reconciliação)")
  } else {
    nome_legenda <- paste0("Reconciliado: ", ancora, " (Topo) + ", metodo_nome, " (Base)")
    subtitulo <- paste0("Âncora Macro: ", ancora, " | Dinâmica Micro: ", metodo_nome, " | Reconciliação: ", nivel)
  }
  
  return(list(legenda = nome_legenda, subtitulo = subtitulo))
}

plotar_trajetoria <- function(df, indicador, modelo_escolhido, nome_arquivo, metodo_nome) {
  df_plot <- df %>%
    select(Ano_Alvo, Horizonte,
           Realidade = paste0("Real_", indicador),
           Modelo = paste0(modelo_escolhido, "_", indicador),
           Focus = paste0("Focus_", indicador)) %>%
    pivot_longer(cols = -c(Ano_Alvo, Horizonte), names_to = "Serie", values_to = "Valor")
  
  df_plot$Serie <- factor(df_plot$Serie, levels = c("Focus", "Modelo", "Realidade"))
  ind_texto <- if(indicador == "EXP") "Exportações Brasileiras" else if(indicador == "IMP") "Importações Brasileiras" else "Saldo Comercial Brasileiro"
  titulo_grafico <- paste0("Evolução Anual das ", ind_texto)
  
  textos <- obter_textos_grafico(modelo_escolhido, metodo_nome)
  
  g <- ggplot(df_plot, aes(x = Ano_Alvo, y = Valor, color = Serie, linetype = Serie)) +
    geom_line(linewidth = 1.2) + geom_point(size = 2.5) + facet_wrap(~ Horizonte, ncol = 2) +
    scale_x_continuous(breaks = seq(min(df_plot$Ano_Alvo, na.rm=TRUE), max(df_plot$Ano_Alvo, na.rm=TRUE), by = 2)) +
    scale_color_manual(values = c("Focus" = "#d62728", "Modelo" = "#1f77b4", "Realidade" = "black"), 
                       labels = c("Focus" = "Boletim Focus (Dezembro)", "Modelo" = textos$legenda, "Realidade" = "Realidade Observada")) +
    scale_linetype_manual(values = c("Focus" = "dotted", "Modelo" = "dashed", "Realidade" = "solid"), 
                          labels = c("Focus" = "Boletim Focus (Dezembro)", "Modelo" = textos$legenda, "Realidade" = "Realidade Observada")) +
    labs(title = titulo_grafico, subtitle = textos$subtitulo, x = "Ano Alvo da Previsão", y = "Bilhões FOB", color = NULL, linetype = NULL) +
    theme_minimal(base_size = 14) + 
    theme(plot.title = element_text(face = "bold", size = 16, hjust = 0), 
          plot.subtitle = element_text(size = 13, hjust = 0, color = "grey30", margin = margin(b = 15)), 
          strip.text = element_text(face = "bold", size = 14), 
          strip.background = element_blank(), 
          axis.text.x = element_text(angle = 45, hjust = 1), 
          legend.position = "bottom", 
          legend.title = element_blank(), 
          panel.grid.minor = element_blank(), 
          panel.grid.major = element_line(color = "grey90"))
  
  ggsave(file.path(pasta_resultados, nome_arquivo), plot = g, width = 14, height = 7, dpi = 300)
}

df_barras_total <- bind_rows(
  res_h1 %>% mutate(Horizonte = "1 Ano", Metodo = "AR12"),
  res_h2 %>% mutate(Horizonte = "2 Anos", Metodo = "AR12"),
  res_auto_h1 %>% mutate(Horizonte = "1 Ano", Metodo = "Autometrics"),
  res_auto_h2 %>% mutate(Horizonte = "2 Anos", Metodo = "Autometrics")
)

plotar_barras_comparacao <- function(df, metrica, modelo_escolhido, metodo_nome, nome_arquivo) {
  df_plot <- df %>% filter(Metodo == metodo_nome) %>% filter(Modelo %in% c("Focus", modelo_escolhido))
  df_plot$Modelo <- factor(df_plot$Modelo, levels = c("Focus", modelo_escolhido))
  df_plot$Indicador <- factor(df_plot$Indicador, levels = c("Exportações", "Importações", "Saldo Comercial"))
  
  nome_metrica <- if(metrica == "RMSE") "Raiz do Erro Quadrático Médio (RMSE)" else "Erro Médio Absoluto (MAE)"
  titulo_grafico <- paste0(nome_metrica, ": Modelo vs. Expectativas de Mercado")
  
  textos <- obter_textos_grafico(modelo_escolhido, metodo_nome)
  
  cores_grafico <- c("#d9534f", "#428bca") 
  names(cores_grafico) <- c("Focus", modelo_escolhido)
  labels_grafico <- c("Boletim Focus (Dezembro)", textos$legenda)
  names(labels_grafico) <- c("Focus", modelo_escolhido)
  
  g <- ggplot(df_plot, aes(x = Indicador, y = .data[[metrica]], fill = Modelo)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.7, color = "black", linewidth = 0.6) +
    geom_text(aes(label = sprintf("%.1f", .data[[metrica]])), position = position_dodge(width = 0.8), vjust = -0.5, fontface = "bold", size = 5) +
    facet_wrap(~ Horizonte, ncol = 2) +
    scale_fill_manual(values = cores_grafico, labels = labels_grafico) + scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    labs(title = titulo_grafico, subtitle = textos$subtitulo, x = "", y = paste("Erro", metrica), fill = NULL) +
    theme_minimal(base_size = 14) + 
    theme(plot.title = element_text(face = "bold", size = 16, hjust = 0), 
          plot.subtitle = element_text(size = 13, hjust = 0, color = "grey30", margin = margin(b = 15)), 
          strip.text = element_text(face = "bold", size = 15), 
          strip.background = element_blank(), 
          axis.text.x = element_text(face = "bold", size = 14, color = "grey30"), 
          axis.text.y = element_text(size = 11, color = "grey50"), 
          axis.title.y = element_text(face = "bold", size = 12), 
          legend.position = "bottom", 
          legend.text = element_text(size = 12), 
          panel.grid.minor = element_blank(), 
          panel.grid.major.x = element_blank(), 
          panel.grid.major.y = element_line(color = "grey90", linewidth = 0.6), 
          axis.line.x = element_line(color = "grey80", linewidth = 0.8))
  
  ggsave(file.path(pasta_resultados, nome_arquivo), plot = g, width = 14, height = 7, dpi = 300)
}

niveis_hierarquia <- c("Base", "NCM1", "NCM2", "Base_VECM", "NCM1_VECM", "NCM2_VECM", "Base_STAMP", "NCM1_STAMP", "NCM2_STAMP")
indicadores <- c("EXP", "IMP", "SALDO")

for (nivel in niveis_hierarquia) {
  for (ind in indicadores) {
    plotar_trajetoria(df_final, ind, nivel, paste0("Graf_Trajetoria_", nivel, "_", ind, ".png"), "AR12")
    plotar_trajetoria(df_final_auto, ind, nivel, paste0("Graf_Trajetoria_", nivel, "_", ind, "_AUTO.png"), "Autometrics")
  }
  plotar_barras_comparacao(df_barras_total, "RMSE", nivel, "AR12", paste0("Graf_Barras_RMSE_", nivel, "_AR12.png"))
  plotar_barras_comparacao(df_barras_total, "MAE", nivel, "AR12", paste0("Graf_Barras_MAE_", nivel, "_AR12.png"))
  plotar_barras_comparacao(df_barras_total, "RMSE", nivel, "Autometrics", paste0("Graf_Barras_RMSE_", nivel, "_AUTO.png"))
  plotar_barras_comparacao(df_barras_total, "MAE", nivel, "Autometrics", paste0("Graf_Barras_MAE_", nivel, "_AUTO.png"))
}

# 6. TESTE DE FORECAST ENCOMPASSING
calcular_encompassing <- function(df, modelo_alt, modelo_bench, indicador, horizonte_label) {
  df_h <- df %>% filter(Horizonte == horizonte_label)
  if(nrow(df_h) < 3) return(NULL)
  
  e0 <- df_h[[paste0("Real_", indicador)]] - df_h[[paste0(modelo_bench, "_", indicador)]]
  diff_f <- df_h[[paste0(modelo_alt, "_", indicador)]] - df_h[[paste0(modelo_bench, "_", indicador)]]
  
  validos <- is.finite(e0) & is.finite(diff_f)
  e0 <- e0[validos]
  diff_f <- diff_f[validos]
  
  if(length(e0) < 3) return(NULL)
  if(var(diff_f) == 0) return(data.frame(Horizonte = horizonte_label, Indicador = indicador, Benchmark = modelo_bench, Alternativo = modelo_alt, Beta_1 = NA, IC_Inf = NA, IC_Sup = NA, Conclusao = "Matematicamente Idênticos", stringsAsFactors = FALSE))
  
  # Regressão de encompassing (HLN, 1998): e_bench = a + b (f_alt - f_bench) + u
  modelo_lm <- lm(e0 ~ diff_f)
  lag_max <- max(ifelse(horizonte_label == "1 Ano", 1, 2) - 1, 0)
  teste <- coeftest(modelo_lm, vcov = NeweyWest(modelo_lm, lag = lag_max, prewhite = FALSE))
  
  beta1 <- teste["diff_f", "Estimate"]
  se_beta1 <- teste["diff_f", "Std. Error"]
  df_res <- df.residual(modelo_lm)
  t_crit <- qt(0.975, df_res)
  ic_inf <- beta1 - t_crit * se_beta1
  ic_sup <- beta1 + t_crit * se_beta1
  
  contem_0 <- (ic_inf <= 0 & ic_sup >= 0)
  contem_1 <- (ic_inf <= 1 & ic_sup >= 1)
  
  # IC de 95% para b: exclui 0 e contém 1 => alternativo engloba; contém 0 e exclui 1 => benchmark engloba
  if (!contem_0 & contem_1) conclusao <- paste0(modelo_alt, " domina ", modelo_bench)
  else if (contem_0 & !contem_1) conclusao <- paste0(modelo_bench, " domina ", modelo_alt)
  else if (!contem_0 & !contem_1) conclusao <- "Complementares"
  else conclusao <- "Inconclusivo"
  
  data.frame(Horizonte = horizonte_label, Indicador = indicador, Benchmark = modelo_bench, Alternativo = modelo_alt, Beta_1 = beta1, IC_Inf = ic_inf, IC_Sup = ic_sup, Conclusao = conclusao, stringsAsFactors = FALSE)
}

comp_enc <- expand.grid(
  Alternativo = c("NCM1", "NCM2", "Base", "Base_VECM", "NCM1_VECM", "NCM2_VECM", "Base_STAMP", "NCM1_STAMP", "NCM2_STAMP"),
  Benchmark   = c("Base", "Focus", "NCM1", "Base_VECM", "Base_STAMP"),
  Indicador   = c("EXP", "IMP", "SALDO"),
  Horizonte   = c("1 Ano", "2 Anos"),
  stringsAsFactors = FALSE
) %>%
  filter(Alternativo != Benchmark) %>% 
  filter(!(Alternativo == "Base" & Benchmark == "NCM1")) %>%
  filter(!(Alternativo == "Base_VECM" & Benchmark == "NCM1_VECM")) %>%
  filter(!(Alternativo == "Base_STAMP" & Benchmark == "NCM1_STAMP"))

tabela_encompassing_ar12 <- bind_rows(lapply(1:nrow(comp_enc), function(i) {
  calcular_encompassing(df_final, comp_enc$Alternativo[i], comp_enc$Benchmark[i], comp_enc$Indicador[i], comp_enc$Horizonte[i]) %>% mutate(Metodologia = "AR12")
}))

tabela_encompassing_auto <- bind_rows(lapply(1:nrow(comp_enc), function(i) {
  calcular_encompassing(df_final_auto, comp_enc$Alternativo[i], comp_enc$Benchmark[i], comp_enc$Indicador[i], comp_enc$Horizonte[i]) %>% mutate(Metodologia = "Autometrics")
}))

tabela_encompassing_completa <- bind_rows(tabela_encompassing_ar12, tabela_encompassing_auto) %>%
  select(Metodologia, Horizonte, Indicador, Benchmark, Alternativo, Beta_1, IC_Inf, IC_Sup, Conclusao) %>%
  arrange(Metodologia, Indicador, Horizonte, Benchmark, Alternativo)

write.csv(tabela_encompassing_completa, file.path(pasta_resultados, "Tabela_Encompassing_Completa.csv"), row.names = FALSE)
cat("\n-> Tabelas de resultados exportadas (âncoras VAR, VECM e STAMP).\n")