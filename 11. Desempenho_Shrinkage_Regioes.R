# ==============================================================================
# AVALIAÇÃO ANUAL - H=1 e H=2 ANOS 
# COMPARAÇÃO: MQO vs SHRINKAGE | NACIONAL vs REGIONAL | FOCUS
# (Exclusivo para Âncoras VECM e STAMP)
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
pasta_forecasts_macro <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24"

# As 4 Pastas de Resultados
pasta_nac_ols <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Resultados"
pasta_nac_shrink <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Resultados_Shrinkage"
pasta_reg_ols <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Resultados_Regioes"
pasta_reg_shrink <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Resultados_Shrinkage_Regioes"

if (!dir.exists(pasta_reg_shrink)) dir.create(pasta_reg_shrink, recursive = TRUE)

# ==============================================================================
# 1. PROCESSAMENTO DAS EXPECTATIVAS (FOCUS) E REALIDADE
# ==============================================================================
cat("\n[Carregando Focus e Dados Reais...]\n")

processar_focus_anual <- function(caminho_excel, nome_var) {
  read_excel(caminho_excel) %>% mutate(reference_date = as.numeric(reference_date), Data_Pub = as.Date(date), Ano_Pub = year(Data_Pub), Mes_Pub = month(Data_Pub)) %>%
    filter(Mes_Pub == 12) %>% mutate(H_Anos = reference_date - Ano_Pub) %>% filter(H_Anos %in% c(1, 2)) %>% mutate(Horizonte = ifelse(H_Anos == 1, "1 Ano", "2 Anos")) %>%
    group_by(Ano_Pub, reference_date, Horizonte) %>% slice_max(order_by = Data_Pub, n = 1, with_ties = FALSE) %>% ungroup() %>%
    select(Ano_Treino = Ano_Pub, Ano_Alvo = reference_date, Horizonte, !!nome_var := median)
}
focus_anual <- processar_focus_anual(file.path(pasta_dados, "Focus", "exp-focus.xlsx"), "Focus_EXP") %>%
  inner_join(processar_focus_anual(file.path(pasta_dados, "Focus", "imp-focus.xlsx"), "Focus_IMP"), by = c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
  inner_join(processar_focus_anual(file.path(pasta_dados, "Focus", "saldo_focus.xlsx"), "Focus_SALDO"), by = c("Ano_Treino", "Ano_Alvo", "Horizonte"))

real_exp <- as.data.frame(read_excel(file.path(pasta_dados, "Exportação", "Agregado_EXP.xlsx"), sheet = "3 Digito(s)")) %>% group_by(Ano_Alvo = CO_ANO) %>% summarise(Real_EXP = sum(VL_FOB, na.rm = TRUE), .groups = 'drop')
real_imp <- as.data.frame(read_excel(file.path(pasta_dados, "Importação", "Agregado_IMP.xlsx"), sheet = "3 Digito(s)")) %>% group_by(Ano_Alvo = CO_ANO) %>% summarise(Real_IMP = sum(VL_FOB, na.rm = TRUE), .groups = 'drop')
real_anual <- real_exp %>% inner_join(real_imp, by = "Ano_Alvo") %>% mutate(Real_SALDO = Real_EXP - Real_IMP) %>% filter(Ano_Alvo <= 2025)

# ==============================================================================
# 2. CARREGAMENTO DOS MODELOS BASE E DAS 4 COMBINAÇÕES (MQO/SHRINKAGE x NACIONAL/REGIONAL)
# ==============================================================================
cat("\n[Agrupando reconciliações (âncoras VECM e STAMP)...]\n")

df_hist_exp_macro <- as.data.frame(read_excel(file.path(pasta_dados, "Exportação", "Agregado_EXP.xlsx"), sheet = "1 Digito(s)"))
df_hist_imp_macro <- as.data.frame(read_excel(file.path(pasta_dados, "Importação", "Agregado_IMP.xlsx"), sheet = "1 Digito(s)"))

formatar_ancora_var_dinamica <- function(caminho_arquivo, df_historico) {
  df <- read.csv(caminho_arquivo)[, -1]; colnames(df)[1:2] <- c("Ano_Treino", "Mes_Treino"); colnames(df)[3:26] <- paste0("h", 1:24); df[, 3:26] <- exp(df[, 3:26])
  df_hist <- df_historico %>% group_by(CO_ANO, CO_MES) %>% summarise(Total_Macro = sum(VL_FOB, na.rm = TRUE), .groups = "drop") %>% mutate(Data = sprintf("%04d-%02d", CO_ANO, CO_MES))
  for (i in 1:nrow(df)) {
    data_str <- sprintf("%04d-%02d", df$Ano_Treino[i], df$Mes_Treino[i]); idx_atual <- max(which(df_hist$Data <= data_str))
    lim <- if(is.infinite(idx_atual) || length(idx_atual) == 0) 45 else mean(df_hist$Total_Macro[max(1, idx_atual - 11):idx_atual], na.rm = TRUE) * 1.60
    v <- as.numeric(df[i, 3:26]); v[v > lim | is.infinite(v)] <- lim; df[i, 3:26] <- as.list(v)
  }
  return(df)
}

preparar_base_anual <- function(caminho_csv, nome_var, hist) {
  df <- formatar_ancora_var_dinamica(caminho_csv, hist)
  h1 <- df %>% rowwise() %>% mutate(!!nome_var := sum(c_across(3:14))) %>% ungroup() %>% select(Ano_Treino, Mes_Treino, !!nome_var) %>% mutate(Ano_Alvo = Ano_Treino + 1, Horizonte = "1 Ano")
  h2 <- df %>% rowwise() %>% mutate(!!nome_var := sum(c_across(15:26))) %>% ungroup() %>% select(Ano_Treino, Mes_Treino, !!nome_var) %>% mutate(Ano_Alvo = Ano_Treino + 2, Horizonte = "2 Anos")
  bind_rows(h1, h2) %>% filter(Mes_Treino == 12) %>% select(-Mes_Treino)
}

base_vecm_anual <- preparar_base_anual(file.path(pasta_forecasts_macro, "VECM_TOTAL/TOTAL_VECM_NIVEL_EXP.csv"), "Base_VECM_EXP", df_hist_exp_macro) %>% inner_join(preparar_base_anual(file.path(pasta_forecasts_macro, "VECM_TOTAL/TOTAL_VECM_NIVEL_IMP.csv"), "Base_VECM_IMP", df_hist_imp_macro), by = c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>% mutate(Base_VECM_SALDO = Base_VECM_EXP - Base_VECM_IMP)
base_stamp_anual <- preparar_base_anual(file.path(pasta_forecasts_macro, "STATE_SPACE_TOTAL/TOTAL_STAMP_LOG_EXP.csv"), "Base_STAMP_EXP", df_hist_exp_macro) %>% inner_join(preparar_base_anual(file.path(pasta_forecasts_macro, "STATE_SPACE_TOTAL/TOTAL_STAMP_LOG_IMP.csv"), "Base_STAMP_IMP", df_hist_imp_macro), by = c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>% mutate(Base_STAMP_SALDO = Base_STAMP_EXP - Base_STAMP_IMP)

agregar_modelo <- function(caminho, nome) {
  if(!file.exists(caminho)) return(NULL)
  
  read.csv(caminho) %>% 
    filter(Mes_Treino == 12) %>% 
    group_by(Ano_Treino) %>% 
    summarise(
      h1 = sum(Total[Horizonte <= 12]), 
      h2 = sum(Total[Horizonte > 12 & Horizonte <= 24]), 
      .groups = 'drop'
    ) %>%
    pivot_longer(cols = c(h1, h2), names_to = "H", values_to = nome) %>% 
    mutate(Ano_Alvo = ifelse(H == "h1", Ano_Treino + 1, Ano_Treino + 2), Horizonte = ifelse(H == "h1", "1 Ano", "2 Anos")) %>% select(-H)
}

carregar_bateria_universal <- function(nome_modelo, pasta_alvo, sufixo_tipo, eh_regional = FALSE) {
  s_exp <- if(nome_modelo=="AR12") "AR12_EXP" else "AUTOMETRICS_EXP"
  s_imp <- if(nome_modelo=="AR12") "AR12_IMP" else "AUTOMETRICS_IMP"
  infix <- if(eh_regional) "_Regiao_" else "_"
  
  df <- agregar_modelo(file.path(pasta_alvo, paste0("Reconciliacao_Otima_NCM1", infix, s_exp, "_VECM.csv")), paste0("NCM1_VECM_", sufixo_tipo, "_EXP")) %>%
    inner_join(agregar_modelo(file.path(pasta_alvo, paste0("Reconciliacao_Otima_NCM1", infix, s_imp, "_VECM.csv")), paste0("NCM1_VECM_", sufixo_tipo, "_IMP")), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
    inner_join(agregar_modelo(file.path(pasta_alvo, paste0("Reconciliacao_Otima_NCM2", infix, s_exp, "_VECM.csv")), paste0("NCM2_VECM_", sufixo_tipo, "_EXP")), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
    inner_join(agregar_modelo(file.path(pasta_alvo, paste0("Reconciliacao_Otima_NCM2", infix, s_imp, "_VECM.csv")), paste0("NCM2_VECM_", sufixo_tipo, "_IMP")), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
    
    inner_join(agregar_modelo(file.path(pasta_alvo, paste0("Reconciliacao_Otima_NCM1", infix, s_exp, "_STAMP.csv")), paste0("NCM1_STAMP_", sufixo_tipo, "_EXP")), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
    inner_join(agregar_modelo(file.path(pasta_alvo, paste0("Reconciliacao_Otima_NCM1", infix, s_imp, "_STAMP.csv")), paste0("NCM1_STAMP_", sufixo_tipo, "_IMP")), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
    inner_join(agregar_modelo(file.path(pasta_alvo, paste0("Reconciliacao_Otima_NCM2", infix, s_exp, "_STAMP.csv")), paste0("NCM2_STAMP_", sufixo_tipo, "_EXP")), by=c("Ano_Treino", "Ano_Alvo", "Horizonte")) %>%
    inner_join(agregar_modelo(file.path(pasta_alvo, paste0("Reconciliacao_Otima_NCM2", infix, s_imp, "_STAMP.csv")), paste0("NCM2_STAMP_", sufixo_tipo, "_IMP")), by=c("Ano_Treino", "Ano_Alvo", "Horizonte"))
  
  df[[paste0("NCM1_VECM_", sufixo_tipo, "_SALDO")]] <- df[[paste0("NCM1_VECM_", sufixo_tipo, "_EXP")]] - df[[paste0("NCM1_VECM_", sufixo_tipo, "_IMP")]]
  df[[paste0("NCM2_VECM_", sufixo_tipo, "_SALDO")]] <- df[[paste0("NCM2_VECM_", sufixo_tipo, "_EXP")]] - df[[paste0("NCM2_VECM_", sufixo_tipo, "_IMP")]]
  df[[paste0("NCM1_STAMP_", sufixo_tipo, "_SALDO")]] <- df[[paste0("NCM1_STAMP_", sufixo_tipo, "_EXP")]] - df[[paste0("NCM1_STAMP_", sufixo_tipo, "_IMP")]]
  df[[paste0("NCM2_STAMP_", sufixo_tipo, "_SALDO")]] <- df[[paste0("NCM2_STAMP_", sufixo_tipo, "_EXP")]] - df[[paste0("NCM2_STAMP_", sufixo_tipo, "_IMP")]]
  
  return(df)
}

df_ar12_nac_ols <- carregar_bateria_universal("AR12", pasta_nac_ols, "NAC_OLS", FALSE)
df_ar12_nac_shrink <- carregar_bateria_universal("AR12", pasta_nac_shrink, "NAC_SHRINK", FALSE)
df_ar12_reg_ols <- carregar_bateria_universal("AR12", pasta_reg_ols, "REG_OLS", TRUE)
df_ar12_reg_shrink <- carregar_bateria_universal("AR12", pasta_reg_shrink, "REG_SHRINK", TRUE)

df_auto_nac_ols <- carregar_bateria_universal("AUTOMETRICS", pasta_nac_ols, "NAC_OLS", FALSE)
df_auto_nac_shrink <- carregar_bateria_universal("AUTOMETRICS", pasta_nac_shrink, "NAC_SHRINK", FALSE)
df_auto_reg_ols <- carregar_bateria_universal("AUTOMETRICS", pasta_reg_ols, "REG_OLS", TRUE)
df_auto_reg_shrink <- carregar_bateria_universal("AUTOMETRICS", pasta_reg_shrink, "REG_SHRINK", TRUE)

df_final_ar12 <- focus_anual %>% inner_join(real_anual, by="Ano_Alvo") %>% inner_join(base_vecm_anual, by=c("Ano_Treino","Ano_Alvo","Horizonte")) %>% inner_join(base_stamp_anual, by=c("Ano_Treino","Ano_Alvo","Horizonte")) %>%
  inner_join(df_ar12_nac_ols, by=c("Ano_Treino","Ano_Alvo","Horizonte")) %>% inner_join(df_ar12_nac_shrink, by=c("Ano_Treino","Ano_Alvo","Horizonte")) %>%
  inner_join(df_ar12_reg_ols, by=c("Ano_Treino","Ano_Alvo","Horizonte")) %>% inner_join(df_ar12_reg_shrink, by=c("Ano_Treino","Ano_Alvo","Horizonte"))

df_final_auto <- focus_anual %>% inner_join(real_anual, by="Ano_Alvo") %>% inner_join(base_vecm_anual, by=c("Ano_Treino","Ano_Alvo","Horizonte")) %>% inner_join(base_stamp_anual, by=c("Ano_Treino","Ano_Alvo","Horizonte")) %>%
  inner_join(df_auto_nac_ols, by=c("Ano_Treino","Ano_Alvo","Horizonte")) %>% inner_join(df_auto_nac_shrink, by=c("Ano_Treino","Ano_Alvo","Horizonte")) %>%
  inner_join(df_auto_reg_ols, by=c("Ano_Treino","Ano_Alvo","Horizonte")) %>% inner_join(df_auto_reg_shrink, by=c("Ano_Treino","Ano_Alvo","Horizonte"))

# ==============================================================================
# 3. TABELAS RMSE E MAE GERAIS
# ==============================================================================
calcular_metricas_completas <- function(df, h_filtro) {
  df_f <- df %>% filter(Horizonte == h_filtro)
  if(nrow(df_f) == 0) return(NULL)
  
  modelos <- c("Base_VECM", "Base_STAMP", 
               "NCM1_VECM_NAC_SHRINK", "NCM1_VECM_REG_SHRINK", "NCM2_VECM_NAC_SHRINK", "NCM2_VECM_REG_SHRINK", 
               "NCM1_STAMP_NAC_SHRINK", "NCM1_STAMP_REG_SHRINK", "NCM2_STAMP_NAC_SHRINK", "NCM2_STAMP_REG_SHRINK")
  res_base <- data.frame()
  
  for(m in modelos) {
    res <- data.frame(
      Modelo = m, Indicador = c("Exportações", "Importações", "Saldo Comercial"),
      RMSE = c(sqrt(mean((df_f[[paste0(m, "_EXP")]] - df_f$Real_EXP)^2, na.rm = TRUE)), 
               sqrt(mean((df_f[[paste0(m, "_IMP")]] - df_f$Real_IMP)^2, na.rm = TRUE)), 
               sqrt(mean((df_f[[paste0(m, "_SALDO")]] - df_f$Real_SALDO)^2, na.rm = TRUE))),
      MAE = c(mean(abs(df_f[[paste0(m, "_EXP")]] - df_f$Real_EXP), na.rm = TRUE), 
              mean(abs(df_f[[paste0(m, "_IMP")]] - df_f$Real_IMP), na.rm = TRUE), 
              mean(abs(df_f[[paste0(m, "_SALDO")]] - df_f$Real_SALDO), na.rm = TRUE))
    )
    res_base <- bind_rows(res_base, res)
  }
  focus <- data.frame(
    Modelo = "Focus", Indicador = c("Exportações", "Importações", "Saldo Comercial"), 
    RMSE = c(sqrt(mean((df_f$Focus_EXP - df_f$Real_EXP)^2, na.rm = TRUE)), 
             sqrt(mean((df_f$Focus_IMP - df_f$Real_IMP)^2, na.rm = TRUE)), 
             sqrt(mean((df_f$Focus_SALDO - df_f$Real_SALDO)^2, na.rm = TRUE))), 
    MAE = c(mean(abs(df_f$Focus_EXP - df_f$Real_EXP), na.rm = TRUE), 
            mean(abs(df_f$Focus_IMP - df_f$Real_IMP), na.rm = TRUE), 
            mean(abs(df_f$Focus_SALDO - df_f$Real_SALDO), na.rm = TRUE))
  )
  return(bind_rows(res_base, focus))
}

write.csv(calcular_metricas_completas(df_final_ar12, "1 Ano"), file.path(pasta_reg_shrink, "Tabela_Resultados_Regioes_AR12_h1.csv"), row.names = FALSE)
write.csv(calcular_metricas_completas(df_final_ar12, "2 Anos"), file.path(pasta_reg_shrink, "Tabela_Resultados_Regioes_AR12_h2.csv"), row.names = FALSE)
write.csv(calcular_metricas_completas(df_final_auto, "1 Ano"), file.path(pasta_reg_shrink, "Tabela_Resultados_Regioes_AUTO_h1.csv"), row.names = FALSE)
write.csv(calcular_metricas_completas(df_final_auto, "2 Anos"), file.path(pasta_reg_shrink, "Tabela_Resultados_Regioes_AUTO_h2.csv"), row.names = FALSE)

# ==============================================================================
# 4. TESTE DIEBOLD-MARIANO
# ==============================================================================
cat("\n[Rodando Diebold-Mariano e Encompassing...]\n")

dm_manual <- function(e1, e2, horizonte_anos) {
  d <- e1^2 - e2^2; d <- d[is.finite(d)]; n <- length(d)
  if (n < 3) return(data.frame(DM = NA_real_, p_valor = NA_real_, n = n))
  
  # Variância de longo prazo com h - 1 defasagens (pesos de Bartlett)
  lag_max <- max(horizonte_anos - 1, 0)
  d_c <- d - mean(d)
  var_lp <- sum(d_c^2) / n
  
  if (lag_max > 0) { 
    for (lag in 1:lag_max) {
      var_lp <- var_lp + 2 * (1 - lag / (lag_max + 1)) * (sum(d_c[(lag + 1):n] * d_c[1:(n - lag)]) / n) 
    }
  }
  if (!is.finite(var_lp) || var_lp <= 0) return(data.frame(DM = NA_real_, p_valor = NA_real_, n = n))
  
  stat_normal <- mean(d) / sqrt(var_lp / n)
  
  # Correção Harvey-Leybourne-Newbold (HLN)
  h <- horizonte_anos
  hln_multiplier <- sqrt((n + 1 - 2*h + (h/n)*(h-1)) / n)
  stat_hln <- stat_normal * hln_multiplier
  
  # Distribuição t de Student
  p_valor <- 2 * pt(-abs(stat_hln), df = n - 1)
  
  data.frame(DM = stat_hln, p_valor = p_valor, n = n)
}

comp_dm <- expand.grid(Prefixo = c("NCM1_VECM", "NCM2_VECM", "NCM1_STAMP", "NCM2_STAMP"), Indicador = c("EXP", "IMP", "SALDO"), stringsAsFactors = FALSE)

calcular_batalhas_dm <- function(df, h_label, h_anos) {
  df_h <- df %>% filter(Horizonte == h_label)
  bind_rows(lapply(1:nrow(comp_dm), function(i) {
    p <- comp_dm$Prefixo[i]; ind <- comp_dm$Indicador[i]
    
    e_reg_shrink <- df_h[[paste0(p, "_REG_SHRINK_", ind)]] - df_h[[paste0("Real_", ind)]]
    e_reg_ols <- df_h[[paste0(p, "_REG_OLS_", ind)]] - df_h[[paste0("Real_", ind)]]
    e_nac_shrink <- df_h[[paste0(p, "_NAC_SHRINK_", ind)]] - df_h[[paste0("Real_", ind)]]
    e_nac_ols <- df_h[[paste0(p, "_NAC_OLS_", ind)]] - df_h[[paste0("Real_", ind)]]
    e_focus <- df_h[[paste0("Focus_", ind)]] - df_h[[paste0("Real_", ind)]]
    
    res_reg_vs_reg <- dm_manual(e_reg_shrink, e_reg_ols, h_anos)
    res_nac_vs_nac <- dm_manual(e_nac_shrink, e_nac_ols, h_anos)
    res_reg_vs_nac <- dm_manual(e_reg_shrink, e_nac_shrink, h_anos)
    res_reg_shrink_vs_focus <- dm_manual(e_reg_shrink, e_focus, h_anos)
    
    bind_rows(
      cbind(Horizonte = h_label, Comparacao = paste0(p, " [", ind, "]: REG Shrink vs REG OLS"), Conclusao = ifelse(res_reg_vs_reg$p_valor < 0.10 & res_reg_vs_reg$DM < 0, "Shrinkage Vence", ifelse(res_reg_vs_reg$p_valor < 0.10 & res_reg_vs_reg$DM > 0, "OLS Vence", "Empate")), res_reg_vs_reg),
      cbind(Horizonte = h_label, Comparacao = paste0(p, " [", ind, "]: NAC Shrink vs NAC OLS"), Conclusao = ifelse(res_nac_vs_nac$p_valor < 0.10 & res_nac_vs_nac$DM < 0, "Shrinkage Vence", ifelse(res_nac_vs_nac$p_valor < 0.10 & res_nac_vs_nac$DM > 0, "OLS Vence", "Empate")), res_nac_vs_nac),
      cbind(Horizonte = h_label, Comparacao = paste0(p, " [", ind, "]: REG Shrink vs NAC Shrink"), Conclusao = ifelse(res_reg_vs_nac$p_valor < 0.10 & res_reg_vs_nac$DM < 0, "Regional Vence", ifelse(res_reg_vs_nac$p_valor < 0.10 & res_reg_vs_nac$DM > 0, "Nacional Vence", "Empate")), res_reg_vs_nac),
      cbind(Horizonte = h_label, Comparacao = paste0(p, " [", ind, "]: REG Shrink vs Focus"), Conclusao = ifelse(res_reg_shrink_vs_focus$p_valor < 0.10 & res_reg_shrink_vs_focus$DM < 0, "Regional Vence", ifelse(res_reg_shrink_vs_focus$p_valor < 0.10 & res_reg_shrink_vs_focus$DM > 0, "Focus Vence", "Empate")), res_reg_shrink_vs_focus)
    )
  }))
}

dm_final <- bind_rows(
  calcular_batalhas_dm(df_final_ar12, "1 Ano", 1) %>% mutate(Metodo="AR12"), calcular_batalhas_dm(df_final_ar12, "2 Anos", 2) %>% mutate(Metodo="AR12"),
  calcular_batalhas_dm(df_final_auto, "1 Ano", 1) %>% mutate(Metodo="Auto"), calcular_batalhas_dm(df_final_auto, "2 Anos", 2) %>% mutate(Metodo="Auto")
)
write.csv(dm_final, file.path(pasta_reg_shrink, "Tabela_DM_Completa.csv"), row.names = FALSE)


# ==============================================================================
# 5. TESTE DE FORECAST ENCOMPASSING CRUZADO
# ==============================================================================
calcular_encompassing <- function(df, mod_alt, mod_bench, indicador, horizonte_label) {
  df_h <- df %>% filter(Horizonte == horizonte_label)
  if(nrow(df_h) < 3) return(NULL)
  
  col_alt <- paste0(mod_alt, "_", indicador)
  
  if(mod_bench == "Focus") { col_bench <- paste0("Focus_", indicador) }
  else if(mod_bench == "Base_Macro") {
    if(grepl("VECM", mod_alt)) col_bench <- paste0("Base_VECM_", indicador)
    else if(grepl("STAMP", mod_alt)) col_bench <- paste0("Base_STAMP_", indicador)
  }
  else { col_bench <- paste0(mod_bench, "_", indicador) }
  
  e0 <- df_h[[paste0("Real_", indicador)]] - df_h[[col_bench]]
  diff_f <- df_h[[col_alt]] - df_h[[col_bench]]
  
  validos <- is.finite(e0) & is.finite(diff_f)
  e0 <- e0[validos]; diff_f <- diff_f[validos]
  
  if(length(e0) < 3) return(NULL)
  if(var(diff_f) == 0) return(data.frame(Horizonte = horizonte_label, Indicador = indicador, Benchmark = col_bench, Alternativo = col_alt, Beta_1 = NA, IC_Inf = NA, IC_Sup = NA, Conclusao = "Matematicamente Idênticos", stringsAsFactors = FALSE))
  
  # Regressão de encompassing (HLN, 1998): e_bench = a + b (f_alt - f_bench) + u
  modelo_lm <- lm(e0 ~ diff_f)
  teste <- coeftest(modelo_lm, vcov = NeweyWest(modelo_lm, lag = max(ifelse(horizonte_label == "1 Ano", 1, 2) - 1, 0), prewhite = FALSE))
  
  beta1 <- teste["diff_f", "Estimate"]; se_beta1 <- teste["diff_f", "Std. Error"]; t_crit <- qt(0.975, df.residual(modelo_lm))
  ic_inf <- beta1 - t_crit * se_beta1; ic_sup <- beta1 + t_crit * se_beta1
  
  # IC de 95% para b: exclui 0 e contém 1 => alternativo engloba; contém 0 e exclui 1 => benchmark engloba
  if (!(ic_inf <= 0 & ic_sup >= 0) & (ic_inf <= 1 & ic_sup >= 1)) conclusao <- paste0(col_alt, " domina ", col_bench)
  else if ((ic_inf <= 0 & ic_sup >= 0) & !(ic_inf <= 1 & ic_sup >= 1)) conclusao <- paste0(col_bench, " domina ", col_alt)
  else if (!(ic_inf <= 0 & ic_sup >= 0) & !(ic_inf <= 1 & ic_sup >= 1)) conclusao <- "Complementares"
  else conclusao <- "Inconclusivo"
  
  data.frame(Horizonte = horizonte_label, Indicador = indicador, Benchmark = col_bench, Alternativo = col_alt, Beta_1 = beta1, IC_Inf = ic_inf, IC_Sup = ic_sup, Conclusao = conclusao, stringsAsFactors = FALSE)
}

comp_enc <- expand.grid(
  Prefixo = c("NCM1_VECM", "NCM2_VECM", "NCM1_STAMP", "NCM2_STAMP"),
  Bench_Sufixo = c("REG_OLS", "NAC_SHRINK", "Focus", "Base_Macro"),
  Indicador = c("EXP", "IMP", "SALDO"), Horizonte = c("1 Ano", "2 Anos"), stringsAsFactors = FALSE
)

tabela_enc <- bind_rows(
  bind_rows(lapply(1:nrow(comp_enc), function(i) {
    p <- comp_enc$Prefixo[i]; b_suf <- comp_enc$Bench_Sufixo[i]
    mod_alt <- paste0(p, "_REG_SHRINK")
    mod_bench <- if(b_suf %in% c("Focus", "Base_Macro")) b_suf else paste0(p, "_", b_suf)
    calcular_encompassing(df_final_ar12, mod_alt, mod_bench, comp_enc$Indicador[i], comp_enc$Horizonte[i])
  })) %>% mutate(Metodologia = "AR12"),
  bind_rows(lapply(1:nrow(comp_enc), function(i) {
    p <- comp_enc$Prefixo[i]; b_suf <- comp_enc$Bench_Sufixo[i]
    mod_alt <- paste0(p, "_REG_SHRINK")
    mod_bench <- if(b_suf %in% c("Focus", "Base_Macro")) b_suf else paste0(p, "_", b_suf)
    calcular_encompassing(df_final_auto, mod_alt, mod_bench, comp_enc$Indicador[i], comp_enc$Horizonte[i])
  })) %>% mutate(Metodologia = "Autometrics")
)

write.csv(tabela_enc, file.path(pasta_reg_shrink, "Tabela_Encompassing_Completa.csv"), row.names = FALSE)


# ==============================================================================
# 6. GRÁFICOS (NACIONAL vs REGIONAL vs FOCUS)
# ==============================================================================
cat("\n[Gerando gráficos comparativos...]\n")

obter_textos_grafico <- function(prefixo_nivel, metodo_nome) {
  ancora <- if(grepl("VECM", prefixo_nivel)) "VECM" else "STAMP"
  nivel <- if(grepl("NCM1", prefixo_nivel)) "NCM 1-Dígito" else "NCM 2-Dígitos"
  nome_legenda <- paste0("Shrinkage + ", metodo_nome)
  subtitulo <- paste0("Âncora: ", ancora, " | Micro: ", metodo_nome, " | Nível Base: ", nivel)
  return(list(legenda = nome_legenda, subtitulo = subtitulo))
}

plotar_trajetoria_comparativa <- function(df, indicador, prefixo_nivel, nome_arquivo, metodo_nome) {
  df_plot <- df %>%
    select(Ano_Alvo, Horizonte,
           Realidade = paste0("Real_", indicador),
           Nacional = paste0(prefixo_nivel, "_NAC_SHRINK_", indicador),
           Regional = paste0(prefixo_nivel, "_REG_SHRINK_", indicador),
           Focus = paste0("Focus_", indicador)) %>%
    pivot_longer(cols = -c(Ano_Alvo, Horizonte), names_to = "Serie", values_to = "Valor")
  
  df_plot$Serie <- factor(df_plot$Serie, levels = c("Focus", "Nacional", "Regional", "Realidade"))
  ind_texto <- if(indicador == "EXP") "Exportações Brasileiras" else if(indicador == "IMP") "Importações Brasileiras" else "Saldo Comercial Brasileiro"
  textos <- obter_textos_grafico(prefixo_nivel, metodo_nome)
  
  g <- ggplot(df_plot, aes(x = Ano_Alvo, y = Valor, color = Serie, linetype = Serie)) +
    geom_line(linewidth = 1.2) + geom_point(size = 2.5) + facet_wrap(~ Horizonte, ncol = 2) +
    scale_x_continuous(breaks = seq(min(df_plot$Ano_Alvo, na.rm=TRUE), max(df_plot$Ano_Alvo, na.rm=TRUE), by = 2)) +
    scale_color_manual(values = c("Focus"="#d62728", "Nacional"="#7f7f7f", "Regional"="#0275d8", "Realidade"="black"), 
                       labels = c("Focus", "MinT Shrinkage (Nacional)", "MinT Shrinkage (Com Regiões)", "Observado")) +
    scale_linetype_manual(values = c("Focus"="dotted", "Nacional"="twodash", "Regional"="dashed", "Realidade"="solid"), 
                          labels = c("Focus", "MinT Shrinkage (Nacional)", "MinT Shrinkage (Com Regiões)", "Observado")) +
    labs(title = paste0("Evolução das ", ind_texto), subtitle = textos$subtitulo, x = "Ano", y = "Bilhões FOB", color = NULL, linetype = NULL) +
    theme_minimal(base_size = 14) + theme(plot.title = element_text(face = "bold", size = 16), strip.text = element_text(face = "bold", size = 14), legend.position = "bottom", panel.grid.minor = element_blank())
  
  ggsave(file.path(pasta_reg_shrink, nome_arquivo), plot = g, width = 14, height = 7, dpi = 300)
}

df_barras_total <- bind_rows(
  calcular_metricas_completas(df_final_ar12, "1 Ano") %>% mutate(Horizonte = "1 Ano", Metodo = "AR12"),
  calcular_metricas_completas(df_final_ar12, "2 Anos") %>% mutate(Horizonte = "2 Anos", Metodo = "AR12"),
  calcular_metricas_completas(df_final_auto, "1 Ano") %>% mutate(Horizonte = "1 Ano", Metodo = "Autometrics"),
  calcular_metricas_completas(df_final_auto, "2 Anos") %>% mutate(Horizonte = "2 Anos", Metodo = "Autometrics")
)

plotar_barras_triplas <- function(df, metrica, prefixo_nivel, metodo_nome, nome_arquivo) {
  df_plot <- df %>% filter(Metodo == metodo_nome) %>% filter(Modelo %in% c("Focus", paste0(prefixo_nivel, "_NAC_SHRINK"), paste0(prefixo_nivel, "_REG_SHRINK")))
  if(nrow(df_plot) == 0) return()
  
  df_plot$Modelo <- factor(df_plot$Modelo, levels = c("Focus", paste0(prefixo_nivel, "_NAC_SHRINK"), paste0(prefixo_nivel, "_REG_SHRINK")))
  df_plot$Indicador <- factor(df_plot$Indicador, levels = c("Exportações", "Importações", "Saldo Comercial"))
  textos <- obter_textos_grafico(prefixo_nivel, metodo_nome)
  
  cores <- c("#d9534f", "#7f7f7f", "#0275d8") 
  names(cores) <- c("Focus", paste0(prefixo_nivel, "_NAC_SHRINK"), paste0(prefixo_nivel, "_REG_SHRINK"))
  labels_grafico <- c("Focus", "Shrinkage Nacional", "Shrinkage Regional")
  
  g <- ggplot(df_plot, aes(x = Indicador, y = .data[[metrica]], fill = Modelo)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.7, color = "black", linewidth = 0.6) +
    geom_text(aes(label = sprintf("%.1f", .data[[metrica]])), position = position_dodge(width = 0.8), vjust = -0.5, fontface = "bold", size = 4.5) +
    facet_wrap(~ Horizonte, ncol = 2) +
    scale_fill_manual(values = cores, labels = labels_grafico) + scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    labs(title = paste0(if(metrica=="RMSE") "RMSE" else "MAE", ": Impacto da Desagregação Regional"), subtitle = textos$subtitulo, x = "", y = paste("Erro", metrica), fill = NULL) +
    theme_minimal(base_size = 14) + theme(plot.title = element_text(face = "bold", size = 16), strip.text = element_text(face = "bold", size = 15), legend.position = "bottom", panel.grid.major.x = element_blank())
  
  ggsave(file.path(pasta_reg_shrink, nome_arquivo), plot = g, width = 14, height = 7, dpi = 300)
}

niveis_para_comparar <- c("NCM1_VECM", "NCM2_VECM", "NCM1_STAMP", "NCM2_STAMP")
for(n in niveis_para_comparar) {
  for(ind in c("EXP", "IMP", "SALDO")) {
    plotar_trajetoria_comparativa(df_final_ar12, ind, n, paste0("Graf_Traj_Regioes_", n, "_", ind, "_AR12.png"), "AR12")
    plotar_trajetoria_comparativa(df_final_auto, ind, n, paste0("Graf_Traj_Regioes_", n, "_", ind, "_AUTO.png"), "Autometrics")
  }
  plotar_barras_triplas(df_barras_total, "RMSE", n, "AR12", paste0("Graf_Barras_RMSE_Regioes_", n, "_AR12.png"))
  plotar_barras_triplas(df_barras_total, "MAE", n, "AR12", paste0("Graf_Barras_MAE_Regioes_", n, "_AR12.png"))
  plotar_barras_triplas(df_barras_total, "RMSE", n, "Autometrics", paste0("Graf_Barras_RMSE_Regioes_", n, "_AUTO.png"))
  plotar_barras_triplas(df_barras_total, "MAE", n, "Autometrics", paste0("Graf_Barras_MAE_Regioes_", n, "_AUTO.png"))
}