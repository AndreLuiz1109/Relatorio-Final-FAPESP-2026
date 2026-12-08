# ==============================================================================
# ANÁLISE DESCRITIVA E DECOMPOSIÇÃO ESTRUTURAL DA BALANÇA COMERCIAL
# ==============================================================================

# 1. PACOTES E CONFIGURAÇÕES INICIAIS
# ==============================================================================
library(dplyr)
library(tidyr)
library(ggplot2)
library(lubridate)
library(readxl)
library(scales)
library(stats)
library(stringr)

# Desativar notação científica globalmente
options(scipen = 999)

# Definição de Caminhos
pasta_dados         <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Dados"
pasta_dados_regioes <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Dados_Regioes"
pasta_saida         <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Descritivas"

if (!dir.exists(pasta_saida)) dir.create(pasta_saida, recursive = TRUE)

# ==============================================================================
# 2. CARREGAMENTO DOS DADOS (COM LIMITE DE AMOSTRA)
# ==============================================================================
cat("[1/5] Carregando bases de dados (Macro, Micro NCM e Micro Regiões)...\n")

data_limite <- as.Date("2025-12-01")

df_exp_macro <- read_excel(file.path(pasta_dados, "Exportação/Agregado_EXP.xlsx"), sheet = "1 Digito(s)") %>%
  group_by(Ano = CO_ANO, Mes = CO_MES) %>% 
  summarise(EXP = sum(VL_FOB, na.rm = TRUE), .groups = "drop")

df_imp_macro <- read_excel(file.path(pasta_dados, "Importação/Agregado_IMP.xlsx"), sheet = "1 Digito(s)") %>%
  group_by(Ano = CO_ANO, Mes = CO_MES) %>% 
  summarise(IMP = sum(VL_FOB, na.rm = TRUE), .groups = "drop")

df_macro <- df_exp_macro %>%
  inner_join(df_imp_macro, by = c("Ano", "Mes")) %>%
  mutate(Data = make_date(Ano, Mes, 1), SALDO = EXP - IMP) %>%
  filter(Data <= data_limite) %>% # Aplicação do limite na base macro
  arrange(Data)

carregar_wide <- function(caminho) {
  if(!file.exists(caminho)) { 
    warning(paste("Arquivo não encontrado:", caminho))
    return(NULL) 
  }
  df <- read.csv(caminho, check.names = FALSE)
  df$Data <- as.Date(paste0(df$Data, "-01"))
  df <- df %>% filter(Data <= data_limite) # Aplicação do limite em todas as bases micro
  return(df)
}

exp_ncm1 <- carregar_wide(file.path(pasta_dados, "Exportação/EXP_NCM_1_Wide.csv"))
imp_ncm1 <- carregar_wide(file.path(pasta_dados, "Importação/IMP_NCM_1_Wide.csv"))
exp_ncm2 <- carregar_wide(file.path(pasta_dados, "Exportação/EXP_NCM_2_Wide.csv"))
imp_ncm2 <- carregar_wide(file.path(pasta_dados, "Importação/IMP_NCM_2_Wide.csv"))

exp_ncm1_reg <- carregar_wide(file.path(pasta_dados_regioes, "Exportação/EXP_NCM_1_Regiao_Wide.csv"))
imp_ncm1_reg <- carregar_wide(file.path(pasta_dados_regioes, "Importação/IMP_NCM_1_Regiao_Wide.csv"))
exp_ncm2_reg <- carregar_wide(file.path(pasta_dados_regioes, "Exportação/EXP_NCM_2_Regiao_Wide.csv"))
imp_ncm2_reg <- carregar_wide(file.path(pasta_dados_regioes, "Importação/IMP_NCM_2_Regiao_Wide.csv"))

# ==============================================================================
# 3. TABELA 1 - SÉRIES AGREGADAS
# ==============================================================================
cat("[2/5] Gerando Tabela 1 (Estatísticas Agregadas)...\n")

gerar_estatisticas_agregadas <- function(df) {
  n_obs <- nrow(df)
  periodo_str <- paste(min(df$Data), "a", max(df$Data))
  
  df %>%
    select(EXP, IMP, SALDO) %>%
    pivot_longer(everything(), names_to = "Indicador", values_to = "Valor") %>%
    group_by(Indicador) %>%
    summarise(
      Media = mean(Valor, na.rm = TRUE),
      Desvio_Padrao = sd(Valor, na.rm = TRUE),
      Minimo = min(Valor, na.rm = TRUE),
      Q1 = quantile(Valor, 0.25, na.rm = TRUE),
      Mediana = median(Valor, na.rm = TRUE),
      Q3 = quantile(Valor, 0.75, na.rm = TRUE),
      Maximo = max(Valor, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      CV_Perc = ifelse(Indicador == "SALDO", NA, (Desvio_Padrao / abs(Media)) * 100),
      N_Observacoes = n_obs,
      Periodo = periodo_str,
      Unidade = "US$ bilhões FOB"
    ) %>%
    mutate(across(where(is.numeric), ~ round(., 4))) 
}

tabela_agregada <- gerar_estatisticas_agregadas(df_macro)
write.csv(tabela_agregada, file.path(pasta_saida, "Tabela_1_Estatisticas_Agregadas.csv"), row.names = FALSE)

# ==============================================================================
# 4. TABELA 2 - DISTRIBUIÇÃO DOS NÓS HIERÁRQUICOS E REGIÕES
# ==============================================================================
cat("[3/5] Gerando Tabela 2 (Nós Hierárquicos e Regiões)...\n")

analisar_nos_hierarquicos <- function(df_wide, nome_fluxo, nivel) {
  if(is.null(df_wide)) return(NULL)
  
  n_obs <- nrow(df_wide)
  periodo_str <- paste(min(df_wide$Data), "a", max(df_wide$Data))
  unidade_medida <- ifelse(str_detect(nivel, "Região"), "US$ milhões FOB", "US$ bilhões FOB")
  
  df_long <- df_wide %>% pivot_longer(-Data, names_to = "Serie", values_to = "Valor")
  
  if(str_detect(nivel, "Região")) {
    df_long <- df_long %>% mutate(Valor = Valor * 1000)
  }
  
  total_mensal <- df_long %>% group_by(Data) %>% summarise(Total = sum(Valor, na.rm = TRUE), .groups = "drop")
  
  df_hhi <- df_long %>%
    left_join(total_mensal, by = "Data") %>%
    mutate(Share = ifelse(Total == 0, 0, Valor / Total)) %>%
    group_by(Data) %>%
    summarise(HHI_Mes = sum((Share * 100)^2, na.rm = TRUE), .groups = "drop")
  
  hhi_medio <- mean(df_hhi$HHI_Mes, na.rm = TRUE)
  
  estatisticas_nos <- df_long %>%
    left_join(total_mensal, by = "Data") %>%
    mutate(Share = ifelse(Total == 0, 0, Valor / Total)) %>%
    group_by(Serie) %>%
    summarise(
      Participacao_Media_Perc = mean(Share, na.rm = TRUE) * 100,
      Media = mean(Valor, na.rm = TRUE),
      Desvio_Padrao = sd(Valor, na.rm = TRUE),
      Minimo = min(Valor, na.rm = TRUE),
      Q1 = quantile(Valor, 0.25, na.rm = TRUE),
      Mediana = median(Valor, na.rm = TRUE),
      Q3 = quantile(Valor, 0.75, na.rm = TRUE),
      Maximo = max(Valor, na.rm = TRUE),
      Perc_Zeros = sum(Valor == 0, na.rm = TRUE) / n() * 100,
      Perc_NA = sum(is.na(Valor)) / n() * 100,
      .groups = "drop"
    ) %>%
    arrange(desc(Participacao_Media_Perc)) %>%
    mutate(Unidade = unidade_medida)
  
  top5_share <- sum(head(estatisticas_nos$Participacao_Media_Perc, 5))
  
  resumo_geral <- data.frame(
    Fluxo = nome_fluxo,
    Nivel = nivel,
    Num_Series = nrow(estatisticas_nos),
    HHI_Medio_Mensal = hhi_medio,
    Share_Top5_Perc = top5_share,
    Perc_Zeros_Media = mean(estatisticas_nos$Perc_Zeros, na.rm = TRUE),
    Perc_Zeros_Mediana = median(estatisticas_nos$Perc_Zeros, na.rm = TRUE),
    Perc_Zeros_P90 = quantile(estatisticas_nos$Perc_Zeros, 0.90, na.rm = TRUE),
    Series_Mais_50p_Zeros_Perc = sum(estatisticas_nos$Perc_Zeros > 50) / nrow(estatisticas_nos) * 100,
    N_Observacoes = n_obs,
    Periodo = periodo_str,
    Unidade = unidade_medida
  )
  
  estatisticas_nos <- estatisticas_nos %>% mutate(across(where(is.numeric), ~ round(., 4)))
  resumo_geral <- resumo_geral %>% mutate(across(where(is.numeric), ~ round(., 4)))
  
  return(list(Resumo = resumo_geral, Detalhado = estatisticas_nos))
}

r_exp1 <- analisar_nos_hierarquicos(exp_ncm1, "Exportação", "NCM1")
r_imp1 <- analisar_nos_hierarquicos(imp_ncm1, "Importação", "NCM1")
r_exp2 <- analisar_nos_hierarquicos(exp_ncm2, "Exportação", "NCM2")
r_imp2 <- analisar_nos_hierarquicos(imp_ncm2, "Importação", "NCM2")
r_expr1 <- analisar_nos_hierarquicos(exp_ncm1_reg, "Exportação", "NCM1_Região")
r_impr1 <- analisar_nos_hierarquicos(imp_ncm1_reg, "Importação", "NCM1_Região")
r_expr2 <- analisar_nos_hierarquicos(exp_ncm2_reg, "Exportação", "NCM2_Região")
r_impr2 <- analisar_nos_hierarquicos(imp_ncm2_reg, "Importação", "NCM2_Região")

tabela_nos_resumo <- bind_rows(
  r_exp1$Resumo, r_imp1$Resumo, r_exp2$Resumo, r_imp2$Resumo,
  r_expr1$Resumo, r_impr1$Resumo, r_expr2$Resumo, r_impr2$Resumo
)
write.csv(tabela_nos_resumo, file.path(pasta_saida, "Tabela_2_Resumo_Nos_Hierarquicos.csv"), row.names = FALSE)

write.csv(r_exp2$Detalhado, file.path(pasta_saida, "Apendice_NCM2_Estatisticas_EXP.csv"), row.names = FALSE)
write.csv(r_imp2$Detalhado, file.path(pasta_saida, "Apendice_NCM2_Estatisticas_IMP.csv"), row.names = FALSE)
write.csv(r_expr2$Detalhado, file.path(pasta_saida, "Apendice_NCM2_Regiao_Estatisticas_EXP.csv"), row.names = FALSE)
write.csv(r_impr2$Detalhado, file.path(pasta_saida, "Apendice_NCM2_Regiao_Estatisticas_IMP.csv"), row.names = FALSE)

# ==============================================================================
# 4.1 APÊNDICE: SALDOS SETORIAIS (NCM2)
# ==============================================================================
cat("[4/5] Gerando Apêndice de Saldos Setoriais...\n")

calcular_saldo_setorial <- function(df_exp, df_imp, nivel_nome) {
  if(is.null(df_exp) | is.null(df_imp)) return()
  n_obs <- nrow(df_exp)
  periodo_str <- paste(min(df_exp$Data), "a", max(df_exp$Data))
  
  df_long_exp <- df_exp %>% pivot_longer(-Data, names_to = "Serie", values_to = "EXP")
  df_long_imp <- df_imp %>% pivot_longer(-Data, names_to = "Serie", values_to = "IMP")
  
  df_saldo <- df_long_exp %>%
    full_join(df_long_imp, by = c("Data", "Serie")) %>% 
    mutate(
      EXP = replace_na(EXP, 0), 
      IMP = replace_na(IMP, 0),
      SALDO = EXP - IMP
    ) %>%
    group_by(Serie) %>%
    summarise(
      Media = mean(SALDO, na.rm=TRUE),
      Desvio_Padrao = sd(SALDO, na.rm=TRUE),
      Minimo = min(SALDO, na.rm=TRUE),
      Q1 = quantile(SALDO, 0.25, na.rm=TRUE),
      Mediana = median(SALDO, na.rm=TRUE),
      Q3 = quantile(SALDO, 0.75, na.rm=TRUE),
      Maximo = max(SALDO, na.rm=TRUE)
    ) %>%
    mutate(
      N_Observacoes = n_obs,
      Periodo = periodo_str,
      Unidade = "US$ bilhões FOB"
    ) %>%
    arrange(Serie) %>%
    mutate(across(where(is.numeric), ~ round(., 4)))
  
  write.csv(df_saldo, file.path(pasta_saida, paste0("Apendice_Saldo_Setorial_", nivel_nome, ".csv")), row.names = FALSE)
}

calcular_saldo_setorial(exp_ncm2, imp_ncm2, "NCM2")

# ==============================================================================
# 5. ANÁLISE GRÁFICA: STL E COMPOSIÇÕES
# ==============================================================================
cat("[5/5] Gerando Gráficos Analíticos...\n")

# Paleta comum aos gráficos de composição
paleta_formal <- c("#999999", "#332288", "#88CCEE", "#44AA99", "#117733", "#DDCC77", "#CC6677")

# A. DECOMPOSIÇÃO STL
gerar_grafico_stl <- function(df, coluna, em_log, titulo, arquivo_saida) {
  ts_dados <- ts(df[[coluna]], start = c(year(min(df$Data)), month(min(df$Data))), frequency = 12)
  
  if (em_log) {
    ts_dados[ts_dados <= 0] <- 1e-6
    stl_obj <- stl(log(ts_dados), s.window = "periodic")
    tendencia <- exp(stl_obj$time.series[, "trend"])
    desvio <- 100 * (exp(stl_obj$time.series[, "remainder"]) - 1)
  } else {
    stl_obj <- stl(ts_dados, s.window = "periodic")
    tendencia <- stl_obj$time.series[, "trend"]
    desvio <- stl_obj$time.series[, "remainder"]
  }
  
  df_plot <- data.frame(Data = df$Data, Realizado = df[[coluna]], Tendencia = as.numeric(tendencia), Desvio = as.numeric(desvio))
  
  g1 <- ggplot(df_plot, aes(x = Data)) +
    geom_line(aes(y = Realizado, color = "Realizado"), alpha = 0.5, linewidth = 0.8) +
    geom_line(aes(y = Tendencia, color = "Tendência (STL)"), linewidth = 1.2) +
    scale_color_manual(values = c("Realizado" = "#7f7f7f", "Tendência (STL)" = "#d62728")) +
    scale_y_continuous(labels = scales::number_format(accuracy = 0.1)) + 
    labs(title = paste(titulo, "- Nível vs Tendência"), x = "", y = "US$ Bilhões FOB", color = "") +
    theme_minimal(base_size = 14) + theme(legend.position = "bottom")
  
  label_y_desvio <- if(em_log) "Desvio (%)" else "Desvio Absoluto (US$ Bilhões)"
  
  g2 <- ggplot(df_plot, aes(x = Data, y = Desvio)) +
    geom_hline(yintercept = 0, color = "black", linetype = "dashed") +
    geom_line(color = "#332288", linewidth = 0.8) +
    scale_y_continuous(labels = scales::number_format(accuracy = 0.1)) + 
    labs(title = paste(titulo, "- Desvios Livres de Tendência e Sazonalidade"), x = "", y = label_y_desvio) +
    theme_minimal(base_size = 14)
  
  ggsave(file.path(pasta_saida, paste0(arquivo_saida, "_Tendencia.png")), plot = g1, width = 12, height = 6)
  ggsave(file.path(pasta_saida, paste0(arquivo_saida, "_Desvios.png")), plot = g2, width = 12, height = 6)
}

gerar_grafico_stl(df_macro, "EXP", em_log = TRUE, "Exportações", "Graf_STL_EXP")
gerar_grafico_stl(df_macro, "IMP", em_log = TRUE, "Importações", "Graf_STL_IMP")
gerar_grafico_stl(df_macro, "SALDO", em_log = FALSE, "Saldo Comercial", "Graf_STL_SALDO")

# B. GRÁFICOS DE ÁREA EMPILHADA - SETORIAL (NCM2)
dicionario_ncm <- c(
  "Capítulo 02" = "Carnes",
  "Capítulo 12" = "Sementes e Grãos",
  "Capítulo 26" = "Minérios",
  "Capítulo 27" = "Combustíveis Minerais",
  "Capítulo 29" = "Prod. Químicos Orgânicos",
  "Capítulo 31" = "Adubos (Fertilizantes)",
  "Capítulo 84" = "Aparelhos Mecânicos",
  "Capítulo 85" = "Aparelhos Elétricos e Eletrônicos",
  "Capítulo 87" = "Veículos Automóveis"
)

gerar_grafico_composicao_topN <- function(df_wide, titulo, arquivo_saida, top_n = 6) {
  if(is.null(df_wide)) return()
  
  df_long <- df_wide %>% pivot_longer(-Data, names_to = "Categoria", values_to = "Valor") %>%
    mutate(Categoria = str_replace_all(Categoria, "VL_FOB_NCM_", "Capítulo "))
  
  top_categorias <- df_long %>% group_by(Categoria) %>%
    summarise(Total = sum(Valor, na.rm = TRUE), .groups = "drop") %>%
    slice_max(Total, n = top_n, with_ties = FALSE) %>% pull(Categoria) # maiores capítulos pelo valor acumulado
  
  df_long_agrupado <- df_long %>%
    mutate(Categoria = ifelse(Categoria %in% top_categorias, Categoria, "Outros")) %>%
    group_by(Data, Categoria) %>%
    summarise(Valor = sum(Valor, na.rm = TRUE), .groups = "drop") %>%
    mutate(Categoria = recode(Categoria, !!!dicionario_ncm))
  
  top_categorias_traduzidas <- recode(top_categorias, !!!dicionario_ncm)
  df_long_agrupado$Categoria <- factor(df_long_agrupado$Categoria, levels = c("Outros", sort(top_categorias_traduzidas)))
  
  cores_grafico <- setNames(paleta_formal[1:(length(top_categorias_traduzidas) + 1)], c("Outros", sort(top_categorias_traduzidas)))
  
  g <- ggplot(df_long_agrupado, aes(x = Data, y = Valor, fill = Categoria)) +
    geom_area(position = "fill", alpha = 0.9) +
    scale_fill_manual(values = cores_grafico) + 
    scale_y_continuous(labels = scales::percent_format(accuracy = 1)) + 
    labs(title = paste("Composição Relativa -", titulo), x = "", y = "Participação (%)", fill = "") +
    theme_minimal(base_size = 14) +
    theme(legend.position = "right", panel.grid.major.x = element_blank(), panel.grid.minor = element_blank())
  
  ggsave(file.path(pasta_saida, paste0(arquivo_saida, ".png")), plot = g, width = 12, height = 6)
}

gerar_grafico_composicao_topN(exp_ncm2, "Exportações (Principais Capítulos)", "Graf_Composicao_NCM2_EXP_Top6")
gerar_grafico_composicao_topN(imp_ncm2, "Importações (Principais Capítulos)", "Graf_Composicao_NCM2_IMP_Top6")

# C. GRÁFICOS DE ÁREA EMPILHADA - MACRO-REGIONAL
gerar_grafico_regioes <- function(df_wide_reg, titulo, arquivo_saida) {
  if(is.null(df_wide_reg)) return()
  
  df_long <- df_wide_reg %>% pivot_longer(-Data, names_to = "Categoria", values_to = "Valor") %>%
    mutate(Regiao = str_replace(Categoria, "^.*?\\d+_", "")) %>%
    mutate(Regiao = case_when(
      str_detect(Regiao, "(?i)Am_Latina|Am Latina") ~ "América Latina",
      str_detect(Regiao, "(?i)Am_Norte|Am Norte") ~ "América do Norte",
      str_detect(Regiao, "(?i)Resto_Mundo|Resto Mundo") ~ "Resto do Mundo",
      str_detect(Regiao, "(?i)Asia|Ásia") ~ "Ásia",
      str_detect(Regiao, "(?i)Europa") ~ "Europa",
      TRUE ~ str_to_title(str_replace_all(Regiao, "_", " "))
    )) %>%
    group_by(Data, Regiao) %>%
    summarise(Valor = sum(Valor, na.rm = TRUE), .groups = "drop")
  
  regioes_unicas <- sort(unique(df_long$Regiao))
  regioes_sem_resto <- regioes_unicas[regioes_unicas != "Resto do Mundo"]
  niveis_ordenados <- c("Resto do Mundo", regioes_sem_resto)
  
  df_long$Regiao <- factor(df_long$Regiao, levels = niveis_ordenados)
  cores_regioes <- setNames(paleta_formal[1:length(niveis_ordenados)], niveis_ordenados)
  
  g <- ggplot(df_long, aes(x = Data, y = Valor, fill = Regiao)) +
    geom_area(position = "fill", alpha = 0.9) +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
    scale_fill_manual(values = cores_regioes) + 
    labs(title = paste("Composição Relativa Geográfica -", titulo), x = "", y = "Participação (%)", fill = "Região") +
    theme_minimal(base_size = 14) +
    theme(legend.position = "right", panel.grid.major.x = element_blank(), panel.grid.minor = element_blank())
  
  ggsave(file.path(pasta_saida, paste0(arquivo_saida, ".png")), plot = g, width = 12, height = 6)
}

gerar_grafico_regioes(exp_ncm1_reg, "Exportações por Destino", "Graf_Composicao_MacroRegioes_EXP")
gerar_grafico_regioes(imp_ncm1_reg, "Importações por Origem", "Graf_Composicao_MacroRegioes_IMP")

cat("\n Análise descritiva finalizada.\n")