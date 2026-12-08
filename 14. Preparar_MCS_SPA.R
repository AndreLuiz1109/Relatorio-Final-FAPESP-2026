# ==============================================================================
# 14. PREPARAÇÃO DAS MATRIZES DE PERDAS PARA MCS E SPA (OxMetrics)
# ------------------------------------------------------------------------------
# Script: reconstrói, a partir dos arquivos já gerados pelos
# scripts 2, 5, 8, 10 e 12, as previsões anuais (h = 1 e 2 anos), o Focus e o
# realizado, e exporta uma matriz de perdas T x K por bloco:
#
#   Especificação dos nós : AR12 | AUTOMETRICS   (blocos separados)
#   Grupo de modelos      : A (16 modelos) | B (24 modelos)
#   Indicador             : EXP | IMP | SALDO
#   Horizonte             : 1 | 2 anos
#   Perda                 : SQ (quadrática) | ABS (absoluta)
#
# Em todas as matrizes, a COLUNA 1 É O FOCUS (benchmark do SPA).
# Formato .mat do Ox: primeira linha "linhas colunas", depois os dados.
#
# Grupo A: Focus + Base (VAR, VECM, STAMP) + NCM1/NCM2 x {VAR, VECM, STAMP}
#          reconciliados por MQO e por MinT-shrinkage separado.
# Grupo B: Grupo A + MinT-shrinkage conjunto (NCM1/NCM2 x {VECM, STAMP})
#          + NCM1/NCM2 regionais com âncora VECM (MQO e shrinkage).
# ==============================================================================

library(dplyr)
library(tidyr)
library(readxl)
library(lubridate)
library(purrr)

# --- CAMINHOS -----------------------------------------------------------------
pasta_raiz            <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I"
pasta_dados           <- file.path(pasta_raiz, "Dados")
pasta_forecasts_macro <- file.path(pasta_raiz, "Forecasts 24")

pastas_rec <- list(
  OLS        = file.path(pasta_raiz, "Resultados"),
  SHRINK     = file.path(pasta_raiz, "Resultados_Shrinkage"),
  CONJ       = file.path(pasta_raiz, "Resultados_Shrinkage_Conjunto"),
  REG_OLS    = file.path(pasta_raiz, "Resultados_Regioes"),
  REG_SHRINK = file.path(pasta_raiz, "Resultados_Shrinkage_Regioes")
)

pasta_saida <- file.path(pasta_raiz, "Resultados_MCS_SPA")
if (!dir.exists(pasta_saida)) dir.create(pasta_saida, recursive = TRUE)

# ==============================================================================
# 1. FOCUS E REALIZADO
# ==============================================================================
processar_focus_anual <- function(caminho_excel, nome_var) {
  read_excel(caminho_excel) %>%
    mutate(reference_date = as.numeric(reference_date), Data_Pub = as.Date(date),
           Ano_Pub = year(Data_Pub), Mes_Pub = month(Data_Pub)) %>%
    filter(Mes_Pub == 12) %>%
    mutate(H_Anos = reference_date - Ano_Pub) %>%
    filter(H_Anos %in% c(1, 2)) %>%
    mutate(Horizonte = ifelse(H_Anos == 1, "1 Ano", "2 Anos")) %>%
    group_by(Ano_Pub, reference_date, Horizonte) %>%
    slice_max(order_by = Data_Pub, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    select(Ano_Treino = Ano_Pub, Ano_Alvo = reference_date, Horizonte, !!nome_var := median)
}

chaves <- c("Ano_Treino", "Ano_Alvo", "Horizonte")

focus_anual <- processar_focus_anual(file.path(pasta_dados, "Focus", "exp-focus.xlsx"), "Focus_EXP") %>%
  inner_join(processar_focus_anual(file.path(pasta_dados, "Focus", "imp-focus.xlsx"), "Focus_IMP"), by = chaves) %>%
  inner_join(processar_focus_anual(file.path(pasta_dados, "Focus", "saldo_focus.xlsx"), "Focus_SALDO"), by = chaves)

real_exp <- as.data.frame(read_excel(file.path(pasta_dados, "Exportação", "Agregado_EXP.xlsx"), sheet = "3 Digito(s)")) %>%
  group_by(Ano_Alvo = CO_ANO) %>% summarise(Real_EXP = sum(VL_FOB, na.rm = TRUE), .groups = "drop")
real_imp <- as.data.frame(read_excel(file.path(pasta_dados, "Importação", "Agregado_IMP.xlsx"), sheet = "3 Digito(s)")) %>%
  group_by(Ano_Alvo = CO_ANO) %>% summarise(Real_IMP = sum(VL_FOB, na.rm = TRUE), .groups = "drop")
real_anual <- real_exp %>% inner_join(real_imp, by = "Ano_Alvo") %>%
  mutate(Real_SALDO = Real_EXP - Real_IMP) %>% filter(Ano_Alvo <= 2025)

# ==============================================================================
# 2. PREVISÕES BASE
# ==============================================================================
df_hist_exp_macro <- as.data.frame(read_excel(file.path(pasta_dados, "Exportação", "Agregado_EXP.xlsx"), sheet = "1 Digito(s)"))
df_hist_imp_macro <- as.data.frame(read_excel(file.path(pasta_dados, "Importação", "Agregado_IMP.xlsx"), sheet = "1 Digito(s)"))

# Âncora: log-nível -> nível, com teto de 1,6 x a média dos últimos 12 meses observados
formatar_ancora_var_dinamica <- function(caminho_arquivo, df_historico) {
  df <- read.csv(caminho_arquivo)[, -1]
  colnames(df)[1:2] <- c("Ano_Treino", "Mes_Treino")
  colnames(df)[3:26] <- paste0("h", 1:24)
  df[, 3:26] <- exp(df[, 3:26])
  df_hist <- df_historico %>% group_by(CO_ANO, CO_MES) %>%
    summarise(Total_Macro = sum(VL_FOB, na.rm = TRUE), .groups = "drop") %>%
    mutate(Data = sprintf("%04d-%02d", CO_ANO, CO_MES))
  for (i in 1:nrow(df)) {
    data_str <- sprintf("%04d-%02d", df$Ano_Treino[i], df$Mes_Treino[i])
    idx_atual <- max(which(df_hist$Data <= data_str))
    lim <- if (is.infinite(idx_atual) || length(idx_atual) == 0) 45 else
      mean(df_hist$Total_Macro[max(1, idx_atual - 11):idx_atual], na.rm = TRUE) * 1.60
    v <- as.numeric(df[i, 3:26]); v[v > lim | is.infinite(v)] <- lim; df[i, 3:26] <- as.list(v)
  }
  df
}

preparar_base_anual <- function(caminho_csv, nome_var, hist) {
  df <- formatar_ancora_var_dinamica(caminho_csv, hist)
  h1 <- df %>% rowwise() %>% mutate(!!nome_var := sum(c_across(3:14))) %>% ungroup() %>%
    select(Ano_Treino, Mes_Treino, !!nome_var) %>% mutate(Ano_Alvo = Ano_Treino + 1, Horizonte = "1 Ano")
  h2 <- df %>% rowwise() %>% mutate(!!nome_var := sum(c_across(15:26))) %>% ungroup() %>%
    select(Ano_Treino, Mes_Treino, !!nome_var) %>% mutate(Ano_Alvo = Ano_Treino + 2, Horizonte = "2 Anos")
  bind_rows(h1, h2) %>% filter(Mes_Treino == 12) %>% select(-Mes_Treino)
}

arquivos_base <- list(
  VAR   = c("VAR_NIVEL/TOTAL_VAR_NIVEL_EXP.csv",          "VAR_NIVEL/TOTAL_VAR_NIVEL_IMP.csv"),
  VECM  = c("VECM_TOTAL/TOTAL_VECM_NIVEL_EXP.csv",        "VECM_TOTAL/TOTAL_VECM_NIVEL_IMP.csv"),
  STAMP = c("STATE_SPACE_TOTAL/TOTAL_STAMP_LOG_EXP.csv",  "STATE_SPACE_TOTAL/TOTAL_STAMP_LOG_IMP.csv")
)

bases <- imap(arquivos_base, function(arqs, ancora) {
  nome <- paste0("Base_", ancora)
  preparar_base_anual(file.path(pasta_forecasts_macro, arqs[1]), paste0(nome, "_EXP"), df_hist_exp_macro) %>%
    inner_join(preparar_base_anual(file.path(pasta_forecasts_macro, arqs[2]), paste0(nome, "_IMP"), df_hist_imp_macro), by = chaves) %>%
    mutate(!!paste0(nome, "_SALDO") := .data[[paste0(nome, "_EXP")]] - .data[[paste0(nome, "_IMP")]])
}) %>% reduce(inner_join, by = chaves)

# ==============================================================================
# 3. PREVISÕES RECONCILIADAS
# ==============================================================================
agregar_modelo <- function(caminho, nome) {
  if (!file.exists(caminho)) stop("Arquivo não encontrado: ", caminho)
  read.csv(caminho) %>% filter(Mes_Treino == 12) %>% group_by(Ano_Treino) %>%
    summarise(h1 = sum(Total[Horizonte <= 12]), h2 = sum(Total[Horizonte > 12 & Horizonte <= 24]), .groups = "drop") %>%
    pivot_longer(cols = c(h1, h2), names_to = "H", values_to = nome) %>%
    mutate(Ano_Alvo = ifelse(H == "h1", Ano_Treino + 1, Ano_Treino + 2),
           Horizonte = ifelse(H == "h1", "1 Ano", "2 Anos")) %>% select(-H)
}

# Catálogo de modelos reconciliados (nome, método/pasta, nível, regional, âncora, grupo)
sufixo_ancora <- c(VAR = "", VECM = "_VECM", STAMP = "_STAMP")

catalogo <- bind_rows(
  expand.grid(metodo = c("OLS", "SHRINK"), ancora = c("VAR", "VECM", "STAMP"), nivel = c("NCM1", "NCM2"),
              regional = FALSE, grupo = "A", stringsAsFactors = FALSE),
  expand.grid(metodo = "CONJ", ancora = c("VECM", "STAMP"), nivel = c("NCM1", "NCM2"),
              regional = FALSE, grupo = "B", stringsAsFactors = FALSE),
  expand.grid(metodo = c("OLS", "SHRINK"), ancora = "VECM", nivel = c("NCM1", "NCM2"),
              regional = TRUE, grupo = "B", stringsAsFactors = FALSE)
) %>%
  mutate(nome = paste0(nivel, ifelse(regional, "R", ""), "_", ancora, "_", metodo),
         pasta = ifelse(regional, paste0("REG_", metodo), metodo)) %>%
  arrange(grupo, regional, factor(metodo, levels = c("OLS", "SHRINK", "CONJ")),
          factor(ancora, levels = c("VAR", "VECM", "STAMP")), nivel)

carregar_modelo <- function(linha, spec) {
  infix <- if (linha$regional) "_Regiao_" else "_"
  arq <- function(fluxo) file.path(pastas_rec[[linha$pasta]],
                                   paste0("Reconciliacao_Otima_", linha$nivel, infix, spec, "_", fluxo,
                                          sufixo_ancora[[linha$ancora]], ".csv"))
  agregar_modelo(arq("EXP"), paste0(linha$nome, "_EXP")) %>%
    inner_join(agregar_modelo(arq("IMP"), paste0(linha$nome, "_IMP")), by = chaves) %>%
    mutate(!!paste0(linha$nome, "_SALDO") := .data[[paste0(linha$nome, "_EXP")]] - .data[[paste0(linha$nome, "_IMP")]])
}

# ==============================================================================
# 4. EXPORTAÇÃO
# ==============================================================================
escrever_mat_ox <- function(M, arquivo) {
  con <- file(arquivo, "w")
  writeLines(paste(nrow(M), ncol(M)), con)
  write.table(formatC(M, digits = 12, format = "g"), con, quote = FALSE,
              row.names = FALSE, col.names = FALSE, sep = " ")
  close(con)
}

modelos_A <- c("Focus", "Base_VAR", "Base_VECM", "Base_STAMP", catalogo$nome[catalogo$grupo == "A"])
modelos_B <- c(modelos_A, catalogo$nome[catalogo$grupo == "B"])
stopifnot(length(modelos_A) == 16, length(modelos_B) == 24)

resumo_amostras <- list()

for (spec in c("AR12", "AUTOMETRICS")) {
  cat("\n[Montando bloco", spec, "]\n")

  rec <- lapply(seq_len(nrow(catalogo)), function(i) carregar_modelo(catalogo[i, ], spec)) %>%
    reduce(inner_join, by = chaves)

  # Amostra comum a TODOS os modelos do grupo B: A e B usam exatamente os mesmos anos
  df <- focus_anual %>%
    inner_join(real_anual, by = "Ano_Alvo") %>%
    inner_join(bases, by = chaves) %>%
    inner_join(rec, by = chaves) %>%
    drop_na() %>%
    arrange(Horizonte, Ano_Alvo)

  if (spec == "AUTOMETRICS") {
    chk <- df %>% filter(Horizonte == "1 Ano")
    cat(sprintf("  Conferência RMSE NCM2-VECM-OLS EXP h1: %.2f (monografia: 29,56)\n",
                sqrt(mean((chk$NCM2_VECM_OLS_EXP - chk$Real_EXP)^2))))
    cat(sprintf("  Conferência RMSE Focus EXP h1:          %.2f (monografia: 27,54)\n",
                sqrt(mean((chk$Focus_EXP - chk$Real_EXP)^2))))
  }

  for (h in c("1 Ano", "2 Anos")) {
    dh <- df %>% filter(Horizonte == h)
    h_tag <- ifelse(h == "1 Ano", "1", "2")

    for (ind in c("EXP", "IMP", "SALDO")) {
      for (grupo in c("A", "B")) {
        modelos <- if (grupo == "A") modelos_A else modelos_B
        E <- sapply(modelos, function(m) dh[[paste0(m, "_", ind)]] - dh[[paste0("Real_", ind)]])
        stopifnot(all(is.finite(E)), colnames(E)[1] == "Focus")

        for (perda in c("SQ", "ABS")) {
          L <- if (perda == "SQ") E^2 else abs(E)
          tag <- paste(spec, grupo, ind, paste0("h", h_tag), perda, sep = "_")
          escrever_mat_ox(L, file.path(pasta_saida, paste0("Perdas_", tag, ".mat")))
          writeLines(modelos, file.path(pasta_saida, paste0("Nomes_", tag, ".txt")))
          write.csv(cbind(Ano_Alvo = dh$Ano_Alvo, as.data.frame(L)),
                    file.path(pasta_saida, paste0("Perdas_", tag, ".csv")), row.names = FALSE)
          resumo_amostras[[tag]] <- data.frame(Arquivo = tag, T = nrow(L), K = ncol(L),
                                               Ano_Ini = min(dh$Ano_Alvo), Ano_Fim = max(dh$Ano_Alvo))
        }
      }
    }
  }
}

resumo_amostras <- bind_rows(resumo_amostras)
write.csv(resumo_amostras, file.path(pasta_saida, "Resumo_Amostras.csv"), row.names = FALSE)
print(resumo_amostras %>% distinct(T, K, Ano_Ini, Ano_Fim))