# ==============================================================================
# 15. COMBINAÇÃO DE PREVISÕES: FOCUS + ARQUITETURAS RECONCILIADAS
# ------------------------------------------------------------------------------
#
# Combinação de duas previsões (Bates e Granger, 1969):
#   C_t = (1 - w_t) * Focus_t + w_t * Modelo_t,   w_t = peso do modelo
#
# Métodos de ponderação:
#   M1_MEDIA      : média simples (w = 0,5); não exige estimação
#   M2_BG_EQM     : Bates-Granger sem correlação, w = EQM_F / (EQM_F + EQM_M)
#   M3_BG_OTIMO   : Bates-Granger com correlação,
#                   w = (S_FF - S_FM) / (S_FF + S_MM - 2 S_FM), truncado em [0, 1]
#                   (equivale à regressão de encompassing sem intercepto)
#   M4_REGRESSAO  : regressão de encompassing com intercepto, estimada no passado:
#                   Real - Focus = a + b (Modelo - Focus) + u
#                   C_t = Focus_t + a + b (Modelo_t - Focus_t), b truncado em [0, 1]
#   M5_BG_DESCONTO: Bates-Granger sem correlação com desconto dos erros antigos
#                   (método iii de Bates e Granger), fator FATOR_DESCONTO por ano
#
# Regra de tempo real: a previsão feita em dezembro do Ano_Treino usa apenas
# erros de anos-alvo <= Ano_Treino - 1 do MESMO horizonte. O ano corrente fica
# de fora porque seu valor anual ainda não está publicado em dezembro.
#
# Avaliação:
#   Amostra "Completa"       : todos os anos-alvo (Focus, modelo e média simples)
#   Amostra "Pos_Aquecimento": anos com pelo menos N_MIN erros passados
#                              (todos os métodos, mesma amostra)
#
# Cada indicador (EXP, IMP, SALDO) é combinado separadamente. O saldo é
# combinado diretamente, pois o Focus possui previsão própria para o saldo.
# ==============================================================================

library(dplyr)
library(tidyr)
library(readxl)
library(lubridate)
library(purrr)
library(ggplot2)

# --- CAMINHOS -----------------------------------------------------------------
pasta_raiz            <- "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I"
pasta_dados           <- file.path(pasta_raiz, "Dados")
pasta_forecasts_macro <- file.path(pasta_raiz, "Forecasts 24")

pastas_rec <- list(
  OLS    = file.path(pasta_raiz, "Resultados"),
  SHRINK = file.path(pasta_raiz, "Resultados_Shrinkage"),
  CONJ   = file.path(pasta_raiz, "Resultados_Shrinkage_Conjunto")
)

pasta_saida <- file.path(pasta_raiz, "Resultados_Combinacao")
if (!dir.exists(pasta_saida)) dir.create(pasta_saida, recursive = TRUE)

# --- PARÂMETROS ---------------------------------------------------------------
# Modelos combinados com o Focus
MODELOS_COMB <- c("Base_VECM",
                  "NCM1_VECM_OLS",    "NCM2_VECM_OLS",
                  "NCM1_VECM_SHRINK", "NCM2_VECM_SHRINK",
                  "NCM1_VECM_CONJ",   "NCM2_VECM_CONJ")

MODELO_PRINCIPAL <- "NCM2_VECM_SHRINK"   # usado no gráfico de pesos e no resumo
ESPECIFICACOES   <- c("AR12", "AUTOMETRICS")
N_MIN            <- 6                    # erros passados mínimos para estimar pesos
FATOR_DESCONTO   <- 0.85                 # M5: peso do erro de k anos atrás = 0,85^k

METODOS <- c("M1_MEDIA", "M2_BG_EQM", "M3_BG_OTIMO", "M4_REGRESSAO", "M5_BG_DESCONTO")
INDICADORES <- c("EXP", "IMP", "SALDO")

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
# 2. PREVISÃO BASE DO VECM 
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

# Carrega apenas as previsões Base que aparecem em MODELOS_COMB
ancoras_base <- sub("^Base_", "", grep("^Base_", MODELOS_COMB, value = TRUE))
bases <- if (length(ancoras_base) == 0) NULL else
  imap(arquivos_base[ancoras_base], function(arqs, ancora) {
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

sufixo_ancora <- c(VAR = "", VECM = "_VECM", STAMP = "_STAMP")

catalogo <- bind_rows(
  expand.grid(metodo = c("OLS", "SHRINK"), ancora = c("VAR", "VECM", "STAMP"), nivel = c("NCM1", "NCM2"),
              stringsAsFactors = FALSE),
  expand.grid(metodo = "CONJ", ancora = c("VECM", "STAMP"), nivel = c("NCM1", "NCM2"),
              stringsAsFactors = FALSE)
) %>%
  mutate(nome = paste0(nivel, "_", ancora, "_", metodo)) %>%
  filter(nome %in% MODELOS_COMB)

nao_encontrados <- setdiff(MODELOS_COMB, c(catalogo$nome, paste0("Base_", ancoras_base)))
if (length(nao_encontrados) > 0) stop("Modelos fora do catálogo: ", paste(nao_encontrados, collapse = ", "))

carregar_modelo <- function(linha, spec) {
  arq <- function(fluxo) file.path(pastas_rec[[linha$metodo]],
                                   paste0("Reconciliacao_Otima_", linha$nivel, "_", spec, "_", fluxo,
                                          sufixo_ancora[[linha$ancora]], ".csv"))
  agregar_modelo(arq("EXP"), paste0(linha$nome, "_EXP")) %>%
    inner_join(agregar_modelo(arq("IMP"), paste0(linha$nome, "_IMP")), by = chaves) %>%
    mutate(!!paste0(linha$nome, "_SALDO") := .data[[paste0(linha$nome, "_EXP")]] - .data[[paste0(linha$nome, "_IMP")]])
}

# ==============================================================================
# 4. PESOS EM TEMPO REAL
# ==============================================================================
# dh: dados de um único horizonte, com colunas Ano_Treino, Ano_Alvo, y, fF, fM.
# Para cada linha, os pesos usam apenas linhas com Ano_Alvo <= Ano_Treino - 1.
pesos_tempo_real <- function(dh) {
  dh <- dh %>% arrange(Ano_Alvo)
  saida <- vector("list", nrow(dh))

  for (i in seq_len(nrow(dh))) {
    passado <- dh %>% filter(Ano_Alvo <= dh$Ano_Treino[i] - 1)
    n <- nrow(passado)
    w <- c(M1_MEDIA = 0.5, M2_BG_EQM = NA, M3_BG_OTIMO = NA, M4_REGRESSAO = NA, M5_BG_DESCONTO = NA)
    a <- NA_real_

    if (n >= N_MIN) {
      eF <- passado$y - passado$fF
      eM <- passado$y - passado$fM

      # M2: Bates-Granger sem correlação (inverso do EQM)
      w["M2_BG_EQM"] <- mean(eF^2) / (mean(eF^2) + mean(eM^2))

      # M3: Bates-Granger com correlação; momentos de segunda ordem dos erros
      sFF <- mean(eF^2); sMM <- mean(eM^2); sFM <- mean(eF * eM)
      den <- sFF + sMM - 2 * sFM
      w["M3_BG_OTIMO"] <- if (den > 0) min(max((sFF - sFM) / den, 0), 1) else 0.5

      # M4: regressão de encompassing com intercepto (mesma especificação do script 3)
      dif <- passado$fM - passado$fF
      if (var(dif) > 0) {
        coef_reg <- coef(lm(eF ~ dif))
        a <- unname(coef_reg[1])
        w["M4_REGRESSAO"] <- min(max(unname(coef_reg[2]), 0), 1)
      }

      # M5: Bates-Granger com desconto dos erros mais antigos
      idade <- max(passado$Ano_Alvo) - passado$Ano_Alvo
      pd <- FATOR_DESCONTO^idade
      sF <- sum(pd * eF^2); sM <- sum(pd * eM^2)
      w["M5_BG_DESCONTO"] <- sF / (sF + sM)
    }

    saida[[i]] <- data.frame(Ano_Treino = dh$Ano_Treino[i], Ano_Alvo = dh$Ano_Alvo[i],
                             N_Passado = n, Metodo = names(w), Peso_Modelo = unname(w),
                             Intercepto = ifelse(names(w) == "M4_REGRESSAO", a, NA_real_))
  }
  bind_rows(saida)
}

combinar <- function(fF, fM, peso, intercepto, metodo) {
  ifelse(metodo == "M4_REGRESSAO",
         fF + intercepto + peso * (fM - fF),
         (1 - peso) * fF + peso * fM)
}

# ==============================================================================
# 5. TESTE DE DIEBOLD-MARIANO 
# ==============================================================================
dm_manual <- function(e1, e2, horizonte_anos) {
  d <- e1^2 - e2^2
  d <- d[is.finite(d)]
  n <- length(d)
  if (n < 3) return(data.frame(DM = NA_real_, p_valor = NA_real_, n = n))
  # Variância de longo prazo com h - 1 defasagens (pesos de Bartlett)
  lag_max <- max(horizonte_anos - 1, 0)
  d_c <- d - mean(d)
  var_lp <- sum(d_c^2) / n
  if (lag_max > 0) {
    for (lag in 1:lag_max) {
      gamma_lag <- sum(d_c[(lag + 1):n] * d_c[1:(n - lag)]) / n
      var_lp <- var_lp + 2 * (1 - lag / (lag_max + 1)) * gamma_lag
    }
  }
  if (!is.finite(var_lp) || var_lp <= 0) return(data.frame(DM = NA_real_, p_valor = NA_real_, n = n))
  stat_normal <- mean(d) / sqrt(var_lp / n)
  h <- horizonte_anos
  stat_hln <- stat_normal * sqrt((n + 1 - 2 * h + (h / n) * (h - 1)) / n)
  data.frame(DM = stat_hln, p_valor = 2 * pt(-abs(stat_hln), df = n - 1), n = n)
}

# ==============================================================================
# 6. GRÁFICO DOS PESOS
# ==============================================================================
rotulos_metodos <- c(M2_BG_EQM = "Bates-Granger (inverso do EQM)",
                     M3_BG_OTIMO = "Bates-Granger (com correlação)",
                     M4_REGRESSAO = "Regressão de encompassing",
                     M5_BG_DESCONTO = "Bates-Granger (com desconto)")

plotar_pesos <- function(pesos, spec, modelo) {
  df_plot <- pesos %>%
    filter(Especificacao == spec, Modelo == modelo, Metodo != "M1_MEDIA", !is.na(Peso_Modelo)) %>%
    mutate(Metodo = factor(rotulos_metodos[Metodo], levels = rotulos_metodos),
           Indicador = factor(recode(Indicador, EXP = "Exportações", IMP = "Importações", SALDO = "Saldo Comercial"),
                              levels = c("Exportações", "Importações", "Saldo Comercial")))
  if (nrow(df_plot) == 0) return(invisible(NULL))

  g <- ggplot(df_plot, aes(x = Ano_Alvo, y = Peso_Modelo, color = Metodo)) +
    geom_hline(yintercept = 0.5, linetype = "dotted", color = "grey50") +
    geom_line(linewidth = 1.1) + geom_point(size = 2) +
    facet_grid(Horizonte ~ Indicador) +
    scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25)) +
    scale_color_manual(values = c("#1f77b4", "#d62728", "#2ca02c", "#ff7f0e")) +
    labs(title = paste0("Peso do modelo na combinação com o Focus: ", modelo),
         subtitle = paste0("Pesos estimados em tempo real | Nós: ", spec,
                           " | Linha pontilhada: média simples"),
         x = "Ano Alvo da Previsão", y = "Peso do modelo", color = NULL) +
    theme_minimal(base_size = 14) +
    theme(plot.title = element_text(face = "bold", size = 16, hjust = 0),
          plot.subtitle = element_text(size = 13, hjust = 0, color = "grey30", margin = margin(b = 15)),
          strip.text = element_text(face = "bold", size = 13),
          strip.background = element_blank(),
          axis.text.x = element_text(angle = 45, hjust = 1),
          legend.position = "bottom",
          panel.grid.minor = element_blank(),
          panel.grid.major = element_line(color = "grey90"))

  ggsave(file.path(pasta_saida, paste0("Graf_Pesos_Combinacao_", modelo, "_", spec, ".png")),
         plot = g, width = 14, height = 8, dpi = 300, bg = "white")
}

# ==============================================================================
# 7. EXECUÇÃO
# ==============================================================================
todas_metricas <- list(); todos_dm <- list(); todos_pesos <- list(); todas_prev <- list()

for (spec in ESPECIFICACOES) {
  cat("\n[Combinações:", spec, "]\n")

  rec <- lapply(seq_len(nrow(catalogo)), function(i) carregar_modelo(catalogo[i, ], spec)) %>%
    reduce(inner_join, by = chaves)

  df <- focus_anual %>%
    inner_join(real_anual, by = "Ano_Alvo") %>%
    inner_join(rec, by = chaves)
  if (!is.null(bases)) df <- df %>% inner_join(bases, by = chaves)
  df <- df %>% drop_na() %>% arrange(Horizonte, Ano_Alvo)

  # Conferência com a tabela de RMSE do artigo (Autometrics, MQO)
  if (spec == "AUTOMETRICS" && "NCM2_VECM_OLS_EXP" %in% names(df)) {
    chk <- df %>% filter(Horizonte == "1 Ano")
    cat(sprintf("  Conferência RMSE NCM2-VECM-OLS EXP h1: %.2f (artigo: 29,56)\n",
                sqrt(mean((chk$NCM2_VECM_OLS_EXP - chk$Real_EXP)^2))))
    cat(sprintf("  Conferência RMSE Focus EXP h1:          %.2f (artigo: 27,54)\n",
                sqrt(mean((chk$Focus_EXP - chk$Real_EXP)^2))))
  }

  for (h in c("1 Ano", "2 Anos")) {
    h_anos <- ifelse(h == "1 Ano", 1, 2)

    for (ind in INDICADORES) {
      for (modelo in MODELOS_COMB) {
        dh <- df %>% filter(Horizonte == h) %>%
          transmute(Ano_Treino, Ano_Alvo,
                    y  = .data[[paste0("Real_", ind)]],
                    fF = .data[[paste0("Focus_", ind)]],
                    fM = .data[[paste0(modelo, "_", ind)]])

        pesos <- pesos_tempo_real(dh)
        prev <- pesos %>%
          inner_join(dh, by = c("Ano_Treino", "Ano_Alvo")) %>%
          mutate(Previsao = combinar(fF, fM, Peso_Modelo, Intercepto, Metodo))

        todos_pesos[[length(todos_pesos) + 1]] <- pesos %>%
          mutate(Especificacao = spec, Horizonte = h, Indicador = ind, Modelo = modelo)
        todas_prev[[length(todas_prev) + 1]] <- prev %>%
          mutate(Especificacao = spec, Horizonte = h, Indicador = ind, Modelo = modelo)

        # Formato largo: uma coluna de previsão por método
        largo <- prev %>% select(Ano_Alvo, N_Passado, y, fF, fM, Metodo, Previsao) %>%
          pivot_wider(names_from = Metodo, values_from = Previsao) %>%
          arrange(Ano_Alvo)

        amostras <- list(
          Completa        = list(linhas = rep(TRUE, nrow(largo)), metodos = "M1_MEDIA"),
          Pos_Aquecimento = list(linhas = largo$N_Passado >= N_MIN, metodos = METODOS)
        )

        for (nome_am in names(amostras)) {
          am <- largo[amostras[[nome_am]]$linhas, ]
          if (nrow(am) < 3) next
          e_F <- am$y - am$fF
          e_M <- am$y - am$fM
          rmse_F <- sqrt(mean(e_F^2)); mae_F <- mean(abs(e_F))

          prevs <- c(list(Focus = am$fF, Modelo = am$fM),
                     setNames(lapply(amostras[[nome_am]]$metodos, function(m) am[[m]]),
                              amostras[[nome_am]]$metodos))

          for (p in names(prevs)) {
            e <- am$y - prevs[[p]]
            todas_metricas[[length(todas_metricas) + 1]] <- data.frame(
              Especificacao = spec, Amostra = nome_am, Horizonte = h, Indicador = ind,
              Modelo = modelo, Previsao = p, T = length(e),
              Ano_Ini = min(am$Ano_Alvo), Ano_Fim = max(am$Ano_Alvo),
              RMSE = sqrt(mean(e^2)), MAE = mean(abs(e)),
              RMSE_rel_Focus = sqrt(mean(e^2)) / rmse_F, MAE_rel_Focus = mean(abs(e)) / mae_F)

            if (p %in% METODOS) {
              todos_dm[[length(todos_dm) + 1]] <- bind_rows(
                cbind(Contra = "Focus",  dm_manual(e, e_F, h_anos)),
                cbind(Contra = "Modelo", dm_manual(e, e_M, h_anos))
              ) %>% mutate(Especificacao = spec, Amostra = nome_am, Horizonte = h,
                           Indicador = ind, Modelo = modelo, Metodo = p, .before = 1)
            }
          }
        }
      }
    }
  }
}

tabela_metricas <- bind_rows(todas_metricas)
tabela_dm       <- bind_rows(todos_dm)
tabela_pesos    <- bind_rows(todos_pesos)
tabela_prev     <- bind_rows(todas_prev)

write.csv(tabela_metricas, file.path(pasta_saida, "Combinacao_Metricas.csv"), row.names = FALSE)
write.csv(tabela_dm,       file.path(pasta_saida, "Combinacao_DM.csv"), row.names = FALSE)
write.csv(tabela_pesos,    file.path(pasta_saida, "Combinacao_Pesos.csv"), row.names = FALSE)
write.csv(tabela_prev %>% select(Especificacao, Horizonte, Indicador, Modelo, Metodo, Ano_Treino, Ano_Alvo,
                                 N_Passado, Peso_Modelo, Intercepto, Real = y, Focus = fF,
                                 Previsao_Modelo = fM, Previsao_Combinada = Previsao),
          file.path(pasta_saida, "Combinacao_Previsoes.csv"), row.names = FALSE)

for (spec in ESPECIFICACOES) plotar_pesos(tabela_pesos, spec, MODELO_PRINCIPAL)

# ==============================================================================
# 8. RESUMO NO CONSOLE (MODELO PRINCIPAL, AUTOMETRICS)
# ==============================================================================
resumo <- tabela_metricas %>%
  filter(Especificacao == "AUTOMETRICS", Modelo == MODELO_PRINCIPAL) %>%
  select(Amostra, Horizonte, Indicador, Previsao, T, RMSE) %>%
  mutate(RMSE = round(RMSE, 2)) %>%
  pivot_wider(names_from = Previsao, values_from = RMSE) %>%
  arrange(Amostra, Indicador, Horizonte)

cat("\n=== RMSE das combinações com", MODELO_PRINCIPAL, "(Autometrics) ===\n")
print(as.data.frame(resumo))
cat("\n-> Resultados exportados em:", pasta_saida, "\n")
