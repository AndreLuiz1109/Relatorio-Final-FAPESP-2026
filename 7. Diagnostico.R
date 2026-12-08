# ==============================================================================
# SCRIPT DE DIAGNÓSTICO
# Lista séries reconciliadas com valor absoluto acima de US$ 50 bi em algum mês (detecção de explosões)
# ==============================================================================
library(dplyr)
library(readr)

limite_explosao <- 50 

diagnosticar_pasta <- function(nome_pasta, nome_arquivo_saida) {
  
  cat(sprintf("\nIniciando varredura na pasta: %s...\n", nome_pasta))
  
  caminhos_csv <- list.files(path = nome_pasta, 
                             pattern = "^Reconciliacao_Otima_.*\\.csv$", 
                             full.names = TRUE)
  
  if(length(caminhos_csv) == 0) {
    cat("Nenhum arquivo de reconciliação encontrado na pasta", nome_pasta, "\n")
    return(NULL)
  }
  
  resultados_pasta <- list()
  
  for(caminho in caminhos_csv) {
    df <- read_csv(caminho, show_col_types = FALSE)
    
    df_ncm <- df %>% 
      select(where(is.numeric)) %>% 
      select(-any_of(c("Ano_Treino", "Mes_Treino", "Horizonte", "Total", "...1", "Unnamed: 0")))
    
    if(ncol(df_ncm) > 0) {
      maximos <- sapply(df_ncm, function(col) max(abs(col), na.rm = TRUE))
      outliers <- maximos[maximos > limite_explosao]
      
      if(length(outliers) > 0) {
        temp_df <- data.frame(
          Pasta = nome_pasta,
          Arquivo = basename(caminho),
          Variavel_Culpada = names(outliers),
          Valor_Maximo_Bi_USD = unname(outliers),
          stringsAsFactors = FALSE
        )
        resultados_pasta[[length(resultados_pasta) + 1]] <- temp_df
      }
    }
  }
  
  if(length(resultados_pasta) > 0) {
    tabela_final <- bind_rows(resultados_pasta) %>% arrange(desc(Valor_Maximo_Bi_USD))
    write_csv(tabela_final, nome_arquivo_saida)
    cat("Valores acima de US$ 50 bi encontrados. Salvo como:", nome_arquivo_saida, "\n")
  } else {
    cat("Nenhuma série granular ultrapassou 50 bilhões nesta pasta.\n")
  }
}

diagnosticar_pasta("Resultados", "Diagnostico_Resultados_Sem_Regioes.csv")
diagnosticar_pasta("Resultados_Regioes", "Diagnostico_Resultados_Com_Regioes.csv")