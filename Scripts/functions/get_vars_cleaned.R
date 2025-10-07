#' @title Limpando e organizando a base de dados de variáveis  - retornar painel balamceado
#' @author Luiz Paulo Tavares Gonçalves

get_vars_cleaned <- function(db){
  
  data_cleaned = db %>% 
                 dplyr::filter(ano >= 2011 & ano <= 2019) %>% 
                 dplyr::mutate(capital = as.numeric(ifelse(energia_eletrica_no_setor_industrial_consumo_mwh %in% c("-", "..."), NA, energia_eletrica_no_setor_industrial_consumo_mwh)),
                               pop_total = as.numeric(populacao_projecao_total_habitantes), 
                               capital_humano = as.numeric(total_de_trabalhadores_com_curso_superior_completo_numero), 
                               y = as.numeric(produto_interno_bruto_per_capita_r), 
                               L = as.numeric(empregos_total_numero)) %>% 
                dplyr::filter(!is.na(capital) & capital != 0) %>% 
                dplyr::select(ano, localidade, 
                              y, capital, L, capital_humano, pop_total)
  
  
 # Verificação de quantos municípios tem em cada ano \* 

  n = data_cleaned %>%
      dplyr::distinct(localidade, ano) %>%
      dplyr::count(ano, name = "n")
  
  cat("Há o seguinte número de Municípios para cada ano:\n")
  print(n)

  # Verificar os municípios que aparecem em TODOS os anos \* 
  
  n_anos = unique(data_cleaned$ano)
  
  localidades_completas <- data_cleaned %>%
                           dplyr::distinct(localidade, ano) %>%
                           dplyr::count(localidade) %>%
                           dplyr::filter(n == length(n_anos)) %>%   
                           dplyr::pull(localidade)
  
  # Filtra para obter o painel balanceado \* 
  
  painel_balanceado <- data_cleaned %>%
                       dplyr::filter(localidade %in% localidades_completas)
  
  
  # Verificar o balanceamento \* 
  
  n = painel_balanceado %>%
      dplyr::distinct(localidade, ano) %>%
      dplyr::count(ano, name = "n")
  
  
  cat("\n")
  cat("\n")
  cat("----- BALANCEANDO -----")
  cat("\n")
  cat("\n")
  
  
  cat("Há o seguinte número de Municípios para cada ano após o balanceamento:\n")
  print(n)
  
  if(length(unique(n$n)) != 1){
    stop("ERRO: O PAINEL ESTÁ DESBALANCEADO")
  }
  
  
  return(painel_balanceado)
  
}
