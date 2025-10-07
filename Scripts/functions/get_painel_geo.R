#' @title Adicionando a segmentação por mesorregiões 
#' @author Luiz Paulo Tavares Gonçalves


get_painel_geo <- function(db_geo, db_painel){
  
  
  geo_cleaned = db_geo %>% 
                dplyr::mutate(localidade = stri_trans_general(localidade, "Latin-ASCII"),
                              localidade = tolower(trimws(localidade)), 
                              localidade = gsub("-", " ", localidade)) %>% 
                dplyr::rename(local = localidade)
  
  
  painel_cleaned = db_painel %>% 
                   dplyr::mutate(local = stri_trans_general(localidade, "Latin-ASCII"),
                                 local = tolower(trimws(local))) 
            
  
  # Guardando o número de observações do painel para validação 
  
  n_length = length(painel_cleaned$localidade)
  
  
  # Join -> Painel com geolocalização das mesorregiões 
  
  painel_balanceado_geo = base::merge(painel_cleaned, 
                                      geo_cleaned, by = "local") %>% dplyr::select(-local)
  
  
  # plot_intro(painel_balanceado_geo)
  # Verificando o painel balanceado 
  
  
  if(length(painel_balanceado_geo$localidade) != n_length){
    
    stop("ERRO: painel desbalanceado")
    
  }
  
  
  return(painel_balanceado_geo)
  
    
}



