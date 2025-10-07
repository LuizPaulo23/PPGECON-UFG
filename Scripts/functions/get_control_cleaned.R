#' @title Limpando e organizando a base de dados de variáveis adicionais de controle: Firjan 
#' @author Luiz Paulo Tavares Gonçalves


get_control_cleaned <- function(db){
  
  
  ifgf = db %>% 
         dplyr::filter(uf == "GO") %>%
         tidyr::pivot_longer(cols = ifgf_2013:ifgf_2024, names_to = "time") %>% 
         dplyr::filter(value != "Dados Indisponíveis") %>% 
         dplyr::mutate(value = as.numeric(value), 
                       time = substr(time, 
                                     start = 6, stop = 9), 
                       time = as.double(time)) %>% 
         dplyr::select(time, municipio, value) 
    

  return(ifgf)    
  
  
}