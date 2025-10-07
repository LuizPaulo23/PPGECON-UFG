#' @title Calculando o Deflator do PIB - Deflator nacional \*   
#' @author Luiz Paulo Tavares Gonçalves


get_deflator_br = function(db = db_deflator, base){
  
  deflator = db %>% 
             dplyr::filter(time >= base) %>% 
             dplyr::mutate(index_price = cumprod(1 + def / 100),
                    deflator = index_price / index_price[1]) %>% 
             dplyr::rename(ano = time)
  
  
  return(deflator)
  
}
