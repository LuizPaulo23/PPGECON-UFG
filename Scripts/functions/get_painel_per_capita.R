#' @title Adicionando aberturas/cálculos necessários 
#' @author Luiz Paulo Tavares Gonçalves

get_painel_per_capita = function(db){
  
  data_cleaned = get_vars_cleaned(db_vars)
  
  data_cleaned_per_capita = data_cleaned %>% 
                            dplyr::mutate(h = (capital_humano/pop_total), 
                                          k = (capital/pop_total), 
                                          l = (L/pop_total))
    
  return(data_cleaned_per_capita)
  
  
}
