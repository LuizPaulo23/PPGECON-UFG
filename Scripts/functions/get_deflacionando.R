#' @title Deflacionando a variável Dependente 
#' @author Luiz Paulo Tavares Gonçalves


get_deflacionando <- function(db_deflator, painel){
 
  painel_deflacionado = painel %>% 
                        dplyr::left_join(db_deflator %>% select(ano, deflator_go), by = "ano") %>%
                        dplyr::mutate(y_real = y/ (deflator_go/100), 
                                      dif_inflacionaria = (y_real - y))
  
  return(painel_deflacionado)
  
  
}
