#' @title Importando as bases de Dados 
#' @author Luiz Paulo Tavares Gonçalves

get_data_import <- function(path_geo, path_vars, path_control, path_deflator_br, path_deflator_go) {

  
  # Importando db_geo \* 
  
  db_geo = readxl::read_excel(path_geo)
  
  # Importando db_vars \* 
  
  db_vars = readxl::read_excel(path_vars) %>% 
            janitor::clean_names() 
  
  # Importando db_ifgf \* 
  
  db_control = readxl::read_excel(path_control) %>% 
               janitor::clean_names()
  
  # Importando o deflator do PIB \* 
  
  
  db_deflator_br <- readxl::read_excel(path_deflator_br,
                                    skip = 4, n_max = 25) %>% 
                 janitor::clean_names() %>% 
                 dplyr::rename(time = x1, 
                               def = deflator_variacao_anual_percent) %>% 
                 dplyr::filter(time >= 2010 & time <= 2019) %>% 
                 dplyr::select(time, def)
  
  # Para o Estado de Goiás \* 
  
  db_deflator_go <- readxl::read_excel("deflator_go.xlsx") %>% 
                    janitor::clean_names() %>% 
                    dplyr::select(ano, deflator) %>% 
                    dplyr::rename(deflator_go = deflator)
  
  
  # Salva no Global Environment \* 
  
  assign("db_geo", db_geo, envir = .GlobalEnv)
  assign("db_vars", db_vars, envir = .GlobalEnv)
  assign("db_control", db_control, envir = .GlobalEnv)
  assign("db_deflator_br", db_deflator_br, envir = .GlobalEnv)
  assign("db_deflator_go", db_deflator_go, envir = .GlobalEnv)
}





