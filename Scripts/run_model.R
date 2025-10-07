#' @title Dissertação do Mestrado - Convergência de Renda 
#' @author Luiz Paulo Tavares 

# Configurações do usuário \* ==================================================

base::rm(list = ls())
grDevices::graphics.off()

setwd("~/Github/Projetos/Studies/Mestrado/Dissertação/DB")
PATH_FUN = "~/Github/Projetos/Studies/Mestrado/Dissertação/Scripts/functions"

# Dependências \* --------------------------------------------------------------

pacman::p_load(tidyverse, 
               DataExplorer,
               RColorBrewer,
               ggspatial,
               patchwork,
               viridis, 
               purrr,
               geobr, 
               grid, 
               sf, stringi)

# FUNCTIONS \* -> Chamando Funções =============================================


purrr::walk(base::list.files(PATH_FUN, pattern = "\\.R$", full.names = TRUE), source)


# Importando bases de dados ====================================================
# Estruturando o Banco de Dados \* 


get_data_import(path_geo = "mesos_goianas.xlsx",
                path_vars = "db_vars.xlsx",
                path_control = "IFGF.xlsx",
                path_deflator_br = "deflator.xls", 
                path_deflator_go = "deflator_go.xlsx")


db_painel_balanceado = get_painel_per_capita(db = db_vars) 
db_painel_balanceado_geo = get_painel_geo(db_painel = db_painel_balanceado, db_geo = db_geo)

# Deflacionando \* -> Painel Balanceado deflacionado \* 
# deflator = get_deflator_br(db = db_deflator_br, base = 2010)

db_model = get_deflacionando(db_deflator = db_deflator_go, painel = db_painel_balanceado_geo)
