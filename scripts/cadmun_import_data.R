#PROJETO ANALISE DADOS DO CENSO
#BASE MICRODADOS 2018/2019
#MARCIO FREIRE - JUNHO-2020

#importação temporária de municipios


#install.packages("readr")
#install.packages("dplyr")
#install.packages("tidyr")
#install.packages("tibble")

library(readr)
library(dplyr)
library(tidyverse)
library(tibble)
setwd('d:/CENSO')
#leitura base IES
BaseMun = read_delim("./raw-data/RELATORIO_DTB_BRASIL_MUNICIPIO.CSV", 
                     ";", 
                     escape_double = FALSE, 
                     col_types = cols(CO_UF = col_character(),
                                      NO_UF = col_character(),
                                      SGL_UF = col_character(),
                                      CO_MESORREGIAO = col_character(),
                                      DS_MESORREGIAO =  col_character(),
                                      CO_MICRORREGIAO = col_character(),
                                      DS_MICRORREGIAO = col_character(),
                                      CO_MUNICIPIO_P = col_character(),
                                      CO_MUNICIPIO = col_integer(),
                                      NOME_MUNICIPIO = col_character(),
                                      LATITUDE = col_character(),
                                      LONGITUDE = col_character()), 
                     locale = locale(encoding = "ISO-8859-1"), 
                     trim_ws = TRUE)

#salvando no banco de dados
saveRDS(BaseMun, "./data/cad_municipios_data.rds")
#liberando variável
rm(BaseMun)
#recuperando para trabalho
BaseMun = readRDS("./data/cad_municipios_data.rds")

