#**************************************************************
#***************  PROJETO RENTABILIDADE NA PANDEMIA   *********
#**********          DISSERTAÇÃO DE MESTRADO          *********
#*********    MARCIO FREIRE      06/09/2021           *********
#********** CARGA E TRATAMENTO DOS DADOS BRUTOS       *********
#********   MICRODADOS CENSO SUPERIOR 2019 E 2020     *********
#**************************************************************

#IMPORTACAO LOCAL DAS OFERTAS DOS CURSOS DAS IES

#install.packages("readr")
#install.packages("dplyr")
#install.packages("tidyr")
#install.packages("tibble")

library(readr)
library(dplyr)
library(tidyverse)
library(tibble)

setwd('E:/MESTRADO/#1.RPROJ_DISSERTACAO_CENSO')
getwd()
#leitura base IES
BaseLocalOferta = read_delim("./raw-data/SUP_LOCAL_OFERTA_2019.CSV", 
                       "|", 
                       escape_double = FALSE, 
                       col_types = cols(NU_ANO_CENSO                     = col_integer(),
                                        CO_LOCAL_OFERTA                  = col_integer(),
                                        NO_LOCAL_OFERTA                  = col_character(),
                                        CO_IES                           = col_integer(),
                                        CO_UF                            = col_integer(),
                                        CO_MUNICIPIO                     = col_integer(),
                                        IN_CAPITAL                       = col_integer(),
                                        IN_SEDE                          = col_integer(),
                                        CO_CURSO_POLO                    = col_integer(),
                                        CO_CURSO                         = col_integer(),
                                        IN_LOCAL_OFERTA_NEAD             = col_integer(),
                                        IN_LOCAL_OFERTA_UAB              = col_integer(),
                                        IN_LOCAL_OFERTA_REITORIA         = col_integer(),
                                        IN_LOCAL_OFERTA_POLO             = col_integer(),
                                        IN_LOCAL_OFERTA_UNID_ACADEMICA   = col_integer(),
                                        QT_COMPUTADOR_DISCENTE           = col_integer(),
                                        IN_ACESSIBILIDADE                = col_integer(),
                                        IN_SINALIZACAO_TATIL             = col_integer(),
                                        IN_RAMPA_ACESSO_CORRIMAO         = col_integer(),
                                        IN_ENTRADA_SAIDA_DIMENSAO        = col_integer(),
                                        IN_AMBIENTE_DESOBSTRUIDO         = col_integer(),
                                        IN_SINALIZACAO_SONORA            = col_integer(),
                                        IN_SINALIZACAO_VISUAL            = col_integer(),
                                        IN_EQUIPAMENTO_ELETROMECANICO    = col_integer(),
                                        IN_BANHEIRO_ADAPTADO             = col_integer(),
                                        IN_ESPACO_ATENDIMENTO_ADAPTADO   = col_integer(),
                                        IN_MOBILIARIO_ADAPTADO           = col_integer(),
                                        IN_BEBEDOURO_LAVABO_ADAPTADO     = col_integer(),
                                        IN_RESTAURANTE_UNIVERSITARIO     = col_integer(),
                                        IN_QUADRA_POLIESPORTIVA          = col_integer(),
                                        IN_PISCINA                       = col_integer(),
                                        IN_QUADRA_COBERTA_GINASIO        = col_integer(),
                                        IN_CINEMA                        = col_integer(),
                                        IN_VESTIARIO                     = col_integer(),
                                        IN_SERVICOS                      = col_integer(),
                                        IN_ESTACIONAMENTO_DOCENTE        = col_integer(),
                                        IN_CANTINA_LANCHONETE            = col_integer(),
                                        IN_PISTA_ATLETISMO               = col_integer(),
                                        IN_CAMPO_PRATICA_ESPORTIVA       = col_integer(),
                                        IN_AUDITORIO_TEATRO              = col_integer(),
                                        IN_REDE_SEM_FIO_COMU_ACADEMICA   = col_integer(),
                                        IN_POSTO_ATENDIMENTO_1_SOCORRO   = col_integer(),
                                        IN_BICICLETARIO                  = col_integer(),
                                        IN_ESTACIONAMENTO_ALUNO          = col_integer(),
                                        IN_MORADIA_ESTUDANTIL            = col_integer(),
                                        IN_EQUIPA_VIDEOCONFERENCIA       = col_integer(),
                                        IN_SALA_COORDENACAO_POLO         = col_integer(),
                                        IN_MICROCOMPUTADOR               = col_integer(),
                                        IN_POSSUI_INTERNET_BANDA_LARGA   = col_integer(),
                                        IN_SALA_ATENDIMENTO_TUTOR        = col_integer()), 
                       locale = locale(encoding = "ISO-8859-1"))


#tratando os dados e colunas nao existentes
#

#FAZ JOIN COM CADASTRO DE MUNICIPIOS(SUBIR DATATABLE BaseMun)
BaseMun = readRDS("./data/cad_municipios_data.rds")
#REMOVER COLUNAS DESNECESSARIAS
BaseLocalOferta = BaseLocalOferta %>% select(-c(5,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31,32,33,34,35,36,37,38,39,40,41,42,43,44,45,46,47,48,49,50))

BaseLocalOferta = BaseLocalOferta %>% 
  left_join(select(BaseMun, SGL_UF, DS_MESORREGIAO, DS_MICRORREGIAO, NOME_MUNICIPIO, LATITUDE, LONGITUDE, CO_MUNICIPIO), by = c("CO_MUNICIPIO" = "CO_MUNICIPIO"))

#salvando no banco de dados
saveRDS(BaseLocalOferta, "./data/localoferta_2019_data.rds")
#liberando vari?vel
rm(BaseLocalOferta)
rm(BaseMun)
#recuperando para trabalho
BaseLocalOferta = readRDS("./data/localoferta_2019_data.rds")



#trabalhar com dados reduzidos
#Base5perc <- Base %>% sample_frac(size = .05)
#saveRDS(Base5perc, "ArquivoBaseRed.rds")
#BaseReduzida<-readRDS("ArquivoBaseRed.rds")


















