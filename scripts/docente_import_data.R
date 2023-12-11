#**************************************************************
#***************  PROJETO RENTABILIDADE NA PANDEMIA   *********
#**********          DISSERTAÇÃO DE MESTRADO          *********
#*********    MARCIO FREIRE      06/09/2021           *********
#********** CARGA E TRATAMENTO DOS DADOS BRUTOS       *********
#********   MICRODADOS CENSO SUPERIOR 18, 19 E 2020   *********
#**************************************************************

#IMPORTACAO DOCENTES DAS IES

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

#leitura base DOCENTE - 2017
BaseDocente = read_delim("./raw-data/SUP_DOCENTE_2017.CSV", 
                         "|", 
                         escape_double = FALSE, 
                         col_types = cols(NU_ANO_CENSO                 = col_integer(),
                                          CO_IES                       = col_integer(),
                                          TP_CATEGORIA_ADMINISTRATIVA  = col_integer(),
                                          TP_ORGANIZACAO_ACADEMICA     = col_integer(),
                                          CO_DOCENTE_IES               = col_integer(),
                                          CO_DOCENTE                   = col_character(),
                                          TP_SITUACAO                  = col_integer(),
                                          TP_ESCOLARIDADE              = col_integer(),
                                          TP_REGIME_TRABALHO           = col_integer(),
                                          TP_SEXO                      = col_integer(),
                                          NU_ANO_NASCIMENTO            = col_integer(),
                                          NU_MES_NASCIMENTO            = col_integer(),  
                                          NU_DIA_NASCIMENTO            = col_integer(),
                                          NU_IDADE                     = col_integer(), 
                                          TP_COR_RACA                  = col_integer(),
                                          CO_PAIS_ORIGEM               = col_integer(),     
                                          TP_NACIONALIDADE             = col_integer(),
                                          CO_UF_NASCIMENTO             = col_integer(),
                                          CO_MUNICIPIO_NASCIMENTO      = col_integer(),  
                                          TP_DEFICIENCIA               = col_integer(), 
                                          IN_DEFICIENCIA_CEGUEIRA      = col_integer(),
                                          IN_DEFICIENCIA_BAIXA_VISAO   = col_integer(),
                                          IN_DEFICIENCIA_SURDEZ        = col_integer(),  
                                          IN_DEFICIENCIA_AUDITIVA      = col_integer(), 
                                          IN_DEFICIENCIA_FISICA        = col_integer(),
                                          IN_DEFICIENCIA_SURDOCEGUEIRA = col_integer(),
                                          IN_DEFICIENCIA_MULTIPLA      = col_integer(), 
                                          IN_DEFICIENCIA_INTELECTUAL   = col_integer(),
                                          IN_ATUACAO_EAD               = col_integer(),  
                                          IN_ATUACAO_EXTENSAO          = col_integer(), 
                                          IN_ATUACAO_GESTAO            = col_integer(),
                                          IN_ATUACAO_GRAD_PRESENCIAL   = col_integer(),
                                          IN_ATUACAO_POS_EAD           = col_integer(),
                                          IN_ATUACAO_POS_PRESENCIAL    = col_integer(),
                                          IN_ATUACAO_SEQUENCIAL        = col_integer(),
                                          IN_ATUACAO_PESQUISA          = col_integer(),
                                          IN_BOLSA_PESQUISA            = col_integer(),
                                          IN_SUBSTITUTO                = col_integer(),
                                          IN_EXERCICIO_DATA_REFERENCIA = col_integer(),
                                          IN_VISITANTE                 = col_integer(), 
                                          TP_VISITANTE_IFES_VINCULO    = col_integer()), 
                         locale = locale(encoding = "ISO-8859-1"))

#tratando os dados e colunas nao existentes
#
BaseDocente = BaseDocente %>% select(everything()) %>% 
  mutate(DS_SITUACAO = case_when(
    TP_SITUACAO == 1  ~ "EM EXERCICIO",
    TP_SITUACAO == 2  ~ "AFASTADO PARA QUALIFICACAO",
    TP_SITUACAO == 3  ~ "AFASTADO PARA OUTROS ORGAOS",
    TP_SITUACAO == 4  ~ "AFASTADO OUTROS MOTIVOS",
    TP_SITUACAO == 5  ~ "AFASTADO SAUDE",
    TP_SITUACAO == 6  ~ "FALECIDO",),
    
    DS_ESCOLARIDADE = case_when(
      TP_ESCOLARIDADE == 1  ~ "SEM GRADUACAO",
      TP_ESCOLARIDADE == 2  ~ "GRADUACAO",
      TP_ESCOLARIDADE == 3  ~ "ESPECIALIZACAO",
      TP_ESCOLARIDADE == 4  ~ "MESTRADO",
      TP_ESCOLARIDADE == 5  ~ "DOUTORADO"),
    
    DS_REGIME_TRABALHO = case_when(
      TP_REGIME_TRABALHO == 1  ~ "INTEGRAL EXCLUSIVA",
      TP_REGIME_TRABALHO == 2  ~ "INTEGRAL N?O EXCLUSIVA",
      TP_REGIME_TRABALHO == 3  ~ "TEMPO PARCIAL",
      TP_REGIME_TRABALHO == 4  ~ "HORISTA"),
    
    DS_SEXO = case_when(
      TP_SEXO == 1  ~ "FEMININO",
      TP_SEXO == 2  ~ "MASCULINO"),
    
    DS_COR_RACA = case_when(
      TP_COR_RACA == 0  ~ "NAO DECLARADO",
      TP_COR_RACA == 1  ~ "BRANCA",
      TP_COR_RACA == 2  ~ "PRETA",
      TP_COR_RACA == 3  ~ "PARDA",
      TP_COR_RACA == 4  ~ "AMARELA",
      TP_COR_RACA == 5  ~ "INDIGENA",
      TP_COR_RACA == 9  ~ "SEM INFO",),
    
    DS_NACIONALIDADE = case_when(
      TP_NACIONALIDADE == 1  ~ "BRASILEIRA",
      TP_NACIONALIDADE == 2  ~ "BRASILEIRO NATURALIZADO",
      TP_NACIONALIDADE == 3  ~ "ESTRANGEIRO"),
    
    DT_NASC = date(str_c(NU_ANO_NASCIMENTO,'-', NU_MES_NASCIMENTO, '-', NU_DIA_NASCIMENTO)) 
  )

#REMOVER COLUNAS DESNECESSARIAS
#BaseDocente = BaseDocente %>% select(-c(3,4,7,8,9,10,11,12,13,14,15,16,17,21,22,23,24,25,26,27,28,29,30,31,32,33,34,35,36,37,38,39,40,41))

#salvando no banco de dados
saveRDS(BaseDocente, "./data/docente_2017_data.rds")
#liberando variavel
rm(BaseDocente)


#leitura base DOCENTE - 2018
BaseDocente = read_delim("./raw-data/SUP_DOCENTE_2018.CSV", 
                         "|", 
                         escape_double = FALSE, 
                         col_types = cols(NU_ANO_CENSO                 = col_integer(),
                                          CO_IES                       = col_integer(),
                                          TP_CATEGORIA_ADMINISTRATIVA  = col_integer(),
                                          TP_ORGANIZACAO_ACADEMICA     = col_integer(),
                                          CO_DOCENTE_IES               = col_integer(),
                                          ID_DOCENTE                   = col_character(),
                                          TP_SITUACAO                  = col_integer(),
                                          TP_ESCOLARIDADE              = col_integer(),
                                          TP_REGIME_TRABALHO           = col_integer(),
                                          TP_SEXO                      = col_integer(),
                                          NU_ANO_NASCIMENTO            = col_integer(),
                                          NU_MES_NASCIMENTO            = col_integer(),  
                                          NU_DIA_NASCIMENTO            = col_integer(),
                                          NU_IDADE                     = col_integer(), 
                                          TP_COR_RACA                  = col_integer(),
                                          CO_PAIS_ORIGEM               = col_integer(),     
                                          TP_NACIONALIDADE             = col_integer(),
                                          CO_UF_NASCIMENTO             = col_integer(),
                                          CO_MUNICIPIO_NASCIMENTO      = col_integer(),  
                                          IN_DEFICIENCIA               = col_integer(), 
                                          IN_DEFICIENCIA_CEGUEIRA      = col_integer(),
                                          IN_DEFICIENCIA_BAIXA_VISAO   = col_integer(),
                                          IN_DEFICIENCIA_SURDEZ        = col_integer(),  
                                          IN_DEFICIENCIA_AUDITIVA      = col_integer(), 
                                          IN_DEFICIENCIA_FISICA        = col_integer(),
                                          IN_DEFICIENCIA_SURDOCEGUEIRA = col_integer(),
                                          IN_DEFICIENCIA_MULTIPLA      = col_integer(), 
                                          IN_DEFICIENCIA_INTELECTUAL   = col_integer(),
                                          IN_ATUACAO_EAD               = col_integer(),  
                                          IN_ATUACAO_EXTENSAO          = col_integer(), 
                                          IN_ATUACAO_GESTAO            = col_integer(),
                                          IN_ATUACAO_GRAD_PRESENCIAL   = col_integer(),
                                          IN_ATUACAO_POS_EAD           = col_integer(),
                                          IN_ATUACAO_POS_PRESENCIAL    = col_integer(),
                                          IN_ATUACAO_SEQUENCIAL        = col_integer(),
                                          IN_ATUACAO_PESQUISA          = col_integer(),
                                          IN_BOLSA_PESQUISA            = col_integer(),
                                          IN_SUBSTITUTO                = col_integer(),
                                          IN_EXERCICIO_DATA_REFERENCIA = col_integer(),
                                          IN_VISITANTE                 = col_integer(), 
                                          TP_VISITANTE_IFES_VINCULO    = col_integer()), 
                         locale = locale(encoding = "ISO-8859-1"))

#tratando os dados e colunas nao existentes
#
BaseDocente = BaseDocente %>% select(everything()) %>% 
  mutate(DS_SITUACAO = case_when(
    TP_SITUACAO == 1  ~ "EM EXERCICIO",
    TP_SITUACAO == 2  ~ "AFASTADO PARA QUALIFICACAO",
    TP_SITUACAO == 3  ~ "AFASTADO PARA OUTROS ORGAOS",
    TP_SITUACAO == 4  ~ "AFASTADO OUTROS MOTIVOS",
    TP_SITUACAO == 5  ~ "AFASTADO SAUDE",
    TP_SITUACAO == 6  ~ "FALECIDO",),
    
    DS_ESCOLARIDADE = case_when(
      TP_ESCOLARIDADE == 1  ~ "SEM GRADUACAO",
      TP_ESCOLARIDADE == 2  ~ "GRADUACAO",
      TP_ESCOLARIDADE == 3  ~ "ESPECIALIZACAO",
      TP_ESCOLARIDADE == 4  ~ "MESTRADO",
      TP_ESCOLARIDADE == 5  ~ "DOUTORADO"),
    
    DS_REGIME_TRABALHO = case_when(
      TP_REGIME_TRABALHO == 1  ~ "INTEGRAL EXCLUSIVA",
      TP_REGIME_TRABALHO == 2  ~ "INTEGRAL N?O EXCLUSIVA",
      TP_REGIME_TRABALHO == 3  ~ "TEMPO PARCIAL",
      TP_REGIME_TRABALHO == 4  ~ "HORISTA"),
    
    DS_SEXO = case_when(
      TP_SEXO == 1  ~ "FEMININO",
      TP_SEXO == 2  ~ "MASCULINO"),
    
    DS_COR_RACA = case_when(
      TP_COR_RACA == 0  ~ "NAO DECLARADO",
      TP_COR_RACA == 1  ~ "BRANCA",
      TP_COR_RACA == 2  ~ "PRETA",
      TP_COR_RACA == 3  ~ "PARDA",
      TP_COR_RACA == 4  ~ "AMARELA",
      TP_COR_RACA == 5  ~ "INDIGENA",
      TP_COR_RACA == 9  ~ "SEM INFO",),
    
    DS_NACIONALIDADE = case_when(
      TP_NACIONALIDADE == 1  ~ "BRASILEIRA",
      TP_NACIONALIDADE == 2  ~ "BRASILEIRO NATURALIZADO",
      TP_NACIONALIDADE == 3  ~ "ESTRANGEIRO"),
    
    DT_NASC = date(str_c(NU_ANO_NASCIMENTO,'-', NU_MES_NASCIMENTO, '-', NU_DIA_NASCIMENTO)) 
  )

#REMOVER COLUNAS DESNECESSARIAS
#BaseDocente = BaseDocente %>% select(-c(3,4,7,8,9,10,11,12,13,14,15,16,17,21,22,23,24,25,26,27,28,29,30,31,32,33,34,35,36,37,38,39,40,41))

#salvando no banco de dados
saveRDS(BaseDocente, "./data/docente_2018_data.rds")
#liberando variavel
rm(BaseDocente)


#leitura base DOCENTE - 2019
BaseDocente = read_delim("./raw-data/SUP_DOCENTE_2019.CSV", 
                       "|", 
                       escape_double = FALSE, 
                       col_types = cols(NU_ANO_CENSO                 = col_integer(),
                                        CO_IES                       = col_integer(),
                                        TP_CATEGORIA_ADMINISTRATIVA  = col_integer(),
                                        TP_ORGANIZACAO_ACADEMICA     = col_integer(),
                                        CO_DOCENTE_IES               = col_integer(),
                                        ID_DOCENTE                   = col_character(),
                                        TP_SITUACAO                  = col_integer(),
                                        TP_ESCOLARIDADE              = col_integer(),
                                        TP_REGIME_TRABALHO           = col_integer(),
                                        TP_SEXO                      = col_integer(),
                                        NU_ANO_NASCIMENTO            = col_integer(),
                                        NU_MES_NASCIMENTO            = col_integer(),  
                                        NU_DIA_NASCIMENTO            = col_integer(),
                                        NU_IDADE                     = col_integer(), 
                                        TP_COR_RACA                  = col_integer(),
                                        CO_PAIS_ORIGEM               = col_integer(),     
                                        TP_NACIONALIDADE             = col_integer(),
                                        CO_UF_NASCIMENTO             = col_integer(),
                                        CO_MUNICIPIO_NASCIMENTO      = col_integer(),  
                                        IN_DEFICIENCIA               = col_integer(), 
                                        IN_DEFICIENCIA_CEGUEIRA      = col_integer(),
                                        IN_DEFICIENCIA_BAIXA_VISAO   = col_integer(),
                                        IN_DEFICIENCIA_SURDEZ        = col_integer(),  
                                        IN_DEFICIENCIA_AUDITIVA      = col_integer(), 
                                        IN_DEFICIENCIA_FISICA        = col_integer(),
                                        IN_DEFICIENCIA_SURDOCEGUEIRA = col_integer(),
                                        IN_DEFICIENCIA_MULTIPLA      = col_integer(), 
                                        IN_DEFICIENCIA_INTELECTUAL   = col_integer(),
                                        IN_ATUACAO_EAD               = col_integer(),  
                                        IN_ATUACAO_EXTENSAO          = col_integer(), 
                                        IN_ATUACAO_GESTAO            = col_integer(),
                                        IN_ATUACAO_GRAD_PRESENCIAL   = col_integer(),
                                        IN_ATUACAO_POS_EAD           = col_integer(),
                                        IN_ATUACAO_POS_PRESENCIAL    = col_integer(),
                                        IN_ATUACAO_SEQUENCIAL        = col_integer(),
                                        IN_ATUACAO_PESQUISA          = col_integer(),
                                        IN_BOLSA_PESQUISA            = col_integer(),
                                        IN_SUBSTITUTO                = col_integer(),
                                        IN_EXERCICIO_DATA_REFERENCIA = col_integer(),
                                        IN_VISITANTE                 = col_integer(), 
                                        TP_VISITANTE_IFES_VINCULO    = col_integer()), 
                       locale = locale(encoding = "ISO-8859-1"))

#tratando os dados e colunas nao existentes
#
BaseDocente = BaseDocente %>% select(everything()) %>% 
  mutate(DS_SITUACAO = case_when(
    TP_SITUACAO == 1  ~ "EM EXERCICIO",
    TP_SITUACAO == 2  ~ "AFASTADO PARA QUALIFICACAO",
    TP_SITUACAO == 3  ~ "AFASTADO PARA OUTROS ORGAOS",
    TP_SITUACAO == 4  ~ "AFASTADO OUTROS MOTIVOS",
    TP_SITUACAO == 5  ~ "AFASTADO SAUDE",
    TP_SITUACAO == 6  ~ "FALECIDO",),
    
    DS_ESCOLARIDADE = case_when(
      TP_ESCOLARIDADE == 1  ~ "SEM GRADUACAO",
      TP_ESCOLARIDADE == 2  ~ "GRADUACAO",
      TP_ESCOLARIDADE == 3  ~ "ESPECIALIZACAO",
      TP_ESCOLARIDADE == 4  ~ "MESTRADO",
      TP_ESCOLARIDADE == 5  ~ "DOUTORADO"),
    
    DS_REGIME_TRABALHO = case_when(
      TP_REGIME_TRABALHO == 1  ~ "INTEGRAL EXCLUSIVA",
      TP_REGIME_TRABALHO == 2  ~ "INTEGRAL N?O EXCLUSIVA",
      TP_REGIME_TRABALHO == 3  ~ "TEMPO PARCIAL",
      TP_REGIME_TRABALHO == 4  ~ "HORISTA"),
    
    DS_SEXO = case_when(
      TP_SEXO == 1  ~ "FEMININO",
      TP_SEXO == 2  ~ "MASCULINO"),
    
    DS_COR_RACA = case_when(
      TP_COR_RACA == 0  ~ "NAO DECLARADO",
      TP_COR_RACA == 1  ~ "BRANCA",
      TP_COR_RACA == 2  ~ "PRETA",
      TP_COR_RACA == 3  ~ "PARDA",
      TP_COR_RACA == 4  ~ "AMARELA",
      TP_COR_RACA == 5  ~ "INDIGENA",
      TP_COR_RACA == 9  ~ "SEM INFO",),
    
    DS_NACIONALIDADE = case_when(
      TP_NACIONALIDADE == 1  ~ "BRASILEIRA",
      TP_NACIONALIDADE == 2  ~ "BRASILEIRO NATURALIZADO",
      TP_NACIONALIDADE == 3  ~ "ESTRANGEIRO"),
    
    DT_NASC = date(str_c(NU_ANO_NASCIMENTO,'-', NU_MES_NASCIMENTO, '-', NU_DIA_NASCIMENTO)) 
    )

#REMOVER COLUNAS DESNECESSARIAS
#BaseDocente = BaseDocente %>% select(-c(3,4,7,8,9,10,11,12,13,14,15,16,17,21,22,23,24,25,26,27,28,29,30,31,32,33,34,35,36,37,38,39,40,41))

#salvando no banco de dados
saveRDS(BaseDocente, "./data/docente_2019_data.rds")
#liberando variavel
rm(BaseDocente)
#recuperando para trabalho
BaseDocente = readRDS("./data/docente_2018_2019_data.rds")



















