#**************************************************************
#***************  PROJETO RENTABILIDADE NA PANDEMIA   *********
#**********          DISSERTAÇÃO DE MESTRADO          *********
#*********    MARCIO FREIRE      06/09/2021           *********
#********** CARGA E TRATAMENTO DOS DADOS BRUTOS       *********
#********   MICRODADOS CENSO SUPERIOR 2019 E 2020     *********
#**************************************************************

#IMPORTACAO CURSO DAS IES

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

#leitura base IES - 2017
BaseMun = readRDS("./data/cad_municipios_data.rds")
BaseCurso = read_delim("./raw-data/SUP_CURSO_2018.CSV", 
                       "|", 
                       escape_double = FALSE, 
                       col_types = cols(NU_ANO_CENSO 					= col_integer(),
                                        CO_IES 							= col_integer(),
                                        TP_CATEGORIA_ADMINISTRATIVA 	= col_integer(),
                                        TP_ORGANIZACAO_ACADEMICA 		= col_integer(),
                                        CO_LOCAL_OFERTA 				= col_integer(),
                                        CO_UF 							= col_integer(),
                                        CO_MUNICIPIO 					= col_integer(),
                                        IN_CAPITAL 						= col_integer(),
                                        CO_CURSO 						= col_integer(),
                                        NO_CURSO 						= col_character(),
                                        TP_SITUACAO 					= col_integer(),
                                        CO_OCDE_AREA_GERAL            = col_character(),
                                        CO_OCDE_AREA_ESPECIFICA       = col_character(),
                                        CO_OCDE_AREA_DETALHADA        = col_character(),
                                        CO_OCDE                       = col_character(),
                                        TP_GRAU_ACADEMICO 				= col_integer(),
                                        TP_MODALIDADE_ENSINO 			= col_integer(),
                                        TP_NIVEL_ACADEMICO 				= col_integer(),
                                        IN_GRATUITO 					= col_integer(),
                                        TP_ATRIBUTO_INGRESSO 			= col_integer(),
                                        NU_CARGA_HORARIA 				= col_integer(),
                                        DT_INICIO_FUNCIONAMENTO 		= col_character(),
                                        DT_AUTORIZACAO_CURSO 			= col_character(),
                                        IN_AJUDA_DEFICIENTE 			= col_integer(),
                                        IN_MATERIAL_DIGITAL 			= col_integer(),
                                        IN_MATERIAL_AMPLIADO 			= col_integer(),
                                        IN_MATERIAL_TATIL 				= col_integer(),
                                        IN_MATERIAL_IMPRESSO 			= col_integer(),
                                        IN_MATERIAL_AUDIO 				= col_integer(),
                                        IN_MATERIAL_BRAILLE 			= col_integer(),
                                        IN_MATERIAL_LIBRAS 				= col_integer(),
                                        IN_DISCIPLINA_LIBRAS 			= col_integer(),
                                        IN_TRADUTOR_LIBRAS 				= col_integer(),
                                        IN_GUIA_INTERPRETE 				= col_integer(),
                                        IN_RECURSOS_COMUNICACAO 		= col_integer(),
                                        IN_RECURSOS_INFORMATICA 		= col_integer(),
                                        IN_INTEGRAL						= col_integer(),
                                        IN_MATUTINO 					= col_integer(),
                                        IN_VESPERTINO 					= col_integer(),
                                        IN_NOTURNO 						= col_integer(),
                                        NU_INTEGRALIZACAO_INTEGRAL 		= col_number(),
                                        NU_INTEGRALIZACAO_MATUTINO 		= col_number(),
                                        NU_INTEGRALIZACAO_VESPERTINO	= col_number(),
                                        NU_INTEGRALIZACAO_NOTURNO 		= col_number(),
                                        NU_INTEGRALIZACAO_EAD 			= col_number(),
                                        IN_OFERECE_DISC_SEMI_PRES 		= col_integer(),
                                        NU_PERC_CARGA_SEMI_PRES 		= col_number(),
                                        IN_POSSUI_LABORATORIO 			= col_integer(),
                                        QT_INSC_VAGA_NOVA_INTEGRAL 		= col_integer(),
                                        QT_INSC_VAGA_NOVA_MATUTINO 		= col_integer(),
                                        QT_INSC_VAGA_NOVA_VESPERTINO	= col_integer(),
                                        QT_INSC_VAGA_NOVA_NOTURNO 		= col_integer(),
                                        QT_INSC_VAGA_NOVA_EAD 			= col_integer(),
                                        QT_INSC_VAGA_REMAN_INTEGRAL 	= col_integer(),
                                        QT_INSC_VAGA_REMAN_MATUTINO 	= col_integer(),
                                        QT_INSC_VAGA_REMAN_VESPERTINO 	= col_integer(),
                                        QT_INSC_VAGA_REMAN_NOTURNO 		= col_integer(),
                                        QT_INSC_VAGA_REMAN_EAD 			= col_integer(),
                                        QT_INSC_PROG_ESP_INTEGRAL 		= col_integer(),
                                        QT_INSC_PROG_ESP_MATUTINO 		= col_integer(),
                                        QT_INSC_PROG_ESP_VESPERTINO 	= col_integer(),
                                        QT_INSC_PROG_ESP_NOTURNO 		= col_integer(),
                                        QT_INSC_PROG_ESP_EAD 			= col_integer(),
                                        QT_INSC_PRINCIPAL_INTEGRAL 		= col_integer(),
                                        QT_INSC_PRINCIPAL_MATUTINO 		= col_integer(),
                                        QT_INSC_PRINCIPAL_VESPERTINO 	= col_integer(),
                                        QT_INSC_PRINCIPAL_NOTURNO 		= col_integer(),
                                        QT_INSC_PRINCIPAL_EAD 			= col_integer(),
                                        QT_INSC_OUTRA_VAGA_INTEGRAL 	= col_integer(),
                                        QT_INSC_OUTRA_VAGA_MATUTINO 	= col_integer(),
                                        QT_INSC_OUTRA_VAGA_VESPERTINO 	= col_integer(),
                                        QT_INSC_OUTRA_VAGA_NOTURNO 		= col_integer(),
                                        QT_INSC_OUTRA_VAGA_EAD 			= col_integer(),
                                        QT_INSC_ANUAL_INTEGRAL 			= col_integer(),
                                        QT_INSC_ANUAL_MATUTINO 			= col_integer(),
                                        QT_INSC_ANUAL_VESPERTINO 		= col_integer(),
                                        QT_INSC_ANUAL_NOTURNO 			= col_integer(),
                                        QT_INSC_ANUAL_EAD 				= col_integer(),
                                        QT_VAGAS_NOVAS_INTEGRAL 		= col_integer(),
                                        QT_VAGAS_NOVAS_MATUTINO 		= col_integer(),
                                        QT_VAGAS_NOVAS_VESPERTINO 		= col_integer(),
                                        QT_VAGAS_NOVAS_NOTURNO 			= col_integer(),
                                        QT_VAGAS_NOVAS_EAD 				= col_integer(),
                                        QT_VAGAS_REMAN_INTEGRAL 		= col_integer(),
                                        QT_VAGAS_REMAN_MATUTINO 		= col_integer(),
                                        QT_VAGAS_REMAN_VESPERTINO 		= col_integer(),
                                        QT_VAGAS_REMAN_NOTURNO 			= col_integer(),
                                        QT_VAGAS_REMAN_EAD 				= col_integer(),
                                        QT_VAGAS_PROG_ESP_INTEGRAL 		= col_integer(),
                                        QT_VAGAS_PROG_ESP_MATUTINO 		= col_integer(),
                                        QT_VAGAS_PROG_ESP_VESPERTINO 	= col_integer(),
                                        QT_VAGAS_PROG_ESP_NOTURNO 		= col_integer(),
                                        QT_VAGAS_PROG_ESP_EAD 			= col_integer(),
                                        QT_VAGAS_PRINCIPAL_INTEGRAL 	= col_integer(),
                                        QT_VAGAS_PRINCIPAL_MATUTINO 	= col_integer(),
                                        QT_VAGAS_PRINCIPAL_VESPERTINO 	= col_integer(),
                                        QT_VAGAS_PRINCIPAL_NOTURNO 		= col_integer(),
                                        QT_VAGAS_PRINCIPAL_EAD 			= col_integer(),
                                        QT_VAGAS_OUTRAS_INTEGRAL 		= col_integer(),
                                        QT_VAGAS_OUTRAS_MATUTINO 		= col_integer(),
                                        QT_VAGAS_OUTRAS_VESPERTINO 		= col_integer(),
                                        QT_VAGAS_OUTRAS_NOTURNO 		= col_integer(),
                                        QT_VAGAS_OUTRAS_EAD 			= col_integer(),
                                        QT_VAGAS_ANUAL_INTEGRAL 		= col_integer(),
                                        QT_VAGAS_ANUAL_MATUTINO 		= col_integer(),
                                        QT_VAGAS_ANUAL_VESPERTINO 		= col_integer(),
                                        QT_VAGAS_ANUAL_NOTURNO 			= col_integer(),
                                        QT_VAGAS_ANUAL_EAD 				= col_integer(),
                                        QT_MATRICULA_TOTAL 				= col_integer(),
                                        QT_CONCLUINTE_TOTAL 			= col_integer(),
                                        QT_INGRESSO_TOTAL 				= col_integer(),
                                        QT_INGRESSO_VAGA_NOVA 			= col_integer(),
                                        QT_INGRESSO_PROCESSO_SELETIVO 	= col_integer(),
                                        QT_VAGA_TOTAL 					= col_integer()), 
                       locale = locale(encoding = "ISO-8859-1"))

#tratando os dados e colunas n?o existentes
#
BaseCurso = BaseCurso %>% select(everything()) %>% 
  mutate(DS_SITUACAO = case_when(
    TP_SITUACAO == 1  ~ "EM ATIVIDADE",
    TP_SITUACAO == 2  ~ "EXTINTO",
    TP_SITUACAO == 3  ~ "EM EXTINCAO"),
    
    NO_GRAU_ACADEMICO = case_when(
      TP_GRAU_ACADEMICO == 1  ~ "BACHARELADO",
      TP_GRAU_ACADEMICO == 2  ~ "LICENCIATURA",
      TP_GRAU_ACADEMICO == 3  ~ "TECNOLOGICO",
      TP_GRAU_ACADEMICO == 4  ~ "BACHARELADO E LICENCIATURA"),
    
    NO_MODALIDADE_ENSINO = case_when(
      TP_MODALIDADE_ENSINO == 1  ~ "PRESENCIAL",
      TP_MODALIDADE_ENSINO == 2  ~ "CURSO A DISTANCIA"),
    
    NO_NIVEL_ACADEMICO = case_when(
      TP_NIVEL_ACADEMICO == 1  ~ "GRADUACAO",
      TP_NIVEL_ACADEMICO == 2  ~ "SEQUENCIAL"),
    
    NO_IN_GRATUITO = case_when(
      IN_GRATUITO == 0  ~ "NAO",
      IN_GRATUITO == 1  ~ "SIM"),
    
    NO_ATRIBUTO_INGRESSO = case_when(
      TP_ATRIBUTO_INGRESSO == 0  ~ "NORMAL",
      TP_ATRIBUTO_INGRESSO == 1  ~ "AREA BASICA DE INGRESSO",
      TP_ATRIBUTO_INGRESSO == 2  ~ "BACHARELADO OU LICENCIATURA")
  )

#FAZ JOIN COM CADASTRO DE MUNICIPIOS(SUBIR DATATABLE BaseMun)
BaseCurso = BaseCurso %>% 
  left_join(select(BaseMun, SGL_UF, DS_MESORREGIAO, DS_MICRORREGIAO, NOME_MUNICIPIO, LATITUDE, LONGITUDE, CO_MUNICIPIO), by = c("CO_MUNICIPIO" = "CO_MUNICIPIO"))


#REMOVER COLUNAS DESNECESS?RIAS
#BaseCurso = BaseCurso %>% select(-c(3,4,6,7,11,12,13,14,15,16,17))

#salvando no banco de dados
saveRDS(BaseCurso, "./data/curso_2017_data.rds")

#liberando vari?vel
rm(BaseMun)
rm(BaseCurso)


#leitura base IES - 2018
BaseMun = readRDS("./data/cad_municipios_data.rds")
BaseCurso = read_delim("./raw-data/SUP_CURSO_2018.CSV", 
                       "|", 
                       escape_double = FALSE, 
                       col_types = cols(NU_ANO_CENSO 					= col_integer(),
                                        CO_IES 							= col_integer(),
                                        TP_CATEGORIA_ADMINISTRATIVA 	= col_integer(),
                                        TP_ORGANIZACAO_ACADEMICA 		= col_integer(),
                                        CO_LOCAL_OFERTA 				= col_integer(),
                                        CO_UF 							= col_integer(),
                                        CO_MUNICIPIO 					= col_integer(),
                                        IN_CAPITAL 						= col_integer(),
                                        CO_CURSO 						= col_integer(),
                                        NO_CURSO 						= col_character(),
                                        TP_SITUACAO 					= col_integer(),
                                        CO_CINE_ROTULO 					= col_character(),
                                        TP_GRAU_ACADEMICO 				= col_integer(),
                                        TP_MODALIDADE_ENSINO 			= col_integer(),
                                        TP_NIVEL_ACADEMICO 				= col_integer(),
                                        IN_GRATUITO 					= col_integer(),
                                        TP_ATRIBUTO_INGRESSO 			= col_integer(),
                                        NU_CARGA_HORARIA 				= col_integer(),
                                        DT_INICIO_FUNCIONAMENTO 		= col_character(),
                                        DT_AUTORIZACAO_CURSO 			= col_character(),
                                        IN_AJUDA_DEFICIENTE 			= col_integer(),
                                        IN_MATERIAL_DIGITAL 			= col_integer(),
                                        IN_MATERIAL_AMPLIADO 			= col_integer(),
                                        IN_MATERIAL_TATIL 				= col_integer(),
                                        IN_MATERIAL_IMPRESSO 			= col_integer(),
                                        IN_MATERIAL_AUDIO 				= col_integer(),
                                        IN_MATERIAL_BRAILLE 			= col_integer(),
                                        IN_MATERIAL_LIBRAS 				= col_integer(),
                                        IN_DISCIPLINA_LIBRAS 			= col_integer(),
                                        IN_TRADUTOR_LIBRAS 				= col_integer(),
                                        IN_GUIA_INTERPRETE 				= col_integer(),
                                        IN_RECURSOS_COMUNICACAO 		= col_integer(),
                                        IN_RECURSOS_INFORMATICA 		= col_integer(),
                                        IN_INTEGRAL						= col_integer(),
                                        IN_MATUTINO 					= col_integer(),
                                        IN_VESPERTINO 					= col_integer(),
                                        IN_NOTURNO 						= col_integer(),
                                        NU_INTEGRALIZACAO_INTEGRAL 		= col_number(),
                                        NU_INTEGRALIZACAO_MATUTINO 		= col_number(),
                                        NU_INTEGRALIZACAO_VESPERTINO	= col_number(),
                                        NU_INTEGRALIZACAO_NOTURNO 		= col_number(),
                                        NU_INTEGRALIZACAO_EAD 			= col_number(),
                                        IN_OFERECE_DISC_SEMI_PRES 		= col_integer(),
                                        NU_PERC_CARGA_SEMI_PRES 		= col_number(),
                                        IN_POSSUI_LABORATORIO 			= col_integer(),
                                        QT_INSC_VAGA_NOVA_INTEGRAL 		= col_integer(),
                                        QT_INSC_VAGA_NOVA_MATUTINO 		= col_integer(),
                                        QT_INSC_VAGA_NOVA_VESPERTINO	= col_integer(),
                                        QT_INSC_VAGA_NOVA_NOTURNO 		= col_integer(),
                                        QT_INSC_VAGA_NOVA_EAD 			= col_integer(),
                                        QT_INSC_VAGA_REMAN_INTEGRAL 	= col_integer(),
                                        QT_INSC_VAGA_REMAN_MATUTINO 	= col_integer(),
                                        QT_INSC_VAGA_REMAN_VESPERTINO 	= col_integer(),
                                        QT_INSC_VAGA_REMAN_NOTURNO 		= col_integer(),
                                        QT_INSC_VAGA_REMAN_EAD 			= col_integer(),
                                        QT_INSC_PROG_ESP_INTEGRAL 		= col_integer(),
                                        QT_INSC_PROG_ESP_MATUTINO 		= col_integer(),
                                        QT_INSC_PROG_ESP_VESPERTINO 	= col_integer(),
                                        QT_INSC_PROG_ESP_NOTURNO 		= col_integer(),
                                        QT_INSC_PROG_ESP_EAD 			= col_integer(),
                                        QT_INSC_PRINCIPAL_INTEGRAL 		= col_integer(),
                                        QT_INSC_PRINCIPAL_MATUTINO 		= col_integer(),
                                        QT_INSC_PRINCIPAL_VESPERTINO 	= col_integer(),
                                        QT_INSC_PRINCIPAL_NOTURNO 		= col_integer(),
                                        QT_INSC_PRINCIPAL_EAD 			= col_integer(),
                                        QT_INSC_OUTRA_VAGA_INTEGRAL 	= col_integer(),
                                        QT_INSC_OUTRA_VAGA_MATUTINO 	= col_integer(),
                                        QT_INSC_OUTRA_VAGA_VESPERTINO 	= col_integer(),
                                        QT_INSC_OUTRA_VAGA_NOTURNO 		= col_integer(),
                                        QT_INSC_OUTRA_VAGA_EAD 			= col_integer(),
                                        QT_INSC_ANUAL_INTEGRAL 			= col_integer(),
                                        QT_INSC_ANUAL_MATUTINO 			= col_integer(),
                                        QT_INSC_ANUAL_VESPERTINO 		= col_integer(),
                                        QT_INSC_ANUAL_NOTURNO 			= col_integer(),
                                        QT_INSC_ANUAL_EAD 				= col_integer(),
                                        QT_VAGAS_NOVAS_INTEGRAL 		= col_integer(),
                                        QT_VAGAS_NOVAS_MATUTINO 		= col_integer(),
                                        QT_VAGAS_NOVAS_VESPERTINO 		= col_integer(),
                                        QT_VAGAS_NOVAS_NOTURNO 			= col_integer(),
                                        QT_VAGAS_NOVAS_EAD 				= col_integer(),
                                        QT_VAGAS_REMAN_INTEGRAL 		= col_integer(),
                                        QT_VAGAS_REMAN_MATUTINO 		= col_integer(),
                                        QT_VAGAS_REMAN_VESPERTINO 		= col_integer(),
                                        QT_VAGAS_REMAN_NOTURNO 			= col_integer(),
                                        QT_VAGAS_REMAN_EAD 				= col_integer(),
                                        QT_VAGAS_PROG_ESP_INTEGRAL 		= col_integer(),
                                        QT_VAGAS_PROG_ESP_MATUTINO 		= col_integer(),
                                        QT_VAGAS_PROG_ESP_VESPERTINO 	= col_integer(),
                                        QT_VAGAS_PROG_ESP_NOTURNO 		= col_integer(),
                                        QT_VAGAS_PROG_ESP_EAD 			= col_integer(),
                                        QT_VAGAS_PRINCIPAL_INTEGRAL 	= col_integer(),
                                        QT_VAGAS_PRINCIPAL_MATUTINO 	= col_integer(),
                                        QT_VAGAS_PRINCIPAL_VESPERTINO 	= col_integer(),
                                        QT_VAGAS_PRINCIPAL_NOTURNO 		= col_integer(),
                                        QT_VAGAS_PRINCIPAL_EAD 			= col_integer(),
                                        QT_VAGAS_OUTRAS_INTEGRAL 		= col_integer(),
                                        QT_VAGAS_OUTRAS_MATUTINO 		= col_integer(),
                                        QT_VAGAS_OUTRAS_VESPERTINO 		= col_integer(),
                                        QT_VAGAS_OUTRAS_NOTURNO 		= col_integer(),
                                        QT_VAGAS_OUTRAS_EAD 			= col_integer(),
                                        QT_VAGAS_ANUAL_INTEGRAL 		= col_integer(),
                                        QT_VAGAS_ANUAL_MATUTINO 		= col_integer(),
                                        QT_VAGAS_ANUAL_VESPERTINO 		= col_integer(),
                                        QT_VAGAS_ANUAL_NOTURNO 			= col_integer(),
                                        QT_VAGAS_ANUAL_EAD 				= col_integer(),
                                        QT_MATRICULA_TOTAL 				= col_integer(),
                                        QT_CONCLUINTE_TOTAL 			= col_integer(),
                                        QT_INGRESSO_TOTAL 				= col_integer(),
                                        QT_INGRESSO_VAGA_NOVA 			= col_integer(),
                                        QT_INGRESSO_PROCESSO_SELETIVO 	= col_integer(),
                                        QT_VAGA_TOTAL 					= col_integer(),
                                        QT_INSCRITO_TOTAL 				= col_integer()
                       ), 
                       locale = locale(encoding = "ISO-8859-1"))

#tratando os dados e colunas n?o existentes
#
BaseCurso = BaseCurso %>% select(everything()) %>% 
  mutate(DS_SITUACAO = case_when(
    TP_SITUACAO == 1  ~ "EM ATIVIDADE",
    TP_SITUACAO == 2  ~ "EXTINTO",
    TP_SITUACAO == 3  ~ "EM EXTINCAO"),
    
    NO_GRAU_ACADEMICO = case_when(
      TP_GRAU_ACADEMICO == 1  ~ "BACHARELADO",
      TP_GRAU_ACADEMICO == 2  ~ "LICENCIATURA",
      TP_GRAU_ACADEMICO == 3  ~ "TECNOLOGICO",
      TP_GRAU_ACADEMICO == 4  ~ "BACHARELADO E LICENCIATURA"),
    
    NO_MODALIDADE_ENSINO = case_when(
      TP_MODALIDADE_ENSINO == 1  ~ "PRESENCIAL",
      TP_MODALIDADE_ENSINO == 2  ~ "CURSO A DISTANCIA"),
    
    NO_NIVEL_ACADEMICO = case_when(
      TP_NIVEL_ACADEMICO == 1  ~ "GRADUACAO",
      TP_NIVEL_ACADEMICO == 2  ~ "SEQUENCIAL"),
    
    NO_IN_GRATUITO = case_when(
      IN_GRATUITO == 0  ~ "NAO",
      IN_GRATUITO == 1  ~ "SIM"),
    
    NO_ATRIBUTO_INGRESSO = case_when(
      TP_ATRIBUTO_INGRESSO == 0  ~ "NORMAL",
      TP_ATRIBUTO_INGRESSO == 1  ~ "AREA BASICA DE INGRESSO",
      TP_ATRIBUTO_INGRESSO == 2  ~ "BACHARELADO OU LICENCIATURA")
  )

#FAZ JOIN COM CADASTRO DE MUNICIPIOS(SUBIR DATATABLE BaseMun)
BaseCurso = BaseCurso %>% 
  left_join(select(BaseMun, SGL_UF, DS_MESORREGIAO, DS_MICRORREGIAO, NOME_MUNICIPIO, LATITUDE, LONGITUDE, CO_MUNICIPIO), by = c("CO_MUNICIPIO" = "CO_MUNICIPIO"))


#REMOVER COLUNAS DESNECESS?RIAS
#BaseCurso = BaseCurso %>% select(-c(3,4,6,7,11,12,13,14,15,16,17))

#salvando no banco de dados
saveRDS(BaseCurso, "./data/curso_2018_data.rds")

#liberando vari?vel
rm(BaseMun)
rm(BaseCurso)

#leitura base IES - 2019

BaseMun = readRDS("./data/cad_municipios_data.rds")

BaseCurso = read_delim("./raw-data/SUP_CURSO_2019.CSV", 
                     "|", 
                     escape_double = FALSE, 
                     col_types = cols(NU_ANO_CENSO 					= col_integer(),
                                      CO_IES 							= col_integer(),
                                      TP_CATEGORIA_ADMINISTRATIVA 	= col_integer(),
                                      TP_ORGANIZACAO_ACADEMICA 		= col_integer(),
                                      CO_LOCAL_OFERTA 				= col_integer(),
                                      CO_UF 							= col_integer(),
                                      CO_MUNICIPIO 					= col_integer(),
                                      IN_CAPITAL 						= col_integer(),
                                      CO_CURSO 						= col_integer(),
                                      NO_CURSO 						= col_character(),
                                      TP_SITUACAO 					= col_integer(),
                                      CO_CINE_ROTULO 					= col_character(),
                                      TP_GRAU_ACADEMICO 				= col_integer(),
                                      TP_MODALIDADE_ENSINO 			= col_integer(),
                                      TP_NIVEL_ACADEMICO 				= col_integer(),
                                      IN_GRATUITO 					= col_integer(),
                                      TP_ATRIBUTO_INGRESSO 			= col_integer(),
                                      NU_CARGA_HORARIA 				= col_integer(),
                                      DT_INICIO_FUNCIONAMENTO 		= col_character(),
                                      DT_AUTORIZACAO_CURSO 			= col_character(),
                                      IN_AJUDA_DEFICIENTE 			= col_integer(),
                                      IN_MATERIAL_DIGITAL 			= col_integer(),
                                      IN_MATERIAL_AMPLIADO 			= col_integer(),
                                      IN_MATERIAL_TATIL 				= col_integer(),
                                      IN_MATERIAL_IMPRESSO 			= col_integer(),
                                      IN_MATERIAL_AUDIO 				= col_integer(),
                                      IN_MATERIAL_BRAILLE 			= col_integer(),
                                      IN_MATERIAL_LIBRAS 				= col_integer(),
                                      IN_DISCIPLINA_LIBRAS 			= col_integer(),
                                      IN_TRADUTOR_LIBRAS 				= col_integer(),
                                      IN_GUIA_INTERPRETE 				= col_integer(),
                                      IN_RECURSOS_COMUNICACAO 		= col_integer(),
                                      IN_RECURSOS_INFORMATICA 		= col_integer(),
                                      IN_INTEGRAL						= col_integer(),
                                      IN_MATUTINO 					= col_integer(),
                                      IN_VESPERTINO 					= col_integer(),
                                      IN_NOTURNO 						= col_integer(),
                                      NU_INTEGRALIZACAO_INTEGRAL 		= col_number(),
                                      NU_INTEGRALIZACAO_MATUTINO 		= col_number(),
                                      NU_INTEGRALIZACAO_VESPERTINO	= col_number(),
                                      NU_INTEGRALIZACAO_NOTURNO 		= col_number(),
                                      NU_INTEGRALIZACAO_EAD 			= col_number(),
                                      IN_OFERECE_DISC_SEMI_PRES 		= col_integer(),
                                      NU_PERC_CARGA_SEMI_PRES 		= col_number(),
                                      IN_POSSUI_LABORATORIO 			= col_integer(),
                                      QT_INSC_VAGA_NOVA_INTEGRAL 		= col_integer(),
                                      QT_INSC_VAGA_NOVA_MATUTINO 		= col_integer(),
                                      QT_INSC_VAGA_NOVA_VESPERTINO	= col_integer(),
                                      QT_INSC_VAGA_NOVA_NOTURNO 		= col_integer(),
                                      QT_INSC_VAGA_NOVA_EAD 			= col_integer(),
                                      QT_INSC_VAGA_REMAN_INTEGRAL 	= col_integer(),
                                      QT_INSC_VAGA_REMAN_MATUTINO 	= col_integer(),
                                      QT_INSC_VAGA_REMAN_VESPERTINO 	= col_integer(),
                                      QT_INSC_VAGA_REMAN_NOTURNO 		= col_integer(),
                                      QT_INSC_VAGA_REMAN_EAD 			= col_integer(),
                                      QT_INSC_PROG_ESP_INTEGRAL 		= col_integer(),
                                      QT_INSC_PROG_ESP_MATUTINO 		= col_integer(),
                                      QT_INSC_PROG_ESP_VESPERTINO 	= col_integer(),
                                      QT_INSC_PROG_ESP_NOTURNO 		= col_integer(),
                                      QT_INSC_PROG_ESP_EAD 			= col_integer(),
                                      QT_INSC_PRINCIPAL_INTEGRAL 		= col_integer(),
                                      QT_INSC_PRINCIPAL_MATUTINO 		= col_integer(),
                                      QT_INSC_PRINCIPAL_VESPERTINO 	= col_integer(),
                                      QT_INSC_PRINCIPAL_NOTURNO 		= col_integer(),
                                      QT_INSC_PRINCIPAL_EAD 			= col_integer(),
                                      QT_INSC_OUTRA_VAGA_INTEGRAL 	= col_integer(),
                                      QT_INSC_OUTRA_VAGA_MATUTINO 	= col_integer(),
                                      QT_INSC_OUTRA_VAGA_VESPERTINO 	= col_integer(),
                                      QT_INSC_OUTRA_VAGA_NOTURNO 		= col_integer(),
                                      QT_INSC_OUTRA_VAGA_EAD 			= col_integer(),
                                      QT_INSC_ANUAL_INTEGRAL 			= col_integer(),
                                      QT_INSC_ANUAL_MATUTINO 			= col_integer(),
                                      QT_INSC_ANUAL_VESPERTINO 		= col_integer(),
                                      QT_INSC_ANUAL_NOTURNO 			= col_integer(),
                                      QT_INSC_ANUAL_EAD 				= col_integer(),
                                      QT_VAGAS_NOVAS_INTEGRAL 		= col_integer(),
                                      QT_VAGAS_NOVAS_MATUTINO 		= col_integer(),
                                      QT_VAGAS_NOVAS_VESPERTINO 		= col_integer(),
                                      QT_VAGAS_NOVAS_NOTURNO 			= col_integer(),
                                      QT_VAGAS_NOVAS_EAD 				= col_integer(),
                                      QT_VAGAS_REMAN_INTEGRAL 		= col_integer(),
                                      QT_VAGAS_REMAN_MATUTINO 		= col_integer(),
                                      QT_VAGAS_REMAN_VESPERTINO 		= col_integer(),
                                      QT_VAGAS_REMAN_NOTURNO 			= col_integer(),
                                      QT_VAGAS_REMAN_EAD 				= col_integer(),
                                      QT_VAGAS_PROG_ESP_INTEGRAL 		= col_integer(),
                                      QT_VAGAS_PROG_ESP_MATUTINO 		= col_integer(),
                                      QT_VAGAS_PROG_ESP_VESPERTINO 	= col_integer(),
                                      QT_VAGAS_PROG_ESP_NOTURNO 		= col_integer(),
                                      QT_VAGAS_PROG_ESP_EAD 			= col_integer(),
                                      QT_VAGAS_PRINCIPAL_INTEGRAL 	= col_integer(),
                                      QT_VAGAS_PRINCIPAL_MATUTINO 	= col_integer(),
                                      QT_VAGAS_PRINCIPAL_VESPERTINO 	= col_integer(),
                                      QT_VAGAS_PRINCIPAL_NOTURNO 		= col_integer(),
                                      QT_VAGAS_PRINCIPAL_EAD 			= col_integer(),
                                      QT_VAGAS_OUTRAS_INTEGRAL 		= col_integer(),
                                      QT_VAGAS_OUTRAS_MATUTINO 		= col_integer(),
                                      QT_VAGAS_OUTRAS_VESPERTINO 		= col_integer(),
                                      QT_VAGAS_OUTRAS_NOTURNO 		= col_integer(),
                                      QT_VAGAS_OUTRAS_EAD 			= col_integer(),
                                      QT_VAGAS_ANUAL_INTEGRAL 		= col_integer(),
                                      QT_VAGAS_ANUAL_MATUTINO 		= col_integer(),
                                      QT_VAGAS_ANUAL_VESPERTINO 		= col_integer(),
                                      QT_VAGAS_ANUAL_NOTURNO 			= col_integer(),
                                      QT_VAGAS_ANUAL_EAD 				= col_integer(),
                                      QT_MATRICULA_TOTAL 				= col_integer(),
                                      QT_CONCLUINTE_TOTAL 			= col_integer(),
                                      QT_INGRESSO_TOTAL 				= col_integer(),
                                      QT_INGRESSO_VAGA_NOVA 			= col_integer(),
                                      QT_INGRESSO_PROCESSO_SELETIVO 	= col_integer(),
                                      QT_VAGA_TOTAL 					= col_integer(),
                                      QT_INSCRITO_TOTAL 				= col_integer()
                     ), 
                     locale = locale(encoding = "ISO-8859-1"))

#tratando os dados e colunas n?o existentes
#
BaseCurso = BaseCurso %>% select(everything()) %>% 
  mutate(DS_SITUACAO = case_when(
      TP_SITUACAO == 1  ~ "EM ATIVIDADE",
      TP_SITUACAO == 2  ~ "EXTINTO",
      TP_SITUACAO == 3  ~ "EM EXTINCAO"),
    
    NO_GRAU_ACADEMICO = case_when(
      TP_GRAU_ACADEMICO == 1  ~ "BACHARELADO",
      TP_GRAU_ACADEMICO == 2  ~ "LICENCIATURA",
      TP_GRAU_ACADEMICO == 3  ~ "TECNOLOGICO",
      TP_GRAU_ACADEMICO == 4  ~ "BACHARELADO E LICENCIATURA"),
      
    NO_MODALIDADE_ENSINO = case_when(
      TP_MODALIDADE_ENSINO == 1  ~ "PRESENCIAL",
      TP_MODALIDADE_ENSINO == 2  ~ "CURSO A DISTANCIA"),
    
    NO_NIVEL_ACADEMICO = case_when(
      TP_NIVEL_ACADEMICO == 1  ~ "GRADUACAO",
      TP_NIVEL_ACADEMICO == 2  ~ "SEQUENCIAL"),
    
    NO_IN_GRATUITO = case_when(
      IN_GRATUITO == 0  ~ "NAO",
      IN_GRATUITO == 1  ~ "SIM"),
    
    NO_ATRIBUTO_INGRESSO = case_when(
      TP_ATRIBUTO_INGRESSO == 0  ~ "NORMAL",
      TP_ATRIBUTO_INGRESSO == 1  ~ "AREA BASICA DE INGRESSO",
      TP_ATRIBUTO_INGRESSO == 2  ~ "BACHARELADO OU LICENCIATURA")
  )

#FAZ JOIN COM CADASTRO DE MUNICIPIOS(SUBIR DATATABLE BaseMun)
BaseCurso = BaseCurso %>% 
  left_join(select(BaseMun, SGL_UF, DS_MESORREGIAO, DS_MICRORREGIAO, NOME_MUNICIPIO, LATITUDE, LONGITUDE, CO_MUNICIPIO), by = c("CO_MUNICIPIO" = "CO_MUNICIPIO"))


#REMOVER COLUNAS DESNECESS?RIAS
#BaseCurso = BaseCurso %>% select(-c(3,4,6,7,11,12,13,14,15,16,17))

#salvando no banco de dados
saveRDS(BaseCurso, "./data/curso_2019_data.rds")

#liberando vari?vel
rm(BaseMun)
rm(BaseCurso)
#recuperando para trabalho
BaseCurso = readRDS("./data/curso_2019_data.rds")



#trabalhar com dados reduzidos
#Base5perc <- Base %>% sample_frac(size = .05)
#saveRDS(Base5perc, "ArquivoBaseRed.rds")
#BaseReduzida<-readRDS("ArquivoBaseRed.rds")


















