#**************************************************************
#***************  PROJETO RENTABILIDADE NA PANDEMIA   *********
#**********          DISSERTAÇÃO DE MESTRADO          *********
#*********    MARCIO FREIRE      06/09/2021           *********
#********** CARGA E TRATAMENTO DOS DADOS BRUTOS       *********
#********   MICRODADOS CENSO SUPERIOR 18,19 E 2020    *********
#**************************************************************
#* TRATAMENTO/EXTRAÇÃO/CONVERSÃO - VALORES FINANCEIROS DAS IES*

#install.packages("readr")
#install.packages("dplyr")
#install.packages("tidyr")
#install.packages("tibble")

library(readr)
library(dplyr)
library(tidyverse)
library(tibble)
library(lubridate)
#para corrigir a visualização dos numéricos grandes.
options(digits=14)

#*** TRATANDO, EXTRAINDO E CONVERTENDO 2017
#*carga dos dados 2019 importados por ies_import_data
ies_2017_full = readRDS("./data/ies_2017_data.rds")
#* SELECIONAR CAMPOS FINANCEIROS E AGRUPAMENTOS, LOCALIZAÇÃO, IDENTIFICAÇÃO DA IES.
ies_2017_ext = ies_2017_full %>% select(c(1,2,3,5,6,48,49,11,50,51,52,53,54,55,56,37, 38,39,
                                          40,41,42,43,44,45,46,47,13))
rm(ies_2017_full)

#* CRIAR COLUNAS COM TOTAL DE DOCENTES ATIVOS
#* 
docentes_2017_full = readRDS("./data/docente_2017_data.rds")

docentes_2017_consolidado_IES = docentes_2017_full %>% 
  select(c(1,2,7)) %>%         #pega somente ano censo, co_ies e situacao
  filter(TP_SITUACAO == 1) %>% #filtra somente os ativos
  group_by(NU_ANO_CENSO, CO_IES) %>% 
  summarise(QTD_DOCENTES = n()) #conta os registros

ies_2017_ext = ies_2017_ext %>% select(everything()) %>% 
  left_join(docentes_2017_consolidado_IES, QTD_DOCENTES, by = c("NU_ANO_CENSO" = "NU_ANO_CENSO", "CO_IES" = "CO_IES"))

rm(docentes_2017_consolidado_IES)
rm(docentes_2017_full)
#* CRIAR COLUNAS COM TOTAL DE ALUNOS ATIVOS PRESENCIAL E EAD
#* 
alunos_2017_full = readRDS("./data/aluno_2017_data.rds")

alunos_2017_consolidado_IES = alunos_2017_full %>% 
  select(c(1,2,8,9,10,42)) %>%         #pega somente ano censo, co_ies e situacao
  filter(TP_SITUACAO %in% c(2,6), TP_NIVEL_ACADEMICO == 1) %>% #filtra somente os ativos e formados
  group_by(NU_ANO_CENSO, CO_IES) %>% 
  summarise(QTD_ALUNO_PRESENCIAL = sum(TP_MODALIDADE_ENSINO == 1), QTD_ALUNO_EAD = sum(TP_MODALIDADE_ENSINO == 2)) #conta os registros

ies_2017_ext = ies_2017_ext %>% select(everything()) %>% 
  left_join(alunos_2017_consolidado_IES, select(QTD_ALUNO_PRESENCIAL, QTD_ALUNO_EAD), by = c("NU_ANO_CENSO" = "NU_ANO_CENSO", "CO_IES" = "CO_IES"))

saveRDS(ies_2017_ext,"./data/ies_consolidado_2017_data.rds")
rm(alunos_2017_consolidado_IES)
rm(alunos_2017_full)


#*** TRATANDO, EXTRAINDO E CONVERTENDO 2018
#*carga dos dados 2019 importados por ies_import_data
ies_2018_full = readRDS("./data/ies_2018_data.rds")
#* SELECIONAR CAMPOS FINANCEIROS E AGRUPAMENTOS, LOCALIZAÇÃO, IDENTIFICAÇÃO DA IES.
ies_2018_ext = ies_2018_full %>% select(c(1,2,3,5,6,49,50,11,51,52,53,54,55,56,57,38, 39,40,
                                          41,42,43,44,45,46,47,48,13))
rm(ies_2018_full)

#* CRIAR COLUNAS COM TOTAL DE DOCENTES ATIVOS
#* 
docentes_2018_full = readRDS("./data/docente_2018_data.rds")
docentes_2018_consolidado_IES = docentes_2018_full %>% 
  select(c(1,2,7)) %>%         #pega somente ano censo, co_ies e situacao
  filter(TP_SITUACAO == 1) %>% #filtra somente os ativos
  group_by(NU_ANO_CENSO, CO_IES) %>% 
  summarise(QTD_DOCENTES = n()) #conta os registros
ies_2018_ext = ies_2018_ext %>% select(everything()) %>% 
  left_join(docentes_2018_consolidado_IES, QTD_DOCENTES, by = c("NU_ANO_CENSO" = "NU_ANO_CENSO", "CO_IES" = "CO_IES"))

rm(docentes_2018_consolidado_IES)
rm(docentes_2018_full)
#* CRIAR COLUNAS COM TOTAL DE ALUNOS ATIVOS PRESENCIAL E EAD
#* 
alunos_2018_full = readRDS("./data/aluno_2018_data.rds")

alunos_2018_consolidado_IES = alunos_2018_full %>% 
  select(c(1,2,8,9,10,39)) %>%         #pega somente ano censo, co_ies e situacao
  filter(TP_SITUACAO %in% c(2,6), TP_NIVEL_ACADEMICO == 1) %>% #filtra somente os ativos e formados
  group_by(NU_ANO_CENSO, CO_IES) %>% 
  summarise(QTD_ALUNO_PRESENCIAL = sum(TP_MODALIDADE_ENSINO == 1), QTD_ALUNO_EAD = sum(TP_MODALIDADE_ENSINO == 2)) #conta os registros
ies_2018_ext = ies_2018_ext %>% select(everything()) %>% 
  left_join(alunos_2018_consolidado_IES, select(QTD_ALUNO_PRESENCIAL, QTD_ALUNO_EAD), by = c("NU_ANO_CENSO" = "NU_ANO_CENSO", "CO_IES" = "CO_IES"))

saveRDS(ies_2018_ext,"./data/ies_consolidado_2018_data.rds")
rm(alunos_2018_consolidado_IES)
rm(alunos_2018_full)



#*** TRATANDO, EXTRAINDO E CONVERTENDO 2019
#*carga dos dados 2019 importados por ies_import_data
ies_2019_full = readRDS("./data/ies_2019_data.rds")
#* SELECIONAR CAMPOS FINANCEIROS E AGRUPAMENTOS, LOCALIZAÇÃO, IDENTIFICAÇÃO DA IES.
ies_2019_ext = ies_2019_full %>% select(c(1,2,3,5,6,49,50,11,51,52,53,54,55,56,57,38, 39,40,
                                          41,42,43,44,45,46,47,48,13))
rm(ies_2019_full)

#* CRIAR COLUNAS COM TOTAL DE DOCENTES ATIVOS
#* 
docentes_2019_full = readRDS("./data/docente_2019_data.rds")
docentes_2019_consolidado_IES = docentes_2019_full %>% 
                                select(c(1,2,7)) %>%         #pega somente ano censo, co_ies e situacao
                                filter(TP_SITUACAO == 1) %>% #filtra somente os ativos
                                group_by(NU_ANO_CENSO, CO_IES) %>% 
                                summarise(QTD_DOCENTES = n()) #conta os registros
ies_2019_ext = ies_2019_ext %>% select(everything()) %>% 
                left_join(docentes_2019_consolidado_IES, QTD_DOCENTES, by = c("NU_ANO_CENSO" = "NU_ANO_CENSO", "CO_IES" = "CO_IES"))

rm(docentes_2019_consolidado_IES)
rm(docentes_2019_full)
#* CRIAR COLUNAS COM TOTAL DE ALUNOS ATIVOS PRESENCIAL E EAD
#* 

alunos_2019_full = readRDS("./data/aluno_2019_data.rds")

alunos_2019_consolidado_IES = alunos_2019_full %>% 
  select(c(1,2,8,9,10,39)) %>%         #pega somente ano censo, co_ies e situacao
  filter(TP_SITUACAO %in% c(2,6), TP_NIVEL_ACADEMICO == 1) %>% #filtra somente os ativos e formados
  group_by(NU_ANO_CENSO, CO_IES) %>% 
  summarise(QTD_ALUNO_PRESENCIAL = sum(TP_MODALIDADE_ENSINO == 1), QTD_ALUNO_EAD = sum(TP_MODALIDADE_ENSINO == 2)) #conta os registros
ies_2019_ext = ies_2019_ext %>% select(everything()) %>% 
  left_join(alunos_2019_consolidado_IES, select(QTD_ALUNO_PRESENCIAL, QTD_ALUNO_EAD), by = c("NU_ANO_CENSO" = "NU_ANO_CENSO", "CO_IES" = "CO_IES"))
rm(alunos_2019_consolidado_IES)
rm(alunos_2019_full)

 saveRDS(ies_2019_ext,"./data/ies_consolidado_2019_data.rds")










