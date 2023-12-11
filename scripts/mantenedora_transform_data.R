#**************************************************************
#***************  PROJETO RENTABILIDADE NA PANDEMIA   *********
#**********          DISSERTAÇÃO DE MESTRADO          *********
#*********    MARCIO FREIRE      06/09/2021           *********
#********** CARGA E TRATAMENTO DOS DADOS BRUTOS       *********
#********   MICRODADOS CENSO SUPERIOR 2019 E 2020     *********
#**************************************************************
#* TRANSFORMAÇÃO DOS DADOS EXTRAIDOS
#************************************************************** 

#install.packages("readr")
#install.packages("dplyr")
#install.packages("tidyr")
#install.packages("tibble")

library(readr)
library(dplyr)
library(tidyverse)
library(tibble)
library(lubridate)
library(ggplot2)

#para corrigir a visualização dos numéricos grandes.
options(digits=12)

#*** TRATANDO, EXTRAINDO E CONVERTENDO 2019
#*carga dos dados tratados por ies_convert_data
mant_agrup = readRDS("./data/mant_agrupado_data.rds")
mant_agrup = mant_agrup %>% select(everything()) %>% 
              mutate(VL_RENTAB = (VL_RECEITA_PROPRIA+VL_RECEITA_TRANSFERENCIA+VL_RECEITA_OUTRA)-
                                 (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+VL_DESPESA_PESSOAL_ENCARGO+
                                  VL_DESPESA_CUSTEIO+VL_DESPESA_INVESTIMENTO+VL_DESPESA_PESQUISA+VL_DESPESA_OUTRA),
                     PERC_RENTAB_BRUTA = 100*(VL_RENTAB/(VL_RECEITA_PROPRIA+VL_RECEITA_TRANSFERENCIA+VL_RECEITA_OUTRA)),
                     TOTAL_MATRICULAS = QTD_ALUNO_PRESENCIAL+QTD_ALUNO_EAD,
                     MODALIDADE_PRINCIPAL = ifelse(QTD_ALUNO_EAD>QTD_ALUNO_PRESENCIAL, 'EAD', "PRES"))
#write.csv(mant_agrup, file = "ValidMant.csv", sep = ";", na = "")

#classificar as mantenedoras por porte SEMESP

#fazer a análise estatística básica
