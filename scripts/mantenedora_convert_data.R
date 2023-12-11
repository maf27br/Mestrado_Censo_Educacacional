#**************************************************************
#***************  PROJETO RENTABILIDADE NA PANDEMIA   *********
#**********          DISSERTAÇÃO DE MESTRADO          *********
#*********    MARCIO FREIRE      06/09/2021           *********
#********** CARGA E TRATAMENTO DOS DADOS BRUTOS       *********
#********   MICRODADOS CENSO SUPERIOR 2019 E 2020     *********
#**************************************************************
#* TRATAMENTO/EXTRAÇÃO - VALORES FINANCEIROS DAS MANTENEDORAS *
#* agrupamento por mantenedora, cada uma c/ varias IES mantidas
#* única maneira de análise de valores devido aos agrupmamentos 
#* existentes. Neste modelo, fica sem infos de localização.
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

#para corrigir a visualização dos numéricos grandes.
options(digits=12)

#*** TRATANDO, EXTRAINDO E CONVERTENDO 2019
#*carga dos dados tratados por ies_convert_data
ies_2017_ext = readRDS("./data/ies_consolidado_2017_data.rds")
ies_2019_ext = readRDS("./data/ies_consolidado_2019_data.rds")
ies_2018_ext = readRDS("./data/ies_consolidado_2018_data.rds")

# deixando somente as privadas
ies_2017_ext = ies_2017_ext %>% filter(NO_CATEGORIA_ADMINISTRATIVA %in% c("PRIVADA COM FINS LUCRATIVOS", "PRIVADA SEM FINS LUCRATIVOS"))
ies_2018_ext = ies_2018_ext %>% filter(NO_CATEGORIA_ADMINISTRATIVA %in% c("PRIVADA COM FINS LUCRATIVOS", "PRIVADA SEM FINS LUCRATIVOS"))
ies_2019_ext = ies_2019_ext %>% filter(NO_CATEGORIA_ADMINISTRATIVA %in% c("PRIVADA COM FINS LUCRATIVOS", "PRIVADA SEM FINS LUCRATIVOS"))

#primeiro selecionar TP_REFERENTE == 2 e somar todos os campos
tpr2_2017 = ies_2017_ext %>% select(c(1,4,5,16, 17:30)) %>% filter(TP_REFERENTE == 2) %>% select(-c(4))
tpr2_2017 = aggregate(.~NU_ANO_CENSO+CO_MANTENEDORA+NO_MANTENEDORA, tpr2_2017, sum)

tpr2_2018 = ies_2018_ext %>% select(c(1,4,5,16, 17:30)) %>% filter(TP_REFERENTE == 2) %>% select(-c(4))
tpr2_2018 = aggregate(.~NU_ANO_CENSO+CO_MANTENEDORA+NO_MANTENEDORA, tpr2_2018, sum)

tpr2_2019 = ies_2019_ext %>% select(c(1,4,5,16, 17:30)) %>% filter(TP_REFERENTE == 2) %>% select(-c(4))
tpr2_2019 = aggregate(.~NU_ANO_CENSO+CO_MANTENEDORA+NO_MANTENEDORA, tpr2_2019, sum)

#segundo passo, selecionar TP_REFERENTE == 1 e usar media para valores financeiros e soma para outros
tpr1_2017 = ies_2017_ext %>% 
   select(c(1,4,5,16, 17:30)) %>% 
   filter(TP_REFERENTE == 1) %>% 
   select(-c(4)) %>% 
   group_by(NU_ANO_CENSO, CO_MANTENEDORA,NO_MANTENEDORA) %>% 
   summarise(VL_RECEITA_PROPRIA         = mean(VL_RECEITA_PROPRIA),
             VL_RECEITA_TRANSFERENCIA   = mean (VL_RECEITA_TRANSFERENCIA),
             VL_RECEITA_OUTRA           = mean(VL_RECEITA_OUTRA),
             VL_DESPESA_PESSOAL_DOCENTE = mean(VL_DESPESA_PESSOAL_DOCENTE),
             VL_DESPESA_PESSOAL_TECNICO = mean(VL_DESPESA_PESSOAL_TECNICO),
             VL_DESPESA_PESSOAL_ENCARGO = mean(VL_DESPESA_PESSOAL_ENCARGO),
             VL_DESPESA_CUSTEIO         = mean(VL_DESPESA_CUSTEIO),
             VL_DESPESA_INVESTIMENTO    = mean(VL_DESPESA_INVESTIMENTO),
             VL_DESPESA_PESQUISA        = mean(VL_DESPESA_PESQUISA),
             VL_DESPESA_OUTRA           = mean(VL_DESPESA_OUTRA),
             QT_TEC_TOTAL               = sum(QT_TEC_TOTAL),
             QTD_DOCENTES               = sum(QTD_DOCENTES),
             QTD_ALUNO_PRESENCIAL       = sum(QTD_ALUNO_PRESENCIAL),
             QTD_ALUNO_EAD              = sum(QTD_ALUNO_EAD))

tpr1_2018 = ies_2018_ext %>% 
   select(c(1,4,5,16, 17:30)) %>% 
   filter(TP_REFERENTE == 1) %>% 
   select(-c(4)) %>% 
   group_by(NU_ANO_CENSO, CO_MANTENEDORA,NO_MANTENEDORA) %>% 
   summarise(VL_RECEITA_PROPRIA         = mean(VL_RECEITA_PROPRIA),
             VL_RECEITA_TRANSFERENCIA   = mean (VL_RECEITA_TRANSFERENCIA),
             VL_RECEITA_OUTRA           = mean(VL_RECEITA_OUTRA),
             VL_DESPESA_PESSOAL_DOCENTE = mean(VL_DESPESA_PESSOAL_DOCENTE),
             VL_DESPESA_PESSOAL_TECNICO = mean(VL_DESPESA_PESSOAL_TECNICO),
             VL_DESPESA_PESSOAL_ENCARGO = mean(VL_DESPESA_PESSOAL_ENCARGO),
             VL_DESPESA_CUSTEIO         = mean(VL_DESPESA_CUSTEIO),
             VL_DESPESA_INVESTIMENTO    = mean(VL_DESPESA_INVESTIMENTO),
             VL_DESPESA_PESQUISA        = mean(VL_DESPESA_PESQUISA),
             VL_DESPESA_OUTRA           = mean(VL_DESPESA_OUTRA),
             QT_TEC_TOTAL               = sum(QT_TEC_TOTAL),
             QTD_DOCENTES               = sum(QTD_DOCENTES),
             QTD_ALUNO_PRESENCIAL       = sum(QTD_ALUNO_PRESENCIAL),
             QTD_ALUNO_EAD              = sum(QTD_ALUNO_EAD))

tpr1_2019 = ies_2019_ext %>% 
      select(c(1,4,5,16, 17:30)) %>% 
      filter(TP_REFERENTE == 1) %>% 
      select(-c(4)) %>% 
      group_by(NU_ANO_CENSO, CO_MANTENEDORA,NO_MANTENEDORA) %>% 
      summarise(VL_RECEITA_PROPRIA         = mean(VL_RECEITA_PROPRIA),
                VL_RECEITA_TRANSFERENCIA   = mean (VL_RECEITA_TRANSFERENCIA),
                VL_RECEITA_OUTRA           = mean(VL_RECEITA_OUTRA),
                VL_DESPESA_PESSOAL_DOCENTE = mean(VL_DESPESA_PESSOAL_DOCENTE),
                VL_DESPESA_PESSOAL_TECNICO = mean(VL_DESPESA_PESSOAL_TECNICO),
                VL_DESPESA_PESSOAL_ENCARGO = mean(VL_DESPESA_PESSOAL_ENCARGO),
                VL_DESPESA_CUSTEIO         = mean(VL_DESPESA_CUSTEIO),
                VL_DESPESA_INVESTIMENTO    = mean(VL_DESPESA_INVESTIMENTO),
                VL_DESPESA_PESQUISA        = mean(VL_DESPESA_PESQUISA),
                VL_DESPESA_OUTRA           = mean(VL_DESPESA_OUTRA),
                QT_TEC_TOTAL               = sum(QT_TEC_TOTAL),
                QTD_DOCENTES               = sum(QTD_DOCENTES),
                QTD_ALUNO_PRESENCIAL       = sum(QTD_ALUNO_PRESENCIAL),
                QTD_ALUNO_EAD              = sum(QTD_ALUNO_EAD))
              
#terceiro passo, juntar as 2 anteriores e somar novamente os campos de valores
mant_2017_agrupado = union_all(tpr1_2017, tpr2_2017)
mant_2017_agrupado = aggregate(.~NU_ANO_CENSO+CO_MANTENEDORA+NO_MANTENEDORA, mant_2017_agrupado, sum)

mant_2018_agrupado = union_all(tpr1_2018, tpr2_2018)
mant_2018_agrupado = aggregate(.~NU_ANO_CENSO+CO_MANTENEDORA+NO_MANTENEDORA, mant_2018_agrupado, sum)

mant_2019_agrupado = union_all(tpr1_2019, tpr2_2019)
mant_2019_agrupado = aggregate(.~NU_ANO_CENSO+CO_MANTENEDORA+NO_MANTENEDORA, mant_2019_agrupado, sum)
#validação com dados de matriculas divulgado em graduação privada (6.523.678)
total_2017 = sum(mant_2017_agrupado$QTD_ALUNO_PRESENCIAL+mant_2017_agrupado$QTD_ALUNO_EAD)
total_2018 = sum(mant_2018_agrupado$QTD_ALUNO_PRESENCIAL+mant_2018_agrupado$QTD_ALUNO_EAD)
total_2019 = sum(mant_2019_agrupado$QTD_ALUNO_PRESENCIAL+mant_2019_agrupado$QTD_ALUNO_EAD)

#salvando dataset
saveRDS(mant_2017_agrupado,"./data/mant_2017_agrupado_data.rds")
rm(mant_2017_agrupado)
saveRDS(mant_2018_agrupado,"./data/mant_2018_agrupado_data.rds")
rm(mant_2018_agrupado)
saveRDS(mant_2019_agrupado,"./data/mant_2019_agrupado_data.rds")
rm(mant_2019_agrupado)
rm(ies_2017_ext)
rm(tpr1_2017)
rm(tpr2_2017)
rm(ies_2018_ext)
rm(tpr1_2018)
rm(tpr2_2018)
rm(ies_2019_ext)
rm(tpr1_2019)
rm(tpr2_2019)
rm(total_2017)
rm(total_2018)
rm(total_2019)



