#**************************************************************
#***************  PROJETO RENTABILIDADE NA PANDEMIA   *********
#**********          DISSERTAÇÃO DE MESTRADO          *********
#*********    MARCIO FREIRE      06/09/2021           *********
#********** CARGA E TRATAMENTO DOS DADOS BRUTOS       *********
#********   MICRODADOS CENSO SUPERIOR 17, 18, 19 E 2020   *********
#**************************************************************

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
#para corrigir a visualização dos numéricos grandes.
options(digits=12)

#IMPORTACAO DAS IES - 2017

#importa já qualificando as variáveis
BaseIES = read_delim("./raw-data/SUP_IES_2017.CSV", 
                     "|", 
                     escape_double = FALSE, 
                     col_types = cols(NU_ANO_CENSO= col_integer(),
                                      CO_IES = col_integer(),
                                      NO_IES = col_character(),
                                      SG_IES = col_character(),
                                      CO_MANTENEDORA = col_integer(),
                                      NO_MANTENEDORA = col_character(),
                                      TP_CATEGORIA_ADMINISTRATIVA = col_integer(),
                                      TP_ORGANIZACAO_ACADEMICA = col_integer(),
                                      CO_REGIAO = col_integer(),
                                      CO_UF = col_integer(),
                                      CO_MUNICIPIO = col_integer(),
                                      IN_CAPITAL = col_integer(),
                                      QT_TEC_TOTAL = col_integer(),
                                      QT_TEC_FUNDAMENTAL_INCOMP_FEM = col_integer(),
                                      QT_TEC_FUNDAMENTAL_INCOMP_MASC = col_integer(),
                                      QT_TEC_FUNDAMENTAL_COMP_FEM = col_integer(),
                                      QT_TEC_FUNDAMENTAL_COMP_MASC = col_integer(),
                                      QT_TEC_MEDIO_FEM = col_integer(),
                                      QT_TEC_MEDIO_MASC = col_integer(),
                                      QT_TEC_SUPERIOR_FEM = col_integer(),
                                      QT_TEC_SUPERIOR_MASC = col_integer(),
                                      QT_TEC_ESPECIALIZACAO_FEM = col_integer(),
                                      QT_TEC_ESPECIALIZACAO_MASC = col_integer(),
                                      QT_TEC_MESTRADO_FEM = col_integer(),
                                      QT_TEC_MESTRADO_MASC = col_integer(),
                                      QT_TEC_DOUTORADO_FEM = col_integer(),
                                      QT_TEC_DOUTORADO_MASC = col_integer(),
                                      IN_ACESSO_PORTAL_CAPES = col_integer(),
                                      IN_ACESSO_OUTRAS_BASES = col_integer(),
                                      #IN_ASSINA_OUTRA_BASE = col_integer(),
                                      IN_REPOSITORIO_INSTITUCIONAL = col_integer(),
                                      IN_BUSCA_INTEGRADA = col_integer(),
                                      IN_SERVICO_INTERNET = col_integer(),
                                      IN_PARTICIPA_REDE_SOCIAL = col_integer(),
                                      IN_CATALOGO_ONLINE = col_integer(),
                                      QT_PERIODICO_ELETRONICO = col_integer(),
                                      QT_LIVRO_ELETRONICO = col_integer(),
                                      TP_REFERENTE = col_integer(),
                                      VL_RECEITA_PROPRIA = col_double(),
                                      VL_RECEITA_TRANSFERENCIA = col_double(),
                                      VL_RECEITA_OUTRA = col_double(),
                                      VL_DESPESA_PESSOAL_DOCENTE = col_double(),
                                      VL_DESPESA_PESSOAL_TECNICO = col_double(),
                                      VL_DESPESA_PESSOAL_ENCARGO = col_double(),
                                      VL_DESPESA_CUSTEIO = col_double(),
                                      VL_DESPESA_INVESTIMENTO = col_double(),
                                      VL_DESPESA_PESQUISA = col_double(),
                                      VL_DESPESA_OUTRA = col_double()), 
                     locale = locale(encoding = "ISO-8859-1"))

#salvando no banco de dados
saveRDS(BaseIES, "./data/ies_2017_data.rds")
#liberando variável
rm(BaseIES)
#recuperando para trabalho eteste
BaseIES = readRDS("./data/ies_2017_data.rds")

#tratando os dados e colunas não existentes
#
BaseIES = BaseIES %>% select(everything()) %>% 
  mutate(NO_CATEGORIA_ADMINISTRATIVA = case_when(
    TP_CATEGORIA_ADMINISTRATIVA == 1  ~ "PUBLICA FEDERAL",
    TP_CATEGORIA_ADMINISTRATIVA == 2  ~ "PUBLICA ESTADUAL",
    TP_CATEGORIA_ADMINISTRATIVA == 3  ~ "PUBLICA MUNICIPAL",
    TP_CATEGORIA_ADMINISTRATIVA == 4  ~ "PRIVADA COM FINS LUCRATIVOS",
    TP_CATEGORIA_ADMINISTRATIVA == 5  ~ "PRIVADA SEM FINS LUCRATIVOS",
    TP_CATEGORIA_ADMINISTRATIVA == 6  ~ "PRIVADA - PARTICULAR EM SENTIDO ESTRITO",
    TP_CATEGORIA_ADMINISTRATIVA == 7  ~ "ESPECIAL",
    TP_CATEGORIA_ADMINISTRATIVA == 8  ~ "PRIVADA COMUNITARIA",
    TP_CATEGORIA_ADMINISTRATIVA == 9  ~ "PRIVADA CONFESSIONAL"),
    
    NO_ORGANIZACAO_ACADEMICA = case_when(
      TP_ORGANIZACAO_ACADEMICA == 1  ~ "UNIVERSIDADE",
      TP_ORGANIZACAO_ACADEMICA == 2  ~ "CENTRO UNIVERSITARIO",
      TP_ORGANIZACAO_ACADEMICA == 3  ~ "FACULDADE",
      TP_ORGANIZACAO_ACADEMICA == 4  ~ "INSTITUTO FEDERAL DE EDUCACAO - CIENCIA E TECNOLOGIA",
      TP_ORGANIZACAO_ACADEMICA == 5  ~ "CENTRO FEDERAL DE EDUCACAO TECNOLOGICA"),
    
    NO_REGIAO = case_when(
      CO_REGIAO == 1  ~ "NORTE",
      CO_REGIAO == 2  ~ "NORDESTE",
      CO_REGIAO == 3  ~ "SUDESTE",
      CO_REGIAO == 4  ~ "SUL",
      CO_REGIAO == 5  ~ "CENTRO-OESTE"),
    
  )
#FAZ JOIN COM CADASTRO DE MUNICIPIOS(SUBIR DATATABLE BaseMun)
BaseMun = readRDS("./data/cad_municipios_data.rds")
BaseIES = BaseIES %>% 
  left_join(select(BaseMun, SGL_UF, DS_MESORREGIAO, DS_MICRORREGIAO, NOME_MUNICIPIO, LATITUDE, LONGITUDE, CO_MUNICIPIO), by = c("CO_MUNICIPIO" = "CO_MUNICIPIO"))

#REMOVER COLUNAS DESNECESS?RIAS
#BaseIES = BaseIES %>% select(-c(7,8,9,10,11,28,29,30,31,32,33,35,35,36,37))

saveRDS(BaseIES, "./data/ies_2017_data.rds")                          
rm(BaseIES)
rm(BaseMun)


#IMPORTACAO DAS IES - 2018

#importa já qualificando as variáveis
BaseIES = read_delim("./raw-data/SUP_IES_2018.CSV", 
                     "|", 
                     escape_double = FALSE, 
                     col_types = cols(NU_ANO_CENSO= col_integer(),
                                      CO_IES = col_integer(),
                                      NO_IES = col_character(),
                                      SG_IES = col_character(),
                                      CO_MANTENEDORA = col_integer(),
                                      NO_MANTENEDORA = col_character(),
                                      TP_CATEGORIA_ADMINISTRATIVA = col_integer(),
                                      TP_ORGANIZACAO_ACADEMICA = col_integer(),
                                      CO_REGIAO = col_integer(),
                                      CO_UF = col_integer(),
                                      CO_MUNICIPIO = col_integer(),
                                      IN_CAPITAL = col_integer(),
                                      QT_TEC_TOTAL = col_integer(),
                                      QT_TEC_FUNDAMENTAL_INCOMP_FEM = col_integer(),
                                      QT_TEC_FUNDAMENTAL_INCOMP_MASC = col_integer(),
                                      QT_TEC_FUNDAMENTAL_COMP_FEM = col_integer(),
                                      QT_TEC_FUNDAMENTAL_COMP_MASC = col_integer(),
                                      QT_TEC_MEDIO_FEM = col_integer(),
                                      QT_TEC_MEDIO_MASC = col_integer(),
                                      QT_TEC_SUPERIOR_FEM = col_integer(),
                                      QT_TEC_SUPERIOR_MASC = col_integer(),
                                      QT_TEC_ESPECIALIZACAO_FEM = col_integer(),
                                      QT_TEC_ESPECIALIZACAO_MASC = col_integer(),
                                      QT_TEC_MESTRADO_FEM = col_integer(),
                                      QT_TEC_MESTRADO_MASC = col_integer(),
                                      QT_TEC_DOUTORADO_FEM = col_integer(),
                                      QT_TEC_DOUTORADO_MASC = col_integer(),
                                      IN_ACESSO_PORTAL_CAPES = col_integer(),
                                      IN_ACESSO_OUTRAS_BASES = col_integer(),
                                      IN_ASSINA_OUTRA_BASE = col_integer(),
                                      IN_REPOSITORIO_INSTITUCIONAL = col_integer(),
                                      IN_BUSCA_INTEGRADA = col_integer(),
                                      IN_SERVICO_INTERNET = col_integer(),
                                      IN_PARTICIPA_REDE_SOCIAL = col_integer(),
                                      IN_CATALOGO_ONLINE = col_integer(),
                                      QT_PERIODICO_ELETRONICO = col_integer(),
                                      QT_LIVRO_ELETRONICO = col_integer(),
                                      TP_REFERENTE = col_integer(),
                                      VL_RECEITA_PROPRIA = col_double(),
                                      VL_RECEITA_TRANSFERENCIA = col_double(),
                                      VL_RECEITA_OUTRA = col_double(),
                                      VL_DESPESA_PESSOAL_DOCENTE = col_double(),
                                      VL_DESPESA_PESSOAL_TECNICO = col_double(),
                                      VL_DESPESA_PESSOAL_ENCARGO = col_double(),
                                      VL_DESPESA_CUSTEIO = col_double(),
                                      VL_DESPESA_INVESTIMENTO = col_double(),
                                      VL_DESPESA_PESQUISA = col_double(),
                                      VL_DESPESA_OUTRA = col_double()), 
                     locale = locale(encoding = "ISO-8859-1"))

#salvando no banco de dados
saveRDS(BaseIES, "./data/ies_2018_data.rds")
#liberando variável
rm(BaseIES)
#recuperando para trabalho eteste
BaseIES = readRDS("./data/ies_2018_data.rds")

#tratando os dados e colunas não existentes
#
BaseIES = BaseIES %>% select(everything()) %>% 
  mutate(NO_CATEGORIA_ADMINISTRATIVA = case_when(
    TP_CATEGORIA_ADMINISTRATIVA == 1  ~ "PUBLICA FEDERAL",
    TP_CATEGORIA_ADMINISTRATIVA == 2  ~ "PUBLICA ESTADUAL",
    TP_CATEGORIA_ADMINISTRATIVA == 3  ~ "PUBLICA MUNICIPAL",
    TP_CATEGORIA_ADMINISTRATIVA == 4  ~ "PRIVADA COM FINS LUCRATIVOS",
    TP_CATEGORIA_ADMINISTRATIVA == 5  ~ "PRIVADA SEM FINS LUCRATIVOS",
    TP_CATEGORIA_ADMINISTRATIVA == 6  ~ "PRIVADA - PARTICULAR EM SENTIDO ESTRITO",
    TP_CATEGORIA_ADMINISTRATIVA == 7  ~ "ESPECIAL",
    TP_CATEGORIA_ADMINISTRATIVA == 8  ~ "PRIVADA COMUNITARIA",
    TP_CATEGORIA_ADMINISTRATIVA == 9  ~ "PRIVADA CONFESSIONAL"),
    
    NO_ORGANIZACAO_ACADEMICA = case_when(
      TP_ORGANIZACAO_ACADEMICA == 1  ~ "UNIVERSIDADE",
      TP_ORGANIZACAO_ACADEMICA == 2  ~ "CENTRO UNIVERSITARIO",
      TP_ORGANIZACAO_ACADEMICA == 3  ~ "FACULDADE",
      TP_ORGANIZACAO_ACADEMICA == 4  ~ "INSTITUTO FEDERAL DE EDUCACAO - CIENCIA E TECNOLOGIA",
      TP_ORGANIZACAO_ACADEMICA == 5  ~ "CENTRO FEDERAL DE EDUCACAO TECNOLOGICA"),
    
    NO_REGIAO = case_when(
      CO_REGIAO == 1  ~ "NORTE",
      CO_REGIAO == 2  ~ "NORDESTE",
      CO_REGIAO == 3  ~ "SUDESTE",
      CO_REGIAO == 4  ~ "SUL",
      CO_REGIAO == 5  ~ "CENTRO-OESTE"),
    
  )
#FAZ JOIN COM CADASTRO DE MUNICIPIOS(SUBIR DATATABLE BaseMun)
BaseMun = readRDS("./data/cad_municipios_data.rds")
BaseIES = BaseIES %>% 
  left_join(select(BaseMun, SGL_UF, DS_MESORREGIAO, DS_MICRORREGIAO, NOME_MUNICIPIO, LATITUDE, LONGITUDE, CO_MUNICIPIO), by = c("CO_MUNICIPIO" = "CO_MUNICIPIO"))

#REMOVER COLUNAS DESNECESS?RIAS
#BaseIES = BaseIES %>% select(-c(7,8,9,10,11,28,29,30,31,32,33,35,35,36,37))

saveRDS(BaseIES, "./data/ies_2018_data.rds")                          
rm(BaseIES)
rm(BaseMun)

#IMPORTACAO DAS IES - 2019

#importa já qualificando as variáveis
BaseIES = read_delim("./raw-data/SUP_IES_2019.CSV", 
                     "|", 
                     escape_double = FALSE, 
                     col_types = cols(NU_ANO_CENSO= col_integer(),
                                      CO_IES = col_integer(),
                                      NO_IES = col_character(),
                                      SG_IES = col_character(),
                                      CO_MANTENEDORA = col_integer(),
                                      NO_MANTENEDORA = col_character(),
                                      TP_CATEGORIA_ADMINISTRATIVA = col_integer(),
                                      TP_ORGANIZACAO_ACADEMICA = col_integer(),
                                      CO_REGIAO = col_integer(),
                                      CO_UF = col_integer(),
                                      CO_MUNICIPIO = col_integer(),
                                      IN_CAPITAL = col_integer(),
                                      QT_TEC_TOTAL = col_integer(),
                                      QT_TEC_FUNDAMENTAL_INCOMP_FEM = col_integer(),
                                      QT_TEC_FUNDAMENTAL_INCOMP_MASC = col_integer(),
                                      QT_TEC_FUNDAMENTAL_COMP_FEM = col_integer(),
                                      QT_TEC_FUNDAMENTAL_COMP_MASC = col_integer(),
                                      QT_TEC_MEDIO_FEM = col_integer(),
                                      QT_TEC_MEDIO_MASC = col_integer(),
                                      QT_TEC_SUPERIOR_FEM = col_integer(),
                                      QT_TEC_SUPERIOR_MASC = col_integer(),
                                      QT_TEC_ESPECIALIZACAO_FEM = col_integer(),
                                      QT_TEC_ESPECIALIZACAO_MASC = col_integer(),
                                      QT_TEC_MESTRADO_FEM = col_integer(),
                                      QT_TEC_MESTRADO_MASC = col_integer(),
                                      QT_TEC_DOUTORADO_FEM = col_integer(),
                                      QT_TEC_DOUTORADO_MASC = col_integer(),
                                      IN_ACESSO_PORTAL_CAPES = col_integer(),
                                      IN_ACESSO_OUTRAS_BASES = col_integer(),
                                      IN_ASSINA_OUTRA_BASE = col_integer(),
                                      IN_REPOSITORIO_INSTITUCIONAL = col_integer(),
                                      IN_BUSCA_INTEGRADA = col_integer(),
                                      IN_SERVICO_INTERNET = col_integer(),
                                      IN_PARTICIPA_REDE_SOCIAL = col_integer(),
                                      IN_CATALOGO_ONLINE = col_integer(),
                                      QT_PERIODICO_ELETRONICO = col_integer(),
                                      QT_LIVRO_ELETRONICO = col_integer(),
                                      TP_REFERENTE = col_integer(),
                                      VL_RECEITA_PROPRIA = col_double(),
                                      VL_RECEITA_TRANSFERENCIA = col_double(),
                                      VL_RECEITA_OUTRA = col_double(),
                                      VL_DESPESA_PESSOAL_DOCENTE = col_double(),
                                      VL_DESPESA_PESSOAL_TECNICO = col_double(),
                                      VL_DESPESA_PESSOAL_ENCARGO = col_double(),
                                      VL_DESPESA_CUSTEIO = col_double(),
                                      VL_DESPESA_INVESTIMENTO = col_double(),
                                      VL_DESPESA_PESQUISA = col_double(),
                                      VL_DESPESA_OUTRA = col_double()), 
                      locale = locale(encoding = "ISO-8859-1"))

#salvando no banco de dados
saveRDS(BaseIES, "./data/ies_2019_data.rds")
#liberando variável
rm(BaseIES)
#recuperando para trabalho eteste
BaseIES = readRDS("./data/ies_2019_data.rds")

#tratando os dados e colunas não existentes
#
BaseIES = BaseIES %>% select(everything()) %>% 
  mutate(NO_CATEGORIA_ADMINISTRATIVA = case_when(
          TP_CATEGORIA_ADMINISTRATIVA == 1  ~ "PUBLICA FEDERAL",
          TP_CATEGORIA_ADMINISTRATIVA == 2  ~ "PUBLICA ESTADUAL",
          TP_CATEGORIA_ADMINISTRATIVA == 3  ~ "PUBLICA MUNICIPAL",
          TP_CATEGORIA_ADMINISTRATIVA == 4  ~ "PRIVADA COM FINS LUCRATIVOS",
          TP_CATEGORIA_ADMINISTRATIVA == 5  ~ "PRIVADA SEM FINS LUCRATIVOS",
          TP_CATEGORIA_ADMINISTRATIVA == 6  ~ "PRIVADA - PARTICULAR EM SENTIDO ESTRITO",
          TP_CATEGORIA_ADMINISTRATIVA == 7  ~ "ESPECIAL",
          TP_CATEGORIA_ADMINISTRATIVA == 8  ~ "PRIVADA COMUNITARIA",
          TP_CATEGORIA_ADMINISTRATIVA == 9  ~ "PRIVADA CONFESSIONAL"),
    
        NO_ORGANIZACAO_ACADEMICA = case_when(
          TP_ORGANIZACAO_ACADEMICA == 1  ~ "UNIVERSIDADE",
          TP_ORGANIZACAO_ACADEMICA == 2  ~ "CENTRO UNIVERSITARIO",
          TP_ORGANIZACAO_ACADEMICA == 3  ~ "FACULDADE",
          TP_ORGANIZACAO_ACADEMICA == 4  ~ "INSTITUTO FEDERAL DE EDUCACAO - CIENCIA E TECNOLOGIA",
          TP_ORGANIZACAO_ACADEMICA == 5  ~ "CENTRO FEDERAL DE EDUCACAO TECNOLOGICA"),
        
        NO_REGIAO = case_when(
          CO_REGIAO == 1  ~ "NORTE",
          CO_REGIAO == 2  ~ "NORDESTE",
          CO_REGIAO == 3  ~ "SUDESTE",
          CO_REGIAO == 4  ~ "SUL",
          CO_REGIAO == 5  ~ "CENTRO-OESTE"),
      
        )
#FAZ JOIN COM CADASTRO DE MUNICIPIOS(SUBIR DATATABLE BaseMun)
BaseMun = readRDS("./data/cad_municipios_data.rds")
BaseIES = BaseIES %>% 
  left_join(select(BaseMun, SGL_UF, DS_MESORREGIAO, DS_MICRORREGIAO, NOME_MUNICIPIO, LATITUDE, LONGITUDE, CO_MUNICIPIO), by = c("CO_MUNICIPIO" = "CO_MUNICIPIO"))

#REMOVER COLUNAS DESNECESS?RIAS
#BaseIES = BaseIES %>% select(-c(7,8,9,10,11,28,29,30,31,32,33,35,35,36,37))

saveRDS(BaseIES, "./data/ies_2019_data.rds")                          

#trabalhar com dados reduzidos
#Base5perc <- Base %>% sample_frac(size = .05)
#saveRDS(Base5perc, "ArquivoBaseRed.rds")
#BaseReduzida<-readRDS("ArquivoBaseRed.rds")

#IMPORTACAO DAS IES - 2020















