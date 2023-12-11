#**************************************************************
#***************  PROJETO RENTABILIDADE NA PANDEMIA   *********
#**********          DISSERTAÇÃO DE MESTRADO          *********
#*********    MARCIO FREIRE      06/09/2021           *********
#********** CARGA E TRATAMENTO DOS DADOS BRUTOS       *********
#********   MICRODADOS CENSO SUPERIOR 2019 E 2020     *********
#**************************************************************

#IMPORTACAO ALUNOS DAS IES

#install.packages("readr")
#install.packages("dplyr")
#install.packages("tidyr")
#install.packages("tibble")

library(readr)
library(dplyr)
library(tidyverse)
library(tibble)
library(lubridate)

setwd('E:/MESTRADO/#1.RPROJ_DISSERTACAO_CENSO')
getwd()
#para corrigir a visualização dos numéricos grandes.
options(digits=14)

#leitura base ALUNOS - 2017
BaseAluno = read_delim("./raw-data/SUP_ALUNO_2017.CSV", 
                       "|", 
                       escape_double = FALSE, 
                       col_types = cols(NU_ANO_CENSO                  = col_integer(),
                                        CO_IES                        = col_integer(),
                                        TP_CATEGORIA_ADMINISTRATIVA   = col_integer(),
                                        TP_ORGANIZACAO_ACADEMICA      = col_integer(),
                                        CO_CURSO                      = col_integer(),
                                        CO_CURSO_POLO                 = col_integer(),
                                        TP_TURNO                      = col_integer(),
                                        TP_GRAU_ACADEMICO             = col_integer(),
                                        TP_MODALIDADE_ENSINO          = col_integer(),
                                        TP_NIVEL_ACADEMICO            = col_integer(),
                                        CO_OCDE_AREA_GERAL            = col_character(),
                                        CO_OCDE_AREA_ESPECIFICA       = col_character(),
                                        CO_OCDE_AREA_DETALHADA        = col_character(),
                                        CO_OCDE                       = col_character(),
                                        CO_ALUNO                      = col_character(),
                                        CO_ALUNO_CURSO                = col_integer(),
                                        CO_ALUNO_CURSO_ORIGEM         = col_integer(),
                                        TP_COR_RACA                   = col_integer(),
                                        TP_SEXO                       = col_integer(),
                                        NU_ANO_NASCIMENTO             = col_integer(),
                                        NU_MES_NASCIMENTO             = col_integer(),
                                        NU_DIA_NASCIMENTO             = col_integer(),
                                        NU_IDADE                      = col_integer(),
                                        TP_NACIONALIDADE              = col_integer(),
                                        CO_PAIS_ORIGEM                = col_integer(),
                                        CO_UF_NASCIMENTO              = col_integer(),
                                        CO_MUNICIPIO_NASCIMENTO       = col_integer(),
                                        TP_DEFICIENCIA                = col_integer(),
                                        IN_DEFICIENCIA_AUDITIVA       = col_integer(),
                                        IN_DEFICIENCIA_FISICA         = col_integer(),
                                        IN_DEFICIENCIA_INTELECTUAL    = col_integer(),
                                        IN_DEFICIENCIA_MULTIPLA       = col_integer(),
                                        IN_DEFICIENCIA_SURDEZ         = col_integer(),
                                        IN_DEFICIENCIA_SURDOCEGUEIRA  = col_integer(),
                                        IN_DEFICIENCIA_BAIXA_VISAO    = col_integer(),
                                        IN_DEFICIENCIA_CEGUEIRA       = col_integer(),
                                        IN_DEFICIENCIA_SUPERDOTACAO   = col_integer(),
                                        IN_TGD_AUTISMO_INFANTIL       = col_integer(),
                                        IN_TGD_SINDROME_ASPERGER      = col_integer(),
                                        IN_TGD_SINDROME_RETT          = col_integer(),
                                        IN_TGD_TRANSTOR_DESINTEGRATIVO= col_integer(),
                                        TP_SITUACAO                   = col_integer(),
                                        QT_CARGA_HORARIA_TOTAL        = col_integer(),
                                        QT_CARGA_HORARIA_INTEG        = col_integer(),
                                        DT_INGRESSO_CURSO             = col_character(),
                                        IN_INGRESSO_VESTIBULAR        = col_integer(),
                                        IN_INGRESSO_ENEM              = col_integer(),
                                        IN_INGRESSO_AVALIACAO_SERIADA = col_integer(),
                                        IN_INGRESSO_SELECAO_SIMPLIFICA= col_integer(),
                                        IN_INGRESSO_OUTRO_TIPO_SELECAO= col_integer(),
                                        IN_INGRESSO_VAGA_REMANESC     = col_integer(),
                                        IN_INGRESSO_VAGA_PROG_ESPECIAL= col_integer(),
                                        IN_INGRESSO_TRANSF_EXOFFICIO  = col_integer(),
                                        IN_INGRESSO_DECISAO_JUDICIAL  = col_integer(),
                                        IN_INGRESSO_CONVENIO_PECG     = col_integer(),
                                        IN_INGRESSO_EGRESSO           = col_integer(),
                                        IN_INGRESSO_OUTRA_FORMA       = col_integer(),
                                        IN_RESERVA_VAGAS              = col_integer(),
                                        IN_RESERVA_ETNICO             = col_integer(), 
                                        IN_RESERVA_DEFICIENCIA        = col_integer(),
                                        IN_RESERVA_ENSINO_PUBLICO     = col_integer(),
                                        IN_RESERVA_RENDA_FAMILIAR     = col_integer(),
                                        IN_RESERVA_OUTRA              = col_integer(),
                                        IN_FINANCIAMENTO_ESTUDANTIL   = col_integer(),
                                        IN_FIN_REEMB_FIES             = col_integer(),
                                        IN_FIN_REEMB_ESTADUAL         = col_integer(),
                                        IN_FIN_REEMB_MUNICIPAL        = col_integer(),
                                        IN_FIN_REEMB_PROG_IES         = col_integer(),
                                        IN_FIN_REEMB_ENT_EXTERNA      = col_integer(),
                                        IN_FIN_REEMB_OUTRA            = col_integer(),
                                        IN_FIN_NAOREEMB_PROUNI_INTEGR = col_integer(),
                                        IN_FIN_NAOREEMB_PROUNI_PARCIAL= col_integer(),
                                        IN_FIN_NAOREEMB_ESTADUAL      = col_integer(),
                                        IN_FIN_NAOREEMB_MUNICIPAL     = col_integer(),
                                        IN_FIN_NAOREEMB_PROG_IES      = col_integer(),
                                        IN_FIN_NAOREEMB_ENT_EXTERNA   = col_integer(),
                                        IN_FIN_NAOREEMB_OUTRA         = col_integer(),
                                        IN_APOIO_SOCIAL               = col_integer(),
                                        IN_APOIO_ALIMENTACAO          = col_integer(),
                                        IN_APOIO_BOLSA_PERMANENCIA    = col_integer(),
                                        IN_APOIO_BOLSA_TRABALHO       = col_integer(),
                                        IN_APOIO_MATERIAL_DIDATICO    = col_integer(),
                                        IN_APOIO_MORADIA              = col_integer(),
                                        IN_APOIO_TRANSPORTE           = col_integer(),
                                        IN_ATIVIDADE_EXTRACURRICULAR  = col_integer(),
                                        IN_COMPLEMENTAR_ESTAGIO       = col_integer(),
                                        IN_COMPLEMENTAR_EXTENSAO      = col_integer(),
                                        IN_COMPLEMENTAR_MONITORIA     = col_integer(),
                                        IN_COMPLEMENTAR_PESQUISA      = col_integer(),
                                        IN_BOLSA_ESTAGIO              = col_integer(),
                                        IN_BOLSA_EXTENSAO             = col_integer(),
                                        IN_BOLSA_MONITORIA            = col_integer(),
                                        IN_BOLSA_PESQUISA             = col_integer(),
                                        TP_ESCOLA_CONCLUSAO_ENS_MEDIO = col_integer(),
                                        IN_ALUNO_PARFOR               = col_integer(),
                                        TP_SEMESTRE_CONCLUSAO         = col_integer(),
                                        TP_SEMESTRE_REFERENCIA        = col_integer(),
                                        IN_MOBILIDADE_ACADEMICA       = col_integer(),
                                        TP_MOBILIDADE_ACADEMICA       = col_integer(),
                                        TP_MOBILIDADE_ACADEMICA_INTERN= col_integer(),  
                                        CO_IES_DESTINO                = col_integer(),  
                                        CO_PAIS_DESTINO               = col_integer(),
                                        IN_MATRICULA                  = col_integer(),
                                        IN_CONCLUINTE                 = col_integer(),
                                        IN_INGRESSO_TOTAL             = col_integer(),
                                        IN_INGRESSO_VAGA_NOVA         = col_integer(),  
                                        IN_INGRESSO_PROCESSO_SELETIVO = col_integer(),
                                        NU_ANO_INGRESSO               = col_integer()), 
                       locale = locale(encoding = "ISO-8859-1"))

#tratando os dados e colunas nao existentes
#
BaseAluno = BaseAluno %>% select(everything()) %>% 
  mutate(DS_TURNO = case_when(
    TP_TURNO == 1  ~ "MATUTINO",
    TP_TURNO == 2  ~ "VESPERTINO",
    TP_TURNO == 3  ~ "NOTURNO",
    TP_TURNO == 4  ~ "INTEGRAL",
    TRUE ~ "EAD"),
    
    DS_GRAU_ACADEMICO = case_when(
      TP_GRAU_ACADEMICO == 1  ~ "BACHARELADO",
      TP_GRAU_ACADEMICO == 2  ~ "LICENCIATURA",
      TP_GRAU_ACADEMICO == 3  ~ "TECNOLOGICO",
      TP_GRAU_ACADEMICO == 4  ~ "BACHARELADO E LICENCIATURA",
      TRUE ~ "NA"),
    
    DS_MODALIDADE_ENSINO = case_when(
      TP_MODALIDADE_ENSINO == 1  ~ "PRESENCIAL",
      TP_MODALIDADE_ENSINO == 2  ~ "CURSO A DISTANCIA"),
    
    DS_NIVEL_ACADEMICO = case_when(
      TP_NIVEL_ACADEMICO == 1  ~ "GRADUACAO",
      TP_NIVEL_ACADEMICO == 2  ~ "SEQUENCIAL DE FORMACAO"),
    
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
    
    DS_SITUACAO = case_when(
      TP_SITUACAO == 2  ~ "CURSANDO",
      TP_SITUACAO == 3  ~ "MATRICULA TRANCADA",
      TP_SITUACAO == 4  ~ "DESVINCULADO",
      TP_SITUACAO == 5  ~ "TRANSFERIDO MESMA IES",
      TP_SITUACAO == 6  ~ "FORMADO",
      TP_SITUACAO == 7  ~ "FALECIDO"),
    
    DT_NASC = date(str_c(NU_ANO_NASCIMENTO,'-', NU_MES_NASCIMENTO, '-', NU_DIA_NASCIMENTO)), 
    
    DT_INGRESSO_D = date(str_c(substr(DT_INGRESSO_CURSO, start = 6, stop = 9), 
                               "-", 
                               case_when(substr(DT_INGRESSO_CURSO, start = 3, stop = 5) == "JAN"  ~ "01",
                                         substr(DT_INGRESSO_CURSO, start = 3, stop = 5) == "JUL"  ~ "07"), 
                               "-", 
                               "01" )))
BaseMun = readRDS("./data/cad_municipios_data.rds")
BaseAluno = BaseAluno %>% 
  left_join(select(BaseMun, SGL_UF, DS_MESORREGIAO, DS_MICRORREGIAO, NOME_MUNICIPIO, LATITUDE, LONGITUDE, CO_MUNICIPIO), by = c("CO_MUNICIPIO_NASCIMENTO" = "CO_MUNICIPIO"))
#OCDE PARA CURSOS SIMILARES
# BaseAluno = BaseAluno %>% 
#   left_join(select(BaseOCDE, NO_CINE_AREA_GERAL, NO_CINE_AREA_ESPECIFICA, NO_CINE_AREA_DETALHADA, NO_CINE_ROTULO, CO_CINE_ROTULO), by = c("CO_CINE_ROTULO" = "CO_CINE_ROTULO"))


#REMOVER COLUNAS DESNECESS?RIAS    
# BaseAluno = BaseAluno %>% select(-c(3,4,7,8,9,10,14,15,16,17,18,19,20,21,22,23,24,26,27,28,29,30,31,32,33,34,35,36,37,38,39,
#                                     42))

#salvando no banco de dados
saveRDS(BaseAluno, "./data/aluno_2017_data.rds")
rm(BaseAluno)
rm(BaseMun)


#leitura base ALUNOS - 2018
BaseAluno = read_delim("./raw-data/SUP_ALUNO_2018.CSV", 
                       "|", 
                       escape_double = FALSE, 
                       col_types = cols(NU_ANO_CENSO                  = col_integer(),
                                        CO_IES                        = col_integer(),
                                        TP_CATEGORIA_ADMINISTRATIVA   = col_integer(),
                                        TP_ORGANIZACAO_ACADEMICA      = col_integer(),
                                        CO_CURSO                      = col_integer(),
                                        CO_CURSO_POLO                 = col_integer(),
                                        TP_TURNO                      = col_integer(),
                                        TP_GRAU_ACADEMICO             = col_integer(),
                                        TP_MODALIDADE_ENSINO          = col_integer(),
                                        TP_NIVEL_ACADEMICO            = col_integer(),
                                        CO_CINE_ROTULO                = col_character(),
                                        ID_ALUNO                      = col_character(),
                                        CO_ALUNO_CURSO                = col_integer(),
                                        CO_ALUNO_CURSO_ORIGEM         = col_integer(),
                                        TP_COR_RACA                   = col_integer(),
                                        TP_SEXO                       = col_integer(),
                                        NU_ANO_NASCIMENTO             = col_integer(),
                                        NU_MES_NASCIMENTO             = col_integer(),
                                        NU_DIA_NASCIMENTO             = col_integer(),
                                        NU_IDADE                      = col_integer(),
                                        TP_NACIONALIDADE              = col_integer(),
                                        CO_PAIS_ORIGEM                = col_integer(),
                                        CO_UF_NASCIMENTO              = col_integer(),
                                        CO_MUNICIPIO_NASCIMENTO       = col_integer(),
                                        IN_DEFICIENCIA                = col_integer(),
                                        IN_DEFICIENCIA_AUDITIVA       = col_integer(),
                                        IN_DEFICIENCIA_FISICA         = col_integer(),
                                        IN_DEFICIENCIA_INTELECTUAL    = col_integer(),
                                        IN_DEFICIENCIA_MULTIPLA       = col_integer(),
                                        IN_DEFICIENCIA_SURDEZ         = col_integer(),
                                        IN_DEFICIENCIA_SURDOCEGUEIRA  = col_integer(),
                                        IN_DEFICIENCIA_BAIXA_VISAO    = col_integer(),
                                        IN_DEFICIENCIA_CEGUEIRA       = col_integer(),
                                        IN_DEFICIENCIA_SUPERDOTACAO   = col_integer(),
                                        IN_TGD_AUTISMO                = col_integer(),
                                        IN_TGD_SINDROME_ASPERGER      = col_integer(),
                                        IN_TGD_SINDROME_RETT          = col_integer(),
                                        IN_TGD_TRANSTOR_DESINTEGRATIVO= col_integer(),
                                        TP_SITUACAO                   = col_integer(),
                                        QT_CARGA_HORARIA_TOTAL        = col_integer(),
                                        QT_CARGA_HORARIA_INTEG        = col_integer(),
                                        DT_INGRESSO_CURSO             = col_character(),
                                        IN_INGRESSO_VESTIBULAR        = col_integer(),
                                        IN_INGRESSO_ENEM              = col_integer(),
                                        IN_INGRESSO_AVALIACAO_SERIADA = col_integer(),
                                        IN_INGRESSO_SELECAO_SIMPLIFICA= col_integer(),
                                        IN_INGRESSO_OUTRO_TIPO_SELECAO= col_integer(),
                                        IN_INGRESSO_VAGA_REMANESC     = col_integer(),
                                        IN_INGRESSO_VAGA_PROG_ESPECIAL= col_integer(),
                                        IN_INGRESSO_TRANSF_EXOFFICIO  = col_integer(),
                                        IN_INGRESSO_DECISAO_JUDICIAL  = col_integer(),
                                        IN_INGRESSO_CONVENIO_PECG     = col_integer(),
                                        IN_INGRESSO_EGRESSO           = col_integer(),
                                        IN_INGRESSO_OUTRA_FORMA       = col_integer(),
                                        IN_RESERVA_VAGAS              = col_integer(),
                                        IN_RESERVA_ETNICO             = col_integer(), 
                                        IN_RESERVA_DEFICIENCIA        = col_integer(),
                                        IN_RESERVA_ENSINO_PUBLICO     = col_integer(),
                                        IN_RESERVA_RENDA_FAMILIAR     = col_integer(),
                                        IN_RESERVA_OUTRA              = col_integer(),
                                        IN_FINANCIAMENTO_ESTUDANTIL   = col_integer(),
                                        IN_FIN_REEMB_FIES             = col_integer(),
                                        IN_FIN_REEMB_ESTADUAL         = col_integer(),
                                        IN_FIN_REEMB_MUNICIPAL        = col_integer(),
                                        IN_FIN_REEMB_PROG_IES         = col_integer(),
                                        IN_FIN_REEMB_ENT_EXTERNA      = col_integer(),
                                        IN_FIN_REEMB_OUTRA            = col_integer(),
                                        IN_FIN_NAOREEMB_PROUNI_INTEGR = col_integer(),
                                        IN_FIN_NAOREEMB_PROUNI_PARCIAL= col_integer(),
                                        IN_FIN_NAOREEMB_ESTADUAL      = col_integer(),
                                        IN_FIN_NAOREEMB_MUNICIPAL     = col_integer(),
                                        IN_FIN_NAOREEMB_PROG_IES      = col_integer(),
                                        IN_FIN_NAOREEMB_ENT_EXTERNA   = col_integer(),
                                        IN_FIN_NAOREEMB_OUTRA         = col_integer(),
                                        IN_APOIO_SOCIAL               = col_integer(),
                                        IN_APOIO_ALIMENTACAO          = col_integer(),
                                        IN_APOIO_BOLSA_PERMANENCIA    = col_integer(),
                                        IN_APOIO_BOLSA_TRABALHO       = col_integer(),
                                        IN_APOIO_MATERIAL_DIDATICO    = col_integer(),
                                        IN_APOIO_MORADIA              = col_integer(),
                                        IN_APOIO_TRANSPORTE           = col_integer(),
                                        IN_ATIVIDADE_EXTRACURRICULAR  = col_integer(),
                                        IN_COMPLEMENTAR_ESTAGIO       = col_integer(),
                                        IN_COMPLEMENTAR_EXTENSAO      = col_integer(),
                                        IN_COMPLEMENTAR_MONITORIA     = col_integer(),
                                        IN_COMPLEMENTAR_PESQUISA      = col_integer(),
                                        IN_BOLSA_ESTAGIO              = col_integer(),
                                        IN_BOLSA_EXTENSAO             = col_integer(),
                                        IN_BOLSA_MONITORIA            = col_integer(),
                                        IN_BOLSA_PESQUISA             = col_integer(),
                                        TP_ESCOLA_CONCLUSAO_ENS_MEDIO = col_integer(),
                                        IN_ALUNO_PARFOR               = col_integer(),
                                        TP_SEMESTRE_CONCLUSAO         = col_integer(),
                                        TP_SEMESTRE_REFERENCIA        = col_integer(),
                                        IN_MOBILIDADE_ACADEMICA       = col_integer(),
                                        TP_MOBILIDADE_ACADEMICA       = col_integer(),
                                        TP_MOBILIDADE_ACADEMICA_INTERN= col_integer(),  
                                        CO_IES_DESTINO                = col_integer(),  
                                        CO_PAIS_DESTINO               = col_integer(),
                                        IN_MATRICULA                  = col_integer(),
                                        IN_CONCLUINTE                 = col_integer(),
                                        IN_INGRESSO_TOTAL             = col_integer(),
                                        IN_INGRESSO_VAGA_NOVA         = col_integer(),  
                                        IN_INGRESSO_PROCESSO_SELETIVO = col_integer(),
                                        NU_ANO_INGRESSO               = col_integer()), 
                       locale = locale(encoding = "ISO-8859-1"))

#tratando os dados e colunas nao existentes
#
BaseAluno = BaseAluno %>% select(everything()) %>% 
  mutate(DS_TURNO = case_when(
    TP_TURNO == 1  ~ "MATUTINO",
    TP_TURNO == 2  ~ "VESPERTINO",
    TP_TURNO == 3  ~ "NOTURNO",
    TP_TURNO == 4  ~ "INTEGRAL",
    TP_TURNO == 5  ~ "AFASTADO SAUDE",
    TRUE ~ "EAD"),
    
    DS_GRAU_ACADEMICO = case_when(
      TP_GRAU_ACADEMICO == 1  ~ "BACHARELADO",
      TP_GRAU_ACADEMICO == 2  ~ "LICENCIATURA",
      TP_GRAU_ACADEMICO == 3  ~ "TECNOLOGICO",
      TP_GRAU_ACADEMICO == 4  ~ "BACHARELADO E LICENCIATURA",
      TRUE ~ "NA"),
    
    DS_MODALIDADE_ENSINO = case_when(
      TP_MODALIDADE_ENSINO == 1  ~ "PRESENCIAL",
      TP_MODALIDADE_ENSINO == 2  ~ "CURSO A DISTANCIA"),
    
    DS_NIVEL_ACADEMICO = case_when(
      TP_NIVEL_ACADEMICO == 1  ~ "GRADUACAO",
      TP_NIVEL_ACADEMICO == 2  ~ "SEQUENCIAL DE FORMACAO"),
    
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
    
    DS_SITUACAO = case_when(
      TP_SITUACAO == 2  ~ "CURSANDO",
      TP_SITUACAO == 3  ~ "MATRICULA TRANCADA",
      TP_SITUACAO == 4  ~ "DESVINCULADO",
      TP_SITUACAO == 5  ~ "TRANSFERIDO MESMA IES",
      TP_SITUACAO == 6  ~ "FORMADO",
      TP_SITUACAO == 7  ~ "FALECIDO"),
    
    DT_NASC = date(str_c(NU_ANO_NASCIMENTO,'-', NU_MES_NASCIMENTO, '-', NU_DIA_NASCIMENTO)), 
    
    DT_INGRESSO_D = date(str_c(substr(DT_INGRESSO_CURSO, start = 6, stop = 9), 
                               "-", 
                               case_when(substr(DT_INGRESSO_CURSO, start = 3, stop = 5) == "JAN"  ~ "01",
                                         substr(DT_INGRESSO_CURSO, start = 3, stop = 5) == "JUL"  ~ "07"), 
                               "-", 
                               "01" )))
BaseMun = readRDS("./data/cad_municipios_data.rds")
BaseAluno = BaseAluno %>% 
  left_join(select(BaseMun, SGL_UF, DS_MESORREGIAO, DS_MICRORREGIAO, NOME_MUNICIPIO, LATITUDE, LONGITUDE, CO_MUNICIPIO), by = c("CO_MUNICIPIO_NASCIMENTO" = "CO_MUNICIPIO"))
#OCDE PARA CURSOS SIMILARES
# BaseAluno = BaseAluno %>% 
#   left_join(select(BaseOCDE, NO_CINE_AREA_GERAL, NO_CINE_AREA_ESPECIFICA, NO_CINE_AREA_DETALHADA, NO_CINE_ROTULO, CO_CINE_ROTULO), by = c("CO_CINE_ROTULO" = "CO_CINE_ROTULO"))


#REMOVER COLUNAS DESNECESS?RIAS    
# BaseAluno = BaseAluno %>% select(-c(3,4,7,8,9,10,14,15,16,17,18,19,20,21,22,23,24,26,27,28,29,30,31,32,33,34,35,36,37,38,39,
#                                     42))

#salvando no banco de dados
saveRDS(BaseAluno, "./data/aluno_2018_data.rds")



#leitura base ALUNOS - 2019
BaseAluno = read_delim("./raw-data/SUP_ALUNO_2019.CSV", 
                       "|", 
                       escape_double = FALSE, 
                       col_types = cols(NU_ANO_CENSO                  = col_integer(),
                                        CO_IES                        = col_integer(),
                                        TP_CATEGORIA_ADMINISTRATIVA   = col_integer(),
                                        TP_ORGANIZACAO_ACADEMICA      = col_integer(),
                                        CO_CURSO                      = col_integer(),
                                        CO_CURSO_POLO                 = col_integer(),
                                        TP_TURNO                      = col_integer(),
                                        TP_GRAU_ACADEMICO             = col_integer(),
                                        TP_MODALIDADE_ENSINO          = col_integer(),
                                        TP_NIVEL_ACADEMICO            = col_integer(),
                                        CO_CINE_ROTULO                = col_character(),
                                        ID_ALUNO                      = col_character(),
                                        CO_ALUNO_CURSO                = col_integer(),
                                        CO_ALUNO_CURSO_ORIGEM         = col_integer(),
                                        TP_COR_RACA                   = col_integer(),
                                        TP_SEXO                       = col_integer(),
                                        NU_ANO_NASCIMENTO             = col_integer(),
                                        NU_MES_NASCIMENTO             = col_integer(),
                                        NU_DIA_NASCIMENTO             = col_integer(),
                                        NU_IDADE                      = col_integer(),
                                        TP_NACIONALIDADE              = col_integer(),
                                        CO_PAIS_ORIGEM                = col_integer(),
                                        CO_UF_NASCIMENTO              = col_integer(),
                                        CO_MUNICIPIO_NASCIMENTO       = col_integer(),
                                        IN_DEFICIENCIA                = col_integer(),
                                        IN_DEFICIENCIA_AUDITIVA       = col_integer(),
                                        IN_DEFICIENCIA_FISICA         = col_integer(),
                                        IN_DEFICIENCIA_INTELECTUAL    = col_integer(),
                                        IN_DEFICIENCIA_MULTIPLA       = col_integer(),
                                        IN_DEFICIENCIA_SURDEZ         = col_integer(),
                                        IN_DEFICIENCIA_SURDOCEGUEIRA  = col_integer(),
                                        IN_DEFICIENCIA_BAIXA_VISAO    = col_integer(),
                                        IN_DEFICIENCIA_CEGUEIRA       = col_integer(),
                                        IN_DEFICIENCIA_SUPERDOTACAO   = col_integer(),
                                        IN_TGD_AUTISMO                = col_integer(),
                                        IN_TGD_SINDROME_ASPERGER      = col_integer(),
                                        IN_TGD_SINDROME_RETT          = col_integer(),
                                        IN_TGD_TRANSTOR_DESINTEGRATIVO= col_integer(),
                                        TP_SITUACAO                   = col_integer(),
                                        QT_CARGA_HORARIA_TOTAL        = col_integer(),
                                        QT_CARGA_HORARIA_INTEG        = col_integer(),
                                        DT_INGRESSO_CURSO             = col_character(),
                                        IN_INGRESSO_VESTIBULAR        = col_integer(),
                                        IN_INGRESSO_ENEM              = col_integer(),
                                        IN_INGRESSO_AVALIACAO_SERIADA = col_integer(),
                                        IN_INGRESSO_SELECAO_SIMPLIFICA= col_integer(),
                                        IN_INGRESSO_OUTRO_TIPO_SELECAO= col_integer(),
                                        IN_INGRESSO_VAGA_REMANESC     = col_integer(),
                                        IN_INGRESSO_VAGA_PROG_ESPECIAL= col_integer(),
                                        IN_INGRESSO_TRANSF_EXOFFICIO  = col_integer(),
                                        IN_INGRESSO_DECISAO_JUDICIAL  = col_integer(),
                                        IN_INGRESSO_CONVENIO_PECG     = col_integer(),
                                        IN_INGRESSO_EGRESSO           = col_integer(),
                                        IN_INGRESSO_OUTRA_FORMA       = col_integer(),
                                        IN_RESERVA_VAGAS              = col_integer(),
                                        IN_RESERVA_ETNICO             = col_integer(), 
                                        IN_RESERVA_DEFICIENCIA        = col_integer(),
                                        IN_RESERVA_ENSINO_PUBLICO     = col_integer(),
                                        IN_RESERVA_RENDA_FAMILIAR     = col_integer(),
                                        IN_RESERVA_OUTRA              = col_integer(),
                                        IN_FINANCIAMENTO_ESTUDANTIL   = col_integer(),
                                        IN_FIN_REEMB_FIES             = col_integer(),
                                        IN_FIN_REEMB_ESTADUAL         = col_integer(),
                                        IN_FIN_REEMB_MUNICIPAL        = col_integer(),
                                        IN_FIN_REEMB_PROG_IES         = col_integer(),
                                        IN_FIN_REEMB_ENT_EXTERNA      = col_integer(),
                                        IN_FIN_REEMB_OUTRA            = col_integer(),
                                        IN_FIN_NAOREEMB_PROUNI_INTEGR = col_integer(),
                                        IN_FIN_NAOREEMB_PROUNI_PARCIAL= col_integer(),
                                        IN_FIN_NAOREEMB_ESTADUAL      = col_integer(),
                                        IN_FIN_NAOREEMB_MUNICIPAL     = col_integer(),
                                        IN_FIN_NAOREEMB_PROG_IES      = col_integer(),
                                        IN_FIN_NAOREEMB_ENT_EXTERNA   = col_integer(),
                                        IN_FIN_NAOREEMB_OUTRA         = col_integer(),
                                        IN_APOIO_SOCIAL               = col_integer(),
                                        IN_APOIO_ALIMENTACAO          = col_integer(),
                                        IN_APOIO_BOLSA_PERMANENCIA    = col_integer(),
                                        IN_APOIO_BOLSA_TRABALHO       = col_integer(),
                                        IN_APOIO_MATERIAL_DIDATICO    = col_integer(),
                                        IN_APOIO_MORADIA              = col_integer(),
                                        IN_APOIO_TRANSPORTE           = col_integer(),
                                        IN_ATIVIDADE_EXTRACURRICULAR  = col_integer(),
                                        IN_COMPLEMENTAR_ESTAGIO       = col_integer(),
                                        IN_COMPLEMENTAR_EXTENSAO      = col_integer(),
                                        IN_COMPLEMENTAR_MONITORIA     = col_integer(),
                                        IN_COMPLEMENTAR_PESQUISA      = col_integer(),
                                        IN_BOLSA_ESTAGIO              = col_integer(),
                                        IN_BOLSA_EXTENSAO             = col_integer(),
                                        IN_BOLSA_MONITORIA            = col_integer(),
                                        IN_BOLSA_PESQUISA             = col_integer(),
                                        TP_ESCOLA_CONCLUSAO_ENS_MEDIO = col_integer(),
                                        IN_ALUNO_PARFOR               = col_integer(),
                                        TP_SEMESTRE_CONCLUSAO         = col_integer(),
                                        TP_SEMESTRE_REFERENCIA        = col_integer(),
                                        IN_MOBILIDADE_ACADEMICA       = col_integer(),
                                        TP_MOBILIDADE_ACADEMICA       = col_integer(),
                                        TP_MOBILIDADE_ACADEMICA_INTERN= col_integer(),  
                                        CO_IES_DESTINO                = col_integer(),  
                                        CO_PAIS_DESTINO               = col_integer(),
                                        IN_MATRICULA                  = col_integer(),
                                        IN_CONCLUINTE                 = col_integer(),
                                        IN_INGRESSO_TOTAL             = col_integer(),
                                        IN_INGRESSO_VAGA_NOVA         = col_integer(),  
                                        IN_INGRESSO_PROCESSO_SELETIVO = col_integer(),
                                        NU_ANO_INGRESSO               = col_integer()), 
                       locale = locale(encoding = "ISO-8859-1"))

#tratando os dados e colunas nao existentes
#
BaseAluno = BaseAluno %>% select(everything()) %>% 
  mutate(DS_TURNO = case_when(
    TP_TURNO == 1  ~ "MATUTINO",
    TP_TURNO == 2  ~ "VESPERTINO",
    TP_TURNO == 3  ~ "NOTURNO",
    TP_TURNO == 4  ~ "INTEGRAL",
    TP_TURNO == 5  ~ "AFASTADO SAUDE",
    TRUE ~ "EAD"),
    
    DS_GRAU_ACADEMICO = case_when(
      TP_GRAU_ACADEMICO == 1  ~ "BACHARELADO",
      TP_GRAU_ACADEMICO == 2  ~ "LICENCIATURA",
      TP_GRAU_ACADEMICO == 3  ~ "TECNOLOGICO",
      TP_GRAU_ACADEMICO == 4  ~ "BACHARELADO E LICENCIATURA",
      TRUE ~ "NA"),
    
    DS_MODALIDADE_ENSINO = case_when(
      TP_MODALIDADE_ENSINO == 1  ~ "PRESENCIAL",
      TP_MODALIDADE_ENSINO == 2  ~ "CURSO A DISTANCIA"),
    
    DS_NIVEL_ACADEMICO = case_when(
      TP_NIVEL_ACADEMICO == 1  ~ "GRADUACAO",
      TP_NIVEL_ACADEMICO == 2  ~ "SEQUENCIAL DE FORMACAO"),
    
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
    
    DS_SITUACAO = case_when(
      TP_SITUACAO == 2  ~ "CURSANDO",
      TP_SITUACAO == 3  ~ "MATRICULA TRANCADA",
      TP_SITUACAO == 4  ~ "DESVINCULADO",
      TP_SITUACAO == 5  ~ "TRANSFERIDO MESMA IES",
      TP_SITUACAO == 6  ~ "FORMADO",
      TP_SITUACAO == 7  ~ "FALECIDO"),
    
    DT_NASC = date(str_c(NU_ANO_NASCIMENTO,'-', NU_MES_NASCIMENTO, '-', NU_DIA_NASCIMENTO)), 
  
    DT_INGRESSO_D = date(str_c(substr(DT_INGRESSO_CURSO, start = 6, stop = 9), 
                               "-", 
                               case_when(substr(DT_INGRESSO_CURSO, start = 3, stop = 5) == "JAN"  ~ "01",
                                         substr(DT_INGRESSO_CURSO, start = 3, stop = 5) == "JUL"  ~ "07"), 
                               "-", 
                               "01" )))
BaseMun = readRDS("./data/cad_municipios_data.rds")
BaseAluno = BaseAluno %>% 
  left_join(select(BaseMun, SGL_UF, DS_MESORREGIAO, DS_MICRORREGIAO, NOME_MUNICIPIO, LATITUDE, LONGITUDE, CO_MUNICIPIO), by = c("CO_MUNICIPIO_NASCIMENTO" = "CO_MUNICIPIO"))
#OCDE PARA CURSOS SIMILARES
# BaseAluno = BaseAluno %>% 
#   left_join(select(BaseOCDE, NO_CINE_AREA_GERAL, NO_CINE_AREA_ESPECIFICA, NO_CINE_AREA_DETALHADA, NO_CINE_ROTULO, CO_CINE_ROTULO), by = c("CO_CINE_ROTULO" = "CO_CINE_ROTULO"))


#REMOVER COLUNAS DESNECESS?RIAS    
# BaseAluno = BaseAluno %>% select(-c(3,4,7,8,9,10,14,15,16,17,18,19,20,21,22,23,24,26,27,28,29,30,31,32,33,34,35,36,37,38,39,
#                                     42))

#salvando no banco de dados
saveRDS(BaseAluno, "./data/aluno_2019_data.rds")
#trabalhar com dados reduzidos
BaseAluno1perc = BaseAluno %>% sample_frac(size = .01)
saveRDS(BaseAluno1perc, "./data/aluno_1perc_2019_data.rds")
#liberando vari?vel
rm(BaseAluno)
rm(BaseAluno1perc)
rm(BaseOCDE)
rm(BaseMun)