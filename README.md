---
title: "FATORES QUE CONTRIBUÍRAM PARA QUE AS IES PRIVADAS BRASILEIRAS SE DISTANCIASSEM DE SEU PONTO DE EQUILÍBRIO FINANCEIRO"
Código: "Marcio Freire"
Dissertação: "Marcio Freire"
Orientador(es): "Marco Antonio Pinheiro da Silveira"
date: "16/03/2022"
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
# setwd('D:/MESTRADO/#1.RPROJ_DISSERTACAO_CENSO')
# getwd()
```

# Introdução

**FATORES QUE CONTRIBUÍRAM PARA QUE AS IES PRIVADAS BRASILEIRAS SE DISTANCIASSEM DE SEU PONTO DE EQUILÍBRIO FINANCEIRO**

Este projeto R é disponibilizado para a comunidade como suporte a publicação da dissertação de mestrado.

O intuito da publicação é permitir ao pesquisador reproduzir, até para outras amostras, o resultado obtido.

Boa leitura.

# Bibliotecas R Utilizadas

**Carga de Bibliotecas utilizadas**

```{r Bibliotecas, message=FALSE, warning=FALSE}
library(readr)
library(dplyr)
library(tidyverse)
library(tibble)
library(stringr)
library(factoextra)
library(reshape2)
library(ggplot2)
library(hrbrthemes)
library(viridis)
library(pastecs)
library(rpart)
library(rpart.plot)
library(iml)
library(randomForest)
library(partykit)
library(patchwork)
library(corrplot)
library(corrgram)
library(caret)
library(leaps)
library(h2o)
library(gtsummary)
library(knitr)
library(lm.beta)
options(digits=12)
```

# Censo Superior 2018

Análise dos dados do Censo Superior 2018

## Importação dos Microdados

Importação dos microdados do censo do ensino superior 2018.
Download em: <https://www.gov.br/inep/pt-br/acesso-a-informacao/dados-abertos/microdados>.

O arquivo contém as seguintes bases (CSV) que iremos importar (base fornecida antes antes de Set/2021):

-   SUP_ALUNO_2018.CSV
-   SUP_LOCAL_OFERTA_2018.CSV
-   SUP_DOCENTE_2018.CSV
-   SUP_IES_2018.CSV
-   SUP_CURSO_2018.CSV

### Instituições - IES - 2018

Importação e tratamento do arquivo relativo ao registro das IES em 2018

```{r}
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
                                      IN_ASSINA_OUTRA_BASE   = col_integer(),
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

#tratando os dados e colunas não existentes
#
BaseIES = BaseIES %>% dplyr::select(everything()) %>% 
  mutate(NO_CATEGORIA_ADMINISTRATIVA = case_when(
    TP_CATEGORIA_ADMINISTRATIVA == 1  ~ "PUBLICA FEDERAL",
    TP_CATEGORIA_ADMINISTRATIVA == 2  ~ "PUBLICA ESTADUAL",
    TP_CATEGORIA_ADMINISTRATIVA == 3  ~ "PUBLICA MUNICIPAL",
    TP_CATEGORIA_ADMINISTRATIVA == 4  ~ "PRIVADA COM FINS LUCRATIVOS",
    TP_CATEGORIA_ADMINISTRATIVA == 5  ~ "PRIVADA SEM FINS LUCRATIVOS",
    TP_CATEGORIA_ADMINISTRATIVA == 6  ~ "PRIVADA CONFESSIONAL",
    TP_CATEGORIA_ADMINISTRATIVA == 7  ~ "ESPECIAL"),
    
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
      CO_REGIAO == 5  ~ "CENTRO-OESTE"))
#FAZ JOIN COM CADASTRO DE MUNICIPIOS(SUBIR DATATABLE BaseMun)
BaseMun = readRDS("./data/cad_municipios_data.rds")
BaseIES = BaseIES %>% 
  left_join(dplyr::select(BaseMun, SGL_UF, DS_MESORREGIAO, DS_MICRORREGIAO, NOME_MUNICIPIO, LATITUDE, LONGITUDE, CO_MUNICIPIO), by = c("CO_MUNICIPIO" = "CO_MUNICIPIO"))

saveRDS(BaseIES, "./data/ies_2018_data.rds")                          
rm(BaseIES)
rm(BaseMun)
gc()
```

### Cursos das IES - 2018

Importação e tratamento do arquivo relativo ao registro dos cursos das IES em 2018

```{r}
BaseMun = readRDS("./data/cad_municipios_data.rds")
BaseCurso = read_delim("./raw-data/SUP_CURSO_2018.CSV", 
                       "|", 
                       escape_double = FALSE, 
                       col_types = 
                         cols(NU_ANO_CENSO 					          = col_integer(),
                              CO_IES 							            = col_integer(),
                              TP_CATEGORIA_ADMINISTRATIVA 	  = col_integer(),
                              TP_ORGANIZACAO_ACADEMICA 		    = col_integer(),
                              CO_LOCAL_OFERTA 				        = col_integer(),
                              CO_UF 							            = col_integer(),
                              CO_MUNICIPIO 					          = col_integer(),
                              IN_CAPITAL 						          = col_integer(),
                              CO_CURSO 						            = col_integer(),
                              NO_CURSO 						            = col_character(),
                              TP_SITUACAO 					          = col_integer(),
                              CO_CINE_ROTULO                  = col_character(),
                              TP_GRAU_ACADEMICO 				      = col_integer(),
                              TP_MODALIDADE_ENSINO 			      = col_integer(),
                              TP_NIVEL_ACADEMICO 				      = col_integer(),
                              IN_GRATUITO 					          = col_integer(),
                              TP_ATRIBUTO_INGRESSO 			      = col_integer(),
                              NU_CARGA_HORARIA 				        = col_integer(),
                              DT_INICIO_FUNCIONAMENTO 		    = col_character(),
                              DT_AUTORIZACAO_CURSO 			      = col_character(),
                              IN_AJUDA_DEFICIENTE 			      = col_integer(),
                              IN_MATERIAL_DIGITAL 			      = col_integer(),
                              IN_MATERIAL_AMPLIADO 			      = col_integer(),
                              IN_MATERIAL_TATIL 				      = col_integer(),
                              IN_MATERIAL_IMPRESSO 			      = col_integer(),
                              IN_MATERIAL_AUDIO 				      = col_integer(),
                              IN_MATERIAL_BRAILLE 			      = col_integer(),
                              IN_MATERIAL_LIBRAS 				      = col_integer(),
                              IN_DISCIPLINA_LIBRAS 			      = col_integer(),
                              IN_TRADUTOR_LIBRAS 				      = col_integer(),
                              IN_GUIA_INTERPRETE 				      = col_integer(),
                              IN_RECURSOS_COMUNICACAO 		    = col_integer(),
                              IN_RECURSOS_INFORMATICA 		    = col_integer(),
                              IN_INTEGRAL						          = col_integer(),
                              IN_MATUTINO 					          = col_integer(),
                              IN_VESPERTINO 					        = col_integer(),
                              IN_NOTURNO 					            = col_integer(),
                              NU_INTEGRALIZACAO_INTEGRAL 		  = col_number(),
                              NU_INTEGRALIZACAO_MATUTINO 		  = col_number(),
                              NU_INTEGRALIZACAO_VESPERTINO	  = col_number(),
                              NU_INTEGRALIZACAO_NOTURNO 		  = col_number(),
                              NU_INTEGRALIZACAO_EAD 			    = col_number(),
                              IN_OFERECE_DISC_SEMI_PRES 		  = col_integer(),
                              NU_PERC_CARGA_SEMI_PRES 		    = col_number(),
                              IN_POSSUI_LABORATORIO 			    = col_integer(),
                              QT_INSC_VAGA_NOVA_INTEGRAL 		  = col_integer(),
                              QT_INSC_VAGA_NOVA_MATUTINO 		  = col_integer(),
                              QT_INSC_VAGA_NOVA_VESPERTINO	  = col_integer(),
                              QT_INSC_VAGA_NOVA_NOTURNO 		  = col_integer(),
                              QT_INSC_VAGA_NOVA_EAD 			    = col_integer(),
                              QT_INSC_VAGA_REMAN_INTEGRAL 	  = col_integer(),
                              QT_INSC_VAGA_REMAN_MATUTINO 	  = col_integer(),
                              QT_INSC_VAGA_REMAN_VESPERTINO 	= col_integer(),
                              QT_INSC_VAGA_REMAN_NOTURNO 		  = col_integer(),
                              QT_INSC_VAGA_REMAN_EAD 			    = col_integer(),
                              QT_INSC_PROG_ESP_INTEGRAL 		  = col_integer(),
                              QT_INSC_PROG_ESP_MATUTINO 		  = col_integer(),
                              QT_INSC_PROG_ESP_VESPERTINO 	  = col_integer(),
                              QT_INSC_PROG_ESP_NOTURNO 		    = col_integer(),
                              QT_INSC_PROG_ESP_EAD 			      = col_integer(),
                              QT_INSC_PRINCIPAL_INTEGRAL 		  = col_integer(),
                              QT_INSC_PRINCIPAL_MATUTINO 		  = col_integer(),
                              QT_INSC_PRINCIPAL_VESPERTINO 	  = col_integer(),
                              QT_INSC_PRINCIPAL_NOTURNO 		  = col_integer(),
                              QT_INSC_PRINCIPAL_EAD 			    = col_integer(),
                              QT_INSC_OUTRA_VAGA_INTEGRAL 	  = col_integer(),
                              QT_INSC_OUTRA_VAGA_MATUTINO 	  = col_integer(),
                              QT_INSC_OUTRA_VAGA_VESPERTINO 	= col_integer(),
                              QT_INSC_OUTRA_VAGA_NOTURNO 		  = col_integer(),
                              QT_INSC_OUTRA_VAGA_EAD 			    = col_integer(),
                              QT_INSC_ANUAL_INTEGRAL 			    = col_integer(),
                              QT_INSC_ANUAL_MATUTINO 			    = col_integer(),
                              QT_INSC_ANUAL_VESPERTINO 		    = col_integer(),
                              QT_INSC_ANUAL_NOTURNO 			    = col_integer(),
                              QT_INSC_ANUAL_EAD 				      = col_integer(),
                              QT_VAGAS_NOVAS_INTEGRAL 		    = col_integer(),
                              QT_VAGAS_NOVAS_MATUTINO 		    = col_integer(),
                              QT_VAGAS_NOVAS_VESPERTINO 		  = col_integer(),
                              QT_VAGAS_NOVAS_NOTURNO 			    = col_integer(),
                              QT_VAGAS_NOVAS_EAD 				      = col_integer(),
                              QT_VAGAS_REMAN_INTEGRAL 		    = col_integer(),
                              QT_VAGAS_REMAN_MATUTINO 		    = col_integer(),
                              QT_VAGAS_REMAN_VESPERTINO 		  = col_integer(),
                              QT_VAGAS_REMAN_NOTURNO 			    = col_integer(),
                              QT_VAGAS_REMAN_EAD 				      = col_integer(),
                              QT_VAGAS_PROG_ESP_INTEGRAL 		  = col_integer(),
                              QT_VAGAS_PROG_ESP_MATUTINO 		  = col_integer(),
                              QT_VAGAS_PROG_ESP_VESPERTINO 	  = col_integer(),
                              QT_VAGAS_PROG_ESP_NOTURNO 		  = col_integer(),
                              QT_VAGAS_PROG_ESP_EAD 			    = col_integer(),
                              QT_VAGAS_PRINCIPAL_INTEGRAL 	  = col_integer(),
                              QT_VAGAS_PRINCIPAL_MATUTINO 	  = col_integer(),
                              QT_VAGAS_PRINCIPAL_VESPERTINO 	= col_integer(),
                              QT_VAGAS_PRINCIPAL_NOTURNO 		  = col_integer(),
                              QT_VAGAS_PRINCIPAL_EAD 			    = col_integer(),
                              QT_VAGAS_OUTRAS_INTEGRAL 		    = col_integer(),
                              QT_VAGAS_OUTRAS_MATUTINO 		    = col_integer(),
                              QT_VAGAS_OUTRAS_VESPERTINO 		  = col_integer(),
                              QT_VAGAS_OUTRAS_NOTURNO 		    = col_integer(),
                              QT_VAGAS_OUTRAS_EAD 			      = col_integer(),
                              QT_VAGAS_ANUAL_INTEGRAL 		    = col_integer(),
                              QT_VAGAS_ANUAL_MATUTINO 		    = col_integer(),
                              QT_VAGAS_ANUAL_VESPERTINO 		  = col_integer(),
                              QT_VAGAS_ANUAL_NOTURNO 			    = col_integer(),
                              QT_VAGAS_ANUAL_EAD 				      = col_integer(),
                              QT_MATRICULA_TOTAL 				      = col_integer(),
                              QT_CONCLUINTE_TOTAL 			      = col_integer(),
                              QT_INGRESSO_TOTAL 				      = col_integer(),
                              QT_INGRESSO_VAGA_NOVA 			    = col_integer(),
                              QT_INGRESSO_PROCESSO_SELETIVO 	= col_integer(),
                              QT_VAGA_TOTAL 					        = col_integer(),
                              QT_INSCRITO_TOTAL				        = col_integer()), 
                       locale = locale(encoding = "ISO-8859-1"))

#tratando os dados e colunas não existentes
#
BaseCurso = BaseCurso %>% dplyr::select(everything()) %>% 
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
  left_join(dplyr::select(BaseMun, SGL_UF, DS_MESORREGIAO, DS_MICRORREGIAO, NOME_MUNICIPIO, LATITUDE, LONGITUDE, CO_MUNICIPIO), by = c("CO_MUNICIPIO" = "CO_MUNICIPIO"))


#salvando no banco de dados
saveRDS(BaseCurso, "./data/curso_2018_data.rds")

#liberando variável
rm(BaseMun)
rm(BaseCurso)
gc()
```

### Docentes das IES - 2018

Importação e tratamento do arquivo relativo ao registro dos docentes das IES em 2018

```{r}
#leitura base DOCENTE - 2018
BaseDocente = read_delim("./raw-data/SUP_DOCENTE_2018.CSV", 
                         "|", 
                         escape_double = FALSE, 
                         col_types = 
                           cols(NU_ANO_CENSO                 = col_integer(),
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
BaseDocente = BaseDocente %>% dplyr::select(everything()) %>% 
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
      TP_REGIME_TRABALHO == 2  ~ "INTEGRAL NÃO EXCLUSIVA",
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
    
    DT_NASC = lubridate::date(str_c(NU_ANO_NASCIMENTO,'-', NU_MES_NASCIMENTO, '-', NU_DIA_NASCIMENTO))
  )

#salvando no banco de dados
saveRDS(BaseDocente, "./data/docente_2018_data.rds")
#liberando variavel
rm(BaseDocente)

```

### Locais de Oferta (pólos) das IES - 2018

Importação e tratamento do arquivo relativo ao registro dos pólos das IES em 2017

```{r}
#leitura base LOCAIS OFERTA - 2018
BaseLocalOferta = read_delim("./raw-data/SUP_LOCAL_OFERTA_2018.CSV", 
                       "|", 
                       escape_double = FALSE, 
                       col_types = 
                         cols(NU_ANO_CENSO                     = col_integer(),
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
BaseLocalOferta = BaseLocalOferta %>% 
  left_join(dplyr::select(BaseMun, SGL_UF, DS_MESORREGIAO, DS_MICRORREGIAO, NOME_MUNICIPIO, LATITUDE, LONGITUDE, CO_MUNICIPIO), by = c("CO_MUNICIPIO" = "CO_MUNICIPIO"))

#salvando no banco de dados
saveRDS(BaseLocalOferta, "./data/localoferta_2018_data.rds")
#liberando vari?vel
rm(BaseLocalOferta)
rm(BaseMun)
gc()
```

### Matrículas das IES - 2018

Importação e tratamento do arquivo relativo ao registro das matrículas das IES em 2018

```{r}
#leitura base MATRICULAS - 2018
 BaseAluno = readr::read_delim("./raw-data/SUP_ALUNO_2018.CSV",
                        delim = "|",
                        escape_double = FALSE,
                        col_types = 
                         cols(NU_ANO_CENSO                  = col_integer(),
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
                              IN_TGD_AUTISMO               = col_integer(),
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
 
 BaseAluno = BaseAluno %>% dplyr::select(everything()) %>%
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
       TP_SITUACAO == 7  ~ "FALECIDO"))

 BaseMun = readRDS("./data/cad_municipios_data.rds")
 BaseAluno = BaseAluno %>%
   left_join(dplyr::select(BaseMun, SGL_UF, DS_MESORREGIAO, DS_MICRORREGIAO, NOME_MUNICIPIO, LATITUDE, LONGITUDE, CO_MUNICIPIO), by = c("CO_MUNICIPIO_NASCIMENTO" = "CO_MUNICIPIO"))

#salvando no banco de dados
 saveRDS(BaseAluno, "./data/aluno_2018_data.rds")
 rm(BaseAluno)
 rm(BaseMun)
 gc()
```

## Tratamento e Uniformização dos dados

A seção trata da uniformização, reconfiguração dos dados e montagem das bases de dados necessárias para a exploração e análise

### Consolidação dos dados das IES - 2018

Agrupamentos e calculos para facilitar a consolidação nas mantenedoras.

```{r }
#*carga dos dados 2017 importados por ies_import_data
ies_2018_full = readRDS("./data/ies_2018_data.rds")
#* SELECIONAR CAMPOS FINANCEIROS E AGRUPAMENTOS, LOCALIZAÇÃO, IDENTIFICAÇÃO DA IES.
ies_2018_ext = ies_2018_full %>% dplyr::select(c(1,2,3,5,6,11,13,38:55))

#criar indice de qualificação corpo técnico = IQCTA
ies_2018_IQCTA = ies_2018_full %>% dplyr::select(c(1,2,13:27))
ies_2018_IQCTA = ies_2018_IQCTA %>% mutate(
                        QT_TEC_D = QT_TEC_DOUTORADO_FEM+QT_TEC_DOUTORADO_MASC,
                        QT_TEC_M = QT_TEC_MESTRADO_FEM+QT_TEC_MESTRADO_MASC,
                        QT_TEC_E = QT_TEC_ESPECIALIZACAO_FEM+QT_TEC_ESPECIALIZACAO_MASC,
                        QT_TEC_G = QT_TEC_SUPERIOR_FEM+QT_TEC_SUPERIOR_MASC,
                        QT_TEC_MD= QT_TEC_MEDIO_FEM+QT_TEC_MEDIO_MASC,
                        QT_TEC_F = QT_TEC_FUNDAMENTAL_COMP_FEM+QT_TEC_FUNDAMENTAL_COMP_MASC)
ies_2018_IQCTA = ies_2018_IQCTA %>% dplyr::select(c(1,2, 18:23))
ies_2018_ext = ies_2018_ext %>% left_join(ies_2018_IQCTA)
rm(ies_2018_full)
rm(ies_2018_IQCTA)

#* CRIAR COLUNAS COM TOTAL DE DOCENTES ATIVOS e IQCD
#* 
docentes_2018_full = readRDS("./data/docente_2018_data.rds")

docentes_2018_consolidado_IES = docentes_2018_full %>% 
  dplyr::select(c(1,2,7,8)) %>%         #pega somente ano censo, co_ies e situacao
  filter(TP_SITUACAO == 1) %>% #filtra somente os ativos
  group_by(NU_ANO_CENSO, CO_IES) %>% 
  dplyr::summarise(QT_DOC = n(), #conta os registros
            QT_DOC_D = sum(TP_ESCOLARIDADE == 5), 
            QT_DOC_M = sum(TP_ESCOLARIDADE == 4),
            QT_DOC_E = sum(TP_ESCOLARIDADE == 3),
            QT_DOC_G = sum(TP_ESCOLARIDADE == 2),
            QT_DOC_SG = sum(TP_ESCOLARIDADE == 1))
ies_2018_ext = ies_2018_ext %>% dplyr::select(everything()) %>% 
  left_join(docentes_2018_consolidado_IES, by = c("NU_ANO_CENSO" = "NU_ANO_CENSO", "CO_IES" = "CO_IES"))


rm(docentes_2018_consolidado_IES)
rm(docentes_2018_full)

#* CRIAR COLUNAS COM DADOS DOS CURSOS
#* 
cursos_2018_full = readRDS("./data/curso_2018_data.rds")
polos_2018_full = readRDS("./data/localoferta_2018_data.rds")

cursos_2018_consolidado_IES = cursos_2018_full %>% 
  dplyr::select(c(1,2,11,108,111)) %>%         #pega somente ano censo, co_ies e situacao
  filter(TP_SITUACAO == 1) %>% #filtra somente os ativos
  group_by(NU_ANO_CENSO, CO_IES, TP_SITUACAO) %>% 
  dplyr::summarise(TVAGAS = sum (QT_VAGA_TOTAL), TINGRESSOS = sum(QT_INGRESSO_TOTAL))
cursos_2018_consolidado_IES = cursos_2018_consolidado_IES %>% dplyr::select(-c(3))

#POLOS
talunos_polos = cursos_2018_full %>% dplyr::select(1,2,5,9,106)

tpolos = polos_2018_full %>% dplyr::select(1,2,4,8,10)

polos_2018_consolidado_IES = talunos_polos %>% left_join(tpolos, by = c("NU_ANO_CENSO" = "NU_ANO_CENSO", "CO_IES" = "CO_IES", "CO_LOCAL_OFERTA" = "CO_LOCAL_OFERTA", "CO_CURSO" = "CO_CURSO"))

polos_2018_consolidado_IES[is.na(polos_2018_consolidado_IES)] = 0

polos_2018_consolidado_IES = polos_2018_consolidado_IES %>% group_by(NU_ANO_CENSO, CO_IES) %>% filter(IN_SEDE != 1) %>% 
                             dplyr::summarise(TMATR_FSEDE = sum(QT_MATRICULA_TOTAL))
                          

ies_2018_ext = ies_2018_ext %>% dplyr::select(everything()) %>% 
  left_join(cursos_2018_consolidado_IES, c(TVAGAS, TINGRESSOS), by = c("NU_ANO_CENSO" = "NU_ANO_CENSO", "CO_IES" = "CO_IES")) %>% 
  left_join(polos_2018_consolidado_IES, TMATR_FSEDE, by = c("NU_ANO_CENSO" = "NU_ANO_CENSO", "CO_IES" = "CO_IES"))

ies_2018_ext[is.na(ies_2018_ext)] = 0

rm(cursos_2018_consolidado_IES)
rm(cursos_2018_full)
rm(polos_2018_full)
rm(talunos_polos)
rm(tpolos)
rm(polos_2018_consolidado_IES)
#* CRIAR COLUNAS COM TOTAL DE ALUNOS ATIVOS PRESENCIAL E EAD
#* 
alunos_2018_full = readRDS("./data/aluno_2018_data.rds")

alunos_2018_consolidado_IES = alunos_2018_full %>% 
  dplyr::select(c(1,2,8,9,10,39,61,75)) %>%         #pega ano censo, co_ies, situacao, modalidade e financiamento/bolsas
  filter(TP_NIVEL_ACADEMICO == 1) %>% 
  group_by(NU_ANO_CENSO, CO_IES) %>% 
  dplyr::summarise(QTD_ALUNO_PRESENCIAL = sum(TP_MODALIDADE_ENSINO == 1 & TP_SITUACAO %in% c(2,6)), 
            QTD_ALUNO_EAD = sum(TP_MODALIDADE_ENSINO == 2 &TP_SITUACAO %in% c(2,6)), 
            QTD_ALUNO_ATIVO = QTD_ALUNO_PRESENCIAL+QTD_ALUNO_EAD,
            QTD_ALUNO_EVADIDO = sum((TP_SITUACAO %in% c(3,4,7))),
            QTD_ALUNO_FINANC = sum((IN_FINANCIAMENTO_ESTUDANTIL == 1 & TP_SITUACAO %in% c(2,6))),
            QTD_ALUNO_BOLSA = sum((IN_APOIO_SOCIAL == 1 & TP_SITUACAO %in% c(2,6))),
            QTD_ALUNOS = QTD_ALUNO_ATIVO + QTD_ALUNO_EVADIDO) #conta os registros

ies_2018_ext = ies_2018_ext %>% dplyr::select(everything()) %>% 
    left_join(alunos_2018_consolidado_IES, dplyr::select(QTD_ALUNO_PRESENCIAL, 
                                                  QTD_ALUNO_EAD, 
                                                  QTD_ALUNO_ATIVO, 
                                                  QTD_ALUNO_EVADIDO, 
                                                  QTD_ALUNO_FINANC,
                                                  QTD_ALUNO_BOLSA, 
                                                  QTD_ALUNOS), 
              by = c("NU_ANO_CENSO" = "NU_ANO_CENSO", "CO_IES" = "CO_IES"))

ies_2018_ext[is.na(ies_2018_ext)] = 0
saveRDS(ies_2018_ext,"./data/ies_consolidado_2018_data.rds")
rm(alunos_2018_consolidado_IES)
rm(alunos_2018_full)
gc()
```

Total de registros e dimensões:

```{r}
dim(ies_2018_ext)
rm (ies_2018_ext)
gc()

```

### Consolidação dos dados nas mantenedoras - 2018

Nesta etapa consolidaremos os dados das IES nas suas mantenedoras, agraupando os valores financeiros de acordo com as regras e criando as váriaveis de suporte

```{r }
#*** TRATANDO, EXTRAINDO E CONVERTENDO 2018
#*carga dos dados tratados por ies_convert_data
ies_2018_ext = readRDS("./data/ies_consolidado_2018_data.rds")

# deixando somente as privadas
ies_2018_ext = ies_2018_ext %>% filter(NO_CATEGORIA_ADMINISTRATIVA %in% c("PRIVADA COM FINS LUCRATIVOS", "PRIVADA SEM FINS LUCRATIVOS"))

#primeiro selecionar TP_REFERENTE == 2 e somar todos os campos
tpr2_2018 = ies_2018_ext %>% dplyr::select(c(1,4,5,7:18,26:47)) %>% filter(TP_REFERENTE == 2) %>% dplyr::select(-c(5))%>% 
                             group_by(NU_ANO_CENSO, CO_MANTENEDORA,NO_MANTENEDORA) %>% 
                             dplyr::summarise(VL_RECEITA_PROPRIA         = sum(VL_RECEITA_PROPRIA),
                                       VL_RECEITA_TRANSFERENCIA   = sum (VL_RECEITA_TRANSFERENCIA),
                                       VL_RECEITA_OUTRA           = sum(VL_RECEITA_OUTRA),
                                       VL_DESPESA_PESSOAL_DOCENTE = sum(VL_DESPESA_PESSOAL_DOCENTE),
                                       VL_DESPESA_PESSOAL_TECNICO = sum(VL_DESPESA_PESSOAL_TECNICO),
                                       VL_DESPESA_PESSOAL_ENCARGO = sum(VL_DESPESA_PESSOAL_ENCARGO),
                                       VL_DESPESA_CUSTEIO         = sum(VL_DESPESA_CUSTEIO),
                                       VL_DESPESA_INVESTIMENTO    = sum(VL_DESPESA_INVESTIMENTO),
                                       VL_DESPESA_PESQUISA        = sum(VL_DESPESA_PESQUISA),
                                       VL_DESPESA_OUTRA           = sum(VL_DESPESA_OUTRA),
                                       QT_TEC_TOTAL               = sum(QT_TEC_TOTAL),
                                       QT_TEC_D                   = sum(QT_TEC_D),
                                       QT_TEC_M                   = sum(QT_TEC_M),
                                       QT_TEC_E                   = sum(QT_TEC_E),
                                       QT_TEC_G                   = sum(QT_TEC_G),
                                       QT_TEC_MD                  = sum(QT_TEC_MD),
                                       QT_TEC_F                   = sum(QT_TEC_F),
                                       QT_DOC                     = sum(QT_DOC),
                                       QT_DOC_D                   = sum(QT_DOC_D),
                                       QT_DOC_M                   = sum(QT_DOC_M),
                                       QT_DOC_E                   = sum(QT_DOC_E),
                                       QT_DOC_G                   = sum(QT_DOC_G),
                                       QT_DOC_SG                  = sum(QT_DOC_SG),
                                       TVAGAS                     = sum(TVAGAS),
                                       TINGRESSOS                 = sum(TINGRESSOS),
                                       TMATR_FSEDE                = sum(TMATR_FSEDE),
                                       QTD_ALUNO_PRESENCIAL       = sum(QTD_ALUNO_PRESENCIAL),
                                       QTD_ALUNO_EAD              = sum(QTD_ALUNO_EAD),
                                       QTD_ALUNO_ATIVO            = sum(QTD_ALUNO_ATIVO),
                                       QTD_ALUNO_EVADIDO          = sum(QTD_ALUNO_EVADIDO),
                                       QTD_ALUNO_FINANC           = sum(QTD_ALUNO_FINANC),
                                       QTD_ALUNO_BOLSA            = sum(QTD_ALUNO_BOLSA),
                                       QTD_ALUNOS                 = sum(QTD_ALUNOS))


#segundo passo, selecionar TP_REFERENTE == 1 e usar media para valores financeiros e soma para outros
tpr1_2018 = ies_2018_ext %>% dplyr::select(c(1,4,5,7:18,26:47)) %>% filter(TP_REFERENTE == 1) %>% dplyr::select(-c(5))%>% 
                             group_by(NU_ANO_CENSO, CO_MANTENEDORA,NO_MANTENEDORA) %>% 
                             dplyr::summarise(VL_RECEITA_PROPRIA         = mean(VL_RECEITA_PROPRIA),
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
                                       QT_TEC_D                   = sum(QT_TEC_D),
                                       QT_TEC_M                   = sum(QT_TEC_M),
                                       QT_TEC_E                   = sum(QT_TEC_E),
                                       QT_TEC_G                   = sum(QT_TEC_G),
                                       QT_TEC_MD                  = sum(QT_TEC_MD),
                                       QT_TEC_F                   = sum(QT_TEC_F),
                                       QT_DOC                     = sum(QT_DOC),
                                       QT_DOC_D                   = sum(QT_DOC_D),
                                       QT_DOC_M                   = sum(QT_DOC_M),
                                       QT_DOC_E                   = sum(QT_DOC_E),
                                       QT_DOC_G                   = sum(QT_DOC_G),
                                       QT_DOC_SG                  = sum(QT_DOC_SG),
                                       TVAGAS                     = sum(TVAGAS),
                                       TINGRESSOS                 = sum(TINGRESSOS),
                                       TMATR_FSEDE                = sum(TMATR_FSEDE),
                                       QTD_ALUNO_PRESENCIAL       = sum(QTD_ALUNO_PRESENCIAL),
                                       QTD_ALUNO_EAD              = sum(QTD_ALUNO_EAD),
                                       QTD_ALUNO_ATIVO            = sum(QTD_ALUNO_ATIVO),
                                       QTD_ALUNO_EVADIDO          = sum(QTD_ALUNO_EVADIDO),
                                       QTD_ALUNO_FINANC           = sum(QTD_ALUNO_FINANC),
                                       QTD_ALUNO_BOLSA            = sum(QTD_ALUNO_BOLSA),
                                       QTD_ALUNOS                 = sum(QTD_ALUNOS))
#terceiro passo, juntar as 2 anteriores e somar novamente os campos de valores
mant_2018_agrupado = union_all(tpr1_2018, tpr2_2018)
mant_2018_agrupado = mant_2018_agrupado %>% 
                     group_by(NU_ANO_CENSO,CO_MANTENEDORA,NO_MANTENEDORA) %>% 
                             dplyr::summarise(VL_RECEITA_PROPRIA         = sum(VL_RECEITA_PROPRIA),
                                       VL_RECEITA_TRANSFERENCIA   = sum (VL_RECEITA_TRANSFERENCIA),
                                       VL_RECEITA_OUTRA           = sum(VL_RECEITA_OUTRA),
                                       VL_DESPESA_PESSOAL_DOCENTE = sum(VL_DESPESA_PESSOAL_DOCENTE),
                                       VL_DESPESA_PESSOAL_TECNICO = sum(VL_DESPESA_PESSOAL_TECNICO),
                                       VL_DESPESA_PESSOAL_ENCARGO = sum(VL_DESPESA_PESSOAL_ENCARGO),
                                       VL_DESPESA_CUSTEIO         = sum(VL_DESPESA_CUSTEIO),
                                       VL_DESPESA_INVESTIMENTO    = sum(VL_DESPESA_INVESTIMENTO),
                                       VL_DESPESA_PESQUISA        = sum(VL_DESPESA_PESQUISA),
                                       VL_DESPESA_OUTRA           = sum(VL_DESPESA_OUTRA),
                                       QT_TEC_TOTAL               = sum(QT_TEC_TOTAL),
                                       QT_TEC_D                   = sum(QT_TEC_D),
                                       QT_TEC_M                   = sum(QT_TEC_M),
                                       QT_TEC_E                   = sum(QT_TEC_E),
                                       QT_TEC_G                   = sum(QT_TEC_G),
                                       QT_TEC_MD                  = sum(QT_TEC_MD),
                                       QT_TEC_F                   = sum(QT_TEC_F),
                                       QT_DOC                     = sum(QT_DOC),
                                       QT_DOC_D                   = sum(QT_DOC_D),
                                       QT_DOC_M                   = sum(QT_DOC_M),
                                       QT_DOC_E                   = sum(QT_DOC_E),
                                       QT_DOC_G                   = sum(QT_DOC_G),
                                       QT_DOC_SG                  = sum(QT_DOC_SG),
                                       TVAGAS                     = sum(TVAGAS),
                                       TINGRESSOS                 = sum(TINGRESSOS),
                                       TMATR_FSEDE                = sum(TMATR_FSEDE),
                                       QTD_ALUNO_PRESENCIAL       = sum(QTD_ALUNO_PRESENCIAL),
                                       QTD_ALUNO_EAD              = sum(QTD_ALUNO_EAD),
                                       QTD_ALUNO_ATIVO            = sum(QTD_ALUNO_ATIVO),
                                       QTD_ALUNO_EVADIDO          = sum(QTD_ALUNO_EVADIDO),
                                       QTD_ALUNO_FINANC           = sum(QTD_ALUNO_FINANC),
                                       QTD_ALUNO_BOLSA            = sum(QTD_ALUNO_BOLSA),
                                       QTD_ALUNOS                 = sum(QTD_ALUNOS))                      

#validação com dados de matriculas divulgado em graduação privada (6.373.274)
total_2018 = sum(mant_2018_agrupado$QTD_ALUNO_ATIVO)
```

Total de registros e dimensões.
Também compara a quantidade de matriculas ativas em comparação com a sinopse estatística oficial 2018, para fins de validação:

Total de Matrículas ativas divulgada na sinopse = 6.241.307

```{r}
total_2018
dim(ies_2018_ext)
#salvando dataset
saveRDS(mant_2018_agrupado,"./data/mant_2018_agrupado_data.rds")
rm(mant_2018_agrupado)
rm(ies_2018_ext)
rm(tpr1_2018)
rm(tpr2_2018)

rm (total_2018)
```

## Exploração e Análise de Dados

Esta seção se dedica a explorar as informações de acordo com cada visualização elaborada.

### Análise de fatores que podem se correlacionar com o resultado do ponto de equilíbrio das mantenedoras

**MONTAGEM E ANÁLISE**

```{r}
# MONTAGEM DO DATASET
mant_2018_agrupado = readRDS("./data/mant_2018_agrupado_data.rds")

ds_PEQ_2018 = mant_2018_agrupado %>% select_all() %>% 
              mutate(VDPEQ = ((VL_RECEITA_PROPRIA - #somente receitas com mensalidades
                              (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+VL_DESPESA_PESSOAL_ENCARGO+
                               VL_DESPESA_CUSTEIO+VL_DESPESA_PESQUISA+VL_DESPESA_OUTRA))/
                               (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+
                                VL_DESPESA_PESSOAL_ENCARGO+VL_DESPESA_CUSTEIO+
                                VL_DESPESA_PESQUISA+VL_DESPESA_OUTRA)), #variavel distancia ponto de equilíbrio
                     VRAD = QTD_ALUNO_ATIVO/QT_DOC,
                     VRAF = QTD_ALUNO_ATIVO/QT_TEC_TOTAL, #alterado para alunos/funcionarios
                     VCFPA = (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+VL_DESPESA_PESSOAL_ENCARGO)/QTD_ALUNO_ATIVO,
                     VCODA = (VL_DESPESA_CUSTEIO+VL_DESPESA_OUTRA)/QTD_ALUNO_ATIVO,
                     VTMA = (VL_RECEITA_PROPRIA/QTD_ALUNO_ATIVO),
                     VOCIO = TINGRESSOS/TVAGAS,
                     VEAD = QTD_ALUNO_EAD/QTD_ALUNO_ATIVO,
                     VPOL = TMATR_FSEDE/QTD_ALUNO_ATIVO,
                     IQCTA = ((5*QT_TEC_D+3*QT_TEC_M+2*QT_TEC_E+QT_TEC_G+0.75*QT_TEC_MD+0.5*QT_TEC_F)/
                                QT_TEC_TOTAL),
                     IQCDO = ((5*QT_DOC_D+3*QT_DOC_M+2*QT_DOC_E+1*QT_DOC_G)/QT_DOC),
                     VFINE = QTD_ALUNO_FINANC / QTD_ALUNO_ATIVO,
                     VBOLS = QTD_ALUNO_BOLSA / QTD_ALUNO_ATIVO,
                     VEVAD = QTD_ALUNO_EVADIDO / QTD_ALUNOS,
                     VRENC = VL_DESPESA_PESSOAL_ENCARGO/(VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO),
                    Porte_S = case_when(QTD_ALUNO_ATIVO<=3000 ~ "P",
                                        QTD_ALUNO_ATIVO>3000 & QTD_ALUNO_ATIVO<=7000 ~ "M",
                                        QTD_ALUNO_ATIVO>7000 & QTD_ALUNO_ATIVO<=20000 ~ "G",
                                        QTD_ALUNO_ATIVO>20000 ~ "GG"))

ds_PEQ_2018 = ds_PEQ_2018 %>% dplyr::select(2,37:51)
ds_PEQ_2018 = (ds_PEQ_2018[,2:17])
rm(mant_2018_agrupado)

```

**ANÁLISE E REMOÇÃO DE OUTLIERS**

Sumário antes da remoção:

```{r message=FALSE, warning=FALSE, paged.print=FALSE}
antes = dim (ds_PEQ_2018)
tbl_summary(ds_PEQ_2018, statistic = list(all_continuous() ~ "{mean} ({p25},{p75})")) #usando gtsummary
```

Boxplot antes do tratamento:

```{r message=FALSE, warning=FALSE, paged.print=FALSE}
ds_boxplot_all = melt(ds_PEQ_2018, id.vars = 'CO_MANTENEDORA', measure.vars = c('VCFPA', 'VTMA'))
ggplot(data = ds_boxplot_all, aes(x=variable, y=value, fill=variable)) +
    geom_boxplot() +
    scale_fill_viridis(discrete = TRUE, alpha=0.6) +
    geom_jitter(color="black", size=0.4, alpha=0.9) +
    theme_ipsum() +
    theme(
      legend.position="none",
      plot.title = element_text(size=11)
    ) +
    ggtitle("Análise de Variáveis Delimitadoras") +
    xlab("")
```

Tratamento e remoção dos extremos, remoção de vazios e outliers com técnica distância de Mahalanobis (p<0.001)

```{r Tratamento e Outliers 2018, message=TRUE, warning=TRUE, paged.print=FALSE}
# remoção de dados vazios ou não calculaveis
ds_PEQ_2018_origem = ds_PEQ_2018
ds_PEQ_2018 = na.omit(ds_PEQ_2018)
ds_PEQ_2018 = ds_PEQ_2018[!is.infinite(rowSums(ds_PEQ_2018)),]
dim(ds_PEQ_2018)
#calculando Mahalanobis com as variáveis preditoras somente
df2 = ds_PEQ_2018[, -c(1,2)]
m_dist = mahalanobis(df2, colMeans(df2), cov(df2))
ds_PEQ_2018$MD = round(m_dist, 1)
ds_PEQ_2018$p_value = pchisq(ds_PEQ_2018$MD, df = ncol(ds_PEQ_2018[,3:16]), lower.tail = F)
ds_PEQ_2018$outlier = "No"
ds_PEQ_2018$outlier[ds_PEQ_2018$p_value <0.001] = "Yes"    #seta outlier
table(ds_PEQ_2018$outlier)
ds_PEQ_2018_noOutliers = ds_PEQ_2018 %>%  filter(outlier == "No")

```

Sumário após remoção:

```{r message=FALSE, warning=FALSE}
tbl_summary(ds_PEQ_2018_noOutliers, statistic = list(all_continuous() ~ "{mean} ({p25},{p75})")) #usando gtsummary
```

Boxplot após tratamento:

```{r message=FALSE, warning=FALSE}
ds_boxplot_NoOutliers = melt(ds_PEQ_2018_noOutliers, id.vars = 'CO_MANTENEDORA', measure.vars = c('VCFPA', 'VTMA'))
ggplot(data = ds_boxplot_NoOutliers, aes(x=variable, y=value, fill=variable)) +
    geom_boxplot() +
    scale_fill_viridis(discrete = TRUE, alpha=0.6) +
    geom_jitter(color="black", size=0.4, alpha=0.9) +
    theme_ipsum() +
    theme(
      legend.position="none",
      plot.title = element_text(size=11)
    ) +
    ggtitle("Análise de Variáveis Delimitadoras") +
    xlab("")
```

Perda Total dos registros (em %)

```{r message=TRUE, warning=TRUE}
perda = 1-(dim(ds_PEQ_2018_noOutliers)[1]/antes[1])
paste(round(100*perda, 2), "%", sep="")

```

**ANÁLISE DOS RESÍDUOS OUTLIERS**

```{r message=TRUE, warning=TRUE}
dim (ds_PEQ_2018_origem)
dim (ds_PEQ_2018_noOutliers)
ds_2018_Outliers = ds_PEQ_2018_origem %>% filter(!(CO_MANTENEDORA %in% ds_PEQ_2018_noOutliers$CO_MANTENEDORA))
sum(is.na(ds_2018_Outliers)) # vazios
(dim(ds_2018_Outliers)[1])-sum(is.na(ds_2018_Outliers))#fora de distância

```

**ANÁLISE DE COMPONENTES PRINCIPAIS - PCA**

```{r PCA 2018, message=FALSE, warning=FALSE}
# analise PCA - Componentes Principais
# Filtrando variáveis númericas
ds_pca = ds_PEQ_2018_noOutliers[,3:16]
# Calculando o desvio padrão das variáveis
sapply(ds_pca, sd)
# PCA com a matriz de covariâncias
pca_cov = prcomp(ds_pca)
summary(pca_cov)

# PCA com a matriz de correlação (variáveis padronizadas)
pca_corr = prcomp(ds_pca, center = T, scale = T)
summary(pca_corr)$importance
summary (pca_corr$rotation)

# Gráfico das variáveis
fviz_pca_var(pca_corr,arrowsize = 1, circlesize = 1,
             col.var = "contrib", # Cor por contribuições para o PC
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
             repel = TRUE,     
             legend.title = "Contribuição"
)
```

Processo de análise de regressão múltipla

```{r message=FALSE, warning=FALSE}
# Modelo de Regressão Linear Múltipla

ds_RLM = ds_PEQ_2018_noOutliers
summary(ds_RLM)

# Correlograma
corrplot(cor(ds_RLM[,c(2:16)]), method="circle", type="lower", order="original", addCoef.col = "black")
clipr::write_clip(cor(ds_RLM[,c(2:16)]))
# Modelo de regressão
modelo_RLM = lm(VDPEQ ~ ., data = ds_RLM[,2:16])
summary(modelo_RLM)
modelo_RLM.beta = lm.beta::lm.beta(modelo_RLM)
beta_padronizado = coef(modelo_RLM.beta, standardized = T)

coeficientes = coef(modelo_RLM)
beta_padronizado = coeficientes / sd(modelo_RLM$model)[,2:3]
tbl_regression(modelo_RLM, pvalue_fun =  ~ style_pvalue(.x , digits =  2)) %>% 
          modify_header(update =list(label  ~  "**Variáveis**" ,
                 p.value  ~  "**Valor-p**")) %>% bold_labels() %>%  #grifa a variavel
  bold_p(t = 0.05) %>%   #grifa os p valores menores que t
  modify_header(update =list(label  ~  "**Variáveis**")) 

kable(broom::tidy(modelo_RLM, conf.int = T))
kable(broom::glance(modelo_RLM, conf.int = T))
plot(modelo_RLM,1) #O ideal é que os pontos estejam distribuídos em torno de uma média 0.
plot(modelo_RLM$residuals) #espera-se que os pontos estejam distribuídos de forma aleatória.
car::vif(modelo_RLM) #ideal valores inferiores a 10
plot(modelo_RLM, 2)  #O ideal é que os pontos estejam próximos da linha tracejada.
shapiro.test(modelo_RLM$residuals)

#algoritmos de seleção de variáveis
ts2 = ds_PEQ_2018_noOutliers[,2:16]
modelo = stats::lm(data = ts2, VDPEQ ~ .)
summary(modelo)
stats::step(modelo, direction = "both", trace = F)
#modelo 2 recomendado
par(mfrow = c(2,2))
plot(modelo_RLM, which = c(1:4), pch = 20)

```

Processo de análise XAI - IA Explicada

```{r}
# analise XAI
# Feature Importance

#carrega arquivo
ds_xai = ds_PEQ_2018_noOutliers[2:16]
head(ds_xai)
#criamos modelo randomForest
modelo_rf = randomForest(VDPEQ ~ ., data = ds_xai, ntree = 500, prox = T)

#previsor, modelo, dados, e previsor
previsor = Predictor$new(modelo_rf,  ds_xai[,-1]   , y = ds_xai$VDPEQ  )
#feature importance
importancia = FeatureImp$new(previsor, loss = "mae")
#dataframe
importancia$results
plot(importancia)
#Feature Interaction

interacao = Interaction$new(previsor)
plot(interacao)
interacao$results
#cria modelo substituto
arvore = TreeSurrogate$new(previsor, maxdepth = 3)
#plot a árvore
plot(arvore$tree)
```
Remove todas as variáveis utilizadas
```{r message=FALSE, warning=FALSE}
rm(list = ls())
gc()
```


# Censo Superior 2019

Análise dos dados do Censo Superior 2019

## Importação dos Microdados

Importação dos microdados do censo do ensino superior 2019.
Download em: <https://www.gov.br/inep/pt-br/acesso-a-informacao/dados-abertos/microdados>.

O arquivo contém as seguintes bases (CSV) que iremos importar (base fornecida antes antes de Set/2021):

-   SUP_ALUNO_2019.CSV
-   SUP_LOCAL_OFERTA_2019.CSV
-   SUP_DOCENTE_2019.CSV
-   SUP_IES_2019.CSV
-   SUP_CURSO_2019.CSV

### Instituições - IES - 2019

Importação e tratamento do arquivo relativo ao registro das IES em 2019

```{r}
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
                                      IN_ASSINA_OUTRA_BASE   = col_integer(),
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

#tratando os dados e colunas não existentes
#
BaseIES = BaseIES %>% dplyr::select(everything()) %>% 
  mutate(NO_CATEGORIA_ADMINISTRATIVA = case_when(
    TP_CATEGORIA_ADMINISTRATIVA == 1  ~ "PUBLICA FEDERAL",
    TP_CATEGORIA_ADMINISTRATIVA == 2  ~ "PUBLICA ESTADUAL",
    TP_CATEGORIA_ADMINISTRATIVA == 3  ~ "PUBLICA MUNICIPAL",
    TP_CATEGORIA_ADMINISTRATIVA == 4  ~ "PRIVADA COM FINS LUCRATIVOS",
    TP_CATEGORIA_ADMINISTRATIVA == 5  ~ "PRIVADA SEM FINS LUCRATIVOS",
    TP_CATEGORIA_ADMINISTRATIVA == 6  ~ "PRIVADA CONFESSIONAL",
    TP_CATEGORIA_ADMINISTRATIVA == 7  ~ "ESPECIAL"),
    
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
  left_join(dplyr::select(BaseMun, SGL_UF, DS_MESORREGIAO, DS_MICRORREGIAO, NOME_MUNICIPIO, LATITUDE, LONGITUDE, CO_MUNICIPIO), by = c("CO_MUNICIPIO" = "CO_MUNICIPIO"))

saveRDS(BaseIES, "./data/ies_2019_data.rds")                          
rm(BaseIES)
rm(BaseMun)
gc()
```

### Cursos das IES - 2019

Importação e tratamento do arquivo relativo ao registro dos cursos das IES em 2019

```{r}
BaseMun = readRDS("./data/cad_municipios_data.rds")
BaseCurso = read_delim("./raw-data/SUP_CURSO_2019.CSV", 
                       "|", 
                       escape_double = FALSE, 
                       col_types = 
                         cols(NU_ANO_CENSO 					          = col_integer(),
                              CO_IES 							            = col_integer(),
                              TP_CATEGORIA_ADMINISTRATIVA 	  = col_integer(),
                              TP_ORGANIZACAO_ACADEMICA 		    = col_integer(),
                              CO_LOCAL_OFERTA 				        = col_integer(),
                              CO_UF 							            = col_integer(),
                              CO_MUNICIPIO 					          = col_integer(),
                              IN_CAPITAL 						          = col_integer(),
                              CO_CURSO 						            = col_integer(),
                              NO_CURSO 						            = col_character(),
                              TP_SITUACAO 					          = col_integer(),
                              CO_CINE_ROTULO                  = col_character(),
                              TP_GRAU_ACADEMICO 				      = col_integer(),
                              TP_MODALIDADE_ENSINO 			      = col_integer(),
                              TP_NIVEL_ACADEMICO 				      = col_integer(),
                              IN_GRATUITO 					          = col_integer(),
                              TP_ATRIBUTO_INGRESSO 			      = col_integer(),
                              NU_CARGA_HORARIA 				        = col_integer(),
                              DT_INICIO_FUNCIONAMENTO 		    = col_character(),
                              DT_AUTORIZACAO_CURSO 			      = col_character(),
                              IN_AJUDA_DEFICIENTE 			      = col_integer(),
                              IN_MATERIAL_DIGITAL 			      = col_integer(),
                              IN_MATERIAL_AMPLIADO 			      = col_integer(),
                              IN_MATERIAL_TATIL 				      = col_integer(),
                              IN_MATERIAL_IMPRESSO 			      = col_integer(),
                              IN_MATERIAL_AUDIO 				      = col_integer(),
                              IN_MATERIAL_BRAILLE 			      = col_integer(),
                              IN_MATERIAL_LIBRAS 				      = col_integer(),
                              IN_DISCIPLINA_LIBRAS 			      = col_integer(),
                              IN_TRADUTOR_LIBRAS 				      = col_integer(),
                              IN_GUIA_INTERPRETE 				      = col_integer(),
                              IN_RECURSOS_COMUNICACAO 		    = col_integer(),
                              IN_RECURSOS_INFORMATICA 		    = col_integer(),
                              IN_INTEGRAL						          = col_integer(),
                              IN_MATUTINO 					          = col_integer(),
                              IN_VESPERTINO 					        = col_integer(),
                              IN_NOTURNO 					            = col_integer(),
                              NU_INTEGRALIZACAO_INTEGRAL 		  = col_number(),
                              NU_INTEGRALIZACAO_MATUTINO 		  = col_number(),
                              NU_INTEGRALIZACAO_VESPERTINO	  = col_number(),
                              NU_INTEGRALIZACAO_NOTURNO 		  = col_number(),
                              NU_INTEGRALIZACAO_EAD 			    = col_number(),
                              IN_OFERECE_DISC_SEMI_PRES 		  = col_integer(),
                              NU_PERC_CARGA_SEMI_PRES 		    = col_number(),
                              IN_POSSUI_LABORATORIO 			    = col_integer(),
                              QT_INSC_VAGA_NOVA_INTEGRAL 		  = col_integer(),
                              QT_INSC_VAGA_NOVA_MATUTINO 		  = col_integer(),
                              QT_INSC_VAGA_NOVA_VESPERTINO	  = col_integer(),
                              QT_INSC_VAGA_NOVA_NOTURNO 		  = col_integer(),
                              QT_INSC_VAGA_NOVA_EAD 			    = col_integer(),
                              QT_INSC_VAGA_REMAN_INTEGRAL 	  = col_integer(),
                              QT_INSC_VAGA_REMAN_MATUTINO 	  = col_integer(),
                              QT_INSC_VAGA_REMAN_VESPERTINO 	= col_integer(),
                              QT_INSC_VAGA_REMAN_NOTURNO 		  = col_integer(),
                              QT_INSC_VAGA_REMAN_EAD 			    = col_integer(),
                              QT_INSC_PROG_ESP_INTEGRAL 		  = col_integer(),
                              QT_INSC_PROG_ESP_MATUTINO 		  = col_integer(),
                              QT_INSC_PROG_ESP_VESPERTINO 	  = col_integer(),
                              QT_INSC_PROG_ESP_NOTURNO 		    = col_integer(),
                              QT_INSC_PROG_ESP_EAD 			      = col_integer(),
                              QT_INSC_PRINCIPAL_INTEGRAL 		  = col_integer(),
                              QT_INSC_PRINCIPAL_MATUTINO 		  = col_integer(),
                              QT_INSC_PRINCIPAL_VESPERTINO 	  = col_integer(),
                              QT_INSC_PRINCIPAL_NOTURNO 		  = col_integer(),
                              QT_INSC_PRINCIPAL_EAD 			    = col_integer(),
                              QT_INSC_OUTRA_VAGA_INTEGRAL 	  = col_integer(),
                              QT_INSC_OUTRA_VAGA_MATUTINO 	  = col_integer(),
                              QT_INSC_OUTRA_VAGA_VESPERTINO 	= col_integer(),
                              QT_INSC_OUTRA_VAGA_NOTURNO 		  = col_integer(),
                              QT_INSC_OUTRA_VAGA_EAD 			    = col_integer(),
                              QT_INSC_ANUAL_INTEGRAL 			    = col_integer(),
                              QT_INSC_ANUAL_MATUTINO 			    = col_integer(),
                              QT_INSC_ANUAL_VESPERTINO 		    = col_integer(),
                              QT_INSC_ANUAL_NOTURNO 			    = col_integer(),
                              QT_INSC_ANUAL_EAD 				      = col_integer(),
                              QT_VAGAS_NOVAS_INTEGRAL 		    = col_integer(),
                              QT_VAGAS_NOVAS_MATUTINO 		    = col_integer(),
                              QT_VAGAS_NOVAS_VESPERTINO 		  = col_integer(),
                              QT_VAGAS_NOVAS_NOTURNO 			    = col_integer(),
                              QT_VAGAS_NOVAS_EAD 				      = col_integer(),
                              QT_VAGAS_REMAN_INTEGRAL 		    = col_integer(),
                              QT_VAGAS_REMAN_MATUTINO 		    = col_integer(),
                              QT_VAGAS_REMAN_VESPERTINO 		  = col_integer(),
                              QT_VAGAS_REMAN_NOTURNO 			    = col_integer(),
                              QT_VAGAS_REMAN_EAD 				      = col_integer(),
                              QT_VAGAS_PROG_ESP_INTEGRAL 		  = col_integer(),
                              QT_VAGAS_PROG_ESP_MATUTINO 		  = col_integer(),
                              QT_VAGAS_PROG_ESP_VESPERTINO 	  = col_integer(),
                              QT_VAGAS_PROG_ESP_NOTURNO 		  = col_integer(),
                              QT_VAGAS_PROG_ESP_EAD 			    = col_integer(),
                              QT_VAGAS_PRINCIPAL_INTEGRAL 	  = col_integer(),
                              QT_VAGAS_PRINCIPAL_MATUTINO 	  = col_integer(),
                              QT_VAGAS_PRINCIPAL_VESPERTINO 	= col_integer(),
                              QT_VAGAS_PRINCIPAL_NOTURNO 		  = col_integer(),
                              QT_VAGAS_PRINCIPAL_EAD 			    = col_integer(),
                              QT_VAGAS_OUTRAS_INTEGRAL 		    = col_integer(),
                              QT_VAGAS_OUTRAS_MATUTINO 		    = col_integer(),
                              QT_VAGAS_OUTRAS_VESPERTINO 		  = col_integer(),
                              QT_VAGAS_OUTRAS_NOTURNO 		    = col_integer(),
                              QT_VAGAS_OUTRAS_EAD 			      = col_integer(),
                              QT_VAGAS_ANUAL_INTEGRAL 		    = col_integer(),
                              QT_VAGAS_ANUAL_MATUTINO 		    = col_integer(),
                              QT_VAGAS_ANUAL_VESPERTINO 		  = col_integer(),
                              QT_VAGAS_ANUAL_NOTURNO 			    = col_integer(),
                              QT_VAGAS_ANUAL_EAD 				      = col_integer(),
                              QT_MATRICULA_TOTAL 				      = col_integer(),
                              QT_CONCLUINTE_TOTAL 			      = col_integer(),
                              QT_INGRESSO_TOTAL 				      = col_integer(),
                              QT_INGRESSO_VAGA_NOVA 			    = col_integer(),
                              QT_INGRESSO_PROCESSO_SELETIVO 	= col_integer(),
                              QT_VAGA_TOTAL 					        = col_integer(),
                              QT_INSCRITO_TOTAL				        = col_integer()), 
                       locale = locale(encoding = "ISO-8859-1"))

#tratando os dados e colunas não existentes
#
BaseCurso = BaseCurso %>% dplyr::select(everything()) %>% 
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
  left_join(dplyr::select(BaseMun, SGL_UF, DS_MESORREGIAO, DS_MICRORREGIAO, NOME_MUNICIPIO, LATITUDE, LONGITUDE, CO_MUNICIPIO), by = c("CO_MUNICIPIO" = "CO_MUNICIPIO"))


#salvando no banco de dados
saveRDS(BaseCurso, "./data/curso_2019_data.rds")

#liberando variável
rm(BaseMun)
rm(BaseCurso)
gc()
```

### Docentes das IES - 2019

Importação e tratamento do arquivo relativo ao registro dos docentes das IES em 2019

```{r}
#leitura base DOCENTE - 2019
BaseDocente = read_delim("./raw-data/SUP_DOCENTE_2019.CSV", 
                         "|", 
                         escape_double = FALSE, 
                         col_types = 
                           cols(NU_ANO_CENSO                 = col_integer(),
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
BaseDocente = BaseDocente %>% dplyr::select(everything()) %>% 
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
      TP_REGIME_TRABALHO == 2  ~ "INTEGRAL NÃO EXCLUSIVA",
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
    
    DT_NASC = lubridate::date(str_c(NU_ANO_NASCIMENTO,'-', NU_MES_NASCIMENTO, '-', NU_DIA_NASCIMENTO))
  )

#salvando no banco de dados
saveRDS(BaseDocente, "./data/docente_2019_data.rds")
#liberando variavel
rm(BaseDocente)
gc()
```

### Locais de Oferta (pólos) das IES - 2019

Importação e tratamento do arquivo relativo ao registro dos pólos das IES em 2017

```{r}
#leitura base LOCAIS OFERTA - 2019
BaseLocalOferta = read_delim("./raw-data/SUP_LOCAL_OFERTA_2019.CSV", 
                       "|", 
                       escape_double = FALSE, 
                       col_types = 
                         cols(NU_ANO_CENSO                     = col_integer(),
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
BaseLocalOferta = BaseLocalOferta %>% 
  left_join(dplyr::select(BaseMun, SGL_UF, DS_MESORREGIAO, DS_MICRORREGIAO, NOME_MUNICIPIO, LATITUDE, LONGITUDE, CO_MUNICIPIO), by = c("CO_MUNICIPIO" = "CO_MUNICIPIO"))

#salvando no banco de dados
saveRDS(BaseLocalOferta, "./data/localoferta_2019_data.rds")
#liberando vari?vel
rm(BaseLocalOferta)
rm(BaseMun)
gc()
```

### Matrículas das IES - 2019

Importação e tratamento do arquivo relativo ao registro das matrículas das IES em 2019

```{r}
#leitura base MATRICULAS - 2019
 BaseAluno = readr::read_delim("./raw-data/SUP_ALUNO_2019.CSV",
                        delim = "|",
                        escape_double = FALSE,
                        col_types = 
                         cols(NU_ANO_CENSO                  = col_integer(),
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
                              IN_TGD_AUTISMO               = col_integer(),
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
 
 BaseAluno = BaseAluno %>% dplyr::select(everything()) %>%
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
       TP_SITUACAO == 7  ~ "FALECIDO"))

 BaseMun = readRDS("./data/cad_municipios_data.rds")
 BaseAluno = BaseAluno %>%
   left_join(dplyr::select(BaseMun, SGL_UF, DS_MESORREGIAO, DS_MICRORREGIAO, NOME_MUNICIPIO, LATITUDE, LONGITUDE, CO_MUNICIPIO), by = c("CO_MUNICIPIO_NASCIMENTO" = "CO_MUNICIPIO"))

#salvando no banco de dados
 saveRDS(BaseAluno, "./data/aluno_2019_data.rds")
 rm(BaseAluno)
 rm(BaseMun)
 gc()
```

## Tratamento e Uniformização dos dados

A seção trata da uniformização, reconfiguração dos dados e montagem das bases de dados necessárias para a exploração e análise

### Consolidação dos dados das IES - 2019

Agrupamentos e calculos para facilitar a consolidação nas mantenedoras.

```{r}
#*carga dos dados 2017 importados por ies_import_data
ies_2019_full = readRDS("./data/ies_2019_data.rds")
#* SELECIONAR CAMPOS FINANCEIROS E AGRUPAMENTOS, LOCALIZAÇÃO, IDENTIFICAÇÃO DA IES.
ies_2019_ext = ies_2019_full %>% dplyr::select(c(1,2,3,5,6,11,13,38:55))

#criar indice de qualificação corpo técnico = IQCTA
ies_2019_IQCTA = ies_2019_full %>% dplyr::select(c(1,2,13:27))
ies_2019_IQCTA = ies_2019_IQCTA %>% mutate(
                        QT_TEC_D = QT_TEC_DOUTORADO_FEM+QT_TEC_DOUTORADO_MASC,
                        QT_TEC_M = QT_TEC_MESTRADO_FEM+QT_TEC_MESTRADO_MASC,
                        QT_TEC_E = QT_TEC_ESPECIALIZACAO_FEM+QT_TEC_ESPECIALIZACAO_MASC,
                        QT_TEC_G = QT_TEC_SUPERIOR_FEM+QT_TEC_SUPERIOR_MASC,
                        QT_TEC_MD= QT_TEC_MEDIO_FEM+QT_TEC_MEDIO_MASC,
                        QT_TEC_F = QT_TEC_FUNDAMENTAL_COMP_FEM+QT_TEC_FUNDAMENTAL_COMP_MASC)
ies_2019_IQCTA = ies_2019_IQCTA %>% dplyr::select(c(1,2, 18:23))
ies_2019_ext = ies_2019_ext %>% left_join(ies_2019_IQCTA)
rm(ies_2019_full)
rm(ies_2019_IQCTA)

#* CRIAR COLUNAS COM TOTAL DE DOCENTES ATIVOS e IQCD
#* 
docentes_2019_full = readRDS("./data/docente_2019_data.rds")

docentes_2019_consolidado_IES = docentes_2019_full %>% 
  dplyr::select(c(1,2,7,8)) %>%         #pega somente ano censo, co_ies e situacao
  filter(TP_SITUACAO == 1) %>% #filtra somente os ativos
  group_by(NU_ANO_CENSO, CO_IES) %>% 
  dplyr::summarise(QT_DOC = n(), #conta os registros
            QT_DOC_D = sum(TP_ESCOLARIDADE == 5), 
            QT_DOC_M = sum(TP_ESCOLARIDADE == 4),
            QT_DOC_E = sum(TP_ESCOLARIDADE == 3),
            QT_DOC_G = sum(TP_ESCOLARIDADE == 2),
            QT_DOC_SG = sum(TP_ESCOLARIDADE == 1))
ies_2019_ext = ies_2019_ext %>% dplyr::select(everything()) %>% 
  left_join(docentes_2019_consolidado_IES, by = c("NU_ANO_CENSO" = "NU_ANO_CENSO", "CO_IES" = "CO_IES"))


rm(docentes_2019_consolidado_IES)
rm(docentes_2019_full)

#* CRIAR COLUNAS COM DADOS DOS CURSOS
#* 
cursos_2019_full = readRDS("./data/curso_2019_data.rds")
polos_2019_full = readRDS("./data/localoferta_2019_data.rds")

cursos_2019_consolidado_IES = cursos_2019_full %>% 
  dplyr::select(c(1,2,11,108,111)) %>%         #pega somente ano censo, co_ies e situacao
  filter(TP_SITUACAO == 1) %>% #filtra somente os ativos
  group_by(NU_ANO_CENSO, CO_IES, TP_SITUACAO) %>% 
  dplyr::summarise(TVAGAS = sum (QT_VAGA_TOTAL), TINGRESSOS = sum(QT_INGRESSO_TOTAL))
cursos_2019_consolidado_IES = cursos_2019_consolidado_IES %>% dplyr::select(-c(3))

#POLOS
talunos_polos = cursos_2019_full %>% dplyr::select(1,2,5,9,106)

tpolos = polos_2019_full %>% dplyr::select(1,2,4,8,10)

polos_2019_consolidado_IES = talunos_polos %>% left_join(tpolos, by = c("NU_ANO_CENSO" = "NU_ANO_CENSO", "CO_IES" = "CO_IES", "CO_LOCAL_OFERTA" = "CO_LOCAL_OFERTA", "CO_CURSO" = "CO_CURSO"))

polos_2019_consolidado_IES[is.na(polos_2019_consolidado_IES)] = 0

polos_2019_consolidado_IES = polos_2019_consolidado_IES %>% group_by(NU_ANO_CENSO, CO_IES) %>% filter(IN_SEDE != 1) %>% 
                             dplyr::summarise(TMATR_FSEDE = sum(QT_MATRICULA_TOTAL))
                          

ies_2019_ext = ies_2019_ext %>% dplyr::select(everything()) %>% 
  left_join(cursos_2019_consolidado_IES, c(TVAGAS, TINGRESSOS), by = c("NU_ANO_CENSO" = "NU_ANO_CENSO", "CO_IES" = "CO_IES")) %>% 
  left_join(polos_2019_consolidado_IES, TMATR_FSEDE, by = c("NU_ANO_CENSO" = "NU_ANO_CENSO", "CO_IES" = "CO_IES"))

ies_2019_ext[is.na(ies_2019_ext)] = 0

rm(cursos_2019_consolidado_IES)
rm(cursos_2019_full)
rm(polos_2019_full)
rm(talunos_polos)
rm(tpolos)
rm(polos_2019_consolidado_IES)
gc()
#* CRIAR COLUNAS COM TOTAL DE ALUNOS ATIVOS PRESENCIAL E EAD
#* 
alunos_2019_full = readRDS("./data/aluno_2019_data.rds")

alunos_2019_consolidado_IES = alunos_2019_full %>% 
  dplyr::select(c(1,2,8,9,10,39,61,75)) %>%         #pega ano censo, co_ies, situacao, modalidade e financiamento/bolsas
  filter(TP_NIVEL_ACADEMICO == 1) %>% 
  group_by(NU_ANO_CENSO, CO_IES) %>% 
  dplyr::summarise(QTD_ALUNO_PRESENCIAL = sum(TP_MODALIDADE_ENSINO == 1 & TP_SITUACAO %in% c(2,6)), 
            QTD_ALUNO_EAD = sum(TP_MODALIDADE_ENSINO == 2 &TP_SITUACAO %in% c(2,6)), 
            QTD_ALUNO_ATIVO = QTD_ALUNO_PRESENCIAL+QTD_ALUNO_EAD,
            QTD_ALUNO_EVADIDO = sum((TP_SITUACAO %in% c(3,4,7))),
            QTD_ALUNO_FINANC = sum((IN_FINANCIAMENTO_ESTUDANTIL == 1 & TP_SITUACAO %in% c(2,6))),
            QTD_ALUNO_BOLSA = sum((IN_APOIO_SOCIAL == 1 & TP_SITUACAO %in% c(2,6))),
            QTD_ALUNOS = QTD_ALUNO_ATIVO + QTD_ALUNO_EVADIDO) #conta os registros

ies_2019_ext = ies_2019_ext %>% dplyr::select(everything()) %>% 
    left_join(alunos_2019_consolidado_IES, dplyr::select(QTD_ALUNO_PRESENCIAL, 
                                                  QTD_ALUNO_EAD, 
                                                  QTD_ALUNO_ATIVO, 
                                                  QTD_ALUNO_EVADIDO, 
                                                  QTD_ALUNO_FINANC,
                                                  QTD_ALUNO_BOLSA, 
                                                  QTD_ALUNOS), 
              by = c("NU_ANO_CENSO" = "NU_ANO_CENSO", "CO_IES" = "CO_IES"))

ies_2019_ext[is.na(ies_2019_ext)] = 0
saveRDS(ies_2019_ext,"./data/ies_consolidado_2019_data.rds")
rm(alunos_2019_consolidado_IES)
rm(alunos_2019_full)
gc()
```

Total de registros e dimensões:

```{r}
dim(ies_2019_ext)
rm (ies_2019_ext)


```

### Consolidação dos dados nas mantenedoras - 2019

Nesta etapa consolidaremos os dados das IES nas suas mantenedoras, agraupando os valores financeiros de acordo com as regras e criando as váriaveis de suporte

```{r}
#*** TRATANDO, EXTRAINDO E CONVERTENDO 2019
#*carga dos dados tratados por ies_convert_data
ies_2019_ext = readRDS("./data/ies_consolidado_2019_data.rds")

# deixando somente as privadas
ies_2019_ext = ies_2019_ext %>% filter(NO_CATEGORIA_ADMINISTRATIVA %in% c("PRIVADA COM FINS LUCRATIVOS", "PRIVADA SEM FINS LUCRATIVOS"))

#primeiro selecionar TP_REFERENTE == 2 e somar todos os campos
tpr2_2019 = ies_2019_ext %>% dplyr::select(c(1,4,5,7:18,26:47)) %>% filter(TP_REFERENTE == 2) %>% dplyr::select(-c(5))%>% 
                             group_by(NU_ANO_CENSO, CO_MANTENEDORA,NO_MANTENEDORA) %>% 
                             dplyr::summarise(VL_RECEITA_PROPRIA         = sum(VL_RECEITA_PROPRIA),
                                       VL_RECEITA_TRANSFERENCIA   = sum (VL_RECEITA_TRANSFERENCIA),
                                       VL_RECEITA_OUTRA           = sum(VL_RECEITA_OUTRA),
                                       VL_DESPESA_PESSOAL_DOCENTE = sum(VL_DESPESA_PESSOAL_DOCENTE),
                                       VL_DESPESA_PESSOAL_TECNICO = sum(VL_DESPESA_PESSOAL_TECNICO),
                                       VL_DESPESA_PESSOAL_ENCARGO = sum(VL_DESPESA_PESSOAL_ENCARGO),
                                       VL_DESPESA_CUSTEIO         = sum(VL_DESPESA_CUSTEIO),
                                       VL_DESPESA_INVESTIMENTO    = sum(VL_DESPESA_INVESTIMENTO),
                                       VL_DESPESA_PESQUISA        = sum(VL_DESPESA_PESQUISA),
                                       VL_DESPESA_OUTRA           = sum(VL_DESPESA_OUTRA),
                                       QT_TEC_TOTAL               = sum(QT_TEC_TOTAL),
                                       QT_TEC_D                   = sum(QT_TEC_D),
                                       QT_TEC_M                   = sum(QT_TEC_M),
                                       QT_TEC_E                   = sum(QT_TEC_E),
                                       QT_TEC_G                   = sum(QT_TEC_G),
                                       QT_TEC_MD                  = sum(QT_TEC_MD),
                                       QT_TEC_F                   = sum(QT_TEC_F),
                                       QT_DOC                     = sum(QT_DOC),
                                       QT_DOC_D                   = sum(QT_DOC_D),
                                       QT_DOC_M                   = sum(QT_DOC_M),
                                       QT_DOC_E                   = sum(QT_DOC_E),
                                       QT_DOC_G                   = sum(QT_DOC_G),
                                       QT_DOC_SG                  = sum(QT_DOC_SG),
                                       TVAGAS                     = sum(TVAGAS),
                                       TINGRESSOS                 = sum(TINGRESSOS),
                                       TMATR_FSEDE                = sum(TMATR_FSEDE),
                                       QTD_ALUNO_PRESENCIAL       = sum(QTD_ALUNO_PRESENCIAL),
                                       QTD_ALUNO_EAD              = sum(QTD_ALUNO_EAD),
                                       QTD_ALUNO_ATIVO            = sum(QTD_ALUNO_ATIVO),
                                       QTD_ALUNO_EVADIDO          = sum(QTD_ALUNO_EVADIDO),
                                       QTD_ALUNO_FINANC           = sum(QTD_ALUNO_FINANC),
                                       QTD_ALUNO_BOLSA            = sum(QTD_ALUNO_BOLSA),
                                       QTD_ALUNOS                 = sum(QTD_ALUNOS))


#segundo passo, selecionar TP_REFERENTE == 1 e usar media para valores financeiros e soma para outros
tpr1_2019 = ies_2019_ext %>% dplyr::select(c(1,4,5,7:18,26:47)) %>% filter(TP_REFERENTE == 1) %>% dplyr::select(-c(5))%>% 
                             group_by(NU_ANO_CENSO, CO_MANTENEDORA,NO_MANTENEDORA) %>% 
                             dplyr::summarise(VL_RECEITA_PROPRIA         = mean(VL_RECEITA_PROPRIA),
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
                                       QT_TEC_D                   = sum(QT_TEC_D),
                                       QT_TEC_M                   = sum(QT_TEC_M),
                                       QT_TEC_E                   = sum(QT_TEC_E),
                                       QT_TEC_G                   = sum(QT_TEC_G),
                                       QT_TEC_MD                  = sum(QT_TEC_MD),
                                       QT_TEC_F                   = sum(QT_TEC_F),
                                       QT_DOC                     = sum(QT_DOC),
                                       QT_DOC_D                   = sum(QT_DOC_D),
                                       QT_DOC_M                   = sum(QT_DOC_M),
                                       QT_DOC_E                   = sum(QT_DOC_E),
                                       QT_DOC_G                   = sum(QT_DOC_G),
                                       QT_DOC_SG                  = sum(QT_DOC_SG),
                                       TVAGAS                     = sum(TVAGAS),
                                       TINGRESSOS                 = sum(TINGRESSOS),
                                       TMATR_FSEDE                = sum(TMATR_FSEDE),
                                       QTD_ALUNO_PRESENCIAL       = sum(QTD_ALUNO_PRESENCIAL),
                                       QTD_ALUNO_EAD              = sum(QTD_ALUNO_EAD),
                                       QTD_ALUNO_ATIVO            = sum(QTD_ALUNO_ATIVO),
                                       QTD_ALUNO_EVADIDO          = sum(QTD_ALUNO_EVADIDO),
                                       QTD_ALUNO_FINANC           = sum(QTD_ALUNO_FINANC),
                                       QTD_ALUNO_BOLSA            = sum(QTD_ALUNO_BOLSA),
                                       QTD_ALUNOS                 = sum(QTD_ALUNOS))
#terceiro passo, juntar as 2 anteriores e somar novamente os campos de valores
mant_2019_agrupado = union_all(tpr1_2019, tpr2_2019)
mant_2019_agrupado = mant_2019_agrupado %>% 
                     group_by(NU_ANO_CENSO,CO_MANTENEDORA,NO_MANTENEDORA) %>% 
                             dplyr::summarise(VL_RECEITA_PROPRIA         = sum(VL_RECEITA_PROPRIA),
                                       VL_RECEITA_TRANSFERENCIA   = sum (VL_RECEITA_TRANSFERENCIA),
                                       VL_RECEITA_OUTRA           = sum(VL_RECEITA_OUTRA),
                                       VL_DESPESA_PESSOAL_DOCENTE = sum(VL_DESPESA_PESSOAL_DOCENTE),
                                       VL_DESPESA_PESSOAL_TECNICO = sum(VL_DESPESA_PESSOAL_TECNICO),
                                       VL_DESPESA_PESSOAL_ENCARGO = sum(VL_DESPESA_PESSOAL_ENCARGO),
                                       VL_DESPESA_CUSTEIO         = sum(VL_DESPESA_CUSTEIO),
                                       VL_DESPESA_INVESTIMENTO    = sum(VL_DESPESA_INVESTIMENTO),
                                       VL_DESPESA_PESQUISA        = sum(VL_DESPESA_PESQUISA),
                                       VL_DESPESA_OUTRA           = sum(VL_DESPESA_OUTRA),
                                       QT_TEC_TOTAL               = sum(QT_TEC_TOTAL),
                                       QT_TEC_D                   = sum(QT_TEC_D),
                                       QT_TEC_M                   = sum(QT_TEC_M),
                                       QT_TEC_E                   = sum(QT_TEC_E),
                                       QT_TEC_G                   = sum(QT_TEC_G),
                                       QT_TEC_MD                  = sum(QT_TEC_MD),
                                       QT_TEC_F                   = sum(QT_TEC_F),
                                       QT_DOC                     = sum(QT_DOC),
                                       QT_DOC_D                   = sum(QT_DOC_D),
                                       QT_DOC_M                   = sum(QT_DOC_M),
                                       QT_DOC_E                   = sum(QT_DOC_E),
                                       QT_DOC_G                   = sum(QT_DOC_G),
                                       QT_DOC_SG                  = sum(QT_DOC_SG),
                                       TVAGAS                     = sum(TVAGAS),
                                       TINGRESSOS                 = sum(TINGRESSOS),
                                       TMATR_FSEDE                = sum(TMATR_FSEDE),
                                       QTD_ALUNO_PRESENCIAL       = sum(QTD_ALUNO_PRESENCIAL),
                                       QTD_ALUNO_EAD              = sum(QTD_ALUNO_EAD),
                                       QTD_ALUNO_ATIVO            = sum(QTD_ALUNO_ATIVO),
                                       QTD_ALUNO_EVADIDO          = sum(QTD_ALUNO_EVADIDO),
                                       QTD_ALUNO_FINANC           = sum(QTD_ALUNO_FINANC),
                                       QTD_ALUNO_BOLSA            = sum(QTD_ALUNO_BOLSA),
                                       QTD_ALUNOS                 = sum(QTD_ALUNOS))                      

#validação com dados de matriculas divulgado em graduação privada (6.523.678)
total_2019 = sum(mant_2019_agrupado$QTD_ALUNO_ATIVO)
```

Total de registros e dimensões.
Também compara a quantidade de matriculas ativas em comparação com a sinopse estatística oficial 2019, para fins de validação:

Total de Matrículas ativas divulgada na sinopse = 6.523.678

```{r}
total_2019

dim(mant_2019_agrupado)
#salvando dataset
saveRDS(mant_2019_agrupado,"./data/mant_2019_agrupado_data.rds")
rm(mant_2019_agrupado)
rm(ies_2019_ext)
rm(tpr1_2019)
rm(tpr2_2019)
rm (total_2019)
gc()
```

## Exploração e Análise de Dados

Esta seção se dedica a explorar as informações de acordo com cada visualização elaborada.

### Análise de fatores que podem se correlacionar com o resultado do ponto de equilíbrio das mantenedoras

**MONTAGEM E ANÁLISE**

```{r Montagem dataset 2019, message=FALSE, warning=FALSE}
# MONTAGEM DO DATASET
mant_2019_agrupado = readRDS("./data/mant_2019_agrupado_data.rds")

ds_PEQ_2019 = mant_2019_agrupado %>% select_all() %>% 
              mutate(VDPEQ = ((VL_RECEITA_PROPRIA - #somente receitas com mensalidades
                              (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+VL_DESPESA_PESSOAL_ENCARGO+
                               VL_DESPESA_CUSTEIO+VL_DESPESA_PESQUISA+VL_DESPESA_OUTRA))/
                               (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+
                                VL_DESPESA_PESSOAL_ENCARGO+VL_DESPESA_CUSTEIO+
                                VL_DESPESA_PESQUISA+VL_DESPESA_OUTRA)), #variavel distancia ponto de equilíbrio
                     VRAD = QTD_ALUNO_ATIVO/QT_DOC,
                     VRAF = QTD_ALUNO_ATIVO/QT_TEC_TOTAL, #alterado para alunos/funcionarios
                     VCFPA = (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+VL_DESPESA_PESSOAL_ENCARGO)/QTD_ALUNO_ATIVO,
                     VCODA = (VL_DESPESA_CUSTEIO+VL_DESPESA_OUTRA)/QTD_ALUNO_ATIVO,
                     VTMA = (VL_RECEITA_PROPRIA/QTD_ALUNO_ATIVO),
                     VOCIO = TINGRESSOS/TVAGAS,
                     VEAD = QTD_ALUNO_EAD/QTD_ALUNO_ATIVO,
                     VPOL = TMATR_FSEDE/QTD_ALUNO_ATIVO,
                     IQCTA = ((5*QT_TEC_D+3*QT_TEC_M+2*QT_TEC_E+QT_TEC_G+0.75*QT_TEC_MD+0.5*QT_TEC_F)/
                                QT_TEC_TOTAL),
                     IQCDO = ((5*QT_DOC_D+3*QT_DOC_M+2*QT_DOC_E+1*QT_DOC_G)/QT_DOC),
                     VFINE = QTD_ALUNO_FINANC / QTD_ALUNO_ATIVO,
                     VBOLS = QTD_ALUNO_BOLSA / QTD_ALUNO_ATIVO,
                     VEVAD = QTD_ALUNO_EVADIDO / QTD_ALUNOS,
                     VRENC = VL_DESPESA_PESSOAL_ENCARGO/(VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO),
                     Porte_S = case_when(QTD_ALUNO_ATIVO<=3000 ~ "P",
                                         QTD_ALUNO_ATIVO>3000 & QTD_ALUNO_ATIVO<=7000 ~ "M",
                                         QTD_ALUNO_ATIVO>7000 & QTD_ALUNO_ATIVO<=20000 ~ "G",
                                         QTD_ALUNO_ATIVO>20000 ~ "GG"))

ds_PEQ_2019 = ds_PEQ_2019 %>% dplyr::select(2,37:51)
ds_PEQ_2019 = (ds_PEQ_2019[,2:17])
rm(mant_2019_agrupado)
```

**ANÁLISE E REMOÇÃO DE OUTLIERS**

Sumário antes da remoção:

```{r message=FALSE, warning=FALSE}
antes = dim(ds_PEQ_2019)
ds_PEQ_2019_origem = ds_PEQ_2019
tbl_summary(ds_PEQ_2019, statistic = list(all_continuous() ~ "{mean} ({p25},{p75})")) #usando gtsummary
```

Boxplot antes do tratamento:

```{r message=FALSE, warning=FALSE}
ds_boxplot_all = melt(ds_PEQ_2019, id.vars = 'CO_MANTENEDORA', measure.vars = c('VCFPA', 'VTMA'))
ggplot(data = ds_boxplot_all, aes(x=variable, y=value, fill=variable)) +
    geom_boxplot() +
    scale_fill_viridis(discrete = TRUE, alpha=0.6) +
    geom_jitter(color="black", size=0.4, alpha=0.9) +
    theme_ipsum() +
    theme(
      legend.position="none",
      plot.title = element_text(size=11)
    ) +
    ggtitle("Análise de Variáveis Delimitadoras") +
    xlab("")
```

Tratamento e remoção dos extremos, analisando distância de Mahalanobis com outlier =  p<0.001

```{r message=FALSE, warning=FALSE}
# remoção de dados vazios ou não calculaveis
ds_PEQ_2019 = na.omit(ds_PEQ_2019)
ds_PEQ_2019 = ds_PEQ_2019[!is.infinite(rowSums(ds_PEQ_2019)),]
dim(ds_PEQ_2019)

#calculando Mahalanobis com as variáveis preditoras
df2 = ds_PEQ_2019[, -c(1,2)]
m_dist = mahalanobis(df2, colMeans(df2), cov(df2))

ds_PEQ_2019$MD = round(m_dist, 1)
ds_PEQ_2019$p_value = pchisq(ds_PEQ_2019$MD, df = ncol(ds_PEQ_2019[,3:16]), lower.tail = F)
ds_PEQ_2019$outlier = "No"
ds_PEQ_2019$outlier[ds_PEQ_2019$p_value <0.001] = "Yes"    #seta outlier
table(ds_PEQ_2019$outlier)
ds_PEQ_2019_noOutliers = ds_PEQ_2019 %>%  filter(outlier == "No")
```

Sumário após remoção:

```{r message=FALSE, warning=FALSE}
tbl_summary(ds_PEQ_2019_noOutliers, statistic = list(all_continuous() ~ "{mean} ({p25},{p75})")) #usando gtsummary
```

Boxplot após tratamento:

```{r message=FALSE, warning=FALSE}
ds_boxplot_NoOutliers = melt(ds_PEQ_2019_noOutliers, id.vars = 'CO_MANTENEDORA', measure.vars = c('VCFPA', 'VTMA'))
ggplot(data = ds_boxplot_NoOutliers, aes(x=variable, y=value, fill=variable)) +
    geom_boxplot() +
    scale_fill_viridis(discrete = TRUE, alpha=0.6) +
    geom_jitter(color="black", size=0.4, alpha=0.9) +
    theme_ipsum() +
    theme(
      legend.position="none",
      plot.title = element_text(size=11)
    ) +
    ggtitle("Análise de Variáveis Delimitadoras") +
    xlab("")
```

Perda Total dos registros (em %)

```{r}
perda = 1-(dim(ds_PEQ_2019_noOutliers)[1]/antes[1])
paste(round(100*perda, 2), "%", sep="")

```

**ANÁLISE DOS RESÍDUOS OUTLIERS**

```{r}
dim (ds_PEQ_2019_origem)
dim (ds_PEQ_2019_noOutliers)
ds_2019_Outliers = ds_PEQ_2019_origem %>% filter(!(CO_MANTENEDORA %in% ds_PEQ_2019_noOutliers$CO_MANTENEDORA))
sum(is.na(ds_2019_Outliers)) # vazios
(dim(ds_2019_Outliers)[1])-sum(is.na(ds_2019_Outliers))#fora de distância

```

**ANÁLISE DE COMPONENTES PRINCIPAIS - PCA**

```{r message=FALSE, warning=FALSE}
# analise PCA - Componentes Principais
# Filtrando variáveis númericas
ds_pca = ds_PEQ_2019_noOutliers[,3:16]
# Calculando o desvio padrão das variáveis
sapply(ds_pca, sd)
# PCA com a matriz de covariâncias
pca_cov = prcomp(ds_pca)
summary(pca_cov)

# PCA com a matriz de correlação (variáveis padronizadas)
pca_corr = prcomp(ds_pca, center = T, scale = T)
summary(pca_corr)$importance

# Gráfico das variáveis
fviz_pca_var(pca_corr, arrowsize = 1, circlesize = 1,
             col.var = "contrib", # Cor por contribuições para o PC
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
             repel = TRUE,     
             legend.title = "Contribuição"
)
```

Processo de análise de regressão múltipla

```{r message=FALSE, warning=FALSE}
# Modelo de Regressão Linear Múltipla

ds_RLM = ds_PEQ_2019_noOutliers
summary(ds_RLM)

# Correlograma
corrplot(cor(ds_RLM[,c(2:16)]), method="circle", type="lower", order="original", addCoef.col = "black")
clipr::write_clip(cor(ds_RLM[,c(2:16)]))

# Modelo de regressão
modelo_RLM = lm(VDPEQ ~ ., data = ds_RLM[,2:16])
summary(modelo_RLM)
modelo_RLM.beta = lm.beta::lm.beta(modelo_RLM)
beta_padronizado = coef(modelo_RLM.beta, standardized = T)

tbl_regression(modelo_RLM, pvalue_fun =  ~ style_pvalue(.x , digits =  2)) %>% 
          modify_header(update =list(label  ~  "**Variáveis**" ,
                 p.value  ~  "**Valor-p**")) %>% bold_labels() %>%  #grifa a variavel
  bold_p(t = 0.05) %>%   #grifa os p valores menores que t
  modify_header(update =list(label  ~  "**Variáveis**")) 

kable(broom::tidy(modelo_RLM, conf.int = T))
kable(broom::glance(modelo_RLM, conf.int = T))
plot(modelo_RLM,1) #O ideal é que os pontos estejam distribuídos em torno de uma média 0.
plot(modelo_RLM$residuals) #espera-se que os pontos estejam distribuídos de forma aleatória.
car::vif(modelo_RLM)
plot(modelo_RLM, 2)  #O ideal é que os pontos estejam próximos da linha tracejada.

#algoritmos de seleção de variáveis
stats::step(modelo_RLM, direction = "both", trace = F)
#modelo 2 recomendado
par(mfrow = c(2,2))
plot(modelo_RLM, which = c(1:4), pch = 20)

```

Processo de análise XAI - IA Explicada

```{r message=FALSE, warning=FALSE}
# analise XAI
# Feature Importance

#carrega arquivo
ds_xai = ds_PEQ_2019_noOutliers[2:16]
head(ds_xai)
#criamos modelo randomForest
modelo_rf = randomForest(VDPEQ ~ ., data = ds_xai, ntree = 500, prox = T)
#previsor, modelo, dados, e previsor
previsor = Predictor$new(modelo_rf,  ds_xai[,-1]   , y = ds_xai$VDPEQ  )
#feature importance
importancia = FeatureImp$new(previsor, loss = "mae")
#dataframe
importancia$results
plot(importancia)
#Feature Interaction

interacao = Interaction$new(previsor)
plot(interacao)
interacao$results
#cria modelo substituto
arvore = TreeSurrogate$new(previsor, maxdepth = 3)
#plot a árvore
plot(arvore$tree)
```
Remove todas as variáveis utilizadas
```{r message=FALSE, warning=FALSE}
rm(list = ls())
gc()
```
# Censo Superior 2020

## Importação dos Microdados

Importação dos microdados do censo do ensino superior 2020.
Com a alteração na publicação detalhada, os dados foram obtidos já consolidados e descaracterizados em visita a sala segura do INEP, em 16/09/2022.
Faça o download em: <https://www.gov.br/inep/pt-br/acesso-a-informacao/dados-abertos/microdados>.

Microdados INEP - Públicos

Importação e tratamento do arquivo relativo ao registro das IES em 2020

O arquivo contém as seguintes bases (CSV) que iremos importar (base fornecida antes antes de Set/2021):

-   MICRODADOS_CADASTRO_IES_2020.CSV
-   MICRODADOS_CADASTRO_CURSOS_2020.CSV

### Instituições - IES - 2020

Importação e tratamento do arquivo relativo ao registro das IES em 2020

```{r}
BaseIES = read_delim("./raw-data/MICRODADOS_CADASTRO_IES_2020.CSV", 
                     ";", 
                     escape_double = FALSE, 
                     col_types = cols(NO_REGIAO_IES = col_character(),
                                      CO_REGIAO_IES = col_integer(),
                                      NO_UF_IES     = col_character(),
                                      SG_UF_IES     = col_character(),
                                      CO_UF_IES = col_integer(),
                                      NO_MUNICIPIO_IES = col_character(),
                                      CO_MUNICIPIO_IES = col_integer(),
                                      IN_CAPITAL_IES = col_integer(),
                                      NO_MESORREGIAO_IES = col_character(),
                                      CO_MESORREGIAO_IES = col_integer(),
                                      NO_MICRORREGIAO_IES = col_character(),
                                      CO_MICRORREGIAO_IES = col_integer(),
                                      TP_ORGANIZACAO_ACADEMICA = col_integer(),
                                      TP_CATEGORIA_ADMINISTRATIVA = col_integer(),
                                      NO_MANTENEDORA = col_character(),
                                      CO_MANTENEDORA = col_integer(),
                                      CO_IES = col_integer(),
                                      NO_IES = col_character(),
                                      SG_IES = col_character(),
                                      DS_ENDERECO_IES = col_character(),
                                      DS_NUMERO_ENDERECO_IES = col_character(),
                                      DS_COMPLEMENTO_ENDERECO_IES = col_character(),
                                      NO_BAIRRO_IES = col_character(),
                                      NU_CEP_IES = col_integer(),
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
                                      QT_DOC_TOTAL = col_integer(),
                                      QT_DOC_EXE = col_integer(),
                                      QT_DOC_EX_FEMI = col_integer(),
                                      QT_DOC_EX_MASC = col_integer(),
                                      QT_DOC_EX_SEM_GRAD = col_integer(),
                                      QT_DOC_EX_GRAD = col_integer(),
                                      QT_DOC_EX_ESP = col_integer(),
                                      QT_DOC_EX_MEST = col_integer(),
                                      QT_DOC_EX_DOUT = col_integer(),
                                      QT_DOC_EX_INT = col_integer(),
                                      QT_DOC_EX_INT_DE = col_integer(),
                                      QT_DOC_EX_INT_SEM_DE = col_integer(),
                                      QT_DOC_EX_PARC = col_integer(),
                                      QT_DOC_EX_HOR = col_integer(),
                                      QT_DOC_EX_0_29 = col_integer(),
                                      QT_DOC_EX_30_34 = col_integer(),
                                      QT_DOC_EX_35_39 = col_integer(),
                                      QT_DOC_EX_40_44 = col_integer(),
                                      QT_DOC_EX_45_49 = col_integer(),
                                      QT_DOC_EX_50_54 = col_integer(),
                                      QT_DOC_EX_55_59 = col_integer(),
                                      QT_DOC_EX_60_MAIS = col_integer(),
                                      QT_DOC_EX_BRANCA = col_integer(),
                                      QT_DOC_EX_PRETA = col_integer(),
                                      QT_DOC_EX_PARDA = col_integer(),
                                      QT_DOC_EX_AMARELA = col_integer(),
                                      QT_DOC_EX_INDIGENA = col_integer(),
                                      QT_DOC_EX_COR_ND = col_integer(),
                                      QT_DOC_EX_BRA = col_integer(),
                                      QT_DOC_EX_EST = col_integer(),
                                      QT_DOC_EX_COM_DEFICIENCIA = col_integer()), 
                     locale = locale(encoding = "ISO-8859-1"))

#tratando os dados e colunas não existentes
#
BaseIES = BaseIES %>% dplyr::select(everything()) %>% 
  mutate(NO_CATEGORIA_ADMINISTRATIVA = case_when(
    TP_CATEGORIA_ADMINISTRATIVA == 1  ~ "PUBLICA FEDERAL",
    TP_CATEGORIA_ADMINISTRATIVA == 2  ~ "PUBLICA ESTADUAL",
    TP_CATEGORIA_ADMINISTRATIVA == 3  ~ "PUBLICA MUNICIPAL",
    TP_CATEGORIA_ADMINISTRATIVA == 4  ~ "PRIVADA COM FINS LUCRATIVOS",
    TP_CATEGORIA_ADMINISTRATIVA == 5  ~ "PRIVADA SEM FINS LUCRATIVOS",
    TP_CATEGORIA_ADMINISTRATIVA == 6  ~ "PRIVADA CONFESSIONAL",
    TP_CATEGORIA_ADMINISTRATIVA == 7  ~ "ESPECIAL"),
    
    NO_ORGANIZACAO_ACADEMICA = case_when(
      TP_ORGANIZACAO_ACADEMICA == 1  ~ "UNIVERSIDADE",
      TP_ORGANIZACAO_ACADEMICA == 2  ~ "CENTRO UNIVERSITARIO",
      TP_ORGANIZACAO_ACADEMICA == 3  ~ "FACULDADE",
      TP_ORGANIZACAO_ACADEMICA == 4  ~ "INSTITUTO FEDERAL DE EDUCACAO - CIENCIA E TECNOLOGIA",
      TP_ORGANIZACAO_ACADEMICA == 5  ~ "CENTRO FEDERAL DE EDUCACAO TECNOLOGICA")
    
  )

saveRDS(BaseIES, "./data/ies_2020_data.rds")                          
rm(BaseIES)
gc()
```

### Cursos das IES - 2020

Importação e tratamento do arquivo relativo ao registro dos cursos das IES em 2020

```{r}
BaseCurso = read_delim("./raw-data/MICRODADOS_CADASTRO_CURSOS_2020.CSV", 
                       ";", 
                       escape_double = FALSE, 
                       col_types = 
                         cols(NU_ANO_CENSO = col_integer(),
                              NO_REGIAO = col_character(),
                              CO_REGIAO = col_integer(),
                              NO_UF = col_character(),
                              SG_UF = col_character(),
                              CO_UF = col_integer(),
                              NO_MUNICIPIO = col_character(),
                              CO_MUNICIPIO = col_integer(),
                              IN_CAPITAL = col_integer(),
                              TP_ORGANIZACAO_ACADEMICA = col_integer(),
                              TP_CATEGORIA_ADMINISTRATIVA = col_integer(),
                              TP_REDE = col_integer(),
                              CO_IES = col_integer(),
                              NO_CINE_ROTULO = col_character(),
                              CO_CINE_ROTULO = col_character(),
                              CO_CINE_AREA_GERAL = col_character(),
                              NO_CINE_AREA_GERAL = col_character(),
                              CO_CINE_AREA_ESPECIFICA = col_character(),
                              NO_CINE_AREA_ESPECIFICA = col_character(),
                              CO_CINE_AREA_DETALHADA = col_character(),
                              NO_CINE_AREA_DETALHADA = col_character(),
                              TP_GRAU_ACADEMICO = col_integer(),
                              TP_MODALIDADE_ENSINO = col_integer(),
                              TP_NIVEL_ACADEMICO = col_integer(),
                              QT_CURSO = col_integer(),
                              QT_VG_TOTAL = col_integer(),
                              QT_VG_TOTAL_DIURNO = col_integer(),
                              QT_VG_TOTAL_NOTURNO = col_integer(),
                              QT_VG_TOTAL_EAD = col_integer(),
                              QT_VG_NOVA = col_integer(),
                              QT_VG_PROC_SELETIVO = col_integer(),
                              QT_VG_REMANESC = col_integer(),
                              QT_VG_PROG_ESPECIAL = col_integer(),
                              QT_INSCRITO_TOTAL = col_integer(),
                              QT_INSCRITO_TOTAL_DIURNO = col_integer(),
                              QT_INSCRITO_TOTAL_NOTURNO = col_integer(),
                              QT_INSCRITO_TOTAL_EAD = col_integer(),
                              QT_INSC_VG_NOVA = col_integer(),
                              QT_INSC_PROC_SELETIVO = col_integer(),
                              QT_INSC_VG_REMANESC = col_integer(),
                              QT_INSC_VG_PROG_ESPECIAL = col_integer(),
                              QT_ING = col_integer(),
                              QT_ING_FEM = col_integer(),
                              QT_ING_MASC = col_integer(),
                              QT_ING_DIURNO = col_integer(),
                              QT_ING_NOTURNO = col_integer(),
                              QT_ING_VG_NOVA = col_integer(),
                              QT_ING_VESTIBULAR = col_integer(),
                              QT_ING_ENEM = col_integer(),
                              QT_ING_AVALIACAO_SERIADA = col_integer(),
                              QT_ING_SELECAO_SIMPLIFICA = col_integer(),
                              QT_ING_EGR = col_integer(),
                              QT_ING_OUTRO_TIPO_SELECAO = col_integer(),
                              QT_ING_PROC_SELETIVO = col_integer(),
                              QT_ING_VG_REMANESC = col_integer(),
                              QT_ING_VG_PROG_ESPECIAL = col_integer(),
                              QT_ING_OUTRA_FORMA = col_integer(),
                              QT_ING_0_17 = col_integer(),
                              QT_ING_18_24 = col_integer(),
                              QT_ING_25_29 = col_integer(),
                              QT_ING_30_34 = col_integer(),
                              QT_ING_35_39 = col_integer(),
                              QT_ING_40_49 = col_integer(),
                              QT_ING_50_59 = col_integer(),
                              QT_ING_60_MAIS = col_integer(),
                              QT_ING_BRANCA = col_integer(),
                              QT_ING_PRETA = col_integer(),
                              QT_ING_PARDA = col_integer(),
                              QT_ING_AMARELA = col_integer(),
                              QT_ING_INDIGENA = col_integer(),
                              QT_ING_CORND = col_integer(),
                              QT_MAT = col_integer(),
                              QT_MAT_FEM = col_integer(),
                              QT_MAT_MASC = col_integer(),
                              QT_MAT_DIURNO = col_integer(),
                              QT_MAT_NOTURNO = col_integer(),
                              QT_MAT_0_17 = col_integer(),
                              QT_MAT_18_24 = col_integer(),
                              QT_MAT_25_29 = col_integer(),
                              QT_MAT_30_34 = col_integer(),
                              QT_MAT_35_39 = col_integer(),
                              QT_MAT_40_49 = col_integer(),
                              QT_MAT_50_59 = col_integer(),
                              QT_MAT_60_MAIS = col_integer(),
                              QT_MAT_BRANCA = col_integer(),
                              QT_MAT_PRETA = col_integer(),
                              QT_MAT_PARDA = col_integer(),
                              QT_MAT_AMARELA = col_integer(),
                              QT_MAT_INDIGENA = col_integer(),
                              QT_MAT_CORND = col_integer(),
                              QT_CONC = col_integer(),
                              QT_CONC_FEM = col_integer(),
                              QT_CONC_MASC = col_integer(),
                              QT_CONC_DIURNO = col_integer(),
                              QT_CONC_NOTURNO = col_integer(),
                              QT_CONC_0_17 = col_integer(),
                              QT_CONC_18_24 = col_integer(),
                              QT_CONC_25_29 = col_integer(),
                              QT_CONC_30_34 = col_integer(),
                              QT_CONC_35_39 = col_integer(),
                              QT_CONC_40_49 = col_integer(),
                              QT_CONC_50_59 = col_integer(),
                              QT_CONC_60_MAIS = col_integer(),
                              QT_CONC_BRANCA = col_integer(),
                              QT_CONC_PRETA = col_integer(),
                              QT_CONC_PARDA = col_integer(),
                              QT_CONC_AMARELA = col_integer(),
                              QT_CONC_INDIGENA = col_integer(),
                              QT_CONC_CORND = col_integer(),
                              QT_ING_NACBRAS = col_integer(),
                              QT_ING_NACESTRANG = col_integer(),
                              QT_MAT_NACBRAS = col_integer(),
                              QT_MAT_NACESTRANG = col_integer(),
                              QT_CONC_NACBRAS = col_integer(),
                              QT_CONC_NACESTRANG = col_integer(),
                              QT_ALUNO_DEFICIENTE = col_integer(),
                              QT_ING_DEFICIENTE = col_integer(),
                              QT_MAT_DEFICIENTE = col_integer(),
                              QT_CONC_DEFICIENTE = col_integer(),
                              QT_ING_FINANC = col_integer(),
                              QT_ING_FINANC_REEMB = col_integer(),
                              QT_ING_FIES = col_integer(),
                              QT_ING_RPFIES = col_integer(),
                              QT_ING_FINANC_REEMB_OUTROS = col_integer(),
                              QT_ING_FINANC_NREEMB = col_integer(),
                              QT_ING_PROUNII = col_integer(),
                              QT_ING_PROUNIP = col_integer(),
                              QT_ING_NRPFIES = col_integer(),
                              QT_ING_FINANC_NREEMB_OUTROS = col_integer(),
                              QT_MAT_FINANC = col_integer(),
                              QT_MAT_FINANC_REEMB = col_integer(),
                              QT_MAT_FIES = col_integer(),
                              QT_MAT_RPFIES = col_integer(),
                              QT_MAT_FINANC_REEMB_OUTROS = col_integer(),
                              QT_MAT_FINANC_NREEMB = col_integer(),
                              QT_MAT_PROUNII = col_integer(),
                              QT_MAT_PROUNIP = col_integer(),
                              QT_MAT_NRPFIES = col_integer(),
                              QT_MAT_FINANC_NREEMB_OUTROS = col_integer(),
                              QT_CONC_FINANC = col_integer(),
                              QT_CONC_FINANC_REEMB = col_integer(),
                              QT_CONC_FIES = col_integer(),
                              QT_CONC_RPFIES = col_integer(),
                              QT_CONC_FINANC_REEMB_OUTROS = col_integer(),
                              QT_CONC_FINANC_NREEMB = col_integer(),
                              QT_CONC_PROUNII = col_integer(),
                              QT_CONC_PROUNIP = col_integer(),
                              QT_CONC_NRPFIES = col_integer(),
                              QT_CONC_FINANC_NREEMB_OUTROS = col_integer(),
                              QT_ING_RESERVA_VAGA = col_integer(),
                              QT_ING_RVREDEPUBLICA = col_integer(),
                              QT_ING_RVETNICO = col_integer(),
                              QT_ING_RVPDEF = col_integer(),
                              QT_ING_RVSOCIAL_RF = col_integer(),
                              QT_ING_RVOUTROS = col_integer(),
                              QT_MAT_RESERVA_VAGA = col_integer(),
                              QT_MAT_RVREDEPUBLICA = col_integer(),
                              QT_MAT_RVETNICO = col_integer(),
                              QT_MAT_RVPDEF = col_integer(),
                              QT_MAT_RVSOCIAL_RF = col_integer(),
                              QT_MAT_RVOUTROS = col_integer(),
                              QT_CONC_RESERVA_VAGA = col_integer(),
                              QT_CONC_RVREDEPUBLICA = col_integer(),
                              QT_CONC_RVETNICO = col_integer(),
                              QT_CONC_RVPDEF = col_integer(),
                              QT_CONC_RVSOCIAL_RF = col_integer(),
                              QT_CONC_RVOUTROS = col_integer(),
                              QT_SIT_TRANCADA = col_integer(),
                              QT_SIT_DESVINCULADO = col_integer(),
                              QT_SIT_TRANSFERIDO = col_integer(),
                              QT_SIT_FALECIDO = col_integer(),
                              QT_ING_PROCESCPUBLICA = col_integer(),
                              QT_ING_PROCESCPRIVADA = col_integer(),
                              QT_ING_PROCNAOINFORMADA = col_integer(),
                              QT_MAT_PROCESCPUBLICA = col_integer(),
                              QT_MAT_PROCESCPRIVADA = col_integer(),
                              QT_MAT_PROCNAOINFORMADA = col_integer(),
                              QT_CONC_PROCESCPUBLICA = col_integer(),
                              QT_CONC_PROCESCPRIVADA = col_integer(),
                              QT_CONC_PROCNAOINFORMADA = col_integer(),
                              QT_PARFOR = col_integer(),
                              QT_ING_PARFOR = col_integer(),
                              QT_MAT_PARFOR = col_integer(),
                              QT_CONC_PARFOR = col_integer(),
                              QT_APOIO_SOCIAL = col_integer(),
                              QT_ING_APOIO_SOCIAL = col_integer(),
                              QT_MAT_APOIO_SOCIAL = col_integer(),
                              QT_CONC_APOIO_SOCIAL = col_integer(),
                              QT_ATIV_EXTRACURRICULAR = col_integer(),
                              QT_ING_ATIV_EXTRACURRICULAR = col_integer(),
                              QT_MAT_ATIV_EXTRACURRICULAR = col_integer(),
                              QT_CONC_ATIV_EXTRACURRICULAR = col_integer(),
                              QT_MOB_ACADEMICA = col_integer(),
                              QT_ING_MOB_ACADEMICA = col_integer(),
                              QT_MAT_MOB_ACADEMICA = col_integer(),
                              QT_CONC_MOB_ACADEMICA = col_integer()), 
                       locale = locale(encoding = "ISO-8859-1"))

#tratando os dados e colunas não existentes
#
BaseCurso = BaseCurso %>% dplyr::select(everything()) %>% 
  mutate(NO_GRAU_ACADEMICO = case_when(
      TP_GRAU_ACADEMICO == 1  ~ "BACHARELADO",
      TP_GRAU_ACADEMICO == 2  ~ "LICENCIATURA",
      TP_GRAU_ACADEMICO == 3  ~ "TECNOLOGICO",
      TP_GRAU_ACADEMICO == 4  ~ "BACHARELADO E LICENCIATURA"),
    
    NO_MODALIDADE_ENSINO = case_when(
      TP_MODALIDADE_ENSINO == 1  ~ "PRESENCIAL",
      TP_MODALIDADE_ENSINO == 2  ~ "CURSO A DISTANCIA"),
    
    NO_NIVEL_ACADEMICO = case_when(
      TP_NIVEL_ACADEMICO == 1  ~ "GRADUACAO",
      TP_NIVEL_ACADEMICO == 2  ~ "SEQUENCIAL"))

#salvando no banco de dados
saveRDS(BaseCurso, "./data/curso_2020_data.rds")

#liberando variável
rm(BaseCurso)
gc()
```

### Dados INEP - Sala Segura

Importação e tratamento do arquivo relativo ao registro das Mantenedoras em 2020

```{r}
BaseSEDAP2020 = read_delim("./raw-data/SEDAP_2020_1.csv", 
                       ";", 
                       escape_double = FALSE, 
                       col_types = 
                         cols(CO_MANTENEDORA = col_integer(),
                              VL_RECEITA_PROPRIA = col_double(),
                              VL_RECEITA_TRANSFERENCIA = col_double(),
                              VL_RECEITA_OUTRA = col_double(),
                              VL_DESPESA_PESSOAL_DOCENTE = col_double(),
                              VL_DESPESA_PESSOAL_TECNICO = col_double(),
                              VL_DESPESA_PESSOAL_ENCARGO = col_double(),
                              VL_DESPESA_CUSTEIO = col_double(),
                              VL_DESPESA_INVESTIMENTO = col_double(),
                              VL_DESPESA_PESQUISA = col_double(),
                              VL_DESPESA_OUTRA = col_double(),
                              QT_TEC_TOTAL = col_integer(),
                              IQCTA = col_double(),
                              QT_VAGA_TOTAL = col_integer(),
                              QT_ING = col_integer(),
                              QT_MAT = col_integer(),
                              QT_CONC = col_integer(),
                              QT_INSC = col_integer(),
                              QT_CURSO = col_integer(),
                              TMATR_FSEDE = col_integer(),
                              TALUNOS = col_integer(),
                              TALUNOS_PRESENCIAL = col_integer(),
                              TALUNOS_EAD = col_integer(),
                              TALUNOS_EV = col_integer(),
                              TALUNOS_PRESENCIAL_EV = col_integer(),
                              TALUNOS_EAD_EV = col_integer(),
                              TALUNOS_FO = col_integer(),
                              TALUNOS_PRESENCIAL_FO = col_integer(),
                              TALUNOS_EAD_FO = col_integer()), 
                       locale = locale(encoding = "ISO-8859-1"))

#tratando os dados e colunas não existentes
#
BaseSEDAP2020[is.na(BaseSEDAP2020)] = 0  
#salvando no banco de dados
saveRDS(BaseSEDAP2020, "./data/sedap_mant_2020_data.rds")

#liberando variável
rm(BaseSEDAP2020)
gc()
```

## Tratamento e Uniformização dos dados

A seção trata da uniformização, reconfiguração dos dados e montagem das bases de dados necessárias para a exploração e análise

### Consolidação dos dados das IES - 2020

Agrupamentos e calculos para facilitar a consolidação nas mantenedoras.

```{r}
#*carga dos dados 2017 importados por ies_import_data
ies_2020_full = readRDS("./data/ies_2020_data.rds")
#* SELECIONAR SOMENTE aCAMPOS NECESSÁRIOS.
ies_2020_ext = ies_2020_full %>% dplyr::select(c(1,18,19,17,16,8,26,82,83))

#criar indice de qualificação corpo técnico = IQCTA
ies_2020_IQCTA = ies_2020_full %>% dplyr::select(c(1,18,27:40))
ies_2020_IQCTA = ies_2020_IQCTA %>% mutate(
                        QT_TEC_D = QT_TEC_DOUTORADO_FEM+QT_TEC_DOUTORADO_MASC,
                        QT_TEC_M = QT_TEC_MESTRADO_FEM+QT_TEC_MESTRADO_MASC,
                        QT_TEC_E = QT_TEC_ESPECIALIZACAO_FEM+QT_TEC_ESPECIALIZACAO_MASC,
                        QT_TEC_G = QT_TEC_SUPERIOR_FEM+QT_TEC_SUPERIOR_MASC,
                        QT_TEC_MD= QT_TEC_MEDIO_FEM+QT_TEC_MEDIO_MASC,
                        QT_TEC_F = QT_TEC_FUNDAMENTAL_COMP_FEM+QT_TEC_FUNDAMENTAL_COMP_MASC+
                                   QT_TEC_FUNDAMENTAL_INCOMP_FEM+QT_TEC_FUNDAMENTAL_INCOMP_MASC)
ies_2020_IQCTA = ies_2020_IQCTA %>% dplyr::select(c(1,2, 17:22))
ies_2020_ext = ies_2020_ext %>% left_join(ies_2020_IQCTA)
rm(ies_2020_IQCTA)

#* CRIAR COLUNAS COM TOTAL DE DOCENTES ATIVOS e IQCD
#* 

docentes_2020_consolidado_IES = ies_2020_full %>% 
  dplyr::select(c(1,18,52,55:59)) %>%         #pega somente ano censo, co_ies e em exercicio
  group_by(NU_ANO_CENSO, CO_IES) %>% 
  dplyr::summarise(QT_DOC = sum(QT_DOC_EXE), 
            QT_DOC_D = sum(QT_DOC_EX_DOUT), 
            QT_DOC_M = sum(QT_DOC_EX_MEST),
            QT_DOC_E = sum(QT_DOC_EX_ESP),
            QT_DOC_G = sum(QT_DOC_EX_GRAD),
            QT_DOC_SG = sum(QT_DOC_EX_SEM_GRAD))
ies_2020_ext = ies_2020_ext %>% dplyr::select(everything()) %>% 
  left_join(docentes_2020_consolidado_IES, by = c("NU_ANO_CENSO" = "NU_ANO_CENSO", "CO_IES" = "CO_IES"))


rm(docentes_2020_consolidado_IES)
rm(docentes_2020_full)

#* CRIAR COLUNAS COM DADOS DOS CURSOS
#* 
cursos_2020_full = readRDS("./data/curso_2020_data.rds")

cursos_2020_consolidado_IES = cursos_2020_full %>% 
  dplyr::select(c(1,13,42,26)) %>%         #pega somente ano censo, co_ies e situacao
  group_by(NU_ANO_CENSO, CO_IES) %>% 
  dplyr::summarise(TVAGAS = sum (QT_VG_TOTAL), TINGRESSOS = sum(QT_ING))

ies_2020_ext = ies_2020_ext %>% dplyr::select(everything()) %>% 
  left_join(cursos_2020_consolidado_IES, c(TVAGAS, TINGRESSOS), by = c("NU_ANO_CENSO" = "NU_ANO_CENSO", "CO_IES" = "CO_IES"))

ies_2020_ext[is.na(ies_2020_ext)] = 0

rm(cursos_2020_consolidado_IES)
rm(cursos_2020_full)

#* CRIAR COLUNAS COM TOTAL DE ALUNOS ATIVOS PRESENCIAL E EAD
#* 
cursos_2020_full = readRDS("./data/curso_2020_data.rds")

alunos_2020_consolidado_IES = cursos_2020_full %>% 
  dplyr::select(c(1,13,24,23,72,168,169,171,130,187)) %>%         #pega ano censo, co_ies, situacao, modalidade e financiamento/bolsas
  filter(TP_NIVEL_ACADEMICO == 1) %>% 
  group_by(NU_ANO_CENSO, CO_IES) %>%
  dplyr::summarise(QTD_ALUNO_PRESENCIAL = sum(QT_MAT[TP_MODALIDADE_ENSINO == 1]), 
            QTD_ALUNO_EAD = sum(QT_MAT[TP_MODALIDADE_ENSINO == 2]), 
            QTD_ALUNO_ATIVO = sum(QT_MAT),
            QTD_ALUNO_EVADIDO = sum(QT_SIT_TRANCADA+QT_SIT_DESVINCULADO+QT_SIT_FALECIDO),
            QTD_ALUNO_FINANC = sum(QT_MAT_FINANC),
            QTD_ALUNO_BOLSA = sum(QT_MAT_APOIO_SOCIAL),
            QTD_ALUNOS = QTD_ALUNO_ATIVO + QTD_ALUNO_EVADIDO)

ies_2020_ext = ies_2020_ext %>% dplyr::select(everything()) %>% 
    left_join(alunos_2020_consolidado_IES, dplyr::select(QTD_ALUNO_PRESENCIAL, 
                                                  QTD_ALUNO_EAD, 
                                                  QTD_ALUNO_ATIVO, 
                                                  QTD_ALUNO_EVADIDO, 
                                                  QTD_ALUNO_FINANC,
                                                  QTD_ALUNO_BOLSA, 
                                                  QTD_ALUNOS), 
              by = c("NU_ANO_CENSO" = "NU_ANO_CENSO", "CO_IES" = "CO_IES"))

ies_2020_ext[is.na(ies_2020_ext)] = 0
saveRDS(ies_2020_ext,"./data/ies_consolidado_2020_data.rds")
rm(alunos_2020_consolidado_IES)
rm(cursos_2020_full)
gc()
```

Total de registros e dimensões:

```{r}
dim(ies_2020_ext)
rm (ies_2020_ext)
gc()

```

### Consolidação dos dados nas mantenedoras - 2019

Nesta etapa consolidaremos os dados das IES nas suas mantenedoras, agrupando os valores financeiros de acordo com as regras e criando as váriaveis de suporte

```{r}
#*** TRATANDO, EXTRAINDO E CONVERTENDO 2019
#*carga dos dados tratados por ies_convert_data
ies_2020_ext = readRDS("./data/ies_consolidado_2020_data.rds")

# deixando somente as privadas
ies_2020_ext = ies_2020_ext %>% filter(NO_CATEGORIA_ADMINISTRATIVA %in% c("PRIVADA COM FINS LUCRATIVOS", "PRIVADA SEM FINS LUCRATIVOS"))

#primeiro somar todos os campos agrupando por mantenedora
temp_2020 = ies_2020_ext %>% dplyr::select(c(1,4,5,7,10:30)) %>%   
                             group_by(NU_ANO_CENSO, CO_MANTENEDORA,NO_MANTENEDORA) %>% 
                             dplyr::summarise(QT_TEC_TOTAL               = sum(QT_TEC_TOTAL),
                                       QT_TEC_D                   = sum(QT_TEC_D),
                                       QT_TEC_M                   = sum(QT_TEC_M),
                                       QT_TEC_E                   = sum(QT_TEC_E),
                                       QT_TEC_G                   = sum(QT_TEC_G),
                                       QT_TEC_MD                  = sum(QT_TEC_MD),
                                       QT_TEC_F                   = sum(QT_TEC_F),
                                       QT_DOC                     = sum(QT_DOC),
                                       QT_DOC_D                   = sum(QT_DOC_D),
                                       QT_DOC_M                   = sum(QT_DOC_M),
                                       QT_DOC_E                   = sum(QT_DOC_E),
                                       QT_DOC_G                   = sum(QT_DOC_G),
                                       QT_DOC_SG                  = sum(QT_DOC_SG),
                                       TVAGAS                     = sum(TVAGAS),
                                       TINGRESSOS                 = sum(TINGRESSOS),
                                       QTD_ALUNO_PRESENCIAL       = sum(QTD_ALUNO_PRESENCIAL),
                                       QTD_ALUNO_EAD              = sum(QTD_ALUNO_EAD),
                                       QTD_ALUNO_ATIVO            = sum(QTD_ALUNO_ATIVO),
                                       QTD_ALUNO_EVADIDO          = sum(QTD_ALUNO_EVADIDO),
                                       QTD_ALUNO_FINANC           = sum(QTD_ALUNO_FINANC),
                                       QTD_ALUNO_BOLSA            = sum(QTD_ALUNO_BOLSA),
                                       QTD_ALUNOS                 = sum(QTD_ALUNOS))


#join com sedap
sedap_2020_mant = readRDS("./data/sedap_mant_2020_data.rds")
mant_2020_agrupado = temp_2020 %>% 
  left_join(sedap_2020_mant, by = c("CO_MANTENEDORA" = "CO_MANTENEDORA"))
mant_2020_agrupado[is.na(mant_2020_agrupado)] = 0
mant_2020_agrupado = mant_2020_agrupado %>% dplyr::select(c(1,2,3,26:35,4:10,11:16,17,18,44,19:25))
colnames(mant_2020_agrupado)[14] = "QT_TEC_TOTAL"

#validação com dados de matriculas divulgado em graduação privada (6.724.002)
total_2020 = sum(mant_2020_agrupado$QTD_ALUNO_ATIVO)
```

Total de registros e dimensões.
Também compara a quantidade de matriculas ativas em comparação com a sinopse estatística oficial 2019, para fins de validação:

Total de Matrículas ativas divulgada na sinopse = 6.724.002

```{r}
total_2020
dim(mant_2020_agrupado)
#salvando dataset
saveRDS(mant_2020_agrupado,"./data/mant_2020_agrupado_data.rds")
rm(mant_2020_agrupado)
rm(ies_2020_ext)
rm (sedap_2020_mant)
rm (temp_2020)
rm (total_2020)
gc()
```

## Exploração e Análise de Dados

Esta seção se dedica a explorar as informações de acordo com cada visualização elaborada.

### Análise de fatores que podem se correlacionar com o resultado do ponto de equilíbrio das mantenedoras

**MONTAGEM E ANÁLISE**

```{r message=FALSE, warning=FALSE}
# MONTAGEM DO DATASET
mant_2020_agrupado = readRDS("./data/mant_2020_agrupado_data.rds")

ds_PEQ_2020 = mant_2020_agrupado %>% select_all() %>% 
              mutate(VDPEQ = ((VL_RECEITA_PROPRIA - #somente receitas com mensalidades
                              (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+VL_DESPESA_PESSOAL_ENCARGO+
                               VL_DESPESA_CUSTEIO+VL_DESPESA_PESQUISA+VL_DESPESA_OUTRA))/
                               (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+
                                VL_DESPESA_PESSOAL_ENCARGO+VL_DESPESA_CUSTEIO+
                                VL_DESPESA_PESQUISA+VL_DESPESA_OUTRA)), #variavel distancia ponto de equilíbrio
                     VRAD = QTD_ALUNO_ATIVO/QT_DOC,
                     VRAF = QTD_ALUNO_ATIVO/QT_TEC_TOTAL, #alterado para alunos/funcionarios
                     VCFPA = (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+VL_DESPESA_PESSOAL_ENCARGO)/QTD_ALUNO_ATIVO,
                     VCODA = (VL_DESPESA_CUSTEIO+VL_DESPESA_OUTRA)/QTD_ALUNO_ATIVO,
                     VTMA = (VL_RECEITA_PROPRIA/QTD_ALUNO_ATIVO),
                     VOCIO = TINGRESSOS/TVAGAS,
                     VEAD = QTD_ALUNO_EAD/QTD_ALUNO_ATIVO,
                     VPOL = TMATR_FSEDE/QTD_ALUNO_ATIVO,
                     IQCTA = ((5*QT_TEC_D+3*QT_TEC_M+2*QT_TEC_E+QT_TEC_G+0.75*QT_TEC_MD+0.5*QT_TEC_F)/
                                QT_TEC_TOTAL),
                     IQCDO = ((5*QT_DOC_D+3*QT_DOC_M+2*QT_DOC_E+1*QT_DOC_G)/QT_DOC),
                     VFINE = QTD_ALUNO_FINANC / QTD_ALUNO_ATIVO,
                     VBOLS = QTD_ALUNO_BOLSA / QTD_ALUNO_ATIVO,
                     VEVAD = QTD_ALUNO_EVADIDO / QTD_ALUNOS,
                     VRENC = VL_DESPESA_PESSOAL_ENCARGO/(VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO),
                     Porte_S = case_when(QTD_ALUNO_ATIVO<=3000 ~ "P",
                                         QTD_ALUNO_ATIVO>3000 & QTD_ALUNO_ATIVO<=7000 ~ "M",
                                         QTD_ALUNO_ATIVO>7000 & QTD_ALUNO_ATIVO<=20000 ~ "G",
                                         QTD_ALUNO_ATIVO>20000 ~ "GG"))

ds_PEQ_2020 = ds_PEQ_2020 %>% dplyr::select(2,37:51)
ds_PEQ_2020 = (ds_PEQ_2020[,2:17])
rm(mant_2020_agrupado)
```

**ANÁLISE E REMOÇÃO DE OUTLIERS**

Sumário antes da remoção:

```{r message=FALSE, warning=FALSE}
tbl_summary(ds_PEQ_2020, statistic = list(all_continuous() ~ "{mean} ({p25},{p75})")) #usando gtsummary
```

Boxplot antes do tratamento:

```{r message=FALSE, warning=FALSE}
ds_boxplot_all = melt(ds_PEQ_2020, id.vars = 'CO_MANTENEDORA', measure.vars = c('VCFPA', 'VTMA'))
ggplot(data = ds_boxplot_all, aes(x=variable, y=value, fill=variable)) +
    geom_boxplot() +
    scale_fill_viridis(discrete = TRUE, alpha=0.6) +
    geom_jitter(color="black", size=0.4, alpha=0.9) +
    theme_ipsum() +
    theme(
      legend.position="none",
      plot.title = element_text(size=11)
    ) +
    ggtitle("Análise de Variáveis Delimitadoras") +
    xlab("")
```

Tratamento e remoção dos extremos, analisando distância de Mahalanobis com outlier =  p<0.001

```{r}
# remoção de dados vazios ou não calculaveis
antes = dim (ds_PEQ_2020)
ds_PEQ_2020_origem = ds_PEQ_2020
ds_PEQ_2020 = na.omit(ds_PEQ_2020)
ds_PEQ_2020 = ds_PEQ_2020[!is.infinite(rowSums(ds_PEQ_2020)),]
dim(ds_PEQ_2020)

#calculando Mahalanobis com as variáveis preditoras
df2 = ds_PEQ_2020[, -c(1,2)]
m_dist = mahalanobis(df2, colMeans(df2), cov(df2))

ds_PEQ_2020$MD = round(m_dist, 1)
ds_PEQ_2020$p_value = pchisq(ds_PEQ_2020$MD, df = ncol(ds_PEQ_2020[,3:16]), lower.tail = F)
ds_PEQ_2020$outlier = "No"
ds_PEQ_2020$outlier[ds_PEQ_2020$p_value <0.001] = "Yes"    #seta outlier
table(ds_PEQ_2020$outlier)
ds_PEQ_2020_noOutliers = ds_PEQ_2020 %>%  filter(outlier == "No")
```

Sumário após remoção:

```{r message=FALSE, warning=FALSE}
tbl_summary(ds_PEQ_2020_noOutliers, statistic = list(all_continuous() ~ "{mean} ({p25},{p75})")) #usando gtsummary
```

Boxplot após tratamento:

```{r message=FALSE, warning=FALSE}
ds_boxplot_NoOutliers = melt(ds_PEQ_2020_noOutliers, id.vars = 'CO_MANTENEDORA', measure.vars = c('VCFPA', 'VTMA'))
ggplot(data = ds_boxplot_NoOutliers, aes(x=variable, y=value, fill=variable)) +
    geom_boxplot() +
    scale_fill_viridis(discrete = TRUE, alpha=0.6) +
    geom_jitter(color="black", size=0.4, alpha=0.9) +
    theme_ipsum() +
    theme(
      legend.position="none",
      plot.title = element_text(size=11)
    ) +
    ggtitle("Análise de Variáveis Delimitadoras") +
    xlab("")
```

Perda Total dos registros (em %)

```{r}
perda = 1-(dim(ds_PEQ_2020_noOutliers)[1]/antes[1])
paste(round(100*perda, 2), "%", sep="")

```

**ANÁLISE DOS RESÍDUOS OUTLIERS**

```{r}
dim (ds_PEQ_2020_origem)
dim (ds_PEQ_2020_noOutliers)
ds_2020_Outliers = ds_PEQ_2020_origem %>% filter(!(CO_MANTENEDORA %in% ds_PEQ_2020_noOutliers$CO_MANTENEDORA))
sum(is.na(ds_2020_Outliers)) # vazios
(dim(ds_2020_Outliers)[1])-sum(is.na(ds_2020_Outliers))#fora de distância

```

**ANÁLISE DE COMPONENTES PRINCIPAIS - PCA**

```{r}
# analise PCA - Componentes Principais
# Filtrando variáveis númericas
ds_pca = ds_PEQ_2020_noOutliers[,3:16]
# Calculando o desvio padrão das variáveis
sapply(ds_pca, sd)
# PCA com a matriz de covariâncias
pca_cov = prcomp(ds_pca)
summary(pca_cov)

# PCA com a matriz de correlação (variáveis padronizadas)
pca_corr = prcomp(ds_pca, center = T, scale = T)
summary(pca_corr)$importance

# Gráfico das variáveis
fviz_pca_var(pca_corr, arrowsize = 1, circlesize = 1,
             col.var = "contrib", # Cor por contribuições para o PC
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
             repel = TRUE,     
             legend.title = "Contribuição"
)
```

Processo de análise de regressão múltipla

```{r}
# Modelo de Regressão Linear Múltipla

ds_RLM = ds_PEQ_2020_noOutliers
summary(ds_RLM)

# Correlograma
corrplot(cor(ds_RLM[,c(2:16)]), method="circle", type="lower", order="original", addCoef.col = "black")
clipr::write_clip(cor(ds_RLM[,c(2:16)]))

# Modelo de regressão
modelo_RLM = lm(VDPEQ ~ ., data = ds_RLM[,2:16])
summary(modelo_RLM)
modelo_RLM.beta = lm.beta::lm.beta(modelo_RLM)
beta_padronizado = coef(modelo_RLM.beta, standardized = T)

tbl_regression(modelo_RLM, pvalue_fun =  ~ style_pvalue(.x , digits =  2)) %>% 
          modify_header(update =list(label  ~  "**Variáveis**" ,
                 p.value  ~  "**Valor-p**")) %>% bold_labels() %>%  #grifa a variavel
  bold_p(t = 0.05) %>%   #grifa os p valores menores que t
  modify_header(update =list(label  ~  "**Variáveis**")) 

plot(modelo_RLM,1) #O ideal é que os pontos estejam distribuídos em torno de uma média 0.
plot(modelo_RLM$residuals) #espera-se que os pontos estejam distribuídos de forma aleatória.
car::vif(modelo_RLM)
plot(modelo_RLM, 2)  #O ideal é que os pontos estejam próximos da linha tracejada.
shapiro.test(modelo_RLM$residuals)
#algoritmos de seleção de variáveis
stats::step(modelo_RLM, direction = "both", trace = F)
#modelo 2 recomendado
par(mfrow = c(2,2))
plot(modelo_RLM, which = c(1:4), pch = 20)

```

Processo de análise XAI - IA Explicada

```{r}
# analise XAI
# Feature Importance

#carrega arquivo
ds_xai = ds_PEQ_2020_noOutliers[2:16]
head(ds_xai)
#criamos modelo randomForest
modelo_rf = randomForest(VDPEQ ~ ., data = ds_xai, ntree = 500, prox = T)
summary(modelo_rf)

#previsor, modelo, dados, e previsor
previsor = Predictor$new(modelo_rf,  ds_xai[,-1]   , y = ds_xai$VDPEQ  )
#feature importance
importancia = FeatureImp$new(previsor, loss = "mae")
#dataframe
importancia$results
plot(importancia)
#Feature Interaction

interacao = Interaction$new(previsor)
plot(interacao)
interacao$results
#cria modelo substituto
arvore = TreeSurrogate$new(previsor, maxdepth = 3)
#plot a árvore
plot(arvore$tree)
```
Remove todas as variáveis utilizadas
```{r message=FALSE, warning=FALSE}
rm(list = ls())
gc()
```

# Análise Por Estrato - 2020

## Exploração e Análise de Dados

Esta seção se dedica a explorar as informações de acordo com cada visualização elaborada.

### Análise de fatores que podem se correlacionar com o resultado do ponto de equilíbrio das mantenedoras

**MONTAGEM E ANÁLISE**

```{r message=FALSE, warning=FALSE}
# MONTAGEM DO DATASET
mant_2020_agrupado = readRDS("./data/mant_2020_agrupado_data.rds")

ds_PEQ_2020 = mant_2020_agrupado %>% select_all() %>% 
              mutate(VDPEQ = ((VL_RECEITA_PROPRIA - #somente receitas com mensalidades
                              (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+VL_DESPESA_PESSOAL_ENCARGO+
                               VL_DESPESA_CUSTEIO+VL_DESPESA_PESQUISA+VL_DESPESA_OUTRA))/
                               (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+
                                VL_DESPESA_PESSOAL_ENCARGO+VL_DESPESA_CUSTEIO+
                                VL_DESPESA_PESQUISA+VL_DESPESA_OUTRA)), #variavel distancia ponto de equilíbrio
                     VRAD = QTD_ALUNO_ATIVO/QT_DOC,
                     VRAF = QTD_ALUNO_ATIVO/QT_TEC_TOTAL, #alterado para alunos/funcionarios
                     VCFPA = (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+VL_DESPESA_PESSOAL_ENCARGO)/QTD_ALUNO_ATIVO,
                     VCODA = (VL_DESPESA_CUSTEIO+VL_DESPESA_OUTRA)/QTD_ALUNO_ATIVO,
                     VTMA = (VL_RECEITA_PROPRIA/QTD_ALUNO_ATIVO),
                     VOCIO = TINGRESSOS/TVAGAS,
                     VEAD = QTD_ALUNO_EAD/QTD_ALUNO_ATIVO,
                     VPOL = TMATR_FSEDE/QTD_ALUNO_ATIVO,
                     IQCTA = ((5*QT_TEC_D+3*QT_TEC_M+2*QT_TEC_E+QT_TEC_G+0.75*QT_TEC_MD+0.5*QT_TEC_F)/
                                QT_TEC_TOTAL),
                     IQCDO = ((5*QT_DOC_D+3*QT_DOC_M+2*QT_DOC_E+1*QT_DOC_G)/QT_DOC),
                     VFINE = QTD_ALUNO_FINANC / QTD_ALUNO_ATIVO,
                     VBOLS = QTD_ALUNO_BOLSA / QTD_ALUNO_ATIVO,
                     VEVAD = QTD_ALUNO_EVADIDO / QTD_ALUNOS,
                     VRENC = VL_DESPESA_PESSOAL_ENCARGO/(VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO),
                     Porte_S = case_when(QTD_ALUNO_ATIVO<=3000 ~ "P",
                                         QTD_ALUNO_ATIVO>3000 & QTD_ALUNO_ATIVO<=7000 ~ "M",
                                         QTD_ALUNO_ATIVO>7000 & QTD_ALUNO_ATIVO<=20000 ~ "G",
                                         QTD_ALUNO_ATIVO>20000 ~ "GG"))

ds_PEQ_2020 = ds_PEQ_2020 %>% dplyr::select(2,37:52)
ds_PEQ_2020 = (ds_PEQ_2020[,2:18])
rm(mant_2020_agrupado)
```

**ANÁLISE E REMOÇÃO DE OUTLIERS**

Tratamento e remoção dos extremos, analisando distância de Mahalanobis com outlier =  p<0.001

```{r}
# remoção de dados vazios ou não calculaveis
antes = dim (ds_PEQ_2020)
ds_PEQ_2020_origem = ds_PEQ_2020
ds_PEQ_2020 = na.omit(ds_PEQ_2020)
ds_PEQ_2020 = ds_PEQ_2020[!is.infinite(rowSums(ds_PEQ_2020[,2:16])),]
dim(ds_PEQ_2020)

#calculando Mahalanobis com as variáveis preditoras
df2 = ds_PEQ_2020[, -c(1,2,17)]
m_dist = mahalanobis(df2, colMeans(df2), cov(df2))

ds_PEQ_2020$MD = round(m_dist, 1)
ds_PEQ_2020$p_value = pchisq(ds_PEQ_2020$MD, df = ncol(ds_PEQ_2020[,3:16]), lower.tail = F)
ds_PEQ_2020$outlier = "No"
ds_PEQ_2020$outlier[ds_PEQ_2020$p_value <0.001] = "Yes"    #seta outlier
table(ds_PEQ_2020$outlier)
ds_PEQ_2020_noOutliers = ds_PEQ_2020 %>%  filter(outlier == "No")
```

Processo de análise de regressão múltipla

```{r}
# Modelo de Regressão Linear Múltipla

ds_RLM_P = ds_PEQ_2020_noOutliers %>% filter(Porte_S == 'P')
ds_RLM_M = ds_PEQ_2020_noOutliers %>% filter(Porte_S == 'M')
ds_RLM_G = ds_PEQ_2020_noOutliers %>% filter(Porte_S == 'G')
ds_RLM_GG = ds_PEQ_2020_noOutliers %>% filter(Porte_S == 'GG')

# Modelo de regressão para cada grupo

ds_teste = ds_PEQ_2020_noOutliers[,c(17,2,9)]
ds_teste_p = scale(ds_teste[,c(2,3)])
ds_teste = cbind(ds_teste[,1], ds_teste_p)

modelo_RLM_M = lm(VDPEQ ~ ., data = ds_RLM_M[,2:16])
modelo_RLM_P.beta = lm.beta::lm.beta(modelo_RLM_P)
beta_padronizado = coef(modelo_RLM_P.beta, standardized = T)
clipr::write_clip(beta_padronizado)
car::vif(modelo_RLM_P)
summary(modelo_RLM_P)

modelo_RLM_M = lm(VDPEQ ~ ., data = ds_RLM_M[,2:16])
modelo_RLM_M.beta = lm.beta::lm.beta(modelo_RLM_M)
beta_padronizado = coef(modelo_RLM_M.beta, standardized = T)
clipr::write_clip(beta_padronizado)
car::vif(modelo_RLM_M)
summary(modelo_RLM_M)

modelo_RLM_G = lm(VDPEQ ~ ., data = ds_RLM_G[,2:16])
modelo_RLM_G.beta = lm.beta::lm.beta(modelo_RLM_G)
beta_padronizado = coef(modelo_RLM_G.beta, standardized = T)
clipr::write_clip(beta_padronizado)
car::vif(modelo_RLM_G)
summary(modelo_RLM_G)

modelo_RLM_GG = lm(VDPEQ ~ ., data = ds_RLM_GG[,2:16])
modelo_RLM_GG.beta = lm.beta::lm.beta(modelo_RLM_GG)
beta_padronizado = coef(modelo_RLM_GG.beta, standardized = T)
clipr::write_clip(beta_padronizado)
car::vif(modelo_RLM_GG)
summary(modelo_RLM_GG)

summary(ds_RLM_P$VCFPA)
summary(ds_RLM_M$VCFPA)
summary(ds_RLM_G$VCFPA)
summary(ds_RLM_GG$VCFPA)
summary(ds_RLM_P$VEAD)
summary(ds_RLM_M$VEAD)
summary(ds_RLM_G$VEAD)
summary(ds_RLM_GG$VEAD)
summary(ds_RLM_P$VTMA)
summary(ds_RLM_M$VTMA)
summary(ds_RLM_G$VTMA)
summary(ds_RLM_GG$VTMA)

```
Remove todas as variáveis utilizadas
```{r message=FALSE, warning=FALSE}
rm(list = ls())
gc()
```

# Hiperplano de Variáveis
```{r}
#install.packages("plot3D", dependencies = T)
library("plot3D")
mant_2020_agrupado = readRDS("./data/mant_2020_agrupado_data.rds")

ds_PEQ_2020 = mant_2020_agrupado %>% select_all() %>% 
              mutate(VDPEQ = ((VL_RECEITA_PROPRIA - #somente receitas com mensalidades
                              (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+VL_DESPESA_PESSOAL_ENCARGO+
                               VL_DESPESA_CUSTEIO+VL_DESPESA_PESQUISA+VL_DESPESA_OUTRA))/
                               (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+
                                VL_DESPESA_PESSOAL_ENCARGO+VL_DESPESA_CUSTEIO+
                                VL_DESPESA_PESQUISA+VL_DESPESA_OUTRA)), #variavel distancia ponto de equilíbrio
                     VRAD = QTD_ALUNO_ATIVO/QT_DOC,
                     VRAF = QTD_ALUNO_ATIVO/QT_TEC_TOTAL, #alterado para alunos/funcionarios
                     VCFPA = (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+VL_DESPESA_PESSOAL_ENCARGO)/QTD_ALUNO_ATIVO,
                     VCTTA = (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+VL_DESPESA_PESSOAL_ENCARGO+
                              VL_DESPESA_CUSTEIO+VL_DESPESA_PESQUISA+VL_DESPESA_OUTRA)/QTD_ALUNO_ATIVO,
                     VTMA = (VL_RECEITA_PROPRIA/QTD_ALUNO_ATIVO),
                     VOCIO = TINGRESSOS/TVAGAS,
                     VEAD = QTD_ALUNO_EAD/QTD_ALUNO_ATIVO,
                     VPOL = TMATR_FSEDE/QTD_ALUNO_ATIVO,
                     IQCTA = ((5*QT_TEC_D+3*QT_TEC_M+2*QT_TEC_E+QT_TEC_G+0.75*QT_TEC_MD+0.5*QT_TEC_F)/
                                QT_TEC_TOTAL),
                     IQCDO = ((5*QT_DOC_D+3*QT_DOC_M+2*QT_DOC_E+1*QT_DOC_G)/QT_DOC),
                     VFINE = QTD_ALUNO_FINANC / QTD_ALUNO_ATIVO,
                     VBOLS = QTD_ALUNO_BOLSA / QTD_ALUNO_ATIVO,
                     VEVAD = QTD_ALUNO_EVADIDO / QTD_ALUNOS)

ds_PEQ_2020[is.na(ds_PEQ_2020)] = 0
ds_PEQ_2020 = ds_PEQ_2020 %>% dplyr::select(2,37:50)
ds_PEQ_2020 = (ds_PEQ_2020[,2:16])
rm(mant_2020_agrupado)

#Remoção de Registros inválidos - Outliers
q_vtma = quantile(ds_PEQ_2020$VTMA, probs = c(.05, .95), na.rm = F)
q_vcfpa = quantile(ds_PEQ_2020$VCFPA, probs = c(.05, .95), na.rm = F)
#dataset sem os outliers
ds_PEQ_2020 = subset(ds_PEQ_2020, (ds_PEQ_2020$VTMA>=(q_vtma[1])&ds_PEQ_2020$VCFPA>=(q_vcfpa[1])) & 
                                  (ds_PEQ_2020$VTMA<=(q_vtma[2]) & ds_PEQ_2020$VCFPA<=(q_vcfpa[2])))


# set the x, y, and z variables
x <- ds_PEQ_2020$VDPEQ
y <- ds_PEQ_2020$VCFPA
z <- ds_PEQ_2020$VTMA

# Compute the linear regression 
fit <- lm(z ~ x + y)

# create a grid from the x and y values (min to max) and predict values for every point
# this will become the regression plane
grid.lines = 40
x.pred <- seq(min(x), max(x), length.out = grid.lines)
y.pred <- seq(min(y), max(y), length.out = grid.lines)
xy <- expand.grid( x = x.pred, y = y.pred)
z.pred <- matrix(predict(fit, newdata = xy), 
                 nrow = grid.lines, ncol = grid.lines)

# create the fitted points for droplines to the surface
fitpoints <- predict(fit)

# scatter plot with regression plane
scatter3D(x, y, z, pch = 19, cex = 1,colvar = NULL, col="gray", 
          theta = 20, phi = 10, bty="b",
          xlab = "Ticket Médio", ylab = "Despesas", zlab = "Distância PE",  
          surf = list(x = x.pred, y = y.pred, z = z.pred,  
                      facets = TRUE, fit = fitpoints, col=ramp.col (col = c("dodgerblue3","seagreen2"), n = 300, alpha=0.9), border="black"), main = "Hiperplano Ticket Médio x Despesas")

rm (ds_PEQ_2020,fit, fitpoints, grid.lines, q_vcfpa, q_vtma, x, x.pred, y, y.pred, z, z.pred, xy)

```

# Estudo de Porte das Mantenedoras

Análise da quantidade de mantenedoras pelo porte das instituições

## Montagem do Dataset

```{r}
#carregando as informações das matenedoras
mant_2017_agrupado = readRDS("./data/mant_2017_agrupado_data.rds")
mant_2018_agrupado = readRDS("./data/mant_2018_agrupado_data.rds")
mant_2019_agrupado = readRDS("./data/mant_2019_agrupado_data.rds")
mant_2020_agrupado = readRDS("./data/mant_2020_agrupado_data.rds")

#2017
m2017_alunos = mant_2017_agrupado %>% dplyr::select(2,3,32) %>% 
                                      mutate(Porte_S = case_when(QTD_ALUNO_ATIVO<=3000 ~ "P",
                                                      QTD_ALUNO_ATIVO>3000 & QTD_ALUNO_ATIVO<=7000 ~ "M",
                                                      QTD_ALUNO_ATIVO>7000 & QTD_ALUNO_ATIVO<=20000 ~ "G",
                                                      QTD_ALUNO_ATIVO>20000 ~ "GG"))

#2018#porte por semesp
m2018_alunos = mant_2018_agrupado %>% dplyr::select(2,3,32) %>% 
                                      mutate(Porte_S = case_when(QTD_ALUNO_ATIVO<=3000 ~ "P",
                                                                QTD_ALUNO_ATIVO>3000 & QTD_ALUNO_ATIVO<=7000 ~ "M",
                                                                QTD_ALUNO_ATIVO>7000 & QTD_ALUNO_ATIVO<=20000 ~ "G",
                                                                QTD_ALUNO_ATIVO>20000 ~ "GG"))
#2019
m2019_alunos = mant_2019_agrupado %>% dplyr::select(2,3,32) %>%  mutate(Porte_S = case_when(QTD_ALUNO_ATIVO<=3000 ~ "P",
                                                                QTD_ALUNO_ATIVO>3000 & QTD_ALUNO_ATIVO<=7000 ~ "M",
                                                                QTD_ALUNO_ATIVO>7000 & QTD_ALUNO_ATIVO<=20000 ~ "G",
                                                                QTD_ALUNO_ATIVO>20000 ~ "GG"))
#2020
m2020_alunos = mant_2020_agrupado %>% dplyr::select(2,3,32) %>%  mutate(Porte_S = case_when(QTD_ALUNO_ATIVO<=3000 ~ "P",
                                                                QTD_ALUNO_ATIVO>3000 & QTD_ALUNO_ATIVO<=7000 ~ "M",
                                                                QTD_ALUNO_ATIVO>7000 & QTD_ALUNO_ATIVO<=20000 ~ "G",
                                                                QTD_ALUNO_ATIVO>20000 ~ "GG"))
#junção dos dados

temp2017 = m2017_alunos %>% group_by (Porte_S) %>% dplyr::summarise("2017" = n())
temp2018 = m2018_alunos %>% group_by (Porte_S) %>% dplyr::summarise("2018" = n())
temp2019 = m2019_alunos %>% group_by (Porte_S) %>% dplyr::summarise("2019" = n())
temp2020 = m2020_alunos %>% group_by (Porte_S) %>% dplyr::summarise("2020" = n())
Mant_Porte = temp2017 %>% left_join(temp2018) %>% left_join(temp2019) %>% left_join(temp2020)
Mant_Porte = gather(Mant_Porte, key = "Ano", value = "Qtd", "2017", "2018", "2019", "2020")
Mant_Porte
clipr::write_clip(Mant_Porte)
```

## Visualização dos dados

```{r}
ggplot(data=Mant_Porte, aes(x=Porte_S, y=Qtd, fill=Ano)) +
  geom_bar(stat="identity", position = position_dodge())+
  geom_text(aes(label=Qtd), vjust=0.5, hjust = -0.1, color="black",
            position = position_dodge(0.9), size=3.5)+
  scale_x_discrete(limits = c("P", "M", "G", "GG"), labels = c("P (<3)", "M (3<->7)", "G (7<->20)", "GG (>20)"))+
  scale_y_continuous(breaks = NULL)+
 labs(title = "Mantenedoras por Porte", x = "Porte(em mil matrículas)", y = "")+
  scale_fill_brewer(palette="Blues")+
  theme(legend.position="left")+
  coord_flip()+
  theme_minimal()

rm(m2017_alunos)
rm(m2018_alunos)
rm(m2019_alunos)
rm(m2020_alunos)
rm(mant_2017_agrupado)
rm(mant_2018_agrupado)
rm(mant_2019_agrupado)
rm(mant_2020_agrupado)
rm (Mant_Porte)
rm (temp2017)
rm (temp2018)
rm (temp2019)
rm (temp2020)
gc()
```

Análise da quantidade de matrículas pelo porte das instituições

### Montagem do Dataset

```{r}
#carregando as informações das matenedoras
mant_2017_agrupado = readRDS("./data/mant_2017_agrupado_data.rds")
mant_2018_agrupado = readRDS("./data/mant_2018_agrupado_data.rds")
mant_2019_agrupado = readRDS("./data/mant_2019_agrupado_data.rds")
mant_2020_agrupado = readRDS("./data/mant_2020_agrupado_data.rds")

#2017
m2017_alunos = mant_2017_agrupado %>% dplyr::select(2,3,32) %>% mutate(Porte_S = case_when(QTD_ALUNO_ATIVO<=3000 ~ "P",
                                                      QTD_ALUNO_ATIVO>3000 & QTD_ALUNO_ATIVO<=7000 ~ "M",
                                                      QTD_ALUNO_ATIVO>7000 & QTD_ALUNO_ATIVO<=20000 ~ "G",
                                                      QTD_ALUNO_ATIVO>20000 ~ "GG"))
#2018
m2018_alunos = mant_2018_agrupado %>% dplyr::select(2,3,32) %>% mutate(Porte_S = case_when(QTD_ALUNO_ATIVO<=3000 ~ "P",
                                                      QTD_ALUNO_ATIVO>3000 & QTD_ALUNO_ATIVO<=7000 ~ "M",
                                                      QTD_ALUNO_ATIVO>7000 & QTD_ALUNO_ATIVO<=20000 ~ "G",
                                                      QTD_ALUNO_ATIVO>20000 ~ "GG"))
#2019
m2019_alunos = mant_2019_agrupado %>% dplyr::select(2,3,32) %>% mutate(Porte_S = case_when(QTD_ALUNO_ATIVO<=3000 ~ "P",
                                                      QTD_ALUNO_ATIVO>3000 & QTD_ALUNO_ATIVO<=7000 ~ "M",
                                                      QTD_ALUNO_ATIVO>7000 & QTD_ALUNO_ATIVO<=20000 ~ "G",
                                                      QTD_ALUNO_ATIVO>20000 ~ "GG"))

#2020
m2020_alunos = mant_2020_agrupado %>% dplyr::select(2,3,32) %>% mutate(Porte_S = case_when(QTD_ALUNO_ATIVO<=3000 ~ "P",
                                                      QTD_ALUNO_ATIVO>3000 & QTD_ALUNO_ATIVO<=7000 ~ "M",
                                                      QTD_ALUNO_ATIVO>7000 & QTD_ALUNO_ATIVO<=20000 ~ "G",
                                                      QTD_ALUNO_ATIVO>20000 ~ "GG"))
#junção dos dados

temp2017 = m2017_alunos %>% group_by (Porte_S) %>% dplyr::summarise(c2017 = sum(QTD_ALUNO_ATIVO)) %>% mutate("2017" = c2017/sum(c2017)*100)
temp2018 = m2018_alunos %>% group_by (Porte_S) %>% dplyr::summarise(c2018 = sum(QTD_ALUNO_ATIVO)) %>% mutate("2018" = c2018/sum(c2018)*100)
temp2019 = m2019_alunos %>% group_by (Porte_S) %>% dplyr::summarise(c2019 = sum(QTD_ALUNO_ATIVO)) %>% mutate("2019" = c2019/sum(c2019)*100)
temp2020 = m2020_alunos %>% group_by (Porte_S) %>% dplyr::summarise(c2020 = sum(QTD_ALUNO_ATIVO)) %>% mutate("2020" = c2020/sum(c2020)*100)

temp2017 = dplyr::select(temp2017, c(1,3))
temp2018 = dplyr::select(temp2018, c(1,3))
temp2019 = dplyr::select(temp2019, c(1,3))
temp2020 = dplyr::select(temp2020, c(1,3))



Matr_Porte = temp2017 %>% left_join(temp2018) %>% left_join(temp2019) %>% left_join(temp2020)
Matr_Porte = gather(Matr_Porte, key = "Ano", value = "Perc","2017", "2018", "2019", "2020")
Matr_Porte$Porte_S = factor(as.character(Matr_Porte$Porte_S), levels = c("P", "M", "G", "GG"))

```

### Visualização dos dados

```{r}
#barras empilhadas por %
ggplot(data=Matr_Porte, aes(x=reorder(Ano, desc(Ano)), y=Perc, fill=Porte_S, label = round(Perc, 1))) +
  geom_col()+
  #scale_fill_manual(values = c("GG", "G", "M", "P"))+
  scale_fill_brewer(palette = 3, type = "qual", guide = guide_legend(reverse = TRUE))+
  geom_text(aes(label = paste0(round(Perc,1), "%")), colour = "black", position = position_stack(vjust = 0.5)) +
  coord_flip()+
  theme_minimal()+
  theme(legend.position="top",
        legend.title = element_blank(),
        axis.text.x = element_blank(), 
        axis.ticks.x = element_blank(), 
        axis.title.x = element_blank(), 
        axis.title.y = element_blank())
```

```{r}
rm(m2017_alunos)
rm(m2018_alunos)
rm(m2019_alunos)
rm(m2020_alunos)
rm(mant_2017_agrupado)
rm(mant_2018_agrupado)
rm(mant_2019_agrupado)
rm(mant_2020_agrupado)
rm (Matr_Porte)
rm (temp2017)
rm (temp2018)
rm (temp2019)
rm (temp2020)
gc()
```


# Estudo de Porte das Mantenedoras

Análise da quantidade de mantenedoras pelo porte das instituições

## Montagem do Dataset

```{r}
#carregando as informações das matenedoras
mant_2017_agrupado = readRDS("./data/mant_2017_agrupado_data.rds")
mant_2018_agrupado = readRDS("./data/mant_2018_agrupado_data.rds")
mant_2019_agrupado = readRDS("./data/mant_2019_agrupado_data.rds")
mant_2020_agrupado = readRDS("./data/mant_2020_agrupado_data.rds")

#2017
m2017_alunos = mant_2017_agrupado %>% dplyr::select(2,3,32) %>% 
                                      mutate(Porte_S = case_when(QTD_ALUNO_ATIVO<=3000 ~ "P",
                                                      QTD_ALUNO_ATIVO>3000 & QTD_ALUNO_ATIVO<=7000 ~ "M",
                                                      QTD_ALUNO_ATIVO>7000 & QTD_ALUNO_ATIVO<=20000 ~ "G",
                                                      QTD_ALUNO_ATIVO>20000 ~ "GG"))

#2018#porte por semesp
m2018_alunos = mant_2018_agrupado %>% dplyr::select(2,3,32) %>% 
                                      mutate(Porte_S = case_when(QTD_ALUNO_ATIVO<=3000 ~ "P",
                                                                QTD_ALUNO_ATIVO>3000 & QTD_ALUNO_ATIVO<=7000 ~ "M",
                                                                QTD_ALUNO_ATIVO>7000 & QTD_ALUNO_ATIVO<=20000 ~ "G",
                                                                QTD_ALUNO_ATIVO>20000 ~ "GG"))
#2019
m2019_alunos = mant_2019_agrupado %>% dplyr::select(2,3,32) %>%  mutate(Porte_S = case_when(QTD_ALUNO_ATIVO<=3000 ~ "P",
                                                                QTD_ALUNO_ATIVO>3000 & QTD_ALUNO_ATIVO<=7000 ~ "M",
                                                                QTD_ALUNO_ATIVO>7000 & QTD_ALUNO_ATIVO<=20000 ~ "G",
                                                                QTD_ALUNO_ATIVO>20000 ~ "GG"))
#2020
m2020_alunos = mant_2020_agrupado %>% dplyr::select(2,3,32) %>%  mutate(Porte_S = case_when(QTD_ALUNO_ATIVO<=3000 ~ "P",
                                                                QTD_ALUNO_ATIVO>3000 & QTD_ALUNO_ATIVO<=7000 ~ "M",
                                                                QTD_ALUNO_ATIVO>7000 & QTD_ALUNO_ATIVO<=20000 ~ "G",
                                                                QTD_ALUNO_ATIVO>20000 ~ "GG"))
#junção dos dados

temp2017 = m2017_alunos %>% group_by (Porte_S) %>% dplyr::summarise("2017" = n())
temp2018 = m2018_alunos %>% group_by (Porte_S) %>% dplyr::summarise("2018" = n())
temp2019 = m2019_alunos %>% group_by (Porte_S) %>% dplyr::summarise("2019" = n())
temp2020 = m2020_alunos %>% group_by (Porte_S) %>% dplyr::summarise("2020" = n())
Mant_Porte = temp2017 %>% left_join(temp2018) %>% left_join(temp2019) %>% left_join(temp2020)
Mant_Porte = gather(Mant_Porte, key = "Ano", value = "Qtd", "2017", "2018", "2019", "2020")
Mant_Porte
clipr::write_clip(Mant_Porte)
```

## Visualização dos dados

```{r}
ggplot(data=Mant_Porte, aes(x=Porte_S, y=Qtd, fill=Ano)) +
  geom_bar(stat="identity", position = position_dodge())+
  geom_text(aes(label=Qtd), vjust=0.5, hjust = -0.1, color="black",
            position = position_dodge(0.9), size=3.5)+
  scale_x_discrete(limits = c("P", "M", "G", "GG"), labels = c("P (<3)", "M (3<->7)", "G (7<->20)", "GG (>20)"))+
  scale_y_continuous(breaks = NULL)+
 labs(title = "Mantenedoras por Porte", x = "Porte(em mil matrículas)", y = "")+
  scale_fill_brewer(palette="Blues")+
  theme(legend.position="left")+
  coord_flip()+
  theme_minimal()

rm(m2017_alunos)
rm(m2018_alunos)
rm(m2019_alunos)
rm(m2020_alunos)
rm(mant_2017_agrupado)
rm(mant_2018_agrupado)
rm(mant_2019_agrupado)
rm(mant_2020_agrupado)
rm (Mant_Porte)
rm (temp2017)
rm (temp2018)
rm (temp2019)
rm (temp2020)
gc()
```

Análise da da base de dados

### Montagem do Dataset

```{r}
#carregando as informações das matenedoras
mant_2018_agrupado = readRDS("./data/mant_2018_agrupado_data.rds")
mant_2019_agrupado = readRDS("./data/mant_2019_agrupado_data.rds")
mant_2020_agrupado = readRDS("./data/mant_2020_agrupado_data.rds")

ds_PEQ_2018 = mant_2018_agrupado %>% select_all() %>% 
              mutate(VDPEQ = ((VL_RECEITA_PROPRIA - #somente receitas com mensalidades
                              (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+VL_DESPESA_PESSOAL_ENCARGO+
                               VL_DESPESA_CUSTEIO+VL_DESPESA_PESQUISA+VL_DESPESA_OUTRA))/
                               (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+
                                VL_DESPESA_PESSOAL_ENCARGO+VL_DESPESA_CUSTEIO+
                                VL_DESPESA_PESQUISA+VL_DESPESA_OUTRA)), #variavel distancia ponto de equilíbrio
                     VRAD = QTD_ALUNO_ATIVO/QT_DOC,
                     VRAF = QTD_ALUNO_ATIVO/QT_TEC_TOTAL, #alterado para alunos/funcionarios
                     VCFPA = (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+VL_DESPESA_PESSOAL_ENCARGO)/QTD_ALUNO_ATIVO,
                     VCODA = (VL_DESPESA_CUSTEIO+VL_DESPESA_OUTRA)/QTD_ALUNO_ATIVO,
                     VTMA = (VL_RECEITA_PROPRIA/QTD_ALUNO_ATIVO),
                     VOCIO = TINGRESSOS/TVAGAS,
                     VEAD = QTD_ALUNO_EAD/QTD_ALUNO_ATIVO,
                     VPOL = TMATR_FSEDE/QTD_ALUNO_ATIVO,
                     IQCTA = ((5*QT_TEC_D+3*QT_TEC_M+2*QT_TEC_E+QT_TEC_G+0.75*QT_TEC_MD+0.5*QT_TEC_F)/
                                QT_TEC_TOTAL),
                     IQCDO = ((5*QT_DOC_D+3*QT_DOC_M+2*QT_DOC_E+1*QT_DOC_G)/QT_DOC),
                     VFINE = QTD_ALUNO_FINANC / QTD_ALUNO_ATIVO,
                     VBOLS = QTD_ALUNO_BOLSA / QTD_ALUNO_ATIVO,
                     VEVAD = QTD_ALUNO_EVADIDO / QTD_ALUNOS,
                     VRENC = VL_DESPESA_PESSOAL_ENCARGO/(VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO),
                     Porte_S = case_when(QTD_ALUNO_ATIVO<=3000 ~ "P",
                                         QTD_ALUNO_ATIVO>3000 & QTD_ALUNO_ATIVO<=7000 ~ "M",
                                         QTD_ALUNO_ATIVO>7000 & QTD_ALUNO_ATIVO<=20000 ~ "G",
                                         QTD_ALUNO_ATIVO>20000 ~ "GG"))

ds_PEQ_2018 = ds_PEQ_2018 %>% dplyr::select(1,2,37:51)
ds_PEQ_2018 = (ds_PEQ_2018[,1:17])
rm(mant_2018_agrupado)


ds_PEQ_2019 = mant_2019_agrupado %>% select_all() %>% 
              mutate(VDPEQ = ((VL_RECEITA_PROPRIA - #somente receitas com mensalidades
                              (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+VL_DESPESA_PESSOAL_ENCARGO+
                               VL_DESPESA_CUSTEIO+VL_DESPESA_PESQUISA+VL_DESPESA_OUTRA))/
                               (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+
                                VL_DESPESA_PESSOAL_ENCARGO+VL_DESPESA_CUSTEIO+
                                VL_DESPESA_PESQUISA+VL_DESPESA_OUTRA)), #variavel distancia ponto de equilíbrio
                     VRAD = QTD_ALUNO_ATIVO/QT_DOC,
                     VRAF = QTD_ALUNO_ATIVO/QT_TEC_TOTAL, #alterado para alunos/funcionarios
                     VCFPA = (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+VL_DESPESA_PESSOAL_ENCARGO)/QTD_ALUNO_ATIVO,
                     VCODA = (VL_DESPESA_CUSTEIO+VL_DESPESA_OUTRA)/QTD_ALUNO_ATIVO,
                     VTMA = (VL_RECEITA_PROPRIA/QTD_ALUNO_ATIVO),
                     VOCIO = TINGRESSOS/TVAGAS,
                     VEAD = QTD_ALUNO_EAD/QTD_ALUNO_ATIVO,
                     VPOL = TMATR_FSEDE/QTD_ALUNO_ATIVO,
                     IQCTA = ((5*QT_TEC_D+3*QT_TEC_M+2*QT_TEC_E+QT_TEC_G+0.75*QT_TEC_MD+0.5*QT_TEC_F)/
                                QT_TEC_TOTAL),
                     IQCDO = ((5*QT_DOC_D+3*QT_DOC_M+2*QT_DOC_E+1*QT_DOC_G)/QT_DOC),
                     VFINE = QTD_ALUNO_FINANC / QTD_ALUNO_ATIVO,
                     VBOLS = QTD_ALUNO_BOLSA / QTD_ALUNO_ATIVO,
                     VEVAD = QTD_ALUNO_EVADIDO / QTD_ALUNOS,
                     VRENC = VL_DESPESA_PESSOAL_ENCARGO/(VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO),
                     Porte_S = case_when(QTD_ALUNO_ATIVO<=3000 ~ "P",
                                         QTD_ALUNO_ATIVO>3000 & QTD_ALUNO_ATIVO<=7000 ~ "M",
                                         QTD_ALUNO_ATIVO>7000 & QTD_ALUNO_ATIVO<=20000 ~ "G",
                                         QTD_ALUNO_ATIVO>20000 ~ "GG"))

ds_PEQ_2019 = ds_PEQ_2019 %>% dplyr::select(1,2,37:51)
ds_PEQ_2019 = (ds_PEQ_2019[,1:17])
rm(mant_2019_agrupado)

ds_PEQ_2020 = mant_2020_agrupado %>% select_all() %>% 
              mutate(VDPEQ = ((VL_RECEITA_PROPRIA - #somente receitas com mensalidades
                              (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+VL_DESPESA_PESSOAL_ENCARGO+
                               VL_DESPESA_CUSTEIO+VL_DESPESA_PESQUISA+VL_DESPESA_OUTRA))/
                               (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+
                                VL_DESPESA_PESSOAL_ENCARGO+VL_DESPESA_CUSTEIO+
                                VL_DESPESA_PESQUISA+VL_DESPESA_OUTRA)), #variavel distancia ponto de equilíbrio
                     VRAD = QTD_ALUNO_ATIVO/QT_DOC,
                     VRAF = QTD_ALUNO_ATIVO/QT_TEC_TOTAL, #alterado para alunos/funcionarios
                     VCFPA = (VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO+VL_DESPESA_PESSOAL_ENCARGO)/QTD_ALUNO_ATIVO,
                     VCODA = (VL_DESPESA_CUSTEIO+VL_DESPESA_OUTRA)/QTD_ALUNO_ATIVO,
                     VTMA = (VL_RECEITA_PROPRIA/QTD_ALUNO_ATIVO),
                     VOCIO = TINGRESSOS/TVAGAS,
                     VEAD = QTD_ALUNO_EAD/QTD_ALUNO_ATIVO,
                     VPOL = TMATR_FSEDE/QTD_ALUNO_ATIVO,
                     IQCTA = ((5*QT_TEC_D+3*QT_TEC_M+2*QT_TEC_E+QT_TEC_G+0.75*QT_TEC_MD+0.5*QT_TEC_F)/
                                QT_TEC_TOTAL),
                     IQCDO = ((5*QT_DOC_D+3*QT_DOC_M+2*QT_DOC_E+1*QT_DOC_G)/QT_DOC),
                     VFINE = QTD_ALUNO_FINANC / QTD_ALUNO_ATIVO,
                     VBOLS = QTD_ALUNO_BOLSA / QTD_ALUNO_ATIVO,
                     VEVAD = QTD_ALUNO_EVADIDO / QTD_ALUNOS,
                     VRENC = VL_DESPESA_PESSOAL_ENCARGO/(VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO),
                     Porte_S = case_when(QTD_ALUNO_ATIVO<=3000 ~ "P",
                                         QTD_ALUNO_ATIVO>3000 & QTD_ALUNO_ATIVO<=7000 ~ "M",
                                         QTD_ALUNO_ATIVO>7000 & QTD_ALUNO_ATIVO<=20000 ~ "G",
                                         QTD_ALUNO_ATIVO>20000 ~ "GG"))

ds_PEQ_2020 = ds_PEQ_2020 %>% dplyr::select(1,2,37:51)
ds_PEQ_2020 = (ds_PEQ_2020[,1:17])
rm(mant_2020_agrupado)

m2018 = ds_PEQ_2018[,1:3]
m2019 = ds_PEQ_2019[,1:3]
m2020 = ds_PEQ_2020[,1:3]

ds = union_all(m2018, m2019)
ds = union_all(ds, m2020)

ggplot(ds, aes(x = NU_ANO_CENSO, y = VDPEQ)) + 
geom_boxplot(aes(fill = NU_ANO_CENSO, group = NU_ANO_CENSO), alpha = .2) +
geom_line(aes(group = NU_ANO_CENSO)) + 
geom_point(size = 2) + 
facet_wrap(~ NU_ANO_CENSO)


```
