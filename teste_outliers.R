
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
         VEVAD = QTD_ALUNO_EVADIDO / QTD_ALUNOS,
         VRENC = VL_DESPESA_PESSOAL_ENCARGO/(VL_DESPESA_PESSOAL_DOCENTE+VL_DESPESA_PESSOAL_TECNICO))
#dataset somente com as variáveis a serem utilizadas
ds_PEQ_2020 = ds_PEQ_2020 %>% dplyr::select(2,37:51)
ds_PEQ_2020 = (ds_PEQ_2020[,2:17])
rm(mant_2020_agrupado)
# remoção de dados vazios ou não calculaveis
dim (ds_PEQ_2020)
ds_PEQ_2020 = na.omit(ds_PEQ_2020)
dim (ds_PEQ_2020)
ds_PEQ_2020 = ds_PEQ_2020[!is.infinite(rowSums(ds_PEQ_2020)),]
dim(ds_PEQ_2020)

#calculando Mahalanobis com as variáveis preditoras
df2 = ds_PEQ_2020[, -c(1,2)]
m_dist = mahalanobis(df2, colMeans(df2), cov(df2))

ds_PEQ_2020$MD = round(m_dist, 1)
ds_PEQ_2020$p_value = pchisq(ds_PEQ_2020$MD, df = 14, lower.tail = F)
ds_PEQ_2020$outlier = "No"
ds_PEQ_2020$outlier[ds_PEQ_2020$p_value <0.001] = "Yes"    #seta outlier
table(ds_PEQ_2020$outlier)


no_outliers = ds_PEQ_2020 %>%  filter(outlier == "No")
perda = 1-(dim(no_outliers)[1]/dim(ds_PEQ_2020)[1])
paste(round(100*perda, 2), "%", sep="")

ds_RLM = no_outliers
summary(ds_RLM)
modelo_RLM = lm(VDPEQ ~ ., data = ds_RLM[,2:16])
summary(modelo_RLM)