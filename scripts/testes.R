#bibliotecas
library(readr)
library(dplyr)
library(gtsummary)
library(reshape2)
library(ggplot2)
library(hrbrthemes)
library(viridis)
library(factoextra)
library(corrplot)
library(corrgram)
library(tidyverse)
library(tibble)
library(stringr)
library(pastecs)
library(rpart)
library(rpart.plot)
library(iml)
library(randomForest)
library(partykit)
library(patchwork)
library(caret)
library(leaps)
library(h2o)
library(knitr)


# MONTAGEM DO DATASET
mant_2017_agrupado = readRDS("./data/mant_2017_agrupado_data.rds")
#mant_2018_agrupado = readRDS("./data/mant_2018_agrupado_data.rds")
#mant_2019_agrupado = readRDS("./data/mant_2019_agrupado_data.rds")
#mant_2020_agrupado = readRDS("./data/mant_2020_agrupado_data.rds")

#2017
m2017_alunos = mant_2017_agrupado %>% 
  mutate(Porte_S = case_when(QTD_ALUNO_ATIVO<=3000 ~ "P",
                             QTD_ALUNO_ATIVO>3000 & QTD_ALUNO_ATIVO<=7000 ~ "M",
                             QTD_ALUNO_ATIVO>7000 & QTD_ALUNO_ATIVO<=20000 ~ "G",
                             QTD_ALUNO_ATIVO>20000 ~ "GG"))

#2018#porte por semesp
# m2018_alunos = mant_2018_agrupado %>% dplyr::select(2,3,32) %>% 
#   mutate(Porte_S = case_when(QTD_ALUNO_ATIVO<=3000 ~ "P",
#                              QTD_ALUNO_ATIVO>3000 & QTD_ALUNO_ATIVO<=7000 ~ "M",
#                              QTD_ALUNO_ATIVO>7000 & QTD_ALUNO_ATIVO<=20000 ~ "G",
#                              QTD_ALUNO_ATIVO>20000 ~ "GG"))
# #2019
# m2019_alunos = mant_2019_agrupado %>% dplyr::select(2,3,32) %>%  mutate(Porte_S = case_when(QTD_ALUNO_ATIVO<=3000 ~ "P",
#                                                                                             QTD_ALUNO_ATIVO>3000 & QTD_ALUNO_ATIVO<=7000 ~ "M",
#                                                                                             QTD_ALUNO_ATIVO>7000 & QTD_ALUNO_ATIVO<=20000 ~ "G",
#                                                                                             QTD_ALUNO_ATIVO>20000 ~ "GG"))
# #2020
# m2020_alunos = mant_2020_agrupado %>% dplyr::select(2,3,32) %>%  mutate(Porte_S = case_when(QTD_ALUNO_ATIVO<=3000 ~ "P",
#                                                                                             QTD_ALUNO_ATIVO>3000 & QTD_ALUNO_ATIVO<=7000 ~ "M",
#                                                                                             QTD_ALUNO_ATIVO>7000 & QTD_ALUNO_ATIVO<=20000 ~ "G",
#                                                                                             QTD_ALUNO_ATIVO>20000 ~ "GG"))
#junção dos dados
#dataset com os outliers excluidos


#calculos
m2017_alunos = m2017_alunos %>% select_all() %>% 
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
m2017_alunos[is.na(m2017_alunos)] = 0

ds_PEQ_2017_P = m2017_alunos %>% filter(Porte_S == "P")
ds_PEQ_2017_M = m2017_alunos %>% filter(Porte_S == "M")
ds_PEQ_2017_G = m2017_alunos %>% filter(Porte_S == "G")
ds_PEQ_2017_GG = m2017_alunos %>% filter(Porte_S == "GG")


ds_PEQ_2017_P = ds_PEQ_2017_P %>% dplyr::select(2,38:51)
ds_PEQ_2017_P = (ds_PEQ_2017_P[,2:16])
ds_PEQ_2017_M = ds_PEQ_2017_M %>% dplyr::select(2,38:51)
ds_PEQ_2017_M = (ds_PEQ_2017_M[,2:16])



rm(mant_2017_agrupado)
rm(m2017_alunos)

#ANÁLISE E REMOÇÃO DE OUTLIERS
tbl_summary(ds_PEQ_2017_M) #usando gtsummary
#Boxplot antes do tratamento:
ds_boxplot_all = melt(ds_PEQ_2017_M, id.vars = 'CO_MANTENEDORA', measure.vars = c('VCFPA', 'VTMA'))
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

#Remoção de Registros inválidos - Outliers
q_vtma = quantile(ds_PEQ_2017_P$VTMA, probs = c(.02, .98), na.rm = F)
q_vcfpa = quantile(ds_PEQ_2017_P$VCFPA, probs = c(.02, .98), na.rm = F)
#dataset sem os outliers
ds_PEQ_2017_P_noOutliers = subset(ds_PEQ_2017_P, (ds_PEQ_2017_P$VTMA>=(q_vtma[1])&ds_PEQ_2017_P$VCFPA>=(q_vcfpa[1])) & 
                                  (ds_PEQ_2017_P$VTMA<=(q_vtma[2]) & ds_PEQ_2017_P$VCFPA<=(q_vcfpa[2])))

#dataset com os outliers excluidos
ds_PEQ_2017_P_Outliers = subset(ds_PEQ_2017_P, !(CO_MANTENEDORA %in% ds_PEQ_2017_P_noOutliers$CO_MANTENEDORA))
#Sumário após remoção:
  
tbl_summary(ds_PEQ_2017_P_noOutliers) #usando gtsummary
#Boxplot após tratamento:

ds_boxplot_NoOutliers = melt(ds_PEQ_2017_P_noOutliers, id.vars = 'CO_MANTENEDORA', measure.vars = c('VCFPA', 'VTMA'))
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
#Perda Total dos registros (em %)
pamostra = (dim(ds_PEQ_2017_M)[1]/dim(m2017_alunos)[1])
paste(round(100*pamostra, 2), "%", sep="")
#regressão teste
ds_RLM = ds_PEQ_2017_M
modelo_RLM = lm(VDPEQ ~ ., data = ds_RLM[,2:15])
summary(modelo_RLM)
#ANÁLISE DOS RESÍDUOS OUTLIERS**

#ANÁLISE DE COMPONENTES PRINCIPAIS - PCA
# analise PCA - Componentes Principais
# Filtrando variáveis númericas
ds_pca = ds_PEQ_2017_P[,2:15]
# Calculando o desvio padrão das variáveis
sapply(ds_pca, sd)
# PCA com a matriz de covariâncias
pca_cov = prcomp(ds_pca)
summary(pca_cov)

# PCA com a matriz de correlação (variáveis padronizadas)
pca_corr = prcomp(ds_pca, center = T, scale = T)
pca_corr$rotation
summary(pca_corr)$importance

# Gráfico das variáveis
fviz_pca_var(pca_corr,
             col.var = "contrib", # Cor por contribuições para o PC
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
             repel = TRUE,     
             legend.title = "Contribuição"
)
# Modelo de Regressão Linear Múltipla

ds_RLM = ds_PEQ_2017_P
summary(ds_RLM)

# Correlograma
corrgram(ds_RLM[,c(2:15)], 
         #upper.panel=panel.cor,
         upper.panel=panel.conf,
         cex.labels=1.5, cex=1.2)
corrplot(cor(ds_RLM[,c(2:15)]), method="circle", type="lower", order="hclust", addCoef.col = "black")

# Modelo de regressão
modelo_RLM = lm(VDPEQ ~ ., data = ds_RLM[,2:15])
summary(modelo_RLM)
tbl_regression(modelo_RLM, pvalue_fun =  ~ style_pvalue(.x , digits =  2)) %>% 
  modify_header(update =list(label  ~  "**Variáveis**" ,
                             p.value  ~  "**Valor-p**")) %>% bold_labels() %>%  #grifa a variavel
  bold_p(t = 0.05) %>%   #grifa os p valores menores que t
  modify_header(update =list(label  ~  "**Variáveis**")) 

kable(broom::tidy(modelo_RLM, conf.int = T))
kable(broom::glance(modelo_RLM, conf.int = T))
plot(modelo_RLM,1) #O ideal é que os pontos estejam distribuídos em torno de uma média 0.
lmtest::gqtest(modelo_RLM, order.by = ~., data = ds_RLM[,3:15], fraction = 7)
lmtest::bptest(modelo_RLM)
plot(modelo_RLM$residuals) #espera-se que os pontos estejam distribuídos de forma aleatória.
car::durbinWatsonTest(modelo_RLM)
car::vif(modelo_RLM)
plot(modelo_RLM, 2)  #O ideal é que os pontos estejam próximos da linha tracejada.
shapiro.test(modelo_RLM$residuals)

#modelo 2 - somente variáveis  mais significativas - PCA
modelo2_RLM = lm(VDPEQ ~ VRAF+VCFPA+VCTTA+VTMA+VEAD+VPOL, data = ds_RLM[,2:15])
summary(modelo2_RLM)
anova(modelo_RLM)

tbl_regression(modelo2_RLM, pvalue_fun =  ~ style_pvalue(.x , digits =  2)) %>% 
  modify_header(update =list(label  ~  "**Variáveis**" ,
                             p.value  ~  "**Valor-p**")) %>% bold_labels() %>%  #grifa a variavel
  bold_p(t = 0.05) %>%   #grifa os p valores menores que t
  modify_header(update =list(label  ~  "**Variáveis**")) 

kable(broom::tidy(modelo2_RLM, conf.int = T))
kable(broom::glance(modelo2_RLM, conf.int = T))
plot(modelo2_RLM,1) #O ideal é que os pontos estejam distribuídos em torno de uma média 0.
lmtest::gqtest(modelo2_RLM, order.by = ~., data = ds_RLM[,3:12], fraction = 7)
lmtest::bptest(modelo2_RLM)
plot(modelo2_RLM$residuals) #espera-se que os pontos estejam distribuídos de forma aleatória.
car::durbinWatsonTest(modelo2_RLM)
car::vif(modelo2_RLM)
plot(modelo2_RLM, 2)  #O ideal é que os pontos estejam próximos da linha tracejada.
shapiro.test(modelo2_RLM$residuals)
faraway::vif(modelo2_RLM)
anova(modelo2_RLM)
#algoritmos de seleção de variáveis
ts2 = ds_PEQ_2017_noOutliers[,-c(1)]
modelo = lm(data = ts2, VDPEQ ~ .)
summary(modelo)
stats::step(modelo, direction = "both", trace = F)
#modelo 2 recomendado
par(mfrow = c(2,2))
plot(modelo2_RLM, which = c(1:4), pch = 20)

# analise XAI
# Feature Importance

#carrega arquivo
ds_xai = ds_PEQ_2017_noOutliers[2:15]
head(ds_xai)
#criamos modelo randomForest
modelo_rf = randomForest(VDPEQ ~ ., data = ds_xai, ntree = 500, prox = T)
summary(modelo_rf)
table(predict(modelo_rf), ds_xai$VDPEQ)
#previsor, modelo, dados, e previsor
previsor = Predictor$new(modelo,  ds_xai[,-1]   , y = ds_xai$VDPEQ  )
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
