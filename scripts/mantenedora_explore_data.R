#**************************************************************
#***************  PROJETO RENTABILIDADE NA PANDEMIA   *********
#**********          DISSERTAÇÃO DE MESTRADO          *********
#*********    MARCIO FREIRE      06/09/2021           *********
#********** CARGA E TRATAMENTO DOS DADOS BRUTOS       *********
#********   MICRODADOS CENSO SUPERIOR 2019 E 2020     *********
#**************************************************************
#* ANALISE DOS DADOS EXTRAIDOS
#************************************************************** 
#*
# install.packages("esquisse", dependencies = 'T')
library(readr)
library(dplyr)
library(tidyverse)
library(tibble)
library(lubridate)
library(esquisse)
library(ggplot2)
library(clipr)

m2017 = readRDS("./data/mant_2017_agrupado_data.rds")
m2018 = readRDS("./data/mant_2018_agrupado_data.rds")
m2019 = readRDS("./data/mant_2019_agrupado_data.rds")

VLR_2017 = m2017 %>% select(2,4,16,17)
VLR_2017 = VLR_2017 %>% select(everything()) %>% rename (VL_RP_2017 = VL_RECEITA_PROPRIA) %>% 
  mutate (TOTAL_ALUNOS_2017 = QTD_ALUNO_PRESENCIAL+QTD_ALUNO_EAD) %>% select(-c(3,4))

VLR_2018 = m2018 %>% select(2,4,16,17)
VLR_2018 = VLR_2018 %>% select(everything()) %>% rename (VL_RP_2018 = VL_RECEITA_PROPRIA) %>% 
            mutate (TOTAL_ALUNOS_2018 = QTD_ALUNO_PRESENCIAL+QTD_ALUNO_EAD) %>% select(-c(3,4))

VLR_2019 = m2019 %>% select(2,4,16,17)
VLR_2019 = VLR_2019 %>% select(everything()) %>% rename (VL_RP_2019 = VL_RECEITA_PROPRIA) %>% 
  mutate (TOTAL_ALUNOS_2019 = QTD_ALUNO_PRESENCIAL+QTD_ALUNO_EAD) %>% select(-c(3,4))
ANALISE_VR = left_join(VLR_2017, VLR_2018)
ANALISE_VR = left_join(ANALISE_VR, VLR_2019)
ANALISE_VR = na.omit(ANALISE_VR)

ANALISE_VR = ANALISE_VR %>% mutate(Var_RP = VL_RP_2019-VL_RP_2018, 
                                   Var_ALUNOS = TOTAL_ALUNOS_2019 - TOTAL_ALUNOS_2018)

ANALISE_VR = ANALISE_VR %>% mutate (Class = case_when(TOTAL_ALUNOS_2019<=3000 ~ "P",
                                                      TOTAL_ALUNOS_2019>3000 & TOTAL_ALUNOS_2019<=7000 ~ "M",
                                                      TOTAL_ALUNOS_2019>7000 & TOTAL_ALUNOS_2019<=20000 ~ "G",
                                                      TOTAL_ALUNOS_2019>20000 ~ "GG"))
write_clip(ANALISE_VR)
write.csv2(ANALISE_VR, file = "aaa.csv")
#modos esquisser browser
esquisser()
# esquisser(viewer = "dialog")
# esquisser(viewer = "browser")
# esquisser(viewer = "pane")

#Instituições por Porte

library(ggplot2)

ggplot(ANALISE_VR) +
 aes(x = Class) +
 geom_bar(position = "dodge", fill = "#112446") +
 labs(x = "Estrato", 
 y = "Quantidade de Mantenedoras", title = "Instituições por Porte") +
 coord_flip() +
 geom_text(stat='count', aes(label=..count..), vjust=-1, colour = "black") +
 theme_minimal()

#matriculas por Porte

library(ggplot2)
library(viridis)
#install.packages("hrbrthemes")
library(hrbrthemes)

ggplot(ANALISE_VR) +
  aes(x = Class, weight = TOTAL_ALUNOS_2019) +
  geom_bar(position = "dodge", fill = "#112446") +
  labs(x = "Matrículas", y = "Porte", title = "Matrículas por Porte") +
  coord_flip() +
  #scale_y_continuous(labels = scales::unit_format(unit = "M", scale = 1e-6))+
  theme_minimal()


#boxplot variação de alunos

AN2 = ANALISE_VR %>%  filter(Class == 'P')

teste %>%
  ggplot( aes(x=Class, y=aaa)) +
  geom_boxplot() +
   #geom_jitter(color="black", size=0.4, alpha=0.9) +
  #theme_ipsum() +
  theme(
    legend.position="none",
    plot.title = element_text(size=11)) +
  ggtitle("Variação de Rentabilidade por Porte") +
  xlab("")

# install.packages("aplpack")
# library(aplpack)
# attach(AN2)
# bagplot(CO_MANTENEDORA,Var_RP, xlab="Porte", ylab="Variação de Receita",
#         main="Variação de Receita")

summary(ANALISE_VR$Var_RP)

# library(lattice)
# attach(AN2)
# bwplot(Class ~ Var_RP,
#        ylab="Cylinders", xlab="Miles per Gallon",
#        main="Mileage by Cylinders and Gears",
#        layout=(c(1,3)))


       