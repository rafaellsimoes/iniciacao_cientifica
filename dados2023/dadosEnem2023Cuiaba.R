setwd("/home/rafaelsimoes/Documentos/topicos_especiais")
getwd()
library(dplyr)
library(readr)
library(ggplot2)
library(tidyverse)    
library(caret)        
library(randomForest) 
library(tidyverse)  
library(rpart)      
library(rpart.plot) 
source("funcoes.R")

dados2023 <- readr::read_delim(
    file = "/home/rafaelsimoes/Documentos/topicos_especiais/dados_enem/RESULTADOS_2023_MT.csv",
    delim = ";",
    locale    = readr::locale(encoding = "Latin1", decimal_mark = ",")
)
colnames(dados2023)

dados2023 <- dados2023 |>
  dplyr::mutate(
    cod_6 = as.numeric(substr(as.character(CO_MUNICIPIO_ESC), 1, 6)),
    mesorregiao = dplyr::case_when(
      cod_6 %in% c(510050, 510130, 510600, 510885, 510726, 510010,
                   510490, 510770, 510300, 510340, 510610, 510780,
                   510840, 510160, 510250, 510343, 510650) ~ "Centro-Sul",
      cod_6 %in% c(510140, 510190, 510285, 510325, 510337, 510515,
                   510517, 510757, 510025, 510080, 510279, 510615,
                   510895, 510629, 510320, 510410, 510560, 510621,
                   510880, 510626, 510642, 510805, 510263, 510268,
                   510330, 510350, 510787, 510510, 510890, 510627,
                   510680, 510730, 510794, 510452, 510454, 510525,
                   510590, 510622, 510624, 510776, 510792, 510800,
                   510305, 510370, 510455, 510558, 510619, 510724,
                   510790, 510830, 510850, 510385, 510620, 510630,
                   510645) ~ "Norte",
      cod_6 %in% c(510267, 510704, 510120, 510390, 510420, 510665,
                   510670, 510700, 510719, 510810, 510820, 510360,
                   510460, 510480, 510520, 510637, 510760, 510729,
                   510740, 510030, 510040, 510060) ~ "Sudeste",
      cod_6 %in% c(510336, 510618, 510675, 510835, 510550, 510170,
                   510345, 510623, 510685, 510795, 510125, 510380,
                   510395, 510450, 510500, 510523, 510562, 510682,
                   510715, 510720, 510775, 510710) ~ "Sudoeste",
      cod_6 %in% c(510035, 510185, 510269, 510335, 510530, 510631,
                   510677, 510718, 510774, 510777, 510785, 510735,
                   510788, 510860, 510020, 510260, 510270, 510617,
                   510625, 510628, 510706, 510779, 510100, 510180,
                   510310) ~ "Nordeste",
      TRUE ~ NA_character_
    )
  )
unique(dados2023$mesorregiao)
colnames(dados2023)
dados <- dados2023 |>
    dplyr::filter(
        TP_PRESENCA_CN == 1
    ) |>
    dplyr::filter(
        TP_PRESENCA_CH == 1
    ) |> 
    dplyr::filter(
        TP_PRESENCA_LC == 1
    ) |>
    dplyr::filter(
        TP_PRESENCA_MT == 1
    )

sd(dados2023$NU_NOTA_MT,na.rm = TRUE)
colnames(dados2023)
str(dados2023)
dados2023_cuiaba <- dados2023 |>
  dplyr::filter( CO_MUNICIPIO_ESC == 5103403   
  )
dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    ESCOLARIDADE_PAI_ID = case_when(
      Q001 == "A" ~ 1,
      Q001 == "B" ~ 1,
      Q001 == "C" ~ 1,
      Q001 == "D" ~ 2,
      Q001 == "E" ~ 3,
      Q001 == "F" ~ 4,
      Q001 == "G" ~ 4,
      Q001 == "H" ~ 0
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    ESCOLARIDADE_PAI = case_when(
      ESCOLARIDADE_PAI_ID == 1 ~ "Ensino Fundamental Incompleto",
      ESCOLARIDADE_PAI_ID == 2 ~ "Ensino Fundamental Completo",
      ESCOLARIDADE_PAI_ID == 3 ~ "Ensino Medio",
      ESCOLARIDADE_PAI_ID == 4 ~ "Ensino Superior",
      ESCOLARIDADE_PAI_ID == 0 ~ "Indefinido"
    )
  )


dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    ESCOLARIDADE_MAE_ID = case_when(
      Q002 == "A" ~ 1,
      Q002 == "B" ~ 1,
      Q002 == "C" ~ 1,
      Q002 == "D" ~ 2,
      Q002 == "E" ~ 3,
      Q002 == "F" ~ 4,
      Q002 == "G" ~ 4,
      Q002 == "H" ~ 0 
    )
  )
dados2023_cuiaba 
dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    FAIXA_ETARIA_ID = case_when(
      TP_FAIXA_ETARIA %in% c(1, 2, 3, 4) ~ 1,
      TP_FAIXA_ETARIA %in% c(5, 6, 7) ~ 2,
      TP_FAIXA_ETARIA %in% c(8, 9, 10) ~ 3,
      TRUE ~ TP_FAIXA_ETARIA
    ),
    FAIXA_ETARIA = case_when(
      FAIXA_ETARIA_ID == 1 ~ "Menor de 17 a 19 anos",
      FAIXA_ETARIA_ID == 2 ~ "20 a 22 anos",
      FAIXA_ETARIA_ID == 3 ~ "23 a 25 anos",
      FAIXA_ETARIA_ID == 11 ~ "Entre 26 e 30 anos",
      FAIXA_ETARIA_ID == 12 ~ "Entre 31 e 35 anos",
      FAIXA_ETARIA_ID == 13 ~ "Entre 36 e 40 anos",
      FAIXA_ETARIA_ID == 14 ~ "Entre 41 e 45 anos",
      FAIXA_ETARIA_ID == 15 ~ "Entre 46 e 50 anos",
      FAIXA_ETARIA_ID == 16 ~ "Entre 51 e 55 anos",
      FAIXA_ETARIA_ID == 17 ~ "Entre 56 e 60 anos",
      FAIXA_ETARIA_ID == 18 ~ "Entre 61 e 65 anos",
      FAIXA_ETARIA_ID == 19 ~ "Entre 66 e 70 anos",
      FAIXA_ETARIA_ID == 20 ~ "Maior de 70 anos",
      TRUE ~ NA_character_
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>  
  dplyr::mutate(
    ESCOLARIDADE_MAE = case_when(
      ESCOLARIDADE_MAE_ID == 1 ~ "Ensino Fundamental Incompleto",
      ESCOLARIDADE_MAE_ID == 2 ~ "Ensino Fundamental Completo",
      ESCOLARIDADE_MAE_ID == 3 ~ "Ensino Medio",
      ESCOLARIDADE_MAE_ID == 4 ~ "Ensino Superior",
      ESCOLARIDADE_MAE_ID == 0 ~ "Indefinido"
    )
  )
colnames(dados2023_cuiaba)
dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    SM = case_when(
      Q006 == "A" ~ 0,
      Q006 == "B" ~ 1,
      Q006 == "C" ~ 2,
      Q006 == "D" ~ 2,
      Q006 == "E" ~ 3,
      Q006 == "F" ~ 3,
      Q006 == "G" ~ 4,
      Q006 == "H" ~ 5,
      Q006 == "I" ~ 6,
      Q006 == "J" ~ 7,
      Q006 == "K" ~ 8,
      Q006 == "L" ~ 9,
      Q006 == "M" ~ 10,
      Q006 == "N" ~ 12,
      Q006 == "O" ~ 15,
      Q006 == "P" ~ 20,
      Q006 == "Q" ~ 21,
      TRUE ~ NA_real_
    ),
    SALARIO_MINIMO = case_when(
      SM == 0  ~ "Sem renda",
      SM == 1  ~ "Até 1 SM",
      SM == 2  ~ "De 1 a 2 SM",
      SM == 3  ~ "De 2 a 3 SM",
      SM == 4  ~ "De 3 a 4 SM",
      SM == 5  ~ "De 4 a 5 SM",
      SM == 6  ~ "De 5 a 6 SM",
      SM == 7  ~ "De 6 a 7 SM",
      SM == 8  ~ "De 7 a 8 SM",
      SM == 9  ~ "De 8 a 9 SM",
      SM == 10 ~ "De 9 a 10 SM",
      SM == 12 ~ "De 10 a 12 SM",
      SM == 15 ~ "De 12 a 15 SM",
      SM == 20 ~ "De 15 a 20 SM",
      SM == 21 ~ "Acima de 20 SM",
      TRUE ~ NA_character_
    )
  )
dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    EM = case_when(
      Q007 == "A" ~ 0,
      Q007 == "B" ~ 1,
      Q007 == "C" ~ 1,
      Q007 == "D" ~ 1
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    TRAB_DOMESTICO = case_when(
      EM == 0 ~ "Não Tem",
      EM == 1 ~ "Tem"
    )
  )
dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    BMR = case_when(
      Q008 == "A" ~ 0,
      Q008 == "B" ~ 1,
      Q008 == "C" ~ 1,
      Q008 == "D" ~ 1,
      Q008 == "E" ~ 1
    ) 
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    BANHEIRO_RESIDENCIA = case_when(
      BMR == 0 ~ "Não tem Banheiro",
      BMR == 1 ~ "Tem Banheiro"
    )
  )
dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    ROOM = case_when(
      Q009 == "A" ~ 0,
      Q009 == "B" ~ 1,
      Q009 == "C" ~ 1,
      Q009 == "D" ~ 1,
      Q009 == "E" ~ 1
    )
  )
dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    QUARTOS = case_when(
    ROOM == 0 ~ "Não tem",
    ROOM == 1 ~ "Tem")
  )
dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    CARROS_ID = case_when(
      Q010 == "A" ~ 0,
      Q010 == "B" ~ 1,
      Q010 == "C" ~ 1,
      Q010 == "D" ~ 1,
      Q010 == "E" ~ 1
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    CARROS = case_when(
      CARROS_ID == 0 ~ "Não possui",
      CARROS_ID == 1 ~ "Possui"
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    MOTOCICLETA_ID = case_when(
      Q011 == "A" ~ 0,
      Q011 == "B" ~ 1,
      Q011 == "C" ~ 1,
      Q011 == "D" ~ 1,
      Q011 == "E" ~ 1
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    MOTOCICLETA = case_when(
      MOTOCICLETA_ID == 0 ~"Não possui",
      MOTOCICLETA_ID == 1 ~"Possui"
    )
  )


dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    GELADEIRA_ID = dplyr::case_when(
      Q012 %in% c("B", "C", "D", "E") | Q013 %in% c("B", "C", "D", "E") ~ 1,
      Q012 == "A" & Q013 == "A" ~ 0
    ),
    GELADEIRA = factor(
      GELADEIRA_ID,
      levels = c(0, 1),
      labels = c("Não", "Sim")
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    MAQUINA_LAVAR_ID = if_else(Q013 == "A", 0, 1)
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    MAQUINA_LAVAR = case_when(
      MAQUINA_LAVAR_ID == 1 ~ "Possui",
      MAQUINA_LAVAR_ID == 0 ~ "Não possui"
    )
  )

dados2023_cuiaba
colnames(dados2023_cuiaba)

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    SECADORA_ID = if_else(
      Q015 == "A",0,1
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    SECADORA = case_when(
      SECADORA_ID == 1 ~"Possui",
      SECADORA_ID == 0 ~ "Não Possui"
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    MAQUINA_LAVAR_ID = ifelse(
      Q014 == "A",0,1
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    MAQUINA_LAVAR = case_when(
      MAQUINA_LAVAR_ID == 0 ~ "Não possui",
      MAQUINA_LAVAR_ID == 1 ~ "Possui"
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    MICROONDAS_ID = ifelse(
      Q016 == "A",0,1
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    MICROODAS = case_when(
      MICROONDAS_ID == 0 ~ "Não possui",
      MICROONDAS_ID == 1 ~ "Possui"
    )
  )


dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    LAVARLOUCA_ID = ifelse(
      Q017 == "A",0,1
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    LAVARLOUCA = case_when(
      LAVARLOUCA_ID ==  0 ~ "Não Possui",
      LAVARLOUCA_ID ==  1 ~ "Possui" 
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    ASPIRADOR_ID = if_else(
      Q018 == "A",0,1
    )
  )
dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    ASPIRADOR = case_when(
      ASPIRADOR_ID == 1 ~"Possui",
      ASPIRADOR_ID == 0 ~"Não Possui"
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    TVCORES_ID = if_else(
      Q019 == "A",0,1
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    TVCORES = case_when(
      TVCORES_ID == 1 ~"Possui",
      TVCORES_ID == 0 ~"Não Possui"
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
   DVD_ID = if_else(
    Q020 == "A",0,1
   ) 
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    DVD = case_when(
      DVD_ID == 1 ~"Possui",
      DVD_ID == 0 ~"Não Possui"
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    TVASSINATURA_ID = if_else(
      Q021 == "A",0,1
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    TVASSINATURA = case_when(
      TVASSINATURA_ID == 0 ~"Não Possui",
      TVASSINATURA_ID == 1 ~"Possui"
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    CELULAR_ID = if_else(
      Q022 == "A",0,1
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    CELULAR = case_when(
      CELULAR_ID == 0 ~ "Não Possui",
      CELULAR_ID == 1 ~ "Possui"   
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    TEELEFONE_ID = if_else(
      Q023 == "A",0,1
    )
  )


dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    TELEFONE = case_when(
      TEELEFONE_ID == 0 ~"Não Possui",
      TEELEFONE_ID == 1 ~"Possui"
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    COMPUTADOR_ID = if_else(
      Q024 == "A",0,1
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    COMPUTADOR = case_when(
      COMPUTADOR_ID == 0 ~ "Não Possui",
      COMPUTADOR_ID == 1 ~ "Possui"
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    INTERNET_ID = if_else(
      Q025 == "A",0,1
    )
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    INTERNET = case_when(
      INTERNET_ID == 0 ~ "Não Possui",
      INTERNET_ID == 1 ~ "Possui"
    )
  )

colnames(dados2023_cuiaba)
str(dados2023_cuiaba$TP_ESCOLA)
unique(dados2023_cuiaba$TP_ESCOLA)

dados2023_cuiaba
unique(dados2023_cuiaba$TP_DEPENDENCIA_ADM_ESC)
dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    REDE_ID = if_else(TP_DEPENDENCIA_ADM_ESC == 4, 1 , 0)
  )

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    REDE = case_when(
      REDE_ID == 1 ~ "PRIVADA",
      REDE_ID == 0 ~"PUBLICA"
    )
  )
colnames(dados2023_cuiaba)
ggplot(dados2023_cuiaba, aes(x = reorder(SALARIO_MINIMO, SM), y = NU_NOTA_MT, color = REDE)) + 
  geom_boxplot() + 
  stat_summary(
    aes(group = REDE),
    fun = median,
    geom = "point",
    shape = 18,
    size = 3,
    color = "black",
    position = position_dodge(width = 0.75)
  ) +
  scale_y_continuous(
    breaks = seq(0, 1000, 50),
    minor_breaks = seq(0, 1000, 25)
  ) +
  labs(
    x = "Renda familiar",
    y = "Notas de Matematica",
    color = "Rede de Ensino",
    caption = "Losango preto: mediana (Q2)"
  ) + 
  theme_minimal() + 
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.major = element_line(color = "grey75"),
    panel.grid.minor = element_line(color = "grey88")
  )


ggplot(dados2023_cuiaba, aes(x = reorder(FAIXA_ETARIA,FAIXA_ETARIA_ID), y = NU_NOTA_MT, color = REDE)) + 
  geom_boxplot() + 
  stat_summary(
    aes(group = REDE),
    fun = median,
    geom = "point",
    shape = 18,
    size = 3,
    color = "black",
    position = position_dodge(width = 0.75)
  ) +
  scale_y_continuous(
    breaks = seq(0, 1000, 50),
    minor_breaks = seq(0, 1000, 25)
  ) +
  labs(
    x = "Faixa Etária",
    y = "Notas de Matematica",
    color = "Rede de Ensino",
    caption = "Losango preto: mediana (Q2)"
  ) + 
  theme_minimal() + 
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.major = element_line(color = "grey75"),
    panel.grid.minor = element_line(color = "grey88")
  )

colnames(dados2023_cuiaba)

unique(dados2023_cuiaba$TP_COR_RACA)

dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    COR_RACA_ID = dplyr::case_when(
      TP_COR_RACA == 1         ~ 1,
      TP_COR_RACA %in% c(2, 3) ~ 2,
      TP_COR_RACA == 4         ~ 3,
      TP_COR_RACA == 5         ~ 4,
      TP_COR_RACA %in% c(0, 9) ~ 5
    ),
    COR_RACA = factor(
      COR_RACA_ID,
      levels = 1:5,
      labels = c("Branca", "Negra", "Amarela", "Indígena", "Sem informação")
    )
  )

dados2023_cuiaba |>
  dplyr::count(TP_COR_RACA, COR_RACA_ID, COR_RACA)

ggplot(dados2023_cuiaba, aes(x = reorder(COR_RACA,COR_RACA_ID), y = NU_NOTA_MT, color = REDE)) + 
  geom_boxplot() + 
  stat_summary(
    aes(group = REDE),
    fun = median,
    geom = "point",
    shape = 18,
    size = 3,
    color = "black",
    position = position_dodge(width = 0.75)
  ) +
  scale_y_continuous(
    breaks = seq(0, 1000, 50),
    minor_breaks = seq(0, 1000, 25)
  ) +
  labs(
    x = "Cor/Raca",
    y = "Notas de Matematica",
    color = "Rede de Ensino",
    caption = "Losango preto: mediana (Q2)"
  ) + 
  theme_minimal() + 
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.major = element_line(color = "grey75"),
    panel.grid.minor = element_line(color = "grey88")
  )


dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    PROEF_MT_ID = if_else(
      NU_NOTA_MT <= 550,0,1
    )
  )


dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::mutate(
    PROEF_MT = case_when(
      PROEF_MT_ID == 0 ~ "Proeficiencia Baixa",
      PROEF_MT_ID == 1 ~ "Proeficiencia Adequada"
    )
  )


dados2023_cuiaba <- dados2023_cuiaba |>
  dplyr::filter(!is.na(NU_NOTA_MT))

colnames(dados2023_cuiaba)
colnames(dados2023_cuiaba)
dados2023_cuiaba_tree <- dados2023_cuiaba |>
  dplyr::select(
    ESCOLARIDADE_MAE_ID,
    ESCOLARIDADE_PAI_ID,
    FAIXA_ETARIA_ID,
    SM,
    EM,
    BMR,
    ROOM,
    CARROS_ID,
    MOTOCICLETA_ID,
    GELADEIRA_ID,
    MAQUINA_LAVAR_ID,
    SECADORA_ID,
    MICROONDAS_ID,
    LAVARLOUCA_ID,
    ASPIRADOR_ID,
    TVCORES_ID,
    DVD_ID,
    TVASSINATURA_ID,
    CELULAR_ID,
    TEELEFONE_ID,
    COMPUTADOR_ID,
    INTERNET_ID,
    PROEF_MT_ID
  )
dados2023_cuiaba_tree <- dados2023_cuiaba_tree |>
  dplyr::rename(
    Y = PROEF_MT_ID
  )
dados2023_cuiaba_tree

dados2023_cuiaba_tree <- dados2023_cuiaba_tree |>
  dplyr::mutate(
    Y = factor(Y,
               levels = c(0, 1),
               labels = c("baixa", "adequada"))
  )
colnames(dados2023_cuiaba_tree)
quantile(dados2023_cuiaba$NU_NOTA_MT)
set.seed(12345)
indice <- createDataPartition(dados2023_cuiaba_tree$Y, p = 0.70,list = FALSE) 
datTrain <- dados2023_cuiaba_tree[indice, ]
datTest  <- dados2023_cuiaba_tree[-indice, ]
datTrain=as.data.frame(datTrain)


x <- datTrain %>%
  select(-Y) %>%
  as.data.frame()

y <- datTrain$Y

set.seed(12345)

FAFit <- caret::train(
  x = x,
  y = y,
  method = "rf",
  ntree = 100,
  importance = TRUE,
  proximity = TRUE
)


FAFit
FAFit$finalModel
m1 <- FAFit$finalModel
plotRF(m1, 10)
plotRF(m1, 15)
plotRF(m1, 100)
tail(
  FAFit$finalModel$err.rate,
  1
)

tail(
  FAFit$finalModel$err.rate,
  1
)

plot(FAFit$finalModel)


varImp(FAFit)

varImpPlot(FAFit$finalModel)


proximidade <- FAFit$finalModel$proximity
rownames(proximidade) <- paste0("Obs", 1:nrow(proximidade))
colnames(proximidade) <- paste0("Obs", 1:ncol(proximidade))

dim(proximidade)


proximidade[1:5, 1:5]


pred <- predict(
  FAFit,
  newdata = datTrain
)

avaliar_modelo(pred, datTrain$Y, positivo ="bom")

MCC(pred, datTrain$Y, positivo ="bom")


pred1 <- predict(
  FAFit,
  newdata = datTest
)

levels(datTest$Y)
levels(pred1)

avaliar_modelo(pred1, datTest$Y, positivo = "adequada")

MCC(pred1, datTest$Y, positivo = "adequada")
