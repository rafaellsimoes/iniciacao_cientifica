getwd()
list.files()
library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)

dados2023 <- readr::read_delim(
    file = "/home/rafaeloliveira/Documentos/Mineração de dados/iniciacao_cientifica/dados2023/RESULTADOS_2023_MT.csv",
    delim = ";",
    locale    = readr::locale(encoding = "Latin1", decimal_mark = ",")
)


dados2023 <- dados2023 |>
    dplyr::filter(
        TP_PRESENCA_CH == 1
    ) |>
    dplyr::filter(
        TP_PRESENCA_CN == 1
    ) |>
    dplyr::filter(
        TP_PRESENCA_LC == 1
    ) |>
    dplyr::filter(
        TP_PRESENCA_MT == 1
    )

dados2023 <- dados2023 |>
    dplyr::filter(
        CO_MUNICIPIO_ESC == 5103403
    )

dados2023


dados2023 <- dados2023 |>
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

dados2023 <- dados2023 |>
  dplyr::mutate(
    ESCOLARIDADE_PAI = case_when(
      ESCOLARIDADE_PAI_ID == 1 ~ "Ensino Fundamental Incompleto",
      ESCOLARIDADE_PAI_ID == 2 ~ "Ensino Fundamental Completo",
      ESCOLARIDADE_PAI_ID == 3 ~ "Ensino Medio",
      ESCOLARIDADE_PAI_ID == 4 ~ "Ensino Superior",
      ESCOLARIDADE_PAI_ID == 0 ~ "Indefinido"
    )
  )

dados2023 <- dados2023 |>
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
dados2023 
dados2023 <- dados2023 |>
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

dados2023 <- dados2023 |>  
  dplyr::mutate(
    ESCOLARIDADE_MAE = case_when(
      ESCOLARIDADE_MAE_ID == 1 ~ "Ensino Fundamental Incompleto",
      ESCOLARIDADE_MAE_ID == 2 ~ "Ensino Fundamental Completo",
      ESCOLARIDADE_MAE_ID == 3 ~ "Ensino Medio",
      ESCOLARIDADE_MAE_ID == 4 ~ "Ensino Superior",
      ESCOLARIDADE_MAE_ID == 0 ~ "Indefinido"
    )
  )
colnames(dados2023)
dados2023 <- dados2023 |>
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
dados2023 <- dados2023 |>
  dplyr::mutate(
    EM = case_when(
      Q007 == "A" ~ 0,
      Q007 == "B" ~ 1,
      Q007 == "C" ~ 1,
      Q007 == "D" ~ 1
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    TRAB_DOMESTICO = case_when(
      EM == 0 ~ "Não Tem",
      EM == 1 ~ "Tem"
    )
  )
dados2023 <- dados2023 |>
  dplyr::mutate(
    BMR = case_when(
      Q008 == "A" ~ 0,
      Q008 == "B" ~ 1,
      Q008 == "C" ~ 1,
      Q008 == "D" ~ 1,
      Q008 == "E" ~ 1
    ) 
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    BANHEIRO_RESIDENCIA = case_when(
      BMR == 0 ~ "Não tem Banheiro",
      BMR == 1 ~ "Tem Banheiro"
    )
  )
dados2023 <- dados2023 |>
  dplyr::mutate(
    ROOM = case_when(
      Q009 == "A" ~ 0,
      Q009 == "B" ~ 1,
      Q009 == "C" ~ 1,
      Q009 == "D" ~ 1,
      Q009 == "E" ~ 1
    )
  )
dados2023 <- dados2023 |>
  dplyr::mutate(
    QUARTOS = case_when(
    ROOM == 0 ~ "Não tem",
    ROOM == 1 ~ "Tem")
  )
dados2023 <- dados2023 |>
  dplyr::mutate(
    CARROS_ID = case_when(
      Q010 == "A" ~ 0,
      Q010 == "B" ~ 1,
      Q010 == "C" ~ 1,
      Q010 == "D" ~ 1,
      Q010 == "E" ~ 1
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    CARROS = case_when(
      CARROS_ID == 0 ~ "Não possui",
      CARROS_ID == 1 ~ "Possui"
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    MOTOCICLETA_ID = case_when(
      Q011 == "A" ~ 0,
      Q011 == "B" ~ 1,
      Q011 == "C" ~ 1,
      Q011 == "D" ~ 1,
      Q011 == "E" ~ 1
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    MOTOCICLETA = case_when(
      MOTOCICLETA_ID == 0 ~"Não possui",
      MOTOCICLETA_ID == 1 ~"Possui"
    )
  )

dados2023 <- dados2023 |>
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

dados2023 <- dados2023 |>
  dplyr::mutate(
    MAQUINA_LAVAR_ID = if_else(Q013 == "A", 0, 1)
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    MAQUINA_LAVAR = case_when(
      MAQUINA_LAVAR_ID == 1 ~ "Possui",
      MAQUINA_LAVAR_ID == 0 ~ "Não possui"
    )
  )

dados2023
colnames(dados2023)

dados2023 <- dados2023 |>
  dplyr::mutate(
    SECADORA_ID = if_else(
      Q015 == "A",0,1
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    SECADORA = case_when(
      SECADORA_ID == 1 ~"Possui",
      SECADORA_ID == 0 ~ "Não Possui"
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    MAQUINA_LAVAR_ID = ifelse(
      Q014 == "A",0,1
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    MAQUINA_LAVAR = case_when(
      MAQUINA_LAVAR_ID == 0 ~ "Não possui",
      MAQUINA_LAVAR_ID == 1 ~ "Possui"
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    MICROONDAS_ID = ifelse(
      Q016 == "A",0,1
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    MICROODAS = case_when(
      MICROONDAS_ID == 0 ~ "Não possui",
      MICROONDAS_ID == 1 ~ "Possui"
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    LAVARLOUCA_ID = ifelse(
      Q017 == "A",0,1
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    LAVARLOUCA = case_when(
      LAVARLOUCA_ID ==  0 ~ "Não Possui",
      LAVARLOUCA_ID ==  1 ~ "Possui" 
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    ASPIRADOR_ID = if_else(
      Q018 == "A",0,1
    )
  )
dados2023 <- dados2023 |>
  dplyr::mutate(
    ASPIRADOR = case_when(
      ASPIRADOR_ID == 1 ~"Possui",
      ASPIRADOR_ID == 0 ~"Não Possui"
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    TVCORES_ID = if_else(
      Q019 == "A",0,1
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    TVCORES = case_when(
      TVCORES_ID == 1 ~"Possui",
      TVCORES_ID == 0 ~"Não Possui"
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
   DVD_ID = if_else(
    Q020 == "A",0,1
   ) 
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    DVD = case_when(
      DVD_ID == 1 ~"Possui",
      DVD_ID == 0 ~"Não Possui"
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    TVASSINATURA_ID = if_else(
      Q021 == "A",0,1
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    TVASSINATURA = case_when(
      TVASSINATURA_ID == 0 ~"Não Possui",
      TVASSINATURA_ID == 1 ~"Possui"
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    CELULAR_ID = if_else(
      Q022 == "A",0,1
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    CELULAR = case_when(
      CELULAR_ID == 0 ~ "Não Possui",
      CELULAR_ID == 1 ~ "Possui"   
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    TEELEFONE_ID = if_else(
      Q023 == "A",0,1
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    TELEFONE = case_when(
      TEELEFONE_ID == 0 ~"Não Possui",
      TEELEFONE_ID == 1 ~"Possui"
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    COMPUTADOR_ID = if_else(
      Q024 == "A",0,1
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    COMPUTADOR = case_when(
      COMPUTADOR_ID == 0 ~ "Não Possui",
      COMPUTADOR_ID == 1 ~ "Possui"
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    INTERNET_ID = if_else(
      Q025 == "A",0,1
    )
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    INTERNET = case_when(
      INTERNET_ID == 0 ~ "Não Possui",
      INTERNET_ID == 1 ~ "Possui"
    )
  )

colnames(dados2023)
str(dados2023$TP_ESCOLA)
unique(dados2023$TP_ESCOLA)

dados2023
unique(dados2023$TP_DEPENDENCIA_ADM_ESC)
dados2023 <- dados2023 |>
  dplyr::mutate(
    REDE_ID = if_else(TP_DEPENDENCIA_ADM_ESC == 4, 1 , 0)
  )

dados2023 <- dados2023 |>
  dplyr::mutate(
    REDE = case_when(
      REDE_ID == 1 ~ "PRIVADA",
      REDE_ID == 0 ~"PUBLICA"
    )
  )

dados2023 <- dados2023 |>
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


colnames(dados2023)

dados2023 <- dados2023 |>
    dplyr::select(
        -NU_INSCRICAO,-NU_ANO
    )

colnames(dados2023)
dados2023 <- dados2023 |>
    dplyr::select(
        -TP_NACIONALIDADE,-NO_MUNICIPIO_ESC, -NO_MUNICIPIO_PROVA, -CO_UF_ESC, -CO_UF_PROVA,
        -TX_RESPOSTAS_CH,-TX_RESPOSTAS_CN, -TX_RESPOSTAS_LC, -TX_RESPOSTAS_MT, 
        -TX_GABARITO_CH, -TX_GABARITO_CN, -TX_GABARITO_LC, -TX_GABARITO_MT
    )

colnames(dados2023)

dados2023
dados2023 <- dados2023 |>
    dplyr::select(
        -SG_UF_ESC,-SG_UF_PROVA
    )

dados2023

t1 <- dados2023 |>
    dplyr::select(REDE,ESCOLARIDADE_MAE,NU_NOTA_MT)

t11 <- t1 |>
    dplyr::group_by(REDE,ESCOLARIDADE_MAE) |>
    dplyr::summarise(
        total = dplyr::n(),
        .groups = "drop_last"
    )

t11_wider <- tidyr::pivot_wider(
    t11,
    id_cols = REDE,
    names_from = ESCOLARIDADE_MAE,
    values_from = total
)
t12 <- t1 |>
    dplyr::group_by(REDE,ESCOLARIDADE_MAE) |>
    dplyr::summarise(
        media_notas_mt = mean(NU_NOTA_MT),
        .groups = "drop_last"
    )
t12_wider <- tidyr::pivot_wider(
    t12,
    id_cols = REDE,
    names_from = ESCOLARIDADE_MAE,
    values_from = media_notas_mt
)

ggplot(t1, aes(x = REDE, y = NU_NOTA_MT, fill = ESCOLARIDADE_MAE)) +
  geom_boxplot(
    position = position_dodge(width = 0.8),
    outlier.size = 0.6,
    alpha = 0.7
  ) +
  stat_summary(
    fun = median,
    geom = "point",
    shape = 18,
    size = 2.5,
    color = "black",
    position = position_dodge(width = 0.8)
  ) +
  scale_y_continuous(
    breaks = seq(0, 1000, 50),
    minor_breaks = seq(0, 1000, 25)
  ) +
  labs(
    x = "Rede de Ensino",
    y = "Notas de Matemática",
    fill = "Escolaridade da mãe",
    caption = "Losango preto: mediana (Q2)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.major = element_line(color = "grey75"),
    panel.grid.minor = element_line(color = "grey88"),
    legend.position = "bottom"
  )


c1 <- dados2023 |>
    dplyr::select(REDE,ESCOLARIDADE_MAE,NU_NOTA_CN)
c11 <- dados2023 |>
    dplyr::group_by(
        REDE,ESCOLARIDADE_MAE
    ) |>
    dplyr::summarise(
        total = n(),
        .groups = "drop_last"
    )
c11_wider <- tidyr::pivot_wider(
    c11,
    id_cols = REDE,
    names_from = ESCOLARIDADE_MAE,
    values_from = total
)

c12 <- c1 |>
    dplyr::group_by(
        REDE,
        ESCOLARIDADE_MAE
    ) |>
    dplyr::summarise(
        media_notas_cn = mean(NU_NOTA_CN),
        .groups = "drop_last"
    )



ggplot(c1, aes(x = REDE, y = NU_NOTA_CN, fill = ESCOLARIDADE_MAE)) +
  geom_boxplot(
    position = position_dodge(width = 0.8),
    outlier.size = 0.6,
    alpha = 0.7
  ) +
  stat_summary(
    fun = median,
    geom = "point",
    shape = 18,
    size = 2.5,
    color = "black",
    position = position_dodge(width = 0.8)
  ) +
  scale_y_continuous(
    breaks = seq(0, 1000, 50),
    minor_breaks = seq(0, 1000, 25)
  ) +
  labs(
    x = "Rede de Ensino",
    y = "Notas de Ciências da Natureza",
    fill = "Escolaridade da mãe",
    caption = "Losango preto: mediana (Q2)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.major = element_line(color = "grey75"),
    panel.grid.minor = element_line(color = "grey88"),
    legend.position = "bottom"
  )

t2 <- dados2023 |>
    dplyr::select(
        REDE,
        ESCOLARIDADE_MAE,ESCOLARIDADE_PAI,
        SM, EM, 
        ASPIRADOR, 
        NU_NOTA_CN, NU_NOTA_MT)

ggplot(t2, aes(x = REDE, y = NU_NOTA_MT, fill = ASPIRADOR)) +
  geom_boxplot(
    position = position_dodge(width = 0.8),
    outlier.size = 0.6,
    alpha = 0.7
  ) +
  stat_summary(
    fun = median,
    geom = "point",
    shape = 18,
    size = 2.5,
    color = "black",
    position = position_dodge(width = 0.8)
  ) +
  scale_y_continuous(
    breaks = seq(0, 1000, 50),
    minor_breaks = seq(0, 1000, 25)
  ) +
  labs(
    x = "Rede de Ensino",
    y = "Notas de Ciências de Matemática",
    fill = "Aspirador de pó",
    caption = "Losango preto: mediana (Q2)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.major = element_line(color = "grey75"),
    panel.grid.minor = element_line(color = "grey88"),
    legend.position = "bottom"
  )
