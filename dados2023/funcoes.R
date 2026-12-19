#===============================================================================
# FUNÇÕES AUXILIARES — MINERAÇÃO DE DADOS E APRENDIZADO DE MÁQUINA
#===============================================================================
# Uso no script principal: source("funcoes.R")
# Reúne métricas, gráficos, modelos personalizados, balanceamento e seleção.
# As funções de balanceamento e seleção são executadas quando chamadas pelo
# script ou pelo caret; carregar este arquivo não ajusta os modelos.
#
# Índice:
# 1. Pacotes
# 2. Funções gerais e avaliação
# 3. Visualização de modelos
# 4. Modelos personalizados: RF1 e KNN com Gower
# 5. Balanceamento: ROSE e SMOTE-NC
# 6. Seleção de atributos: filtros, RFE e Boruta
# 7. Curva empírica de calibração
#===============================================================================

#===============================================================================
# 1. VERIFICAÇÃO, INSTALAÇÃO E CARREGAMENTO DOS PACOTES
#===============================================================================
# Instala somente os ausentes; requer conexão com o repositório de pacotes.
# Pacotes de modelos usados apenas em outros scripts (klaR, glmnet etc.)
# devem continuar declarados no início dos respectivos scripts.

pacotes_necessarios <- c(
  "outliers",      # Teste de Grubbs
  "caret",         # Treinamento, avaliação, filtros e RFE
  "randomForest",  # RF1 e importâncias do seletor RFE
  "rpart",         # Árvore de decisão e modelo com seleção de atributos
  "igraph",        # Grafos para representar árvores da floresta
  "ggraph",        # Visualização dos grafos de árvores
  "RSNNS",         # Modelos MLP usados pela função plot.mlpML
  "ROSE",          # Balanceamento sintético para dados mistos
  "themis",        # SMOTE-NC para preditores numéricos e categóricos
  "Boruta",        # Seleção por comparação com atributos-sombra
  "ranger",        # Motor padrão de importância do Boruta
  "pROC",          # Cálculo da AUC em caret::twoClassSummary
  "ggplot2",       # Gráficos e curva de calibração
  "tidyverse"      # Manipulação e gráficos; carregado por último
)

pacotes_ausentes <- pacotes_necessarios[
  !vapply(pacotes_necessarios, requireNamespace, logical(1), quietly = TRUE)
]

if (length(pacotes_ausentes) > 0) {
  install.packages(pacotes_ausentes, repos = "https://cloud.r-project.org")
}

invisible(lapply(pacotes_necessarios, library, character.only = TRUE))


# ==========================================================
# 1. IDENTIFICAÇÃO DE OUTLIERS COM O TESTE DE GRUBBS
# ==========================================================
# Aplica o teste sucessivamente e marca os valores identificados.

grubbs.ident=function(x) {
  outliers=NULL
  teste=x
  grubbs=grubbs.test(teste)
  valorp=grubbs$p.value
  while(valorp<0.05) {
    outliers=c(outliers,as.numeric(strsplit(grubbs$alternative," ")[[1]][3]))
    teste=x[!x %in% outliers]
    grubbs=grubbs.test(teste)
    valorp=grubbs$p.value
  }
  return(data.frame(X=x,Outlier=(x %in% outliers)))
}

# ==========================================================
# 2. CLASSIFICAÇÃO BINÁRIA POR PONTO DE CORTE
# ==========================================================
# Atribui classe 1 aos escores acima do limiar e classe 0 aos demais.

pred_cut=function(escore,cut=0.5){
  ifelse(escore>cut,1,0)
}

# ==========================================================
# 3. COEFICIENTE DE CORRELAÇÃO DE MATTHEWS
# ==========================================================
# Calcula o coeficiente a partir das classes previstas e observadas.

mcc=function(x,y,positive=NULL){
  if(is.null(positive)) positive=levels(as.factor(x))[1]
  P=as.double(length(which(y==positive)))
  VP=as.double( length(which(y==positive & x==positive)))
  FP=P-VP
  N=as.double(length(which(y!=positive)))
  VN=as.double(length(which(y!=positive & x!=positive)))
  FN=N-VN
  aux1=VP*VN-FP*FN
  aux2=sqrt((VP+FP)*(VP+FN)*(VN+FP)*(VN+FN))
  mcc=aux1/aux2
  return(mcc)
}

# ==========================================================
# 4. TESTE DE PERMUTAÇÃO PARA O COEFICIENTE DE MATTHEWS
# ==========================================================
# Retorna o coeficiente observado e o valor-p estimado por permutação.

MCC=function(data,reference,positivo=NULL,nper=1000){
  set.seed(12345)
  x=data
  y=reference
  if(is.null(positivo)) positivo=levels(as.factor(x))[1]
  mcc.ref=mcc(x,y,positivo)
  count=0
  for(i in 1:nper){
    xx=sample(x)
    yy=sample(y)
    m=mcc(xx,yy,positivo)
    if(m>mcc.ref) count=count+1
  }
  valorp=count/nper
  if (valorp == 0)  valorp=1/(nper+1)
  resul=list(mcc=mcc.ref,valorp=valorp)
  return(resul)
  
}

# ==========================================================
# 5. VISUALIZAÇÃO DE UMA ÁRVORE DA FLORESTA ALEATÓRIA
# ==========================================================
# Extrai e desenha a árvore de índice k do modelo ajustado.

# 3.1 Árvore de Random Forest

plotRF <- function(model,k) {
  tree <- getTree(model,k ,labelVar = TRUE) %>%
    tibble::rownames_to_column() %>%
    mutate(`split point` = ifelse(is.na(prediction), `split point`, NA))
  
  # prepare data frame for graph
  graph_frame <- data.frame(from = rep(tree$rowname, 2),
                            to = c(tree$`left daughter`, tree$`right daughter`))
  
  # convert to graph and delete the last node that we don't want to plot
  graph <- graph_from_data_frame(graph_frame) %>%
    delete_vertices("0")
  
  # set node labels
  V(graph)$node_label <- gsub("_", " ", as.character(tree$`split var`))
  V(graph)$leaf_label <- substr(as.character(tree$prediction), 1, 1)
  V(graph)$split <- as.character(round(tree$`split point`, digits = 2))
  
  # plot
  plot <- ggraph(graph, 'tree') + 
    theme_graph(base_family = "sans") +
    geom_edge_link() +
    geom_node_point() +
    geom_node_text(aes(label = node_label), na.rm = TRUE, repel = TRUE)+
    geom_node_label(aes(label = leaf_label, fill = leaf_label), na.rm = TRUE, 
                    repel = FALSE, colour = "white",
                    show.legend = FALSE)
  
  print(plot)
  
}

# ==========================================================
# 7. VISUALIZAÇÃO DE UMA REDE NEURAL MLP
# ==========================================================
# Desenha as camadas, os neurônios e as conexões da rede ajustada.

# 3.2 Rede neural MLP — RSNNS / caret

plot.mlpML <- function(
    modelo,
    nid = TRUE,
    rel.rsc = 5,
    circle.cex = 3,
    node.labs = TRUE,
    var.labs = TRUE,
    cex.val = 0.7,
    pos.col = "black",
    neg.col = "grey60",
    circle.col = "lightblue",
    max.sp = FALSE,
    ...
) {
  
  # --------------------------------------------------------
  # 1. Extrair o modelo final do caret
  # --------------------------------------------------------
  
  if (inherits(modelo, "train")) {
    modelo <- modelo$finalModel
  }
  
  if (!inherits(modelo, "mlp")) {
    stop(
      "O modelo deve ser da classe 'mlp' do RSNNS ",
      "ou um objeto caret::train com método mlpML."
    )
  }
  
  # --------------------------------------------------------
  # 2. Identificar a estrutura da rede
  # --------------------------------------------------------
  
  estrutura <- c(
    modelo$nInputs,
    modelo$archParams$size,
    modelo$nOutputs
  )
  
  estrutura <- as.integer(estrutura)
  estrutura <- estrutura[!is.na(estrutura) & estrutura > 0]
  
  ncamadas <- length(estrutura)
  
  if (ncamadas < 2) {
    stop("Estrutura da rede inválida.")
  }
  
  # --------------------------------------------------------
  # 3. Obter matriz de pesos e nomes das unidades
  # --------------------------------------------------------
  
  pesos <- modelo$snnsObject$getCompleteWeightMatrix()
  
  unidades <- modelo$snnsObject$getUnitDefinitions()
  
  if (is.null(rownames(pesos)) ||
      is.null(colnames(pesos))) {
    stop("A matriz de pesos não possui nomes de unidades.")
  }
  
  # --------------------------------------------------------
  # 4. Identificar unidades por camada
  # --------------------------------------------------------
  
  nomes <- unidades$unitName
  
  entradas <- nomes[grepl("^Input", nomes)]
  
  saidas <- nomes[grepl("^Output", nomes)]
  
  ocultas <- lapply(
    seq_len(ncamadas - 2),
    function(i) {
      nomes[grepl(
        paste0("^Hidden_", i + 1, "($|_)"),
        nomes
      )]
    }
  )
  
  camadas <- c(
    list(entradas),
    ocultas,
    list(saidas)
  )
  
  # Conferir a estrutura identificada
  encontrados <- lengths(camadas)
  
  if (!identical(
    as.integer(encontrados),
    as.integer(estrutura))) {
    
    stop(
      "Não foi possível identificar corretamente ",
      "as unidades de todas as camadas.\n",
      "Estrutura esperada: ",
      paste(estrutura, collapse = "-"),
      "\nUnidades encontradas: ",
      paste(encontrados, collapse = "-")
    )
  }
  
  # --------------------------------------------------------
  # 5. Definir posições dos neurônios
  # --------------------------------------------------------
  
  xcamadas <- seq(
    0.15,
    0.85,
    length.out = ncamadas
  )
  
  posicoes <- vector("list", ncamadas)
  
  for (i in seq_len(ncamadas)) {
    
    n <- estrutura[i]
    
    if (max.sp) {
      y <- seq(0.9, 0.1, length.out = n)
    } else {
      intervalo <- min(0.8, 0.075 * max(n - 1, 1))
      
      y <- seq(
        0.5 + intervalo / 2,
        0.5 - intervalo / 2,
        length.out = n
      )
    }
    
    posicoes[[i]] <- data.frame(
      nome = camadas[[i]],
      x = rep(xcamadas[i], n),
      y = y,
      camada = i,
      stringsAsFactors = FALSE
    )
  }
  
  nos <- do.call(rbind, posicoes)
  
  # --------------------------------------------------------
  # 6. Preparar as conexões e os pesos
  # --------------------------------------------------------
  
  conexoes <- list()
  contador <- 0L
  
  for (i in seq_len(ncamadas - 1)) {
    
    origem <- posicoes[[i]]
    destino <- posicoes[[i + 1]]
    
    for (a in seq_len(nrow(origem))) {
      for (b in seq_len(nrow(destino))) {
        
        no1 <- origem$nome[a]
        no2 <- destino$nome[b]
        
        # Identificar a orientação da matriz
        if (no1 %in% rownames(pesos) &&
            no2 %in% colnames(pesos)) {
          
          peso <- pesos[no1, no2]
          
        } else if (
          no2 %in% rownames(pesos) &&
          no1 %in% colnames(pesos)
        ) {
          
          peso <- pesos[no2, no1]
          
        } else {
          next
        }
        
        if (!is.finite(peso)) next
        
        contador <- contador + 1L
        
        conexoes[[contador]] <- data.frame(
          x0 = origem$x[a],
          y0 = origem$y[a],
          x1 = destino$x[b],
          y1 = destino$y[b],
          peso = as.numeric(peso)
        )
      }
    }
  }
  
  if (length(conexoes) == 0) {
    stop("Nenhuma conexão foi identificada.")
  }
  
  conexoes <- do.call(rbind, conexoes)
  
  # --------------------------------------------------------
  # 7. Dimensionar as espessuras das conexões
  # --------------------------------------------------------
  
  if (nid) {
    
    maxpeso <- max(abs(conexoes$peso))
    
    if (maxpeso > 0) {
      larguras <- 0.5 +
        rel.rsc * abs(conexoes$peso) / maxpeso
    } else {
      larguras <- rep(1, nrow(conexoes))
    }
    
  } else {
    larguras <- rep(1, nrow(conexoes))
  }
  
  cores <- ifelse(
    conexoes$peso >= 0,
    pos.col,
    neg.col
  )
  
  # --------------------------------------------------------
  # 8. Criar o gráfico
  # --------------------------------------------------------
  
  plot(
    NA,
    xlim = c(0, 1),
    ylim = c(0, 1),
    xlab = "",
    ylab = "",
    axes = FALSE,
    asp = 1,
    ...
  )
  
  # Desenhar conexões
  segments(
    x0 = conexoes$x0,
    y0 = conexoes$y0,
    x1 = conexoes$x1,
    y1 = conexoes$y1,
    col = cores,
    lwd = larguras
  )
  
  # Desenhar neurônios
  points(
    nos$x,
    nos$y,
    pch = 21,
    bg = circle.col,
    col = "black",
    cex = circle.cex
  )
  
  # --------------------------------------------------------
  # 9. Identificar os neurônios
  # --------------------------------------------------------
  
  if (node.labs) {
    
    for (i in seq_len(ncamadas)) {
      
      camada <- posicoes[[i]]
      
      prefixo <- if (i == 1) {
        "I"
      } else if (i == ncamadas) {
        "O"
      } else {
        paste0("H", i - 1, ".")
      }
      
      text(
        camada$x,
        camada$y,
        labels = paste0(
          prefixo,
          seq_len(nrow(camada))
        ),
        cex = cex.val
      )
    }
  }
  
  # --------------------------------------------------------
  # 10. Identificar entradas e saídas
  # --------------------------------------------------------
  
  if (var.labs) {
    
    entrada <- posicoes[[1]]
    saida <- posicoes[[ncamadas]]
    
    text(
      entrada$x - 0.04,
      entrada$y,
      labels = entrada$nome,
      pos = 2,
      cex = cex.val
    )
    
    text(
      saida$x + 0.04,
      saida$y,
      labels = saida$nome,
      pos = 4,
      cex = cex.val
    )
  }
  
  invisible(list(
    estrutura = estrutura,
    nos = nos,
    conexoes = conexoes
  ))
}

#===============================================================================
# 4. MODELOS PERSONALIZADOS PARA O CARET
#===============================================================================

#-------------------------------------------------------------------------------
# 4.1 Random Forest — ajuste simultâneo de mtry e ntree
#-------------------------------------------------------------------------------
# mtry: número de variáveis candidatas em cada divisão.
# ntree: número de árvores da floresta.
#
# O pacote randomForest deve estar instalado.

RF1 <- list(
  label = "Random Forest — mtry e ntree",
  type = "Classification",
  library = "randomForest",
  loop = NULL
)

#-------------------------------------------------------------------------------
# Hiperparâmetros disponíveis para tuning
#-------------------------------------------------------------------------------

RF1$parameters <- data.frame(
  parameter = c("mtry", "ntree"),
  class = c("numeric", "numeric"),
  label = c(
    "Número de variáveis por divisão",
    "Número de árvores"
  )
)

#-------------------------------------------------------------------------------
# Geração das combinações de hiperparâmetros
#-------------------------------------------------------------------------------

RF1$grid <- function(x, y, len = 3, search = "grid") {
  
  # Grid search: combina valores igualmente espaçados.
  if (search == "grid") {
    
    grade <- expand.grid(
      mtry = unique(
        round(seq(1, ncol(x), length.out = len))
      ),
      ntree = unique(
        round(seq(100, 1000, length.out = len))
      )
    )
    
    return(grade)
  }
  
  # Random search: sorteia combinações sem reposição.
  # Não depende da grade usada no grid search.
  candidatos <- expand.grid(
    mtry = seq_len(ncol(x)),
    ntree = seq(100, 1000, by = 50)
  )
  
  indice <- sample.int(
    n = nrow(candidatos),
    size = min(len, nrow(candidatos)),
    replace = FALSE
  )
  
  candidatos[indice, , drop = FALSE]
}

#-------------------------------------------------------------------------------
# Ajuste do modelo
#-------------------------------------------------------------------------------

RF1$fit <- function(
    x, y, wts, param, lev, last, classProbs, ...) {
  
  randomForest::randomForest(
    x = x,
    y = y,
    mtry = param$mtry,
    ntree = param$ntree,
    ...
  )
}

#-------------------------------------------------------------------------------
# Predição das classes
#-------------------------------------------------------------------------------

RF1$predict <- function(
    modelFit, newdata, preProc = NULL, submodels = NULL) {
  
  predict(
    modelFit,
    newdata = newdata,
    type = "response"
  )
}

#-------------------------------------------------------------------------------
# Predição das probabilidades
#-------------------------------------------------------------------------------

RF1$prob <- function(
    modelFit, newdata, preProc = NULL, submodels = NULL) {
  
  predict(
    modelFit,
    newdata = newdata,
    type = "prob"
  )
}

#-------------------------------------------------------------------------------
# Ordenação das combinações
#-------------------------------------------------------------------------------

RF1$sort <- function(x) {
  
  x[order(x$mtry, x$ntree), , drop = FALSE]
}

#-------------------------------------------------------------------------------
# Níveis da variável resposta
#-------------------------------------------------------------------------------

RF1$levels <- function(x) {
  
  x$classes
}

# ==========================================================
# AVALIAÇÃO DAS PREVISÕES DA VALIDAÇÃO CRUZADA
# ==========================================================

avaliar_cv <- function(modelo, classe_positiva = "bom") {
  # O caret salva as previsões fora das dobras em modelo$pred.
  predicoes <- modelo$pred
  
  if (is.null(predicoes) || nrow(predicoes) == 0L) {
    stop('Ajuste o modelo com savePredictions = "final" no trainControl().')
  }
  
  # Se todas as previsões foram salvas, mantém somente aquelas
  # correspondentes aos hiperparâmetros selecionados.
  for (parametro in names(modelo$bestTune)) {
    if (!parametro %in% names(predicoes)) {
      stop("Hiperparâmetro ausente nas previsões: ", parametro)
    }
    
    valor <- predicoes[[parametro]]
    manter <- !is.na(valor) & valor == modelo$bestTune[[parametro]]
    predicoes <- predicoes[manter, , drop = FALSE]
  }
  
  if (nrow(predicoes) == 0L || !all(c("pred", "obs") %in% names(predicoes))) {
    stop("As previsões do ajuste selecionado devem conter pred e obs.")
  }
  
  niveis <- levels(modelo)
  if (length(niveis) != 2L || !classe_positiva %in% niveis) {
    stop("Informe uma classe positiva válida para classificação binária.")
  }
  
  previsto <- factor(predicoes$pred, levels = niveis)
  observado <- factor(predicoes$obs, levels = niveis)
  
  if (anyNA(previsto) || anyNA(observado)) {
    stop("Há classes ausentes ou inválidas nas previsões da validação cruzada.")
  }
  
  # Reúne as previsões das dobras em uma única matriz de confusão.
  matriz <- caret::confusionMatrix(
    data = previsto,
    reference = observado,
    positive = classe_positiva
  )
  
  metricas <- data.frame(
    Metrica = c(
      "Acurácia",
      "Sensibilidade",
      "Especificidade",
      "Valor preditivo positivo",
      "Valor preditivo negativo",
      "F1"
    ),
    Valor = unname(c(
      matriz$overall["Accuracy"],
      matriz$byClass[c("Sensitivity", "Specificity",
                       "Pos Pred Value", "Neg Pred Value", "F1")]
    ))
  )
  
  print(matriz$table)
  print(metricas, row.names = FALSE)
  
  invisible(list(matriz = matriz$table, metricas = metricas))
}


avaliar_modelo <- function(predito, observado, positivo) {
  
  # Matriz de confusão
  cm <-  caret::confusionMatrix(
    data = predito,
    reference = observado,
    positive = positivo
  )
  
  # Imprimir a matriz de confusão
  print(cm$table)
  
  # Calcular o Escore F1
  vpp <- cm$byClass["Pos Pred Value"]
  sensibilidade <- cm$byClass["Sensitivity"]
  
  f1 <- 2 * (vpp * sensibilidade) /
    (vpp + sensibilidade)
  
  # Organizar as métricas
  metricas <- data.frame(
    Metrica = c(
      "Acurácia",
      "Sensibilidade",
      "Especificidade",
      "Valor Preditivo Positivo",
      "Valor Preditivo Negativo",
      "Escore F1"
    ),
    Valor = c(
      cm$overall["Accuracy"],
      cm$byClass["Sensitivity"],
      cm$byClass["Specificity"],
      cm$byClass["Pos Pred Value"],
      cm$byClass["Neg Pred Value"],
      f1
    )
  )
  
  # Imprimir as métricas
  print(metricas, row.names = FALSE)
}

# 4.2.1 Matriz de dissimilaridade

gower_matrix <- function(train, newdata) {
  
  #-----------------------------------------------------------
  # Conversão para data.frame
  #-----------------------------------------------------------
  
  train   <- as.data.frame(train)
  newdata <- as.data.frame(newdata)
  
  # Verifica se os conjuntos possuem as mesmas variáveis
  if (!identical(names(train), names(newdata))) {
    stop("train e newdata devem possuir as mesmas variáveis.")
  }
  
  n_train <- nrow(train)
  n_new   <- nrow(newdata)
  
  #-----------------------------------------------------------
  # Matrizes auxiliares
  #-----------------------------------------------------------
  
  # Soma das dissimilaridades
  D <- matrix(
    0,
    nrow = n_new,
    ncol = n_train
  )
  
  # Número de variáveis válidas em cada comparação
  W <- matrix(
    0,
    nrow = n_new,
    ncol = n_train
  )
  
  #-----------------------------------------------------------
  # Percorre as variáveis explicativas
  #-----------------------------------------------------------
  
  for (j in seq_along(train)) {
    
    x <- train[[j]]
    z <- newdata[[j]]
    
    #=========================================================
    # VARIÁVEL CATEGÓRICA ORDINAL
    #=========================================================
    
    if (is.ordered(x)) {
      
      # Número de categorias
      m <- nlevels(x)
      
      # Verificação
      if (m < 2) {
        next
      }
      
      #-------------------------------------------------------
      # Transformação das categorias para escala 0 a 1
      #
      # Exemplo com cinco categorias:
      #
      # 1 -> 0.00
      # 2 -> 0.25
      # 3 -> 0.50
      # 4 -> 0.75
      # 5 -> 1.00
      #-------------------------------------------------------
      
      x_num <- (as.numeric(x) - 1) / (m - 1)
      
      # newdata deve respeitar os níveis definidos no treino
      z_factor <- factor(
        z,
        levels = levels(x),
        ordered = TRUE
      )
      
      z_num <- (as.numeric(z_factor) - 1) / (m - 1)
      
      # Comparações válidas
      valido <- outer(
        !is.na(z_num),
        !is.na(x_num),
        FUN = "&"
      )
      
      # Dissimilaridade
      d <- abs(
        outer(
          z_num,
          x_num,
          FUN = "-"
        )
      )
      
      d[!valido] <- 0
      
      # Atualiza as matrizes
      D <- D + d
      W <- W + valido
      
      
      #=========================================================
      # VARIÁVEL QUANTITATIVA
      #=========================================================
      
    } else if (is.numeric(x) || is.integer(x)) {
      
      # Amplitude calculada somente no conjunto de treinamento
      amplitude <- diff(
        range(
          x,
          na.rm = TRUE
        )
      )
      
      # Variáveis constantes não contribuem
      if (is.finite(amplitude) && amplitude > 0) {
        
        valido <- outer(
          !is.na(z),
          !is.na(x),
          FUN = "&"
        )
        
        # Dissimilaridade normalizada pela amplitude
        d <- abs(
          outer(
            z,
            x,
            FUN = "-"
          )
        ) / amplitude
        
        d[!valido] <- 0
        
        # Atualiza as matrizes
        D <- D + d
        W <- W + valido
      }
      
      
      #=========================================================
      # VARIÁVEL CATEGÓRICA NOMINAL
      #=========================================================
      
    } else {
      
      # Converte para caracteres
      x_char <- as.character(x)
      z_char <- as.character(z)
      
      # Comparações válidas
      valido <- outer(
        !is.na(z_char),
        !is.na(x_char),
        FUN = "&"
      )
      
      #-------------------------------------------------------
      # Categorias iguais     -> 0
      # Categorias diferentes -> 1
      #-------------------------------------------------------
      
      d <- outer(
        z_char,
        x_char,
        FUN = "!="
      )
      
      d[!valido] <- 0
      
      # Atualiza as matrizes
      D <- D + d
      W <- W + valido
    }
  }
  
  #===========================================================
  # DISSIMILARIDADE FINAL
  #===========================================================
  
  resultado <- D / W
  
  # Quando nenhuma variável puder ser comparada
  resultado[W == 0] <- NA_real_
  
  return(resultado)
}


#=============================================================
# 4.2.2 Predição do KNN com Gower
#=============================================================
# A matriz de Gower é calculada uma única vez.
#
# Os vizinhos também são ordenados apenas uma vez.
#
# A mesma ordenação pode ser utilizada para diferentes
# valores de K.
#=============================================================

predict_knn_gower <- function(modelFit, newdata, k) {
  
  #-----------------------------------------------------------
  # Preparação dos dados
  #-----------------------------------------------------------
  
  newdata <- as.data.frame(newdata)
  
  #-----------------------------------------------------------
  # Matriz de dissimilaridade de Gower
  #-----------------------------------------------------------
  
  D <- gower_matrix(
    train   = modelFit$x,
    newdata = newdata
  )
  
  # Comparações impossíveis recebem distância infinita
  D[is.na(D)] <- Inf
  
  #-----------------------------------------------------------
  # Verificação do valor máximo de K
  #-----------------------------------------------------------
  
  max_k <- max(k)
  
  if (max_k > nrow(modelFit$x)) {
    stop(
      "O valor de K não pode ser maior que o número de observações ",
      "do conjunto de treinamento."
    )
  }
  
  #-----------------------------------------------------------
  # Ordenação dos vizinhos
  #-----------------------------------------------------------
  # A ordenação é realizada apenas uma vez para cada
  # observação nova.
  #-----------------------------------------------------------
  
  vizinhos <- t(
    vapply(
      seq_len(nrow(D)),
      function(i) {
        
        order(
          D[i, ],
          na.last = TRUE
        )[seq_len(max_k)]
        
      },
      integer(max_k)
    )
  )
  
  #-----------------------------------------------------------
  # Predição para um determinado valor de K
  #-----------------------------------------------------------
  
  pred_k <- function(k_atual) {
    
    n_new <- nrow(D)
    
    # Vetor para armazenar as classes previstas
    pred <- character(n_new)
    
    # Matriz para armazenar as probabilidades
    prob <- matrix(
      0,
      nrow = n_new,
      ncol = length(modelFit$lev)
    )
    
    colnames(prob) <- modelFit$lev
    
    #---------------------------------------------------------
    # Percorre as novas observações
    #---------------------------------------------------------
    
    for (i in seq_len(n_new)) {
      
      # K vizinhos mais próximos
      idx <- vizinhos[
        i,
        seq_len(k_atual)
      ]
      
      # Classes dos vizinhos
      classes <- modelFit$y[idx]
      
      # Frequência das classes
      tab <- table(
        factor(
          classes,
          levels = modelFit$lev
        )
      )
      
      #-------------------------------------------------------
      # Probabilidade estimada de cada classe
      #-------------------------------------------------------
      
      prob[i, ] <- as.numeric(tab) / k_atual
      
      #-------------------------------------------------------
      # Classe com maior número de votos
      #-------------------------------------------------------
      
      pred[i] <- modelFit$lev[
        which.max(prob[i, ])
      ]
    }
    
    #---------------------------------------------------------
    # Resultado
    #---------------------------------------------------------
    
    list(
      
      pred = factor(
        pred,
        levels = modelFit$lev
      ),
      
      prob = as.data.frame(
        prob,
        check.names = FALSE
      )
    )
  }
  
  #-----------------------------------------------------------
  # Executa para todos os valores de K solicitados
  #-----------------------------------------------------------
  
  lapply(
    k,
    pred_k
  )
}


#=============================================================
# 4.2.3 Modelo KNN com Gower para o caret
#=============================================================

knn_gower <- list(
  
  #-----------------------------------------------------------
  # Informações do modelo
  #-----------------------------------------------------------
  
  label = "KNN com Dissimilaridade de Gower",
  
  library = NULL,
  
  type = "Classification",
  
  
  #-----------------------------------------------------------
  # Hiperparâmetro
  #-----------------------------------------------------------
  
  parameters = data.frame(
    
    parameter = "k",
    
    class = "numeric",
    
    label = "Número de Vizinhos",
    
    stringsAsFactors = FALSE
  ),
  
  
  #-----------------------------------------------------------
  # Grade automática de valores de K
  #-----------------------------------------------------------
  # Quando o usuário não informa tuneGrid, o caret utiliza
  # esta função para gerar automaticamente valores de K.
  #
  # O argumento len é definido pelo caret e representa a
  # quantidade de valores que serão avaliados.
  #-----------------------------------------------------------
  
  grid = function(x, y, len = NULL, search = "grid") {
    
    # Caso len não seja informado
    if (is.null(len)) {
      len <- 3
    }
    
    #---------------------------------------------------------
    # Grade regular
    #---------------------------------------------------------
    
    if (search == "grid") {
      
      # Valores ímpares de K
      candidatos <- seq(
        from = 3,
        to = nrow(x),
        by = 2
      )
      
      # Caso o conjunto de dados seja muito pequeno
      if (length(candidatos) == 0) {
        candidatos <- 1
      }
      
      # Selecionar os primeiros valores da grade
      k <- head(
        candidatos,
        len
      )
      
      #---------------------------------------------------------
      # Busca aleatória
      #---------------------------------------------------------
      
    } else {
      
      # Valores possíveis de K
      candidatos <- seq(
        from = 3,
        to = min(51, nrow(x)),
        by = 2
      )
      
      if (length(candidatos) == 0) {
        candidatos <- 1
      }
      
      # Sortear valores de K
      k <- sample(
        candidatos,
        size = min(
          len,
          length(candidatos)
        )
      )
    }
    
    data.frame(
      k = k
    )
  },
  
  
  #-----------------------------------------------------------
  # Ajuste do Modelo
  #-----------------------------------------------------------
  # Diferentemente de outros métodos, o KNN não estima
  # coeficientes.
  #
  # O conjunto de treinamento precisa ser armazenado porque
  # será utilizado posteriormente para calcular a
  # dissimilaridade de Gower das novas observações.
  #-----------------------------------------------------------
  
  fit = function(x,
                 y,
                 wts,
                 param,
                 lev,
                 last,
                 classProbs,
                 ...) {
    
    # Manter os preditores como data.frame
    x <- as.data.frame(x)
    
    # Armazenar as informações necessárias
    list(
      
      x = x,
      
      y = factor(
        y,
        levels = lev
      ),
      
      k = param$k,
      
      lev = lev
    )
  },
  
  
  #-----------------------------------------------------------
  # Predição das Classes
  #-----------------------------------------------------------
  
  predict = function(modelFit,
                     newdata,
                     submodels = NULL) {
    
    # Manter os tipos das variáveis
    newdata <- as.data.frame(newdata)
    
    # Calcular a predição
    resultado <- predict_knn_gower(
      
      modelFit = modelFit,
      
      newdata = newdata,
      
      k = modelFit$k
    )
    
    # Retornar a classe prevista
    resultado[[1]]$pred
  },
  
  
  #-----------------------------------------------------------
  # Probabilidades das Classes
  #-----------------------------------------------------------
  
  prob = function(modelFit,
                  newdata,
                  submodels = NULL) {
    
    # Manter os tipos das variáveis
    newdata <- as.data.frame(newdata)
    
    # Calcular as probabilidades
    resultado <- predict_knn_gower(
      
      modelFit = modelFit,
      
      newdata = newdata,
      
      k = modelFit$k
    )
    
    # Retornar as probabilidades
    resultado[[1]]$prob
  },
  
  
  #-----------------------------------------------------------
  # Ordenação dos Resultados
  #-----------------------------------------------------------
  
  sort = function(x) {
    
    x[
      order(x$k),
      ,
      drop = FALSE
    ]
  }
)

# ==========================================================
# COMPARAÇÃO DOS MELHORES AJUSTES NA VALIDAÇÃO CRUZADA
# ==========================================================

comparar_ajustes_cv <- function(modelos, digitos = 4) {
  
  if (
    !is.list(modelos) ||
    length(modelos) == 0L ||
    is.null(names(modelos)) ||
    anyNA(names(modelos)) ||
    any(names(modelos) == "")
  ) {
    stop("Informe uma lista nomeada de modelos.")
  }
  
  tabelas <- lapply(seq_along(modelos), function(i) {
    
    nome <- names(modelos)[i]
    modelo <- modelos[[i]]
    
    if (!inherits(modelo, "train")) {
      stop("O modelo '", nome, "' deve ser ajustado por caret::train().")
    }
    
    parametros <- modelo$bestTune
    resultado <- modelo$results
    
    # Selecionar a linha dos melhores hiperparâmetros.
    for (parametro in names(parametros)) {
      
      if (!parametro %in% names(resultado)) {
        stop("Hiperparâmetro ausente nos resultados: ", parametro)
      }
      
      manter <- !is.na(resultado[[parametro]]) &
        resultado[[parametro]] == parametros[[parametro]][1L]
      
      resultado <- resultado[manter, , drop = FALSE]
    }
    
    if (
      nrow(resultado) != 1L ||
      !all(c("ROC", "Sens", "Spec") %in% names(resultado))
    ) {
      stop(
        "Confira o melhor ajuste de '", nome,
        "'. São necessárias as métricas ROC, Sens e Spec."
      )
    }
    
    hiperparametros <- paste(
      names(parametros),
      vapply(
        parametros,
        function(valor) as.character(valor[1L]),
        character(1)
      ),
      sep = " = ",
      collapse = "; "
    )
    
    data.frame(
      Modelo = nome,
      Hiperparâmetros = hiperparametros,
      `Classe positiva` = modelo$levels[1L],
      `ROC média` = resultado$ROC,
      Sensibilidade = resultado$Sens,
      Especificidade = resultado$Spec,
      check.names = FALSE
    )
  })
  
  tabela <- do.call(rbind, tabelas)
  rownames(tabela) <- NULL
  
  print(knitr::kable(
    tabela,
    digits = digitos,
    row.names = FALSE,
    format.args = list(decimal.mark = ","),
    caption = "Melhor ajuste de cada modelo na validação cruzada"
  ))
  
  invisible(tabela)
}

# ==========================================================
# COMPARAÇÃO DOS MELHORES AJUSTES NA VALIDAÇÃO CRUZADA
# ==========================================================

comparar_modelos_cv <- function(
    modelos,
    positivo = "bom",
    limiar = 0.50,
    digitos = 4
) {
  
  if (
    !is.list(modelos) ||
    length(modelos) == 0L ||
    is.null(names(modelos)) ||
    anyNA(names(modelos)) ||
    any(names(modelos) == "")
  ) {
    stop("Informe uma lista nomeada de modelos.")
  }
  
  if (
    length(limiar) != 1L ||
    !is.numeric(limiar) ||
    !is.finite(limiar) ||
    limiar < 0 ||
    limiar > 1
  ) {
    stop("limiar deve estar entre 0 e 1.")
  }
  
  if (
    length(digitos) != 1L ||
    !is.numeric(digitos) ||
    !is.finite(digitos) ||
    digitos < 0 ||
    digitos != floor(digitos)
  ) {
    stop("digitos deve ser um inteiro maior ou igual a zero.")
  }
  
  resultados <- lapply(seq_along(modelos), function(i) {
    
    nome <- names(modelos)[i]
    modelo <- modelos[[i]]
    
    if (!inherits(modelo, "train")) {
      stop("O modelo '", nome, "' deve ser ajustado com caret::train().")
    }
    
    niveis <- modelo$levels
    
    if (
      length(niveis) != 2L ||
      length(positivo) != 1L ||
      !positivo %in% niveis
    ) {
      stop("Confira a classe positiva e as duas classes de '", nome, "'.")
    }
    
    negativo <- setdiff(niveis, positivo)
    parametros <- modelo$bestTune
    resultado_cv <- modelo$results
    predicoes <- modelo$pred
    
    if (
      is.null(predicoes) ||
      !all(c("obs", positivo) %in% names(predicoes))
    ) {
      stop(
        "O modelo '", nome,
        "' precisa de classProbs = TRUE e savePredictions = 'final'."
      )
    }
    
    # Selecionar automaticamente os melhores hiperparâmetros.
    for (parametro in names(parametros)) {
      
      if (
        !parametro %in% names(predicoes) ||
        !parametro %in% names(resultado_cv)
      ) {
        stop("Hiperparâmetro ausente em '", nome, "': ", parametro)
      }
      
      escolhido <- parametros[[parametro]][1L]
      
      manter_pred <- !is.na(predicoes[[parametro]]) &
        predicoes[[parametro]] == escolhido
      
      manter_cv <- !is.na(resultado_cv[[parametro]]) &
        resultado_cv[[parametro]] == escolhido
      
      predicoes <- predicoes[manter_pred, , drop = FALSE]
      resultado_cv <- resultado_cv[manter_cv, , drop = FALSE]
    }
    
    if (
      nrow(resultado_cv) != 1L ||
      nrow(predicoes) == 0L ||
      !"ROC" %in% names(resultado_cv)
    ) {
      stop(
        "Confira o melhor ajuste e a métrica ROC de '", nome, "'."
      )
    }
    
    observado <- factor(predicoes$obs, levels = niveis)
    probabilidade <- predicoes[[positivo]]
    
    if (
      anyNA(observado) ||
      !is.numeric(probabilidade) ||
      anyNA(probabilidade) ||
      any(!is.finite(probabilidade)) ||
      any(probabilidade < 0 | probabilidade > 1) ||
      any(table(observado) == 0L)
    ) {
      stop("Verifique as respostas e probabilidades de '", nome, "'.")
    }
    
    # Classificar com o mesmo limiar em todos os modelos.
    previsto <- factor(
      ifelse(probabilidade >= limiar, positivo, negativo),
      levels = niveis
    )
    
    # Formatar os melhores hiperparâmetros para apresentação.
    hiperparametros <- paste(
      names(parametros),
      vapply(
        parametros,
        function(valor) {
          if (is.numeric(valor)) {
            format(
              valor[1L],
              digits = max(1L, digitos),
              trim = TRUE,
              decimal.mark = ","
            )
          } else {
            as.character(valor[1L])
          }
        },
        character(1)
      ),
      sep = " = ",
      collapse = "; "
    )
    
    # AUC calculada com as previsões reunidas das dobras.
    roc <- pROC::roc(
      response = observado,
      predictor = probabilidade,
      levels = c(negativo, positivo),
      direction = "<",
      quiet = TRUE
    )
    
    cm <- caret::confusionMatrix(
      data = previsto,
      reference = observado,
      positive = positivo
    )
    
    # ------------------------------------------------------
    # Tabela 1 — hiperparâmetros e métricas gerais
    # ------------------------------------------------------
    
    principais <- data.frame(
      Modelo = nome,
      Hiperparâmetros = hiperparametros,
      ROC = resultado_cv$ROC[1L],
      `AUC reunida` = as.numeric(pROC::auc(roc)),
      Brier = mean(
        (probabilidade - as.integer(observado == positivo))^2
      ),
      Acurácia = unname(cm$overall["Accuracy"]),
      check.names = FALSE
    )
    
    # ------------------------------------------------------
    # Tabela 2 — métricas considerando cada classe positiva
    # ------------------------------------------------------
    
    por_classe <- do.call(
      rbind,
      lapply(c(positivo, negativo), function(classe) {
        
        avaliacao <- caret::confusionMatrix(
          data = previsto,
          reference = observado,
          positive = classe
        )
        
        data.frame(
          Modelo = nome,
          Classe = classe,
          N = sum(observado == classe),
          Sensibilidade = unname(avaliacao$byClass["Sensitivity"]),
          Especificidade = unname(avaliacao$byClass["Specificity"]),
          VPP = unname(avaliacao$byClass["Pos Pred Value"]),
          VPN = unname(avaliacao$byClass["Neg Pred Value"]),
          F1 = unname(avaliacao$byClass["F1"]),
          check.names = FALSE
        )
      })
    )
    
    list(principais = principais, por_classe = por_classe)
  })
  
  tabela_principais <- do.call(
    rbind,
    lapply(resultados, function(x) x$principais)
  )
  
  tabela_classes <- do.call(
    rbind,
    lapply(resultados, function(x) x$por_classe)
  )
  
  rownames(tabela_principais) <- NULL
  rownames(tabela_classes) <- NULL
  
  # Formatar a exibição e preservar os números nas tabelas retornadas.
  formatar_tabela <- function(tabela) {
    
    numericas <- names(tabela)[
      vapply(tabela, is.numeric, logical(1))
    ]
    
    numericas <- setdiff(numericas, "N")
    
    tabela[numericas] <- lapply(tabela[numericas], function(x) {
      ifelse(
        is.na(x),
        "—",
        formatC(
          x,
          format = "f",
          digits = digitos,
          decimal.mark = ","
        )
      )
    })
    
    tabela
  }
  
  print(knitr::kable(
    formatar_tabela(tabela_principais),
    format = "pipe",
    row.names = FALSE,
    align = c("l", "l", rep("r", 4)),
    caption = "Melhor ajuste de cada modelo na validação cruzada"
  ))
  
  cat("\n\n")
  
  print(knitr::kable(
    formatar_tabela(tabela_classes),
    format = "pipe",
    row.names = FALSE,
    align = c("l", "l", rep("r", 6)),
    caption = "Métricas de classificação por classe"
  ))
  
  invisible(list(
    principais = tabela_principais,
    por_classe = tabela_classes
  ))
}


# ==========================================================
# RESUMO DO MODELO E AVALIAÇÃO DA VALIDAÇÃO CRUZADA OU TESTE
# ==========================================================

resumo_modelo <- function(
    modelo,
    nome = "Modelo",
    dados = NULL,
    resposta = "Y",
    positivo = "bom",
    limiar = 0.50,
    usar_treino = FALSE
) {
  if (!inherits(modelo, "train")) {
    stop("modelo deve ser ajustado por caret::train().")
  }
  
  niveis <- modelo$levels
  if (length(niveis) != 2L ||
      length(positivo) != 1L ||
      !positivo %in% niveis) {
    stop("Informe uma classe positiva válida para classificação binária.")
  }
  
  if (length(limiar) != 1L || !is.numeric(limiar) ||
      !is.finite(limiar) || limiar < 0 || limiar > 1) {
    stop("limiar deve estar entre 0 e 1.")
  }
  
  if (!identical(usar_treino, TRUE) && !identical(usar_treino, FALSE)) {
    stop("usar_treino deve ser TRUE ou FALSE.")
  }
  
  negativo <- setdiff(niveis, positivo)
  parametros <- modelo$bestTune
  resultado_cv <- modelo$results
  
  # Selecionar os resultados dos melhores hiperparâmetros.
  for (parametro in names(parametros)) {
    manter <- !is.na(resultado_cv[[parametro]]) &
      resultado_cv[[parametro]] == parametros[[parametro]][1L]
    
    resultado_cv <- resultado_cv[manter, , drop = FALSE]
  }
  
  # Recuperar o conjunto de treino salvo pelo caret.
  if (usar_treino) {
    if (!is.null(dados)) {
      stop("Escolha entre usar_treino = TRUE e informar dados.")
    }
    
    dados <- modelo$trainingData
    if (is.null(dados) || nrow(dados) == 0L) {
      stop(paste(
        "O modelo não guardou os dados de treino.",
        "Informe dados = datTrain ou ajuste com returnData = TRUE."
      ))
    }
    
    # O caret pode guardar a resposta sob o nome .outcome.
    if (".outcome" %in% names(dados)) {
      resposta <- ".outcome"
    }
  }
  
  if (is.null(dados)) {
    # Sem dados informados, usar as previsões fora das dobras.
    predicoes <- modelo$pred
    if (is.null(predicoes) || nrow(predicoes) == 0L) {
      stop('Use savePredictions = "final" ou informe dados.')
    }
    
    for (parametro in names(parametros)) {
      if (!parametro %in% names(predicoes)) {
        stop("Hiperparâmetro ausente nas previsões: ", parametro)
      }
      
      manter <- !is.na(predicoes[[parametro]]) &
        predicoes[[parametro]] == parametros[[parametro]][1L]
      
      predicoes <- predicoes[manter, , drop = FALSE]
    }
    
    if (!all(c("obs", positivo) %in% names(predicoes))) {
      stop("Confira se trainControl() foi ajustado com classProbs = TRUE.")
    }
    
    observado <- predicoes$obs
    probabilidade <- predicoes[[positivo]]
    origem <- "Previsões fora das dobras da validação cruzada"
  } else {
    if (!resposta %in% names(dados)) {
      stop("Coluna de resposta ausente nos dados: ", resposta)
    }
    
    observado <- dados[[resposta]]
    probabilidades <- predict(modelo, newdata = dados, type = "prob")
    
    if (!positivo %in% colnames(probabilidades)) {
      stop("Classe positiva ausente nas probabilidades: ", positivo)
    }
    
    probabilidade <- probabilidades[, positivo]
    origem <- if (usar_treino) {
      "Previsões no conjunto de treino"
    } else {
      "Previsões nos dados informados"
    }
  }
  
  observado <- factor(observado, levels = niveis)
  
  if (length(observado) == 0L ||
      length(observado) != length(probabilidade) ||
      anyNA(observado) ||
      !is.numeric(probabilidade) ||
      any(!is.finite(probabilidade)) ||
      any(probabilidade < 0 | probabilidade > 1) ||
      any(table(observado) == 0L)) {
    stop("Verifique as respostas e as probabilidades das duas classes.")
  }
  
  predito <- factor(
    ifelse(probabilidade >= limiar, positivo, negativo),
    levels = niveis
  )
  
  cm <- caret::confusionMatrix(
    data = predito,
    reference = observado,
    positive = positivo
  )
  
  roc <- pROC::roc(
    response = observado,
    predictor = probabilidade,
    levels = c(negativo, positivo),
    direction = "<",
    quiet = TRUE
  )
  
  auc <- as.numeric(pROC::auc(roc))
  brier <- mean((probabilidade - as.integer(observado == positivo))^2)
  
  metricas <- data.frame(
    Metrica = c(
      "Acurácia", "Sensibilidade", "Especificidade",
      "Valor Preditivo Positivo", "Valor Preditivo Negativo",
      "Escore F1", "AUC", "Brier"
    ),
    Valor = unname(c(
      cm$overall["Accuracy"],
      cm$byClass[c(
        "Sensitivity", "Specificity",
        "Pos Pred Value", "Neg Pred Value", "F1"
      )],
      auc,
      brier
    ))
  )
  
  dados_roc <- data.frame(
    falso_positivo = 1 - roc$specificities,
    sensibilidade = roc$sensitivities
  )
  
  grafico_roc <- ggplot2::ggplot(
    dados_roc,
    ggplot2::aes(falso_positivo, sensibilidade)
  ) +
    ggplot2::geom_path(colour = "#1565C0", linewidth = 1) +
    ggplot2::geom_abline(
      intercept = 0, slope = 1, linetype = 2, colour = "grey50"
    ) +
    ggplot2::coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
    ggplot2::labs(
      title = paste0("Curva ROC — ", nome),
      subtitle = paste0(
        "AUC = ",
        formatC(auc, format = "f", digits = 4, decimal.mark = ",")
      ),
      x = "1 − Especificidade",
      y = "Sensibilidade"
    ) +
    ggplot2::theme_minimal(base_size = 12)
  
  cat(
    "\n", nome,
    "\n", origem,
    "\nClasse positiva: ", positivo,
    "\nLimiar: ", limiar, "\n",
    sep = ""
  )
  
  cat("\nHiperparâmetros selecionados\n")
  print(parametros, row.names = FALSE)
  
  cat("\nResultados da validação cruzada do ajuste selecionado\n")
  print(resultado_cv, row.names = FALSE)
  
  cat("\nMatriz de confusão\n")
  print(cm$table)
  
  cat("\nMétricas de avaliação — ", origem, "\n", sep = "")
  print(metricas, row.names = FALSE, digits = 4)
  
  print(grafico_roc)
  
  invisible(list(
    hiperparametros = parametros,
    resultado_cv = resultado_cv,
    matriz = cm$table,
    metricas = metricas,
    roc = roc,
    auc = auc,
    brier = brier,
    grafico_roc = grafico_roc
  ))
}

# ROSE com preservação dos fatores
amostrar_rose <- function(x, y) {
  x <- as.data.frame(x)
  variaveis_fator <- names(x)[vapply(x, is.factor, logical(1))]
  niveis <- lapply(x[variaveis_fator], levels)
  ordenadas <- vapply(x[variaveis_fator], is.ordered, logical(1))
  x_rose <- x
  for (nome in variaveis_fator) {
    x_rose[[nome]] <- factor(as.character(x[[nome]]), levels = niveis[[nome]])
  }
  entrada <- x_rose
  entrada$Y <- y
  saida <- ROSE::ROSE(Y ~ ., data = entrada, N = nrow(entrada), p = 0.5)$data
  for (nome in variaveis_fator) {
    saida[[nome]] <- factor(as.character(saida[[nome]]),
                            levels = niveis[[nome]], ordered = ordenadas[[nome]])
  }
  list(
    x = saida[, names(x), drop = FALSE],
    y = factor(as.character(saida$Y), levels = levels(y))
  )
}

sampling_rose <- list(
  name = "ROSE com preservação dos fatores",
  func = amostrar_rose,
  first = TRUE
)


# ==========================================================
# 5.2 SMOTE-NC: variáveis numéricas e categóricas
# ==========================================================
# Valores numéricos são interpolados; categorias permanecem válidas.
# Ordinais são tratadas como categorias nesta adaptação; seus níveis e
# atributo ordered são restaurados, sem supor intervalos numéricos iguais.
# k = 5 exige pelo menos seis casos por classe em cada parte de ajuste.
# Dados ausentes devem ser tratados dentro da reamostragem antes desta etapa.
amostrar_smotenc <- function(x, y) {
  x <- as.data.frame(x)
  stopifnot(!anyNA(x), !anyNA(y), min(table(y)) >= 6)
  fatores <- names(x)[vapply(x, is.factor, logical(1))]
  niveis <- lapply(x[fatores], levels)
  ordenadas <- vapply(x[fatores], is.ordered, logical(1))
  entrada <- x
  for (nome in fatores) {
    entrada[[nome]] <- factor(as.character(x[[nome]]), levels = niveis[[nome]])
  }
  entrada$Y <- y
  saida <- themis::smotenc(entrada, var = "Y", k = 5, over_ratio = 1)
  for (nome in fatores) {
    saida[[nome]] <- factor(as.character(saida[[nome]]),
                            levels = niveis[[nome]], ordered = ordenadas[[nome]])
  }
  list(x = as.data.frame(saida[, names(x), drop = FALSE]),
       y = factor(as.character(saida$Y), levels = levels(y)))
}

sampling_smotenc <- list(
  name = "SMOTE-NC para dados mistos",
  func = amostrar_smotenc,
  first = TRUE
)

#===============================================================================
# 6. SELEÇÃO DE ATRIBUTOS
#===============================================================================

# 6.1 Filtros de baixa variabilidade e correlação entre numéricas

selecionar_filtro <- function(x, y) {
  remover <- caret::nearZeroVar(x, names = TRUE)
  manter <- setdiff(names(x), remover)
  numericas <- manter[vapply(x[manter], is.numeric, logical(1))]
  if (length(numericas) > 1) {
    correlacoes <- cor(x[numericas])
    redundantes <- caret::findCorrelation(correlacoes, cutoff = 0.90, names = TRUE)
    manter <- setdiff(manter, redundantes)
  }
  # Regra prévia para não produzir modelo sem preditores.
  if (length(manter) == 0) manter <- names(x)
  list(atributos = manter, detalhe = list(removidos = setdiff(names(x), manter)))
}
# Correlação é calculada apenas entre variáveis numéricas, não entre
# códigos de categorias. Baixa variabilidade pode remover categorias raras
# relevantes; compare o desempenho e examine o contexto do problema.

# ==========================================================
# 6.2 RFE do caret: seletor por floresta aleatória
# ==========================================================
# A floresta fornece a ordenação para o RFE, mas o classificador final
# continua sendo árvore de decisão. Trata-se de um seletor transferido entre
# modelos, não de um RFE orientado pelas importâncias da árvore final.
funcoes_rfe <- caret::rfFuncs
funcoes_rfe$summary <- caret::twoClassSummary
funcoes_rfe$fit <- function(x, y, first, last, ...) {
  randomForest::randomForest(x = x, y = y, ntree = 200, importance = TRUE)
}
funcoes_rfe$pred <- function(object, x) {
  probabilidades <- as.data.frame(predict(object, x, type = "prob"))
  data.frame(pred = predict(object, x, type = "response"),
             probabilidades, check.names = FALSE)
}

selecionar_rfe <- function(x, y) {
  # Estas três dobras usam apenas os dados recebidos pelo seletor.
  # Dentro de train(), eles são a parte de ajuste de uma dobra externa.
  controle_interno <- rfeControl(
    functions = funcoes_rfe,
    method = "cv",
    number = 3,
    rerank = TRUE,
    returnResamp = "final",
    allowParallel = FALSE
  )
  tamanhos <- sort(unique(pmin(c(5, 10, 15, ncol(x)), ncol(x))))
  ajuste <- caret::rfe(
    x = x, y = y,
    sizes = tamanhos,
    metric = "ROC",
    maximize = TRUE,
    rfeControl = controle_interno
  )
  list(atributos = caret::predictors(ajuste), detalhe = ajuste)
}

# ==========================================================
# 6.3 Boruta: atributos confirmados como relevantes
# ==========================================================
selecionar_boruta <- function(x, y) {
  ajuste <- Boruta::Boruta(x = x, y = y, maxRuns = 100, doTrace = 0)
  manter <- Boruta::getSelectedAttributes(ajuste, withTentative = FALSE)
  # Regra explícita: usar apenas Confirmed. Tentative não é confirmado.
  # Se nenhum atributo for confirmado, manter todos como fallback prévio.
  sem_confirmados <- length(manter) == 0
  if (sem_confirmados) manter <- names(x)
  list(atributos = manter,
       detalhe = list(ajuste = ajuste, fallback_todos = sem_confirmados))
}

# ==========================================================
# 6.4 Árvore com seleção dentro de cada ajuste
# ==========================================================
criar_arvore_com_selecao <- function(seletor, rotulo) {
  force(seletor)
  original <- caret::getModelInfo("rpart", regex = FALSE)[[1]]
  metodo <- original
  metodo$label <- rotulo
  metodo$loop <- NULL
  metodo$fit <- function(x, y, wts, param, lev, last, classProbs, ...) {
    selecao <- seletor(as.data.frame(x), y)
    ajuste <- original$fit(
      x = x[, selecao$atributos, drop = FALSE], y = y,
      wts = wts, param = param, lev = lev, last = last,
      classProbs = classProbs, ...
    )
    ajuste$atributos_selecionados <- selecao$atributos
    ajuste$detalhe_selecao <- selecao$detalhe
    ajuste
  }
  metodo$predict <- function(modelFit, newdata, submodels = NULL) {
    original$predict(modelFit,
                     newdata[, modelFit$atributos_selecionados, drop = FALSE], submodels)
  }
  metodo$prob <- function(modelFit, newdata, submodels = NULL) {
    original$prob(modelFit,
                  newdata[, modelFit$atributos_selecionados, drop = FALSE], submodels)
  }
  metodo
}


plot_calibracao <- function(
    modelo,
    dados,
    resposta = "Y",
    positivo = "bom",
    grupos = 10L,
    titulo = "Calibração no teste — Árvore de decisão"
) {
  observado <- dados[[resposta]]
  if (!is.factor(observado) || nlevels(observado) != 2L ||
      !positivo %in% levels(observado)) {
    stop("A resposta deve ser um fator binário com a classe positiva informada.",
         call. = FALSE)
  }
  
  probabilidades <- stats::predict(modelo, newdata = dados, type = "prob")
  prob <- probabilidades[[positivo]]
  
  if (is.null(prob) || length(prob) != nrow(dados) ||
      anyNA(prob) || anyNA(observado)) {
    stop("Confira as classes observadas e as probabilidades da classe positiva.",
         call. = FALSE)
  }
  
  cal <- caret::calibration(
    observado ~ prob,
    data = data.frame(observado = observado, prob = prob),
    class = positivo,
    cuts = seq(0, 1, length.out = grupos + 1L)
  )
  
  # Retira as faixas sem observações antes de desenhar a linha.
  dados_cal <- cal$data[cal$data$Count > 0, , drop = FALSE]
  
  ggplot2::ggplot(dados_cal, ggplot2::aes(x = midpoint, y = Percent)) +
    ggplot2::geom_abline(
      slope = 1, intercept = 0, linetype = "dashed", colour = "grey50"
    ) +
    (if (nrow(dados_cal) > 1L) {
      ggplot2::geom_line(colour = "#0072B2", linewidth = 1)
    }) +
    ggplot2::coord_equal(xlim = c(0, 100), ylim = c(0, 100)) +
    ggplot2::labs(
      title = titulo,
      subtitle = paste("Classe positiva:", positivo),
      x = "Ponto médio da faixa de probabilidade (%)",
      y = "Percentual observado da classe positiva"
    ) +
    ggplot2::theme_minimal()
}

classificar_teste <- function(modelo, dados,
                              resposta = "Y",
                              positiva = "bom",
                              limiar = 0.50) {
  if (!inherits(modelo, "train")) {
    stop("O modelo deve ser ajustado com caret::train().")
  }
  
  classes <- modelo$levels
  
  if (length(classes) != 2L ||
      length(positiva) != 1L ||
      !positiva %in% classes) {
    stop("Informe uma classe positiva válida para classificação binária.")
  }
  
  if (!resposta %in% names(dados)) {
    stop("A variável resposta não foi encontrada nos dados.")
  }
  
  if (!is.numeric(limiar) || length(limiar) != 1L ||
      !is.finite(limiar) || limiar < 0 || limiar > 1) {
    stop("O limiar deve ser um número entre 0 e 1.")
  }
  
  if (!all(dados[[resposta]] %in% classes)) {
    stop("A resposta contém valores ausentes ou classes desconhecidas.")
  }
  
  # Calcula a probabilidade da classe positiva.
  probabilidades <- predict(
    modelo,
    newdata = dados,
    type = "prob"
  )
  
  prob_positiva <- probabilidades[[positiva]]
  
  if (length(prob_positiva) != nrow(dados) ||
      any(!is.finite(prob_positiva) |
          prob_positiva < 0 | prob_positiva > 1)) {
    stop("As probabilidades devem ser válidas para todas as linhas do teste.")
  }
  
  negativa <- setdiff(classes, positiva)
  
  observado <- factor(dados[[resposta]], levels = classes)
  
  predito <- factor(
    ifelse(prob_positiva >= limiar, positiva, negativa),
    levels = classes
  )
  
  matriz <- table(Predito = predito, Observado = observado)
  
  total <- colSums(matriz)
  erros <- total - diag(matriz)
  
  list(
    prob_positiva = prob_positiva,
    predito = predito,
    matriz = matriz,
    erro_por_classe = data.frame(
      Classe = classes,
      Total = as.integer(total),
      Erros = as.integer(erros),
      Erro_percentual = ifelse(
        total > 0, 100 * erros / total, NA_real_
      ),
      row.names = NULL
    )
  )
}