# install.packages(c("plumber", "randomForest", "jsonlite"))

library(plumber)
library(randomForest)
library(jsonlite)

# ==========================================
# CARREGAR DADOS
# ==========================================

jurimetria <- read.csv(
  "C:/Users/202203377701/Downloads/dados_jurimetria.csv",
  fileEncoding = "UTF-8",
  stringsAsFactors = TRUE
)

# ==========================================
# TREINAR MODELO
# ==========================================

set.seed(123)

modelo <- randomForest(
  resultado ~ area +
    valor_acao +
    tipo_parte_autora +
    ente_publico_reu +
    advogado_especializado +
    foro,
  data = jurimetria
)

# ==========================================
# API PLUMBER
# ==========================================

#* Verificar API
#* @get /health
function() {
  return(list(
    status = "online"
  ))
}

#* Classificar processo judicial
#* @param area:string Área do processo
#* @param valor_acao:double Valor da ação
#* @param tipo_parte_autora:string Tipo da parte autora
#* @param ente_publico_reu:string Réu é ente público?
#* @param advogado_especializado:string Possui advogado especializado?
#* @param foro:string Foro do processo
#* @post /predict
#* @serializer json
function(
    area,
    valor_acao,
    tipo_parte_autora,
    ente_publico_reu,
    advogado_especializado,
    foro
) {
  
  novo <- data.frame(
    area = factor(area, levels = levels(jurimetria$area)),
    
    valor_acao = as.numeric(valor_acao),
    
    tipo_parte_autora = factor(
      tipo_parte_autora,
      levels = levels(jurimetria$tipo_parte_autora)
    ),
    
    ente_publico_reu = factor(
      ente_publico_reu,
      levels = levels(jurimetria$ente_publico_reu)
    ),
    
    advogado_especializado = factor(
      advogado_especializado,
      levels = levels(jurimetria$advogado_especializado)
    ),
    
    foro = factor(
      foro,
      levels = levels(jurimetria$foro)
    )
  )
  
  previsao <- predict(modelo, novo)
  
  return(list(
    area = area,
    valor_acao = valor_acao,
    previsao = as.character(previsao)
  ))
}