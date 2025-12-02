#Leitura do dataset
Dados_Grafo<-read.csv(file.choose(),header = TRUE,sep = ",")
Dados_Grafo

#Matriz de incidência
matriz_inc<-xtabs(weight~from+to,data=Dados_Grafo)
class(matriz_inc)

#Transformar o tipo em matriz
matriz_inc<-unclass(matriz_inc)
class(matriz_inc)

print(matriz_inc)

#Matriz de similaridade S=GXGt
S<-matriz_inc%*%t(matriz_inc)
print(S)

#Zerando a diagonal principal
diag(S)<-0
print(S)

#Matriz de coocorrência C=GtXG
c<-t(matriz_inc)%*%matriz_inc
print(c)

#Zerando a diagonal principal
diag(c)<-0
print(c)

#Gerando os Grafos

install.packages('igraph')
library('igraph')

grafo_inc<-graph_from_biadjacency_matrix(matriz_inc,directed=T,mode="out",weighted=T)

grafo_sim<-graph_from_adjacency_matrix(S,weighted=T,mode="undirected")

grafo_co<-graph_from_adjacency_matrix(c,weighted=T,mode="undirected", diag = FALSE)
 
#Visualização dos Grafos

plot(grafo_inc, edge.width=E(grafo_inc)$weight, edge.arrow=0.01)
plot(grafo_sim, edge.width=E(grafo_sim)$weigth)
plot(grafo_co, edge.width=E(grafo_co)$weigth)

# ----------------------------

#A função 'edge_density()' calcula a densidade do grafo
#A densidade de um grafo é a razão entre o número de arestas existentes e o número total máximo de arestas possíveis.
#Densidade do Grafo de Incidência
densidade_inc <- edge_density(grafo_inc, loops = FALSE)

#Densidade do Grafo de Similaridade (Pessoa-Pessoa)
densidade_sim <- edge_density(grafo_sim, loops = FALSE)

#Densidade do Grafo de Coocorrência (Comida-Comida)
densidade_co <- edge_density(grafo_co, loops = FALSE)

#Imprimir resultados
print(paste("Densidade Grafo Incidência (Pessoa x Comida):", densidade_inc))
print(paste("Densidade Grafo Similaridade (Pessoa-Pessoa):", densidade_sim))
print(paste("Densidade Grafo Coocorrência (Comida-Comida):", densidade_co))

#--- 

#Média de ESCOLHAS feitas por Pessoa (Grau de Saída)
grau_medio_inc_out <- mean(degree(grafo_inc, mode="out"))
print(paste("Grau Médio de Saída (Pessoas):", grau_medio_inc_out))

#Média de VEZES que uma Comida é escolhida (Grau de Entrada)
grau_medio_inc_in <- mean(degree(grafo_inc, mode="in"))
print(paste("Grau Médio de Entrada (Comidas):", grau_medio_inc_in))

#Grafo de Similaridade (Pessoa-Pessoa)

# Média de pessoas com gostos em comum.
grau_medio_sim <- mean(degree(grafo_sim))
print(paste("Grau Médio Similaridade (Pessoas):", grau_medio_sim))

#Grafo de Coocorrência (Comida-Comida)

#Média de outras comidas que coocorrem na escolha.
grau_medio_co <- mean(degree(grafo_co))
print(paste("Grau Médio Coocorrência (Comidas):", grau_medio_co))

#---
#Grafo de Similaridade (Pessoa-Pessoa)
#Indica, em média, a força total dos gostos em comum que 
#cada pessoa compartilha com o resto do grupo.

grau_sim <- degree(grafo_sim)
forca_sim <- strength(grafo_sim)

# força média por conexão
conectividade_media_sim <- forca_sim / grau_sim

# média geral
conectividade_media_sim_geral <- mean(conectividade_media_sim, na.rm = TRUE)

print(paste("Força de Conectividade Média (Similaridade Pessoas):",
            conectividade_media_sim_geral))

#Grafo de Coocorrência(Comida-Comida)
grau_co <- degree(grafo_co)
print(grau_co)
forca_co <- strength(grafo_co)
print(forca_co)

# força média por conexão
conectividade_media_co <- forca_co / grau_co

# média geral
conectividade_media_co_geral <- mean(conectividade_media_co, na.rm = TRUE)

print(paste("Força de Conectividade Média (Coocorrência Comidas):",
            conectividade_media_co_geral))

#---Visualização Personalizada---
#Instalando a biblioteca visNetwork
install.packages('visNetwork')
library(visNetwork)

#Convertendo objeto igraph para objeto VIS
vis_inc <- toVisNetworkData(grafo_inc) #grafo da matriz de incidência

vis_sim <- toVisNetworkData(grafo_sim) #grafo da matriz de similaridade

vis_co <- toVisNetworkData(grafo_co) #grafo da matriz de coocorrência

#Cria dataframes simples de nós extraindo o ID e o rótulo (label) dos dados convertidos.
node_inc<-data.frame("id"=vis_inc$nodes$id, "label"=vis_inc$nodes$label)

node_sim<-data.frame("id"=vis_sim$nodes$id, "label"=vis_sim$nodes$label)

node_co<-data.frame("id"=vis_co$nodes$id, "label"=vis_co$nodes$label)

#Fazendo a identificação das ligações das matrizes 
#Cria dataframes de ligações, extraindo-os dos dados convertidos.
links_inc<-as.data.frame(vis_inc$edges) #incidencia
links_sim<-as.data.frame(vis_sim$edges) #similaridade
links_co<-as.data.frame(vis_co$edges) #coocorrencia

#renomeando de weight para width para leitura do visNetwork
colnames(links_inc)[3]<-'width'

colnames(links_sim)[3]<-'width'

colnames(links_co)[3]<-'width'

#ver as matrizes
#gera as vizualizações interativas dos grafos de incidencia, similaridade e coocorrencia
visNetwork(node_inc, links_inc) %>% 
  visOptions(highlightNearest = TRUE, nodesIdSelection = TRUE) %>%
  visEdges(arrows = "to") %>%  #somente se for direcionado!
  visIgraphLayout(layout ="layout_with_fr")

visNetwork(node_sim, links_sim) %>% 
  visOptions(highlightNearest = TRUE, nodesIdSelection = TRUE) %>%
  visIgraphLayout(layout ="layout_with_fr")

visNetwork(node_co, links_co) %>% 
  visOptions(highlightNearest = TRUE, nodesIdSelection = TRUE) %>%
  visIgraphLayout(layout ="layout_with_fr")

