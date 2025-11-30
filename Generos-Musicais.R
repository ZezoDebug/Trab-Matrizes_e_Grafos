# Lê o arquivo .txt como se fosse um CSV (com separador vírgula)
dados <- read.csv(file.choose(), header = TRUE, sep = ",")

#leitura do dataset
dados

# --- MATRIZ DE INCIDÊNCIA --- # 
# Usamos xtabs para somar os pesos corretamente
matriz_inc <- xtabs(weight ~ from + to, data = dados)

#consultando o tipo da variável com a função class()
class(matriz_inc)

#transformar o tipo do objeto para matriz usando a função unclass()
matriz_inc<-unclass(matriz_inc)

class(matriz_inc)

# Visualiza a matriz de incidência
print(matriz_inc)


# Cada linha é um Aluno que fez a ligação
# Cada coluna é um gênero musical que recebeu a conexão
# Os valores indicam o número de conexões (peso)

# --- MATRIZ DE SIMILARIDADE --- #
# Primeiro fazemos a Transposta da Matriz de Incidência
matriz_sim <- matriz_inc %*% t(matriz_inc) #e "linkamos" com a Matriz Similaridade

matriz_sim
class(matriz_sim)

# Zeramos a Diagonal Principal
diag(matriz_sim)<-0

matriz_sim


# --- MATRIZ DE COCOORÊNCIA --- #
# Primeiro fazemos a Transposta da Matriz de Incidência
matriz_co <- t(matriz_inc) %*% matriz_inc # e "linkamos" com a Matriz Coocorrencia

matriz_co

# Zeramos a Diagonal Principal
diag(matriz_co)<-0

matriz_co

# instalando pacotes
install.packages('igraph')
library('igraph')

grafo_inc<-graph_from_incidence_matrix(matriz_inc, directed = T, mode="out", weighted = T)

grafo_sim <- graph_from_adjacency_matrix(matriz_sim, weighted = T, mode = "undirected")


grafo_co <- graph_from_adjacency_matrix(matriz_co, weighted = T, mode = "undirected")

#desenhando os grafos com a funcao plot
plot(grafo_inc, edge.width=E(grafo_inc)$weight, edge.arrow.size=0.1)

plot(grafo_sim, edge.width=E(grafo_sim)$weight)

plot(grafo_co, edge.width=E(grafo_co)$weight)

# métricas topológicas

# V(grafo)
# identifica as vértices"
V(grafo_sim)

# length(V(grafo))
# obtem o número de vértices"
length(V(grafo_sim))

# identificando as ligações com "E()"
E(grafo_sim)

# ecount(grafo)
# Conta o número total de arestas no grafo
ecount(grafo_sim)

# degree(grafo)
# obtem os graus de vértice"
degree(grafo_sim)

# mean(degree(grafo))
# Calcula o grau médio da rede (média dos valores retornados por degree())
mean(degree(grafo_sim))

# obtendo os pesos do grafo com "E()$weight"
E(grafo_sim)$weight #pesos do grafo

# mean(E(grafo)$weight)
# Calcula a média dos pesos das arestas (força média das conexões)
mean(E(grafo_sim)$weight)

# obtendo a densidade da rede com a função "edge_density()"
edge_density(grafo_sim, loops = FALSE)
