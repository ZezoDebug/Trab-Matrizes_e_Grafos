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
