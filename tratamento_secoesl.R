install.packages("RPostgres")  
install.packages("readr") 
install.packages("dplyr") 
install.packages("readxl") 
install.packages("DBI") 

# se ainda não estiver instalado

library(DBI)        # Interface de banco de dados genérica
library(RPostgres)  # Driver específico para PostgreSQL
library(readxl)
library(dplyr)
library(readr)

#carregar tabelas
#df_linha = read_excel("C:/Users/nathanjorge/Desktop/linhas_precarias/02-10/linhas_licitacao.xlsx")
df_sec = read_excel("C:/Users/Thiago/Downloads/Intermun/PontosDeSeção_202509.xlsx")

#selecionei colunas especificas
df <- df_sec %>% select("linha","Código Ponto","soma","Município")

#juntar tabelas
#df <- left_join(df_linha, df_sec, by = "linha")

rm(df_sec)

head(df)

# Exemplo: gerar coluna id sequencial por grupo "cod"
df <- df %>%
  group_by(linha) %>%           # agrupa por código
  mutate(id = row_number()) %>% # cria coluna id sequencial dentro do grupo
  ungroup()    

#alterar nome das colunas
colnames(df)[c(2)] = c('Codigo_Ponto')
colnames(df)[c(3)] = c('extensao')
colnames(df)

df_result <- df %>%
  arrange(linha, id) %>%
  group_by(linha) %>%
  do({
    dados <- .
    n <- nrow(dados)
    res <- data.frame()
    for (i in 1:(n - 1)) {
      for (j in (i + 1):n) {
        soma_ext <- sum(dados$extensao[i:j])
        res <- rbind(
          res,
          data.frame(
            linha = dados$linha[i],
            cod_inicial = dados$Codigo_Ponto[i],
            id_inicial = dados$id[i],
            cod_final = dados$Codigo_Ponto[j],
            id_final = dados$id[j],
            extensao = soma_ext
          )
        )
      }
    }
    res
  }) %>%
  ungroup()

head(df_result)

# Aplicar para cada grupo (cod)
#resultado <- df %>%
  #group_split(cod) %>%
  #lapply(calcula_distancias) %>%
  #bind_rows()

#agrupar
resultado <- resultado %>%
  arrange(linha, origem_id, destino_id)

#retirar notação cientifica
options(scipen = 999)


# Salvar df como CSV
write.csv(df_result,
          file = "C:/Users/Thiago/Downloads/Intermun/secoes.csv",
          row.names = FALSE,   # não salva os números das linhas
          fileEncoding = "UTF-8")  # evita problemas com acentos