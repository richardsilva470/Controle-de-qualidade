# Dados Gerais ------------------------------------------------------------

# Vetor com os dados da Turma A
dados = c(
  4.2, 2.6, 4.3, 3.5, 3, 5.4, 3.3, 3.1,3.5, 3.3, 3.6, 4,  3.7, 4.6, 3.6, 4,
  4.3, 4.7, 5.6, 3.4,5.6, 2.8, 3.9, 4.1,5.4, 3.9, 4.5, 3.8,3.8, 3.9, 2.9, 3.8,
  4.9, 4.7, 4.5, 4.1,4.1, 2.8, 5.9, 4.7,5, 5.5, 3.5, 3.7,4.1, 2.9, 3.1, 2.3,
  4.9, 4.5, 2.9, 5.8,3.8, 2.4, 4.5, 3.1,4.3, 3.7, 3, 4,4.1,3.3, 2.7, 4.6,
  4.2, 3.7, 2.4, 4.5,3.1, 3.5, 2.7, 4.4,2.8, 2.7, 3.5, 5.2,5.7, 4.2, 5.1, 3.1,5.3, 5.8, 6, 5.7,
  5.9, 5.5, 6.9, 5.3,6.5, 6.3, 5.3, 5.1,5.7, 5.7, 6.2, 5.5,6.4, 6, 5.7, 6.1,
  6.4, 5.8, 6.7, 5.7,5.7, 6, 5.9, 5.9,6.1, 5.7, 5.6, 5.8,6.3, 7, 5.3, 5.7,
  5.9, 5.7, 6.6, 5.8,6.7, 5.9, 6.1, 5.8,5.7, 5.7, 6.5, 5.6,5.8, 6.1, 5.4, 6.4,
  6.4, 6.7, 6.3, 6.8,6, 5.8, 6.2, 5,6.5, 4.9, 5.7, 4.6,5.4, 4.9, 5.7, 5.7,
  5.6, 5.8, 5.3, 5.1,6.1, 6.2, 6.2, 5.9,5.1, 5.3, 6.2, 5.4)



range(dados)

library(fdth)
length(dados)



tabela <- fdt(dados, 
              start = 1.5, 
              end = 8, 
              h = 0.47)
tabela
plot(tabela)
abline(v=3.5, col="red")
abline(v=6.5, col="red")
abline(v=5, col="blue")
text(x = 3.5, y = 20, 
     labels = "LIE")
text(x = 5, y = 20, 
     labels = "VN")
text(x = 6.5, y = 20, 
     labels = "LSE")


# Turma A -----------------------------------------------------------------


turmaA <- c(4.2, 2.6, 4.3, 3.5, 3, 5.4, 3.3, 3.1, 3.5, 3.3, 3.6, 4, 3.7, 4.6, 3.6, 4,
            4.3, 4.7, 5.6, 3.4, 5.6, 2.8, 3.9, 4.1, 5.4, 3.9, 4.5, 3.8, 3.8, 3.9, 2.9, 3.8,
            4.9, 4.7, 4.5, 4.1, 4.1, 2.8, 5.9, 4.7, 5, 5.5, 3.5, 3.7, 4.1, 2.9, 3.1, 2.3,
            4.9, 4.5, 2.9, 5.8, 3.8, 2.4, 4.5, 3.1, 4.3, 3.7, 3, 4, 4.1, 3.3, 2.7, 4.6,
            4.2, 3.7, 2.4, 4.5, 3.1, 3.5, 2.7, 4.4, 2.8, 2.7, 3.5, 5.2, 5.7, 4.2, 5.1, 3.1)




range(turmaA)

library(fdth)
length(turmaA)



tabela <- fdt(turmaA, 
              start = 1.5, 
              end = 7, 
              h = 0.45)
tabela
plot(tabela)
abline(v=3.5, col="red")
abline(v=6.5, col="red")
abline(v=5, col="blue")
text(x = 3.5, y = 10, 
     labels = "LIE")
text(x = 5, y = 10, 
     labels = "VN")
text(x = 6.5, y = 10, 
     labels = "LSE")


### calculando a média a partir da classes 

limites <- strsplit(gsub("\\[|\\]|\\)|\\(", "", tabela[["table"]][["Class limits"]]), ",")
lim_inf <- as.numeric(sapply(limites, function(x) x[1]))
lim_sup <- as.numeric(sapply(limites, function(x) x[2]))
# Calcular a marca de classe
pm <- (lim_inf + lim_sup) / 2

# Frequências absolutas
freq <- tabela[["table"]][["f"]]

# Média ponderada
media_ponderada <- sum(pm * freq) / sum(freq)
media_ponderada
abline(v=media_ponderada, col="green")
text(x = 3.955625, y = 10, 
     labels = expression(bar(x)))

## Desvio padrão a partir da classe


s2<- (sum(pm^2 * freq)-((sum(pm * freq))^2/sum(freq)))/(sum(freq)-1)
s<-sqrt(s2)
s
# 1º passo: calcular a proporção de itens não defeituosos: X~N(81,5;3,82^2)

#especifiçãoes
li<-3.5; ls<-6.5 ;x<-5
m<-media_ponderada

z1<-(li-m)/s; z1
z2<-(ls-m)/s; z2
# p -> não defeituosos
p<-pnorm(q = 2.84, mean = 0, sd = 1) - pnorm(q = -0.5, mean = 0, sd = 1)
p
# p1-> defeituosos
p1<-(1-p)*100; p1

## da forma que está o processo está com 31,07% são de itens defeituosos 

# agora se o processo estivesse trabalhando em cima do valor nominal. x_barra=5.
#especifiçãoes
li<-3.5; ls<-6.5 ;x<-5
m<-media_ponderada

z1<-(li-x)/s; z1
z2<-(ls-x)/s; z2
# p -> não defeituosos
p<-pnorm(q = 1.678845, mean = 0, sd = 1) - pnorm(q = -1.678845, mean = 0, sd = 1)
p
# p2-> defeituosos
p2<-(1-p)*100; p2


#com a média que realmente deveria ser o itens defeituosos são 9,31%


# ganho 
at<-p1
dp<-p2
g<-(p1-p2)/p1*100; g

#Tendo um ganho de 70,01% no ajuste da média 

# Turma B -----------------------------------------------------------------

turmaB <- c(
  5.3, 5.8, 6, 5.7,5.9, 5.5, 6.9, 5.3, 6.5, 6.3, 5.3, 5.1,5.7, 5.7, 6.2, 5.5,
  6.4, 6, 5.7, 6.1, 6.4, 5.8, 6.7, 5.7, 5.7, 6, 5.9, 5.9, 6.1, 5.7, 5.6, 5.8,
  6.3, 7, 5.3, 5.7, 5.9, 5.7, 6.6, 5.8, 6.7, 5.9, 6.1, 5.8, 5.7, 5.7, 6.5, 5.6,
  5.8, 6.1, 5.4, 6.4, 6.4, 6.7, 6.3, 6.8, 6, 5.8, 6.2, 5, 6.5, 4.9, 5.7, 4.6,
  5.4, 4.9, 5.7, 5.7, 5.6, 5.8, 5.3, 5.1, 6.1, 6.2, 6.2, 5.9, 5.1, 5.3, 6.2, 5.4)


range(turmaB)

library(fdth)
length(turmaB)



tabela <- fdt(turmaB, 
              start = 3, 
              end = 8, 
              h = 0.45)
tabela
plot(tabela)
abline(v=3.5, col="red")
abline(v=6.5, col="red")
abline(v=5, col="blue")
text(x = 3.5, y = 20, 
     labels = "LIE")
text(x = 5, y = 20, 
     labels = "VN")
text(x = 6.5, y = 20, 
     labels = "LSE")



### calculando a média a partir da classes 

limites <- strsplit(gsub("\\[|\\]|\\)|\\(", "", tabela[["table"]][["Class limits"]]), ",")
lim_inf <- as.numeric(sapply(limites, function(x) x[1]))
lim_sup <- as.numeric(sapply(limites, function(x) x[2]))
# Calcular a marca de classe
pm <- (lim_inf + lim_sup) / 2

# Frequências absolutas
freq <- tabela[["table"]][["f"]]

# Média ponderada
media_ponderada <- sum(pm * freq) / sum(freq)
media_ponderada
abline(v=media_ponderada, col="green")
text(x = 5.9325, y = 20, 
     labels = expression(bar(x)))

## Desvio padrão a partir da classe


s2<- (sum(pm^2 * freq)-((sum(pm * freq))^2/sum(freq)))/(sum(freq)-1)
s<-sqrt(s2)
s
# 1º passo: calcular a proporção de itens não defeituosos: X~N(81,5;3,82^2)

#especifiçãoes
li<-3.5; ls<-6.5 ;x<-5
m<-media_ponderada

z1<-(li-m)/s; z1
z2<-(ls-m)/s; z2
# p -> não defeituosos
p<-pnorm(q = 1.158848, mean = 0, sd = 1) - pnorm(q = -4.96722, mean = 0, sd = 1)
p

# p1-> defeituosos
p1<-(1-p)*100; p1


## da forma que está o processo está com 12,32% de itens defeituosos 

# agora se o processo estivesse trabalhando em cima do valor nominal. x_barra=5.
#especifiçãoes
li<-3.5; ls<-6.5 ;x<-5
m<-media_ponderada

z1<-(li-x)/s; z1
z2<-(ls-x)/s; z2
# p -> não defeituosos
p<-pnorm(q = 3.063034, mean = 0, sd = 1) - pnorm(q = -3.063034, mean = 0, sd = 1)
p
# p2-> defeituosos
p2<-(1-p)*100; p2

#com o ajuste da média essa porcentagem cai para 0,21%

# ganho 
at<-p1
dp<-p2
g<-(p1-p2)/p1*100; g

#Tendo um ganho de 98,22% na produção 

