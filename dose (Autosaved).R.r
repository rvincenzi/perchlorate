# R 4.2.0
# PARA EXPERIMENTO SUMMER ON MARS - Grupo Quimiosfera
# Scrip para gráficos e análises de dados do experimento Summer on Mars, Ciclo de congelamento e descongelamento

# REGRAS DE ENTRADA: vírgula para decimal, tab para separação de células
# ORDEM DAS COLUNAS: 1. Ponto | 2. Concentração de NaCl | 3. Horas de experimento | 4-7. Contagem de UFC | 8. Fator de correção da diluição | 9. Média corrigida

# ********** PACOTES E BIBLIOTECAS **********
#install.packages('dplyr')
library(dplyr)
#install.packages('janitor')
library(janitor)
#install.packages('ggplot2')
library(ggplot2)
#install.packages('viridis')
library(viridis)
#install.packages('matrixStats')
library(matrixStats)
#install.packages('MASS')
library(MASS)
#install.packages('scales')
library(scales)
#install.packages('tidyverse')
#library(tidyverse)
#install.packages(ggtext)
#library(ggtext)

#diretorio

setwd("/Users/rvincenzi/Documents/USP/Doutorado/Dados/perclorato_concentrações")

#source("/home/rvincenzi/Documents/USP-Pós/Projeto Summer on Mars/redacao cientifica/summer.R")

# ********** LEITURA E PRÉ-PROCESSAMENTO **********


# Função para calcular média corrigida
calc_media_corrigida <- function(data, col_indices) {   # col_indices -> numero de gotas (ou seja, de colunas de ufc)
  #n_col <- length(col_indices)
  ufc <- as.matrix(data[, col_indices]) #vou pegar só as colunas de ufc
  media_ufc <- rowMeans(ufc, na.rm = TRUE)
  media_corrigida <- media_ufc * data$dil * 100 #multiplico por 100 no final pq quero o resultado em ml
  return(media_corrigida)
}


# Função para calcular desvio padrão
calc_desvio_padrao <- function(data, col_indices) {     # col_indices -> numero de gotas (ou seja, de colunas de ufc)
  data_ufc <- as.matrix(data[, col_indices])
  sd <- rowSds(data_ufc, na.rm = TRUE)
  se <- sd / sqrt(3)
  return(se)
}

# Função para calcular erro associado
calc_erro_associado <- function(data, se) {
  erro <- (data$dil) * se * 100          #multiplico por 100 no final pq quero o resultado em ml
  return(erro)
}


dose <- read.table('dose.tsv', sep = '\t', dec = ',', header = TRUE, fill = TRUE)

rep1 <- filter(dose, rep == "1")

rep2 <- filter(dose, rep == "2")

rep3 <- filter(dose, rep == "3")


rep1_0 <- filter(rep1, dose == "0")

rep2_0 <- filter(rep2, rep == "2")

rep3_0 <- filter(rep3, rep == "3")


col_indices <- c(4, 5, 6, 7)


mc_rep1 <- calc_media_corrigida(rep1, col_indices)
mc_rep2 <- calc_media_corrigida(rep2, col_indices)
mc_rep3 <- calc_media_corrigida(rep3, col_indices)


# Cálculo do desvio padrão
sd_rep1 <- calc_desvio_padrao(rep1, col_indices)
sd_rep2 <- calc_desvio_padrao(rep2, col_indices)
sd_rep3 <- calc_desvio_padrao(rep3, col_indices)


# Cálculo do erro associado
se_rep1 <- calc_erro_associado(rep1, sd_rep1)
se_rep2 <- calc_erro_associado(rep2, sd_rep2)
se_rep3 <- calc_erro_associado(rep3, sd_rep3)


# Criação dos vetores com médias corrigidas do ponto zero
mc0_rep1 <- c(mc_rep1[1], mc_rep1[7], mc_rep1[13], mc_rep1[19], mc_rep1[25], mc_rep1[31])
mc0_rep2 <- c(mc_rep2[1], mc_rep2[7], mc_rep2[13], mc_rep2[19], mc_rep2[25], mc_rep2[31])
mc0_rep3 <- c(mc_rep3[1], mc_rep3[7], mc_rep3[13], mc_rep3[19], mc_rep3[25], mc_rep3[31])



# Cálculo do erro padrão para o ponto zero
sd0_rep1 <- c(sd_rep1[1], sd_rep1[7], sd_rep1[13], sd_rep1[19], sd_rep1[25], sd_rep1[31])
sd0_rep2 <- c(sd_rep2[1], sd_rep2[7], sd_rep2[13], sd_rep2[19], sd_rep2[25], sd_rep2[31])
sd0_rep3 <- c(sd_rep3[1], sd_rep3[7], sd_rep3[13], sd_rep3[19], sd_rep3[25], sd_rep3[31])



# Cálculo do erro associado para o ponto zero
se0_rep1 <- c(se_rep1[1], se_rep1[7], se_rep1[13], se_rep1[19], se_rep1[25], se_rep1[31])
se0_rep2 <- c(se_rep2[1], se_rep2[7], se_rep2[13], se_rep2[19], se_rep2[25], se_rep2[31])
se0_rep3 <- c(se_rep3[1], se_rep3[7], se_rep3[13], se_rep3[19], se_rep3[25], se_rep3[31])


# Cálculo das médias, sobrevivência e erros
media <- rowMeans(cbind(mc_rep1, mc_rep2, mc_rep3), na.rm = TRUE)
media0 <- rowMeans(cbind(mc0_rep1, mc0_rep2, mc0_rep3), na.rm = TRUE)

um <- c(media0[1],media0[1],media0[1],media0[1],media0[1],media0[1])
dois <- c(media0[2],media0[2],media0[2],media0[2],media0[2],media0[2])
tres <- c(media0[3],media0[3],media0[3],media0[3],media0[3],media0[3])
quatro <- c(media0[4],media0[4],media0[4],media0[4],media0[4],media[4])
cinco <- c(media0[5],media0[5],media0[5],media0[5],media0[5],media0[5])
seis <- c(media0[6],media0[6],media0[6],media0[6],media0[6],media0[6])

media_controle <- c(um, dois, tres, quatro, cinco, seis)

sob <- media / media_controle


erro <- sqrt(rowSums(cbind((1/4 * se_rep1)^2, (1/4 * se_rep2)^2, (1/4 * se_rep3)^2), na.rm = TRUE))
#erro0 <- sqrt(rowSums(cbind((1/4 * se0_rep1)^2, (1/4 * se0_rep2)^2, (1/4 * se0_rep3)^2), na.rm = TRUE)) -> Preciso corrigir o erro0
erro_sob <- sqrt((sob^2) * (((erro / media)^2) + ((erro0 / media0)^2)))


# dataframe completo

conc <- rep1$dose   
isolados <- rep1$Isolados   

sob_graf <- cbind.data.frame(isolados, conc, sob)   #Junta todos os dados necessários pro gráfico num único data frame

write.table(sob_graf, file='sob.tsv', quote=FALSE, sep='\t', col.names = NA)

bruto_graf <- cbind.data.frame(isolados, conc, media, erro) 


log10_minor_break = function (...){
  function(x) {
    minx         = floor(min(log10(x), na.rm=T))-1;
    maxx         = ceiling(max(log10(x), na.rm=T))+1;
    n_major      = maxx-minx+1;
    major_breaks = seq(minx, maxx, by=1)
    minor_breaks =
      rep(log10(seq(1, 9, by=1)), times = n_major)+
      rep(major_breaks, each = 9)
    return(10^(minor_breaks))
  }
}


bruto<- ggplot(bruto_graf, aes(x=conc, y=media)) +
    geom_point(size=1, color="#CC0000")+
    geom_line(size=.7, color="#CC0000")+
    geom_errorbar(aes(ymin=media-erro, ymax=media+erro), width=0.05, size=.5, color="#CC0000")+
    theme_bw()+
    labs(x='Concentration (mol.L-1)', y='CFU/ml', color='')+
    facet_wrap(~isolados)+ #multi plot
    theme(
      panel.grid.major = element_line(size=.5),
      panel.grid.minor = element_line(size=.2)) +
    #scale_color_manual(values = c("gray51", "black")) +
    #  legend.title = element_text(size=12, family='mono'),
    #  legend.text = element_text(size = 10, family='sans'),
    #  axis.text = element_text(colour = 'black', size=10, family='sans'),
    #  axis.title = element_text(size=12, family='sans'))+
    scale_y_log10(#limits = c(10, NA),
                   labels = trans_format("log10", math_format(10^.x)),
                   breaks=trans_breaks("log10", function(x) 10^x, n=8)
                   #minor_breaks=log10_minor_break()
                   )+
    scale_x_continuous(breaks = c(0, 0.2, 0.3, 0.5, 0.7, 1.0))

bruto

ggsave("dose_ufc_artigo.png")  

library(ggplot2)
library(scales)

bruto_graf <- bruto_graf %>%
  mutate(conc = factor(conc, levels = c(0, 0.2, 0.3, 0.5, 0.7, 1.0)))  # define ordem das barras

bruto_graf <- bruto_graf %>%
  filter(!is.na(conc)) %>%
  mutate(conc = factor(conc, levels = c(0, 0.2, 0.3, 0.5, 0.7, 1.0)))


bruto_barras <- ggplot(bruto_graf, aes(x = conc, y = media)) +
  geom_col(fill = "#31688e", color = "black", width = 0.6, alpha = 0.8) +  # gráfico de barras
  geom_errorbar(aes(ymin = media - erro, ymax = media + erro),
                width = 0.1, size = 0.5, color = "black") +
  theme_bw() +
  labs(x = 'Concentration (mol.L-1)', y = 'CFU/ml') +
  facet_wrap(~isolados) +
  scale_y_log10(
    labels = trans_format("log10", math_format(10^.x)),
    breaks = trans_breaks("log10", function(x) 10^x, n = 8)
  )

bruto_barras

ggsave(
  filename = "barra_dose_ufc_artigo.png",
  plot = bruto_barras,
  width = 12,      # largura em polegadas
  height = 9,      # altura em polegadas
  dpi = 600        # alta resolução
)

