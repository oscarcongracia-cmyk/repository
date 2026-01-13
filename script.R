###############  ANÁLISE EXPLORATORIA DE oSCAR  #################
# Carregar pacotes necessários
library(readxl)
library(dplyr)
library(ggplot2)
library(vegan)
library(lme4)
library(glmmTMB)
library(patchwork)
library(viridis)
library(tidyr)
library(stringr)
library(writexl)

#1 Importar dados
#Dados da planilha tamanho da arvore
Dadosto <- read_excel("C:\\Users\\oskr_\\Desktop\\analise disciplina\\tamanho da arvore.xlsx")


#Dados da planilha dados totais 
Dados <- read_excel("C:\\Users\\oskr_\\Desktop\\analise disciplina\\dados_totais.xlsx")

# Visualizar estrutura dos dados

str(Dados)
head(Dados)
str(Dadosto)
head(Dadosto)


#Corrigir o nome da coluna REGIÃO
names(Dadosto)[names(Dadosto) == "REGIÃO"] <- "REGIAO"

# Primeiro, definir o mapeamento das regiões
regiao_map <- c("B" = "Belmonte", "I" = "Ilhéus", "U" = "Una")

# Criar chaves únicas em ambos os dataframes
Dados$CHAVE <- paste(Dados$REGIAO, Dados$ID_SITIO, Dados$BLOCO, Dados$TRATAMENTO, sep = "_")

# Para Dadosto, precisamos converter os nomes completos para códigos primeiro
# Criar mapeamento reverso
reverse_map <- c("Belmonte" = "B", "Ilhéus" = "I", "Una" = "U")

# Adicionar coluna com código da região em Dadosto
Dadosto$REGIAO_CODE <- reverse_map[Dadosto$REGIAO]
# Agora criar a chave em Dadosto
Dadosto$CHAVE <- paste(Dadosto$REGIAO_CODE, Dadosto$ID_SITIO, Dadosto$BLOCO, Dadosto$TRATAMENTO, sep = "_")

# Verificar as chaves
cat("Primeiras chaves em Dados:", head(Dados$CHAVE), "\n")
cat("Primeiras chaves em Dadosto:", head(Dadosto$CHAVE), "\n")

# Verificar correspondências
chaves_comuns <- intersect(Dados$CHAVE, Dadosto$CHAVE)
cat("Chaves em comum:", length(chaves_comuns), "de", length(unique(Dados$CHAVE)), "\n")
cat("Exemplo de chaves comuns:", head(chaves_comuns), "\n")

# Fazer o merge
Dados <- merge(Dados, Dadosto[, c("CHAVE", "VOLUME")], by = "CHAVE", all.x = TRUE)

# Verificar resultado
cat("Resumo do VOLUME após merge:\n")
print(summary(Dados$VOLUME))
cat("NAs no VOLUME:", sum(is.na(Dados$VOLUME)), "de", nrow(Dados), "observações\n")


# Calcular ABUNDÂNCIA RELATIVA para todas as colunas de contagem

# Lista de todas as colunas que representam contagens de artrópodes
colunas_abundancia <- c("TOTAL", "ARANEAE", "COLEOPTERA", "THYSANOPTERA", "PSOCOPTERA",
                        "HYMENOPTERA", "ORTHOPTERA", "HEMIPTERA", "LEPIDOPTERA")

# Função para calcular abundância relativa
calcular_ab_rel <- function(abundancia, volume) {
  return(abundancia / volume)
}

# Aplicar a função para todas as colunas de abundância em 'Dados'
for (col in colunas_abundancia) {
  nova_col <- paste0(col, "_REL")
  Dados[[nova_col]] <- calcular_ab_rel(Dados[[col]], Dados$VOLUME)
}
# Calcular abundância relativa para Fitófagos
# Supondo que Dadosto tenha as mesmas colunas de Dados, mais as específicas de fitófagos
colunas_dados <- c("FITOFAGO_total", "HEMfit", "COLfit", "P_ornata")

for (col in colunas_dados) {
  nova_col <- paste0(col, "_REL")
  Dados[[nova_col]] <- calcular_ab_rel(Dados[[col]], Dados$VOLUME)
}


############### VERIFICAÇÃO DO VOLUME POR TRATAMENTO #################

# Análise descritiva do volume por tratamento
volume_por_tratamento <- Dados %>%
  group_by(TRATAMENTO) %>%
  summarise(
    Media_Volume = mean(VOLUME, na.rm = TRUE),
    DP_Volume = sd(VOLUME, na.rm = TRUE),
    Mediana_Volume = median(VOLUME, na.rm = TRUE),
    N = n()
  )

print("Volume por tratamento:")
print(volume_por_tratamento)

# Teste estatístico para diferenças no volume entre tratamentos
# ANOVA para verificar se há diferenças significativas
anova_volume <- aov(VOLUME ~ TRATAMENTO, data = Dados)
cat("\n=== ANOVA do Volume por Tratamento ===\n")
print(summary(anova_volume))

# Teste post-hoc se a ANOVA for significativa
if (summary(anova_volume)[[1]]$'Pr(>F)'[1] < 0.05) {
  cat("\n=== Teste Post-Hoc (Tukey HSD) ===\n")
  print(TukeyHSD(anova_volume))
}

# Correlação entre volume e abundância total relativa
cor_test <- cor.test(Dados$VOLUME, Dados$TOTAL_REL, method = "pearson")
cat("\n=== Correlação entre Volume e Abundância Total Relativa ===\n")
print(cor_test)


################# 2. ESTATÍSTICAS DESCRITIVAS BÁSICAS################################
#####################################################################################
Esta.Trata<-Dados
Esta.Trata %>%
  group_by(TRATAMENTO) %>%
  summarise(
    Media = mean(TOTAL_REL),           
    Mediana = median(TOTAL_REL),       
    Desvio_Padrao = sd(TOTAL_REL),     
    Minimo = min(TOTAL_REL),           
    Maximo = max(TOTAL_REL),           
    N = n()
  )

print(Esta.Trata)


# Abundância relativa por tratamento 
abun_total_rel <- Dados %>%
  group_by(TRATAMENTO) %>%
  summarise(Abundancia_Total_Rel = sum(TOTAL_REL))

print(abun_total_rel)


# Análise descritiva por tratamento 
media_var_total_rel <- Dados %>%      
  group_by(TRATAMENTO) %>%
  summarise(
    Media = mean(TOTAL_REL, na.rm = TRUE),      
    Variancia = var(TOTAL_REL, na.rm = TRUE), 
    Razao = Variancia / Media  # Razão variância/média
  )
print(media_var_total_rel) 


################# 3. BINOMIAL NEGATIVA (assumindo superdispersão)#############################
##############################################################################################
############ Abundancia Relativa 
boxplot(TOTAL_REL~TRATAMENTO,Dados)
#glmm0_total <- glmmTMB(
#  TOTAL_REL ~ TRATAMENTO + (1|REGIAO/ID_SITIO),  # Hierarquia: Sítios aninhados em regiões
#  data = Dados,
#  family = nbinom2  # Variância = μ + μ²/θ
#)
# Resultados do modelo
#summary(glmm0_total) # efeito significativo dos tratamento sobre a abundância de aranhas
glmm1_total_sitio <- glmmTMB(
  TOTAL_REL ~ TRATAMENTO + (1 | ID_SITIO),  # Efeito aleatório: apenas Sítios
  data = Dados,
  family = nbinom2  # Variância = μ + μ²/θ
)

# Resultados do modelo
summary(glmm1_total_sitio) # efeito significativo dos tratamento sobre a abundância de aranhas

############ RIQUEZA DE ORDENS
Dados$RIQUEZA <- rowSums(Dados[, ordens] > 0)

# Verificar se a coluna foi criada corretamente
head(Dados$RIQUEZA) # Mostra os primeiros valores
summary(Dados$RIQUEZA) # Mostra um resumo (mínimo, máximo, média, etc.)
table(Dados$RIQUEZA)

# GRAFICOS
boxplot(RIQUEZA~TRATAMENTO,Dados)

# Gráfico de dispersão entre Abundância de Aranhas e Riqueza de Ordens
plot(RIQUEZA ~ ARANEAE, 
     data = Dados, 
     main = "Relação entre Abundância de Aranhas e Riqueza de Ordens",
     xlab = "Número de indivíduos de Araneae (Aranhas)",
     ylab = "Riqueza de Ordens de Artrópodes",
     pch = 16,        # Usa pontos sólidos
     col = "darkblue" # Cor dos pontos
)

# Histograma
hist(Dados$RIQUEZA,
     main = "Distribuição da Riqueza de Ordens",
     xlab = "Número de Ordens por Amostra",
     ylab = "Frequência",
     col = "lightblue",
     border = "black",
     breaks = 10)  # Controla o número de barras

# Teste de Shapiro-Wilk para normalidade da variável RIQUEZA
shapiro.test(Dados$RIQUEZA)

# Modelo com estrutura hierárquica completa (Região/Sítio) - Poisson
#glmm0.riqueza <- glmmTMB(
#  RIQUEZA ~ TRATAMENTO + (1|REGIAO/ID_SITIO),
#  data = Dados,
#  family = poisson  # Distribuição Poisson para dados de contagem
#)
#summary(glmm0.riqueza )

# Modelo com apenas ID_SITIO como efeito aleatório - Poisson
glmm1.riqueza <- glmmTMB(
  RIQUEZA ~ TRATAMENTO + (1|ID_SITIO),
  data = Dados,
  family = poisson
)
summary(glmm1.riqueza )

################# 4. ABUNDANCIA RELATIVA PARA CADA ORDEM ########################################
##############################################################################################
#ARANEAE
boxplot(ARANEAE_REL ~ TRATAMENTO, Dados, main = "Abundância Relativa de Aranhas por Tratamento")

#boxplot(ARANEAE_REL ~ ID_SITIO, Dados,
#    main = "Abundância de Aranhas por Sítio",
#   xlab = "Sítio", ylab = "Nº de indivíduos (Araneae)",
#    col = "orange", las = 2)

# boxplot(ARANEAE_REL ~ REGIAO, Dados,
#      main = "Abundância de Aranhas por Região",
#     xlab = "Região", ylab = "Nº de indivíduos (Araneae)",
#     col = "pink")
# Modelo com estrutura hierárquica completa
# glmm0.aran <- glmmTMB(
#   ARANEAE_REL ~ TRATAMENTO + (1|REGIAO/ID_SITIO),
#  data = Dados,
#  family = nbinom2
#)
# summary(glmm0.aran)
# Modelo simplificado (apenas ID_SITIO)
glmm1.aran <- glmmTMB(
  ARANEAE_REL ~ TRATAMENTO + (1|ID_SITIO),
  data = Dados,
  family = nbinom2
)  
summary(glmm1.aran)#efeito significativo dos tratamento sobre a abundância de aranhas

#COLEOPTERA
boxplot(COLEOPTERA_REL ~ TRATAMENTO, Dados, main = "Abundância Relativa de Coleoptera por Tratamento")
# boxplot(COLEOPTERA_REL ~ ID_SITIO, Dados,
#     main = "COLEOPTERA por Sítio",
#     xlab = "Sítio", ylab = "Abundância",
#    las = 2, cex.axis = 0.7)
# boxplot(COLEOPTERA_REL ~ REGIAO, Dados,
#  main = "COLEOPTERA por Região",
#     xlab = "Região", ylab = "Abundância",
#     col = c("red", "blue", "green"))
# Modelo com estrutura hierárquica completa
# glmm0.col <- glmmTMB(
#  COLEOPTERA_REL ~ TRATAMENTO + (1|REGIAO/ID_SITIO),
#   data = Dados,
#  family = nbinom2
#)
# summary(glmm0.col)
# Modelo simplificado (apenas ID_SITIO)
glmm1.col <- glmmTMB(
  COLEOPTERA_REL ~ TRATAMENTO + (1|ID_SITIO),
  data = Dados,
  family = nbinom2
)

summary(glmm1.col)#RESULTADO: efeito não significativo dos tratamento sobre a abundância de COLEOPTERA
#Apenas tratamento ET gera tendência de aumento na adundância de COLEOPTERA


#THYSANOPTERA
boxplot(THYSANOPTERA_REL ~ TRATAMENTO, Dados, main = "Abundância Relativa de THYSANOPTERA por Tratamento")
# Modelo com estrutura hierárquica completa
# glmm0.thys <- glmmTMB(
#   THYSANOPTERA_REL ~ TRATAMENTO + (1|REGIAO/ID_SITIO),
#  data = Dados,
#   family = nbinom2
#)
# summary(glmm0.thys)
# Modelo simplificado (apenas ID_SITIO)
glmm1.thys <- glmmTMB(
  THYSANOPTERA_REL ~ TRATAMENTO + (1|ID_SITIO),
  data = Dados,
  family = nbinom2
)

summary(glmm1.thys)
#HYMENOPTERA
boxplot(HYMENOPTERA_REL ~ TRATAMENTO, Dados, main = "Abundância Relativa de HYMENOPTERA por Tratamento")

# Modelo com estrutura hierárquica completa
# glmm0.hym <- glmmTMB(
#  HYMENOPTERA_REL ~ TRATAMENTO + (1|REGIAO/ID_SITIO),
#  data = Dados,
# family = nbinom2
#)
# summary(glmm0.hym)
# Modelo simplificado (apenas ID_SITIO)
glmm1.hym <- glmmTMB(
  HYMENOPTERA_REL ~ TRATAMENTO + (1|ID_SITIO),
  data = Dados,
  family = nbinom2
)
summary(glmm1.hym)

#ORTHOPTERA
boxplot(ORTHOPTERA_REL ~ TRATAMENTO, Dados, main = "Abundância Relativa de ORTHOPTERA por Tratamento")
# Modelo com estrutura hierárquica completa
# glmm0.orth <- glmmTMB(
#   ORTHOPTERA_REL ~ TRATAMENTO + (1|REGIAO/ID_SITIO),
#   data = Dados,
#  family = nbinom2
#)
# summary(glmm0.orth)
# Modelo simplificado (apenas ID_SITIO)
glmm1.orth <- glmmTMB(
  ORTHOPTERA_REL ~ TRATAMENTO + (1|ID_SITIO),
  data = Dados,
  family = nbinom2
)
summary(glmm1.orth)
#HEMIPTERA
boxplot(HEMIPTERA_REL ~ TRATAMENTO, Dados, main = "Abundância Relativa de HEMIPTERA por Tratamento")
# boxplot(HEMIPTERA_REL ~ ID_SITIO, Dados,
#       main = "HEMIPTERA por Sítio", 
#        xlab = "Sítio", ylab = "Abundância",
#         las = 2, cex.axis = 0.7)
# boxplot(HEMIPTERA_REL ~ REGIAO, Dados, 
#        main = "HEMIPTERA por Região",
#        xlab = "Região", ylab = "Abundância",
#        col = c("red", "blue", "green"))

# Modelo com estrutura hierárquica completa
# glmm0.hem <- glmmTMB(
#   HEMIPTERA_REL ~ TRATAMENTO + (1|REGIAO/ID_SITIO),
#   data = Dados,
#  family = nbinom2
#)
# summary(glmm0.hem)
# Modelo simplificado (apenas ID_SITIO)
glmm1.hem <- glmmTMB(
  HEMIPTERA_REL ~ TRATAMENTO + (1|ID_SITIO),
  data = Dados,
  family = nbinom2
)
summary(glmm1.hem)
#LEPIDOPTERA
boxplot(LEPIDOPTERA_REL ~ TRATAMENTO, Dados, main = "Abundância Relativa deLEPIDOPTERA por Tratamento")
# boxplot(LEPIDOPTERA_REL ~ ID_SITIO, Dados,
#        main = "LEPIDOPTERA por Sítio",
#        xlab = "Sítio", ylab = "Abundância",
#       las = 2, cex.axis = 0.7)

# boxplot(LEPIDOPTERA_REL ~ REGIAO, Dados,
#         main = "LEPIDOPTERA por Região",
#        xlab = "Região", ylab = "Abundância",
#        col = c("red", "blue", "green"))

# Modelo com estrutura hierárquica completa
# glmm0.lep <- glmmTMB(
#   LEPIDOPTERA_REL~ TRATAMENTO + (1|REGIAO/ID_SITIO),
#  data = Dados,
#   family = nbinom2
#)
# summary(glmm0.lep)
# Modelo simplificado (apenas ID_SITIO)
glmm1.lep <- glmmTMB(
  LEPIDOPTERA_REL ~ TRATAMENTO + (1|ID_SITIO),
  data = Dados,
  family = nbinom2
)
summary(glmm1.lep)





################# 4. ANÁLISE DE FITÓFAGOS ##############################
#####################################################################

#FITOFAGO RELATIVOS

# Converter variáveis categóricas em fatores
Dados$REGIAO <- as.factor(Dados$REGIAO)
Dados$ID_SITIO <- as.factor(Dados$ID_SITIO)
Dados$TRATAMENTO <- as.factor(Dados$TRATAMENTO)

# Verificar e corrigir problemas na variável FITOFAGO relativo
# Nota: Há um valor "varios" que precisa ser corrigido
Dados$FITOFAGO_total <- as.numeric(Dados$FITOFAGO_total)
Dados$FITOFAGO_total[is.na(Dados$FITOFAGO_total)] <- median(Dados$FITOFAGO_total, na.rm = TRUE)

# Boxplot de FITOFAGO total 
boxplot(FITOFAGO_total_REL ~ TRATAMENTO, Dados) 

# Gráfico de dispersão de FITOFAGO relativo
scatter_plot <- ggplot(Dados, aes(x = TRATAMENTO, y = FITOFAGO_total_REL, color = TRATAMENTO)) +
  geom_point(position = position_jitter(width = 0.2), size = 3, alpha = 0.7) +
  labs(title = "Dispersão de FITOFAGO_total RELATIVO por TRATAMENTO",
       x = "Tratamento",
       y = "FITOFAGO_total (Abundância Relativa)") +
  theme_minimal()

print(scatter_plot)

# Histograma de FITOFAGO total
histogram_plot <- ggplot(Dados, aes(x = FITOFAGO_total_REL)) +
  geom_histogram(bins = 20, fill = "lightblue", color = "black") +
  labs(title = "Distribuição de FITOFAGO_total (Abundância Relativa)",
       x = "FITOFAGO_total (Abundância Relativa)",
       y = "Frequência") +
  theme_minimal()

print(histogram_plot)

# TESTE DE NORMALIDADE (Shapiro-Wilk)
shapiro_test <- shapiro.test(Dados$FITOFAGO_total_REL)
cat("Teste de Shapiro-Wilk para normalidade (Abundância Relativa):\n")
print(shapiro_test)


# Calcular média e variância
media <- mean(Dados$FITOFAGO_total_REL)
variancia <- var(Dados$FITOFAGO_total_REL)

# Modelo com estrutura hierárquica completa (Região/Sítio) 
#glmm0_full <- glmmTMB(
# FITOFAGO_total_REL ~ TRATAMENTO + (1 | REGIAO/ID_SITIO),
# data = Dados,
# family = nbinom2  # Usando binomial negativa devido à superdispersão
#)
#summary(glmm0_full )
# Modelo apenas com ID_SITIO como efeito aleatório
glmm1_sitio_only <- glmmTMB(
  FITOFAGO_total_REL ~ TRATAMENTO + (1 | ID_SITIO),
  data = Dados,
  family = nbinom2
)
summary(glmm1_sitio_only)



#HEMÍPTEROS FITÓFAGOS

# Boxplot de HEMfit por tratamento
boxplot(HEMfit_REL ~ TRATAMENTO, Dados, 
        main = "HEMfit por Tratamento",
        xlab = "Tratamento", ylab = "HEMfit",
        col = c("lightblue", "lightgreen", "lightyellow", "lightpink"))

# Gráfico de dispersão de HEMfit
scatter_plot <- ggplot(Dados, aes(x = TRATAMENTO, y = HEMfit_REL, color = TRATAMENTO)) +
  geom_point(position = position_jitter(width = 0.2), size = 3, alpha = 0.7) +
  labs(title = "Dispersão de HEMfit por TRATAMENTO",
       x = "Tratamento",
       y = "HEMfit") +
  theme_minimal()

print(scatter_plot)

# Histograma de HEMfit
histogram_plot <- ggplot(Dados, aes(x = HEMfit_REL)) +
  geom_histogram(bins = 15, fill = "lightblue", color = "black") +
  labs(title = "Distribuição de HEMfit",
       x = "HEMfit",
       y = "Frequência") +
  theme_minimal()

print(histogram_plot)

# TESTE DE NORMALIDADE (Shapiro-Wilk)
shapiro_test <- shapiro.test(Dados$HEMfit_REL)
cat("Teste de Shapiro-Wilk para normalidade de HEMfit:\n")
print(shapiro_test)

# Modelo com estrutura hierárquica completa (Região/Sítio) 
#glmm0_full <- glmmTMB(
# HEMfit_REL ~ TRATAMENTO + (1 | REGIAO/ID_SITIO),
# data = Dados,
#  family = nbinom2  # Usando binomial negativa devido à superdispersão
#)
#cat("\n=== Modelo com estrutura hierárquica completa ===\n")
#summary(glmm0_full)

# Modelo apenas com ID_SITIO como efeito aleatório
glmm1_sitio_only <- glmmTMB(
  HEMfit_REL ~ TRATAMENTO + (1 | ID_SITIO),
  data = Dados,
  family = nbinom2
)
cat("\n=== Modelo apenas com ID_SITIO como efeito aleatório ===\n")
summary(glmm1_sitio_only)

# COLEÓPTEROS FITÓFAGOS

# Boxplot de COLfit por TRATAMENTO
boxplot(COLfit_REL ~ TRATAMENTO, Dados,
        main = "COLfit por Tratamento",
        xlab = "Tratamento", ylab = "COLfit (Coleópteros fitófagos)")

# Gráfico de dispersão de COLfit
scatter_plot <- ggplot(Dados, aes(x = TRATAMENTO, y = COLfit_REL, color = TRATAMENTO)) +
  geom_point(position = position_jitter(width = 0.2), size = 3, alpha = 0.7) +
  labs(title = "Dispersão de COLfit por TRATAMENTO",
       x = "Tratamento",
       y = "COLfit (Coleópteros fitófagos)") +
  theme_minimal()

print(scatter_plot)

# Histograma de COLfit
histogram_plot <- ggplot(Dados, aes(x = COLfit_REL)) +
  geom_histogram(bins = 20, fill = "lightgreen", color = "black") +
  labs(title = "Distribuição de COLfit",
       x = "COLfit (Coleópteros fitófagos)",
       y = "Frequência") +
  theme_minimal()

print(histogram_plot)

# TESTE DE NORMALIDADE (Shapiro-Wilk)
shapiro_test <- shapiro.test(Dados$COLfit_REL)
cat("Teste de Shapiro-Wilk para normalidade de COLfit:\n")
print(shapiro_test)

# Modelo com estrutura hierárquica completa (Região/Sítio) 
#glmm0_full <- glmmTMB(
#  COLfit_REL ~ TRATAMENTO + (1 | REGIAO/ID_SITIO),
#  data = Dados,
#  family = nbinom2
#)
#cat("\nModelo com estrutura hierárquica completa (Região/Sítio):\n")
#summary(glmm0_full)

# Modelo apenas com ID_SITIO como efeito aleatório
glmm1_sitio_only <- glmmTMB(
  COLfit_REL ~ TRATAMENTO + (1 | ID_SITIO),
  data = Dados,
  family = nbinom2
)
cat("\nModelo apenas com ID_SITIO como efeito aleatório:\n")
summary(glmm1_sitio_only)


# P. ORNATA
Dados$P_ornata <- ifelse(Dados$P_ornata == "varios", 
                         NA, 
                         Dados$P_ornata)
Dados$P_ornata <- as.numeric(Dados$P_ornata)
Dados$P_ornata[is.na(Dados$P_ornata)] <- median(Dados$P_ornata, na.rm = TRUE)

# Calcule a abundância relativa
Dados$P_ornata_REL <- Dados$P_ornata / Dados$VOLUME

# Boxplot de P_ornata por tratamento
boxplot(P_ornata_REL ~ TRATAMENTO, Dados, 
        main = "P_ornata por Tratamento",
        xlab = "Tratamento", ylab = "Contagem de P_ornata")

# Gráfico de dispersão de P_ornata
scatter_plot <- ggplot(Dados, aes(x = TRATAMENTO, y = P_ornata_REL, color = TRATAMENTO)) +
  geom_point(position = position_jitter(width = 0.2), size = 3, alpha = 0.7) +
  labs(title = "Dispersão de P_ornata por TRATAMENTO",
       x = "Tratamento",
       y = "Contagem de P_ornata") +
  theme_minimal()

print(scatter_plot)


# Histograma de P_ornata
histogram_plot <- ggplot(Dados, aes(x = P_ornata_REL)) +
  geom_histogram(bins = 20, fill = "lightblue", color = "black") +
  labs(title = "Distribuição de P_ornata",
       x = "Contagem de P_ornata",
       y = "Frequência") +
  theme_minimal()

print(histogram_plot)

# TESTE DE NORMALIDADE (Shapiro-Wilk)
shapiro_test <- shapiro.test(Dados$P_ornata_REL)
cat("Teste de Shapiro-Wilk para normalidade:\n")
print(shapiro_test)

# Calcular média e variância
media <- mean(Dados$P_ornata_REL)
variancia <- var(Dados$P_ornata_REL)
cat("Média:", media, "Variância:", variancia, "Razão:", variancia/media, "\n")

# Modelo com estrutura hierárquica completa (Região/Sítio) 
#glmm0_full <- glmmTMB(
# P_ornata_REL ~ TRATAMENTO + (1 | REGIAO/ID_SITIO),
#  data = Dados,
#  family = nbinom2
#)
#cat("\nModelo com estrutura hierárquica completa (Região/Sítio):\n")
#summary(glmm0_full)

# Modelo apenas com ID_SITIO como efeito aleatório
glmm1_ornata <- glmmTMB(
  P_ornata_REL ~ TRATAMENTO + (1 | ID_SITIO),
  data = Dados,
  family = nbinom2
)
cat("\nModelo apenas com ID_SITIO como efeito aleatório:\n")
summary(glmm1_sitio_only)


# CRIAR O PAINEL DE FIGURAS PARA GRUPOS DE FITOFAGOS QUE DERAM SIGNIFICATIVOS

# Função para obter letras de significância

letras_manual <- data.frame(
  TRATAMENTO = c("C", "EA", "EM", "ET"),
  Total = c("A", "A", "B", "A"),           
  Araneae = c("A", "A", "B", "B"),         
  Coleoptera = c("A", "A", "B", "A"),      
  Orthoptera = c("A", "A", "B", "B"),      
  Coleo_fitofagos = c("A", "A", "B", "A"), 
  P_ornata = c("A", "A", "B", "A")         
)

# 2. Calcular posições Y para cada grupo
calcular_posicoes <- function(variavel) {
  max_val <- max(Dados[[variavel]], na.rm = TRUE)
  return(max_val * 1.1)
}

y_pos_total <- calcular_posicoes("TOTAL_REL")
y_pos_aran <- calcular_posicoes("ARANEAE_REL")
y_pos_orth <- calcular_posicoes("ORTHOPTERA_REL")
y_pos_col <- calcular_posicoes("COLEOPTERA_REL")
y_pos_colfit <- calcular_posicoes("COLfit_REL")
y_pos_ornata <- calcular_posicoes("P_ornata_REL")

# 3. Função auxiliar para criar dataframes de letras com posições Y
criar_df_letras <- function(letras_col, y_pos) {
  df <- data.frame(
    TRATAMENTO = c("C", "EA", "EM", "ET"),
    letra = letras_col,
    y_pos = y_pos
  )
  
  # AJUSTE: Reduzir 10% a posição Y da letra "B" no tratamento EM
  df <- df %>%
    dplyr::mutate(
      y_pos = dplyr::case_when(
        letra == "B" & TRATAMENTO == "EM" ~ y_pos * 0.60,  # 10% mais baixo
        TRUE ~ y_pos
      )
    )
  
  return(df)
}

# 4. Criar cada gráfico individualmente COM TÍTULOS ABAIXO DA NUMERAÇÃO
plot_total <- ggplot(Dados, aes(x = TRATAMENTO, y = TOTAL_REL)) + 
  geom_boxplot() +
  geom_text(data = criar_df_letras(letras_manual$Total, y_pos_total), 
            aes(x = TRATAMENTO, y = y_pos, label = letra),
            size = 3) +
  labs(title = "Abundância total relativa", y = "Abundância relativa", x = "Tratamento") + 
  theme_classic() +
  expand_limits(y = y_pos_total * 1.15) +
  theme(plot.title = element_text(hjust = 0.5, margin = margin(b = 10)))

plot_aran <- ggplot(Dados, aes(x = TRATAMENTO, y = ARANEAE_REL)) + 
  geom_boxplot() +
  geom_text(data = criar_df_letras(letras_manual$Araneae, y_pos_aran), 
            aes(x = TRATAMENTO, y = y_pos, label = letra),
            size = 3) +
  labs(title = "Araneae", y = "Abundância Relativa", x = "Tratamento") +
  theme_classic() +
  expand_limits(y = y_pos_aran * 1.15) +
  theme(plot.title = element_text(hjust = 0.5, margin = margin(b = 10)))

plot_orth <- ggplot(Dados, aes(x = TRATAMENTO, y = ORTHOPTERA_REL)) + 
  geom_boxplot() +
  geom_text(data = criar_df_letras(letras_manual$Orthoptera, y_pos_orth), 
            aes(x = TRATAMENTO, y = y_pos, label = letra),
            size = 3) +
  labs(title = "Orthoptera", y = "Abundância relativa", x = "Tratamento") + 
  theme_classic() +
  expand_limits(y = y_pos_orth * 1.15) +
  theme(plot.title = element_text(hjust = 0.5, margin = margin(b = 10)))

plot_col <- ggplot(Dados, aes(x = TRATAMENTO, y = COLEOPTERA_REL)) + 
  geom_boxplot() +
  geom_text(data = criar_df_letras(letras_manual$Coleoptera, y_pos_col), 
            aes(x = TRATAMENTO, y = y_pos, label = letra),
            size = 3) +
  labs(title = "Coleoptera", y = "Abundância relativa", x = "Tratamento") + 
  theme_classic() +
  expand_limits(y = y_pos_col * 1.15) +
  theme(plot.title = element_text(hjust = 0.5, margin = margin(b = 10)))

plot_colfit <- ggplot(Dados, aes(x = TRATAMENTO, y = COLfit_REL)) +
  geom_boxplot() +
  geom_text(data = criar_df_letras(letras_manual$Coleo_fitofagos, y_pos_colfit), 
            aes(x = TRATAMENTO, y = y_pos, label = letra),
            size = 3) +
  labs(title = "Coleoptera fitófagos", y = "Abundância Relativa", x = "Tratamento") +
  theme_classic() +
  expand_limits(y = y_pos_colfit * 1.15) +
  theme(plot.title = element_text(hjust = 0.5, margin = margin(b = 10)))

plot_ornata <- ggplot(Dados, aes(x = TRATAMENTO, y = P_ornata_REL)) +
  geom_boxplot() +
  geom_text(data = criar_df_letras(letras_manual$P_ornata, y_pos_ornata), 
            aes(x = TRATAMENTO, y = y_pos, label = letra),
            size = 3) +
  labs(title = "Percolaspis ornata", y = "Abundância Relativa", x = "Tratamento") +
  theme_classic() +
  expand_limits(y = y_pos_ornata * 1.15) +
  theme(plot.title = element_text(hjust = 0.5, margin = margin(b = 10)))

# 5. Unir os gráficos em um painel 
painel_final <- (plot_total + plot_aran) / 
  (plot_col + plot_orth) / 
  (plot_colfit + plot_ornata) +
  plot_annotation(tag_levels = 'a', tag_prefix = '(', tag_suffix = ')') &
  theme(plot.tag = element_text(face = "bold", size = 15))

# 6. Visualizar o painel
print(painel_final)

# Salvar a figura
ggsave("Figura1_Resposta_Arthropoda.png", plot = painel_final, 
       width = 5, height = 8, dpi = 300)


# CRIAR O PAINEL DE FIGURAS PARA GRUPOS DE FITOFAGOS QUE DERAM SIGNIFICATIVOS

# Função para obter letras de significância

asteriscos_manual <- data.frame(
  TRATAMENTO = c("C", "EA", "EM", "ET"),
  Total = c("", "", "*", ""),           
  Araneae = c("", "", "*", "*"),       
  Coleoptera = c("", "", "*", ""),      
  Orthoptera = c("", "", "*", "*"),     
  Coleo_fitofagos = c("", "", "*", ""), 
  P_ornata = c("", "", "*", "")              
)

# 2. Calcular posições Y para cada grupo
calcular_posicoes <- function(variavel) {
  max_val <- max(Dados[[variavel]], na.rm = TRUE)
  return(max_val * 1.1)
}

y_pos_total <- calcular_posicoes("TOTAL_REL")
y_pos_aran <- calcular_posicoes("ARANEAE_REL")
y_pos_orth <- calcular_posicoes("ORTHOPTERA_REL")
y_pos_col <- calcular_posicoes("COLEOPTERA_REL")
y_pos_colfit <- calcular_posicoes("COLfit_REL")
y_pos_ornata <- calcular_posicoes("P_ornata_REL")

# 3. Função auxiliar para criar dataframes de letras com posições Y
criar_df_asteriscos <- function(asteriscos_col, y_pos) {
  df <- data.frame(
    TRATAMENTO = c("C", "EA", "EM", "ET"),
    asterisco = asteriscos_col,
    y_pos = y_pos
  )
  
  #AJUSTE: Reduzir 40% a posição dos asteriscos
  df <- df %>%
    dplyr::mutate(
      y_pos = y_pos * 1.10  
    )
  
  return(df)
}

# 4. Criar cada gráfico individualmente COM TÍTULOS ABAIXO DA NUMERAÇÃO
plot_total <- ggplot(Dados, aes(x = TRATAMENTO, y = TOTAL_REL)) + 
  geom_boxplot(width = 0.8, size = 0.2, alpha = 0.8 ) +
  geom_text(data = criar_df_asteriscos(asteriscos_manual$Total, y_pos_total), 
            aes(x = TRATAMENTO, y = y_pos, label = asterisco),
            size = 6, fontface = "bold") +
  labs(title = "Abundância total relativa", y = "Abundância Relativa", x = "Tratamento") + 
  theme_classic() +
  expand_limits(y = y_pos_total * 1.3) +
  theme(plot.title = element_text(hjust = 0.5, margin = margin(b = 10),size = 10,face = "bold"),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 8),
        axis.text.y = element_text(size = 8),
        axis.text.x = element_text(size = 8))

plot_aran <- ggplot(Dados, aes(x = TRATAMENTO, y = ARANEAE_REL)) + 
  geom_boxplot( width = 0.8, size = 0.2, alpha = 0.8 ) +
  geom_text(data = criar_df_asteriscos(asteriscos_manual$Araneae, y_pos_aran), 
            aes(x = TRATAMENTO, y = y_pos, label = asterisco),
            size = 6, fontface = "bold") +
  labs(title = "Araneae", y = "Abundância Relativa", x = "Tratamento") +
  theme_classic() +
  expand_limits(y = y_pos_aran * 1.3) +
  theme(plot.title = element_text(hjust = 0.5, margin = margin(b = 10),size = 10, face = "bold"),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 8),
        axis.text.y = element_text(size = 8),
        axis.text.x = element_text(size = 8))

plot_orth <- ggplot(Dados, aes(x = TRATAMENTO, y = ORTHOPTERA_REL)) + 
  geom_boxplot( width = 0.8, size = 0.2, alpha = 0.8 ) +
  geom_text(data = criar_df_asteriscos(asteriscos_manual$Orthoptera, y_pos_orth), 
            aes(x = TRATAMENTO, y = y_pos, label = asterisco),
            size = 6, fontface = "bold") +
  labs(title = "Orthoptera", y = "Abundância Relativa", x = "Tratamento") + 
  theme_classic() +
  expand_limits(y = y_pos_orth * 1.3) +
  theme(plot.title = element_text(hjust = 0.5, margin = margin(b = 10),size = 10, face = "bold"),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 8),
        axis.text.y = element_text(size = 8),
        axis.text.x = element_text(size = 8))

plot_col <- ggplot(Dados, aes(x = TRATAMENTO, y = COLEOPTERA_REL)) + 
  geom_boxplot( width = 0.8, size = 0.2, alpha = 0.8 ) +
  geom_text(data = criar_df_asteriscos(asteriscos_manual$Coleoptera, y_pos_col), 
            aes(x = TRATAMENTO, y = y_pos, label = asterisco),
            size = 6, fontface = "bold") +
  labs(title = "Coleoptera", y = "Abundância Relativa", x = "Tratamento") + 
  theme_classic() +
  expand_limits(y = y_pos_col * 1.3) +
  theme(plot.title = element_text(hjust = 0.5, margin = margin(b = 10),size = 10, face = "bold"),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 8),
        axis.text.y = element_text(size = 8),
        axis.text.x = element_text(size = 8))

plot_colfit <- ggplot(Dados, aes(x = TRATAMENTO, y = COLfit_REL)) +
  geom_boxplot( width = 0.8, size = 0.2, alpha = 0.8 ) +
  geom_text(data = criar_df_asteriscos(asteriscos_manual$Coleo_fitofagos, y_pos_colfit), 
            aes(x = TRATAMENTO, y = y_pos, label = asterisco),
            size = 6, fontface = "bold") +
  labs(title = "Coleoptera fitófagos", y = "Abundância Relativa", x = "Tratamento") +
  theme_classic() +
  expand_limits(y = y_pos_colfit * 1.3) +
  theme(plot.title = element_text(hjust = 0.5, margin = margin(b = 10),size = 10, face = "bold"),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 8),
        axis.text.y = element_text(size = 8),
        axis.text.x = element_text(size = 8))
plot_ornata <- ggplot(Dados, aes(x = TRATAMENTO, y = P_ornata_REL)) +
  geom_boxplot( width = 0.8, size = 0.2, alpha = 0.8) +
  geom_text(data = criar_df_asteriscos(asteriscos_manual$P_ornata, y_pos_ornata), 
            aes(x = TRATAMENTO, y = y_pos, label = asterisco),
            size = 6, fontface = "bold") +
  labs(title = "Percolaspis ornata", y = "Abundância Relativa", x = "Tratamento") +
  theme_classic() +
  expand_limits(y = y_pos_ornata * 1.3) +
  theme(plot.title = element_text(hjust = 0.5, margin = margin(b = 10),size = 10, face = "bold"),
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 8),
        axis.text.y = element_text(size = 8),
        axis.text.x = element_text(size = 8))

# 5. Unir os gráficos em um painel 
painel_final <- (plot_total + plot_aran) / 
  (plot_col + plot_orth) / 
  (plot_colfit + plot_ornata) +
  plot_annotation(tag_levels = 'a', tag_prefix = '(', tag_suffix = ')') &
  theme(plot.tag = element_text(face = "bold", size = 18))

# 6. Visualizar o painel
print(painel_final)

# Salvar a figura
ggsave("Figura1_Resposta_Arthropoda.png", plot = painel_final, 
       width = 10, height = 18, dpi = 500)


# boxplots individuais com asteriscos 
boxplot_asteriscos_garantido <- function(variavel, tratamentos_signif, titulo = "", eixo_y = "") {
  
  # Criar boxplot
  boxplot(Dados[[variavel]] ~ Dados$TRATAMENTO, 
          main = titulo,
          xlab = "Tratamento", 
          ylab = eixo_y,
          ylim = c(0, max(Dados[[variavel]], na.rm = TRUE) * 1.25)) # Expandir limite Y
  
  # Posição Y FIXA no topo 85% do gráfico
  y_range <- par("usr")[3:4] # Limites Y do gráfico
  y_pos <- y_range[2] * 0.85  # 85% da altura total
  
  # Adicionar asteriscos GRANDES
  posicoes <- c("C" = 1, "EA" = 2, "EM" = 3, "ET" = 4)
  
  for(trat in tratamentos_signif) {
    posicao <- posicoes[trat]
    text(x = posicao, y = y_pos, labels = "*", cex = 3, font = 2, col = "black")
  }
}

# Executar os boxplots

boxplot_asteriscos_garantido("P_ornata_REL", c("EM"), "Percolaspis ornata", "Abundância Relativa")

boxplot_asteriscos_garantido("COLfit_REL", c("EM"),  "Coleópteros Fitófagos", "Abundância Relativa")

boxplot_asteriscos_garantido("COLEOPTERA_REL", c("EM"),  "Abundância Relativa de Coleoptera", "Abundância Relativa")

boxplot_asteriscos_garantido("ORTHOPTERA_REL", c("EM", "ET"),  "Abundância Relativa de Orthoptera", "Abundância Relativa")

boxplot_asteriscos_garantido("ARANEAE_REL", c("EM", "ET"),  "Abundância Relativa de Araneae", "Abundância Relativa")

boxplot_asteriscos_garantido("TOTAL_REL", c("EM"), "Abundância Total Relativa", "Abundância Relativa")







################# 5. ANÁLISES PARA COMPOSIÇÃO DA COMUNIDADE ########################################
##############################################################################################
####  NMDS

# Criar um vetor com os nomes das colunas de ABUNDÂNCIA RELATIVA
ordens_rel <- paste0(ordens, "_REL") 

# Verificar se as colunas existem 
print("Verificando colunas de abundância relativa:")
print(ordens_rel %in% colnames(Dados))

# Transformação Hellinger para dados de abundância relativa
dados_hell <- decostand(Dados[, ordens_rel], "hellinger")
nmds <- metaMDS(dados_hell, k = 2, trymax = 100)
scores <- as.data.frame(scores(nmds, "sites"))
scores$TRATAMENTO <- Dados$TRATAMENTO
scores$ID_SITIO <- Dados$ID_SITIO
scores$REGIAO <- Dados$REGIAO

ggplot(scores, aes(x = NMDS1, y = NMDS2, color = REGIAO)) +
  geom_point() +
  stat_ellipse(level = 0.7) +
  labs(title = "NMDS da Composição de Artrópodes",
       subtitle = paste("Stress =", round(nmds$stress, 2))) +
  theme_minimal()

ggplot(scores, aes(x = NMDS1, y = NMDS2, color = ID_SITIO)) +
  geom_point() +
  stat_ellipse(level = 0.7) +
  labs(title = "NMDS da Composição de Artrópodes",
       subtitle = paste("Stress =", round(nmds$stress, 2))) +
  theme_minimal()


ggplot(scores, aes(x = NMDS1, y = NMDS2, color = TRATAMENTO)) +
  geom_point() +
  stat_ellipse(level = 0.7) +
  labs(title = "NMDS da Composição de Artrópodes",
       subtitle = paste("Stress =", round(nmds$stress, 2))) +
  theme_minimal()
#######################################################################
####  PERMANOVA

# Converter em fator
Dados$TRATAMENTO <- as.factor(Dados$TRATAMENTO)
Dados$ID_SITIO <- as.factor(Dados$ID_SITIO)
Dados$REGIAO <- as.factor(Dados$REGIAO)


# Teste PERMANOVA PARA COMPARACAO ENTRE SITIOS usando distâncias de Bray-Curtis
permanova_sitio <- adonis2(dados_hell ~ ID_SITIO, 
                           data = Dados, 
                           method = "bray", 
                           permutations = 999)
print(permanova_sitio)

# Teste PERMANOVA PARA COMPARACAO ENTRE REGIOES usando distâncias de Bray-Curtis
permanova_regiao <- adonis2(dados_hell ~ REGIAO, 
                            data = Dados, 
                            method = "bray", 
                            permutations = 999)
print(permanova_regiao)

# Teste PERMANOVA para comparacao entre tratamentos usando distâncias de Bray-Curtis e SITIOS como strata
permanova_tratamento <- adonis2(dados_hell ~ TRATAMENTO, 
                                data = Dados, 
                                method = "bray",
                                strata = Dados$ID_SITIO,
                                permutations = 999)

# Exibir resultados
print(permanova_tratamento)

# Teste de homogeneidade de dispersões (pré-requisito para PERMANOVA)
dispersion <- betadisper(vegdist(dados_hell, method = "bray"), 
                         group = Dados$TRATAMENTO)
permutest(dispersion)


### UNIR GRAFICOS de tratamentos E SITIOS PARA A COMPOSIÇÃO DE ARTROPODES

# Gráfico A: NMDS por Tratamento
nmds_tratamento <- ggplot(scores, aes(x = NMDS1, y = NMDS2, color = TRATAMENTO)) +
  geom_point(size = 3, alpha = 0.8) +
  stat_ellipse(level = 0.7, linewidth = 1.2) +
  labs(title = NULL, color = "Tratamento") +
  theme_minimal() +
  theme(legend.position = "bottom")

# Gráfico B: NMDS por SITIO  
nmds_sitio <- ggplot(scores, aes(x = NMDS1, y = NMDS2, color = ID_SITIO)) +
  geom_point(size = 3, alpha = 0.8) +
  stat_ellipse(level = 0.7, linewidth = 1.2) +
  labs(title = NULL, color = "Sítio") +
  theme_minimal() +
  theme(legend.position = "bottom")

# Combinar os painéis
(nmds_tratamento + nmds_sitio) +
  plot_annotation(tag_levels = 'a', tag_prefix = '(', tag_suffix = ')') &
  theme(plot.tag = element_text(face = "bold", size = 14))

# Salvar
ggsave("NMDS_Composicao_Arthropoda.png", width = 10, height = 8, dpi = 300)




# Gráfico A: NMDS por Tratamento
nmds_tratamento <- ggplot(scores, aes(x = NMDS1, y = NMDS2, color = TRATAMENTO)) +
  geom_point(size = 3, alpha = 0.8) +
  stat_ellipse(level = 0.7, linewidth = 1.2) +
  labs(title = NULL, color = "Treatment") +
  theme_minimal() +
  theme(legend.position = "bottom")



# Combinar os painéis
(nmds_tratamento) +
  plot_annotation(tag_levels = NULL, tag_prefix = '(', tag_suffix = ')') &
  theme(plot.tag = element_text(face = "bold", size = 14))

# Salvar
ggsave("NMDS_Composicao_Arthropoda.png", width = 10, height = 8, dpi = 300)

