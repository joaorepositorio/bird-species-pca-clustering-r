###########################################################
# Aprendizagem Estatística Não Supervisionada 2026/27 
# Grupo 6
###########################################################

# Bibliotecas
library(auk)
library(dplyr)
library(stringr)
library(readxl)
library(rvest)
library(tibble)
library(psych)
library(corrplot)
library(cluster)

##############################################################
############ ETAPA I  - COMPREENSÃO DO NEGÓCIO ###############
################ E PREPARAÇÃO DOS DADOS ######################
##############################################################

##############################################################
################### COMPREENSÃO DOS DADOS ####################
##############################################################

dados <- read.csv('aves_prince_edward_island.csv', header=TRUE, sep=",",stringsAsFactors=FALSE)

# Primeira visualização da base de dados
head(dados)

# Verificar quantos NAs por coluna
colSums(is.na(dados))

# Verificar quantos NAs por linha
rowSums(is.na(dados))

# Verificamos que cada espécie ocupa uma linha e que cada ano ocupa uma coluna
# Também conseguimos ver que 2020 é só NAs, logo vamos removê-los

dados <- subset(dados, select = -X2020)

sum(is.na(dados))
# Depois de removermos 2020, no total, existem 341 NAs

# Decidimos passar os NAs para 0
dados %>% summarise(across(everything(), ~ sum(is.na(.x))))
anos <- dados[, -1]
anos[is.na(anos)] <- 0
dados[, -1] <- anos

nrow(dados) # 144 espécies
# Verificamos que existem 2 unidentified espécies. Vamos retirá-las

# Remover registos de aves não identificadas (não são espécies)
dados[grepl("unid.", dados$species, fixed = TRUE), "species"]   # Confirmar quais são
dados <- dados[!grepl("unid.", dados$species, fixed = TRUE), ]
nrow(dados) # 142 espécies

# Vamos verificar se há duplicados
sum(duplicated(dados))
# Não existem duplicados

##############################################################
################### PREPARAÇÃO DOS DADOS #####################
##############################################################

# Vamos criar a nossa base de dados, para adicionarmos as variáveis
bd <- data.frame(species = dados$species)
head(bd)

##############################################################
##################### VARIÁVEIS ATIVAS #######################
##############################################################

# ------------- Variáveis obrigatórias -------------- #

# Vamos colocar as colunas anos numa variável porque vai ser usado frequentemente
anos <- dados[, -1]

# Vamos retirar os números dos anos
anos_num <- as.numeric(sub("X", "", names(dados)[-1]))

# Número total de avistamentos
bd$Total <- rowSums(anos, na.rm = TRUE)
bd$Total

# Número total de avistamentos nos primeiros 10 anos
bd$Total_P10 <- rowSums(dados[, 2:11], na.rm = TRUE)
bd$Total_P10

# Número total de avistamentos nos últimos 10 anos
bd$Total_U10 <- rowSums(dados[, (ncol(dados)-9):ncol(dados)])
bd$Total_U10

# Número médio de avistamentos por ano
bd$Media <- rowMeans(anos, na.rm = TRUE)
bd$Media

# Pico de avistamentos (número máximo de avistamentos)
bd$Pico <- apply(anos, 1, max, na.rm = TRUE)
bd$Pico

# Variância do número de avistamentos
bd$Var <- apply(anos, 1, var, na.rm = TRUE)
bd$Var

# Número de avistamentos no primeiro ano em que houve pelo menos um avistamento
bd$Avist_1o <- apply(dados[, -1], 1, function(x) {
  primeiro <- which(x > 0)[1]
  if (is.na(primeiro)) 0 else x[primeiro]
})

# Número de avistamentos no último ano em que houve pelo menos um avistamento
bd$Avist_ult <- apply(dados[, -1], 1, function(x) {
  anos <- which(x > 0)
  if (length(anos) == 0) 0 else x[tail(anos, 1)]
})

# Número de anos decorridos desde o primeiro avistamento
bd$Anos_1o <- apply(dados[, -1], 1, function(x) {
  primeiro <- which(x > 0)
  if (length(primeiro) == 0) 0 else {
    2025 - as.numeric(sub("X", "", names(x)[primeiro[1]]))
  }
})

# Número de anos decorridos desde o último avistamento
bd$Anos_ult <- apply(dados[, -1], 1, function(x) {
  anos <- which(x > 0)
  if (length(anos) == 0) 0 else {
    2025 - as.numeric(sub("X", "", names(x)[tail(anos, 1)]))
  }
})

# Número de anos decorridos desde o pico de avistamentos
# Em caso de empate (o máximo repete-se em vários anos), usamos a média
# dos anos empatados, para não favorecer nem o primeiro nem o último
bd$Anos_pico <- apply(dados[, -1], 1, function(x) {
  anos_pico <- anos_num[x == max(x)]
  2025 - mean(anos_pico)
})

# Proporção de anos em que houve pelo menos um avistamento no conjunto de
# anos do horizonte temporal
bd$Prop <- apply(dados[, -1], 1, function(x) {
  sum(x > 0) / length(x)
})

# Proporção de anos em que houve avistamentos nos primeiros dez anos
bd$Prop_P10 <- apply(dados[, 2:11], 1, function(x) {
  sum(x > 0) / 10
})

# Proporção de anos em que houve avistamentos nos últimos dez anos
bd$Prop_U10 <- apply(dados[, (ncol(dados)-9):ncol(dados)], 1, function(x) {
  sum(x > 0) / 10
})

# Número médio de anos entre avistamentos
bd$Interv_med <- apply(dados[, -1], 1, function(x) {
  a <- anos_num[x > 0]
  if (length(a) < 2) 59 else mean(diff(a))
})

# Número máximo de anos entre avistamentos
bd$Interv_max <- apply(dados[, -1], 1, function(x) {
  a <- anos_num[x > 0]
  if (length(a) < 2) 59 else max(diff(a))
})

# ------------- Variáveis opcionais -------------- #

# Ano do pico de avistamentos
# Segue a mesma regra que anos pico
bd$Ano_pico <- apply(dados[, -1], 1, function(x) {
  mean(anos_num[x == max(x)])
})

# Declive da frequência de ocorrência, desde 2000
# Negativo significa que a frequência diminui
# Positivo significa que a frequência aumenta
# Próximo de 0 significa que se manteve estável

bd$Declive <- apply(dados[, -1], 1, function(x) {
  selecao <- anos_num >= 2000
  presenca <- as.numeric(x[selecao] > 0)
  coef(lm(presenca ~ anos_num[selecao]))[2]
})

# Frequência de reaparecimento após ausência
# Para calcular a ocorrência após ausência, precisamos de contar quantas
# vezes um pássaro voltou a ser avistado depois de pelo menos um ano sem
# avistamentos. Só contamos depois do primeiro avistamento, para a 
# primeira aparição não contar como reaparecimento
bd$Reap <- apply(dados[, -1], 1, function(x) {
  y <- x[which(x > 0)[1]:length(x)]   #série a partir do 1.º avistamento
  sum(y[-1] > 0 & y[-length(y)] == 0)
})

# Frequência absoluta de ocorrência nos últimos dez anos
bd$Freq_U10 <- apply(dados[, (ncol(dados)-9):ncol(dados)], 1, function(x) {
  sum(x > 0)
})

# Proporção de anos sem registos entre o primeiro e último avistamento
bd$Prop_lacunas <- apply(dados[, -1], 1, function(x) {
  anos <- which(x > 0)

  if (length(anos) < 2) 1 else {
    periodo <- x[anos[1]:tail(anos, 1)]
    sum(periodo == 0) / length(periodo)
  }
})

##############################################################
#################### VARIÁVEIS PASSIVAS ######################
##############################################################

# -------- Nomes científicos e famílias taxonómicas -------- #

# Obter a taxonomia atual do eBird
taxonomia_atual <- auk::get_ebird_taxonomy(locale = "en")

# Selecionar apenas espécies
taxonomia <- taxonomia_atual %>%
  filter(category == "species") %>%
  select(
    nome_taxonomia = common_name,
    nome_cientifico = scientific_name,
    Familia = family
  )

# Preparar os nomes das espécies
correspondencia <- bd %>%
  distinct(species) %>%
  mutate(
    # Retirar nomes antigos entre parenteses
    nome_taxonomia = str_remove(
      species, "^\\([^)]*\\)\\s*"
    ),
    
    nome_taxonomia = str_squish(nome_taxonomia),
    
    # Atualizar algumas designações históricas
    nome_taxonomia = case_when(
      nome_taxonomia == "Herring Gull" ~
        "American Herring Gull",
      
      nome_taxonomia == "Willet" ~
        "Saltmarsh Willet",
      
      nome_taxonomia == "Yellow Warbler" ~
        "Northern Yellow Warbler",
      
      TRUE ~ nome_taxonomia
    )
  )

# Identificar nomes ambíguos na taxonomia
nomes_ambiguos <- taxonomia %>%
  count(nome_taxonomia) %>%
  filter(n > 1)

# Excluir nomes ambíguos para evitar associações incorretas
taxonomia_unica <- taxonomia %>%
  add_count(nome_taxonomia) %>%
  filter(n == 1) %>%
  select(-n)

# Associar os nomes científicos e as famílias
correspondencia <- correspondencia %>%
  left_join(
    taxonomia_unica,
    by = "nome_taxonomia"
  )

# Verificar os resultados
# Número de especies identificadas
sum(!is.na(correspondencia$nome_cientifico))

# Espécies sem correspondencia
nao_encontradas <- correspondencia %>%
  filter(is.na(nome_cientifico))

nao_encontradas

# Acrescentar as variáveis à base de dados final
bd <- bd %>%
  left_join(
    correspondencia %>%
      select(species, nome_cientifico, Familia),
    by = "species"
  )

nrow(bd) # Continuamos com 142 espécies

# Verificar a base de dados
head(bd)

# -------- Habitat -------- #

# Descarregar automaticamente o BIRDBASE

url_birdbase <- "https://ndownloader.figshare.com/files/55634729"

ficheiro_birdbase <- "BIRDBASE.xlsx"

if (!file.exists(ficheiro_birdbase)) {
  download.file(
    url_birdbase,
    destfile = ficheiro_birdbase,
    mode = "wb",
    method = "libcurl"
  )
}

# Importar os dados da folha Data

birdbase <- read_excel(
  ficheiro_birdbase,
  sheet = "Data",
  skip = 1
)

# Selecionar o nome científico e o habitat principal

habitat_birdbase <- birdbase %>%
  transmute(
    nome_cientifico = `Latin (BirdLife > IOC > Clements>AviList)`,
    Habitat = `Primary Habitat`
  ) %>%
  mutate(
    nome_cientifico = str_squish(nome_cientifico),
    Habitat = str_squish(Habitat)
  ) %>%
  filter(
    !is.na(nome_cientifico),
    nome_cientifico != ""
  ) %>%
  distinct()

# Verificar a existência de nomes científicos duplicados

duplicados_habitat <- habitat_birdbase %>%
  count(nome_cientifico) %>%
  filter(n > 1)

print(duplicados_habitat)

# Fazer a correspondência com as espécies da bd

correspondencia_habitat <- bd %>%
  distinct(nome_cientifico) %>%
  left_join(
    habitat_birdbase,
    by = "nome_cientifico"
  )

nrow(bd) # Tem de dar 142 espécies

# Verificar os resultados da correspondência

# Espécies com habitat encontrado
cat(
  "Espécies com habitat:",
  sum(!is.na(correspondencia_habitat$Habitat)),
  "\n"
)

# Espécies sem habitat encontrado
cat(
  "Espécies sem habitat:",
  sum(is.na(correspondencia_habitat$Habitat)),
  "\n"
)

# Identificar espécies sem correspondência
nao_encontradas_habitat <- correspondencia_habitat %>%
  filter(is.na(Habitat))

print(nao_encontradas_habitat)

# Consultar as categorias de habitat

categorias_habitat <- correspondencia_habitat %>%
  count(Habitat, sort = TRUE)

print(categorias_habitat)

# Acrescentar Habitat à base de dados original

bd <- bd %>%
  left_join(
    habitat_birdbase,
    by = "nome_cientifico"
  )

# -------------- REPRODUÇÃO ---------------- #

url_reprod <- "https://www.birdsofpei.info/p/birds-breeding-on-pei.html"

pagina_reprod <- read_html(url_reprod)

texto_reprod <- pagina_reprod %>%
  html_element("body") %>%
  html_text2()

# Extrair os nomes científicos que aparecem entre parênteses
nomes_reprod <- str_match_all(
  texto_reprod,
  "\\(([A-Za-z]+\\s+[a-z]+)\\)"
)[[1]][, 2]

especies_reprodutoras <- tibble(
  nome_cientifico = unique(nomes_reprod)
)

head(especies_reprodutoras)

# Espécies da nossa base de dados que aparecem na lista de reprodução
correspondencia_reprod <- bd %>%
  distinct(nome_cientifico) %>%
  left_join(
    especies_reprodutoras %>%
      mutate(Reprod_ilha = "Sim"),
    by = "nome_cientifico"
  )


# Espécies sem correspondência
nao_encontradas_reprod <- correspondencia_reprod %>%
  filter(is.na(Reprod_ilha))

print(nao_encontradas_reprod)

# Número de espécies encontradas
sum(!is.na(correspondencia_reprod$Reprod_ilha))

# Correspondências entre nomes científicos atuais
# e nomes utilizados na lista de 2014

equivalencias_reprod <- data.frame(
  nome_cientifico = c(
    "Astur atricapillus",
    "Mareca americana",
    "Spatula discors",
    "Nannopterum auritum",
    "Dryobates pubescens",
    "Hesperiphona vespertina",
    "Mareca strepera",
    "Anas crecca",
    "Leuconotopicus villosus",
    "Catharus guttatus",
    "Leiothlypis ruficapilla",
    "Ammospiza nelsoni",
    "Spatula clypeata",
    "Pinicola enucleator",
    "Aythya collaris",
    "Columba livia",
    "Corthylio calendula",
    "Archilochus colubris",
    "Leiothlypis peregrina",
    "Nannus hiemalis",
    "Setophaga aestiva",
    "Sphyrapicus varius"
  ),
  nome_lista = c(
    "Accipiter gentilis",
    "Anas americana",
    "Anas discors",
    "Phalacrocorax auritus",
    "Picoides pubescens",
    "Coccothraustes vespertinus",
    "Anas strepera",
    "Anas carolinensis",
    "Dryobates villosus",
    "Cattarus guttatus",
    "Oreothlypis ruficapilla",
    "Ammodramus nelsoni",
    "Anas clypeata",
    "pinicola enucleator",
    "Aythia collaris",
    "Columbia livia",
    "Regulus calendula",
    "Archilochus colibris",
    "Oreothlypis peregrina",
    "Troglodytes hiemalis",
    "Setophaga petechia",
    "sphyrapicus varius"
  )
)


# Preparar nomes para cruzamento
bd_reprod <- bd %>%
  mutate(
    nome_lista = nome_cientifico
  ) %>%
  left_join(
    equivalencias_reprod,
    by = "nome_cientifico",
    suffix = c("", "_corrigido")
  ) %>%
  mutate(
    nome_lista = ifelse(
      !is.na(nome_lista_corrigido),
      nome_lista_corrigido,
      nome_lista
    )
  )

nrow(bd_reprod) # Tem de dar 142 espécies

# Cruzar com a lista de espécies reprodutoras
bd_reprod <- bd_reprod %>%
  left_join(
    especies_reprodutoras %>%
      mutate(Reprod_ilha = "Sim"),
    by = c("nome_lista" = "nome_cientifico")
  ) %>%
  mutate(
    Reprod_ilha = ifelse(
      is.na(Reprod_ilha),
      "Não",
      Reprod_ilha
    )
  ) %>%
  select(-nome_lista, -nome_lista_corrigido)

nrow(bd_reprod) # Tem de dar 142 espécies

# Verificar resultados
table(bd_reprod$Reprod_ilha)

# Atualizar a base de dados
bd <- bd_reprod

##############################################################
######## ETAPA II - ANÁLISE EM COMPONENTES PRINCIPAIS ########
##############################################################

head(bd)
str(bd)
nrow(bd)   # 142 espécies

##############################################################
#################### SELEÇÃO DAS VARIÁVEIS ###################
##############################################################

# Na PCA só entram as variáveis ativas. As passivas ficam de fora porque são
# funções exatas de variáveis ativas (contariam a mesma informação duas vezes):
#   Media    = Total / 59
#   Freq_U10 = Prop_U10 * 10
#   Ano_pico = 2025 - Anos_pico
# O enunciado diz ainda que a PCA só pode usar variáveis obtidas à custa dos
# dados fornecidos, por isso eventual informação externa também fica de fora.

# Temos 3 variáveis redundantes
cor(bd$Total, bd$Media)  # =1
cor(bd$Prop_U10, bd$Freq_U10) # =1
cor(bd$Anos_pico, as.numeric(bd$Ano_pico)) # =-1

# E as passivas que definimos na Etapa I
passivas <- c("Media", "Freq_U10", "Ano_pico", "nome_cientifico", "Familia", "Habitat", "Reprod_ilha")
ativas <- bd[, !(names(bd) %in% c("species", passivas))]
names(ativas)   # Devem ser 18 variáveis

# Verificar que não há NAs (a PCA não aceita valores omissos)
colSums(is.na(ativas))

##############################################################
################# VERIFICAÇÃO DA ADEQUAÇÃO ###################
######################### DA ANÁLISE #########################
##############################################################

correlation <- cor(ativas)
round(correlation, 3)
corrplot(correlation)

# Há dois blocos de correlações fortes: volume e regularidade
# As variáveis temporais (Anos_1o, Anos_ult, Anos_pico), o Declive e o Reap
# correlacionam-se pouco com as restantes.
# Existem padrões de correlação, por isso a PCA parece fazer sentido, mas o
# corrplot sozinho não chega para decidir: avançamos para os testes formais.

# Teste de Esfericidade de Bartlett
cortest.bartlett(correlation, n = nrow(ativas))
# H0: a matriz de correlações é uma matriz identidade
# Como o p-value é praticamente 0, rejeitamos H0. As variáveis estão correlacionadas

# MSA/KMO
KMO(correlation)
# Ambos variam entre 0 e 1 e são tanto maiores quanto mais cada
# variável pode ser prevista pelas restantes
# KMO global ≈ 0.68 (adequação medíocre), mas existem
# MSA individuais, como por exemplo Anos_ult (≈0.38), que ficam abaixo de 0.5.
# Vamos começar por retirar o Declive, porque abaixo de 0.5 é inaceitável 
# para a PCA e devemos começar pela que tem menor MSA. De seguida, o KMO volta
# a ser calculado.

# Passo 1: a variável com menor MSA é o Declive (≈0.23)
round(sort(KMO(cor(ativas))$MSAi), 2)
ativas <- ativas[, names(ativas) != "Declive"]

KMO(ativas)
round(sort(KMO(cor(ativas))$MSAi), 2)

# Passo 2: a variável com menor MSA passa a ser Anos_ult (≈0.37)
ativas <- ativas[, names(ativas) != "Anos_ult"]

KMO(ativas)
round(sort(KMO(cor(ativas))$MSAi), 2)

# Passo 3: a variável com menor MSA passa a ser Anos_pico (≈0.49)
ativas <- ativas[, names(ativas) != "Anos_pico"]

KMO(ativas)
round(sort(KMO(cor(ativas))$MSAi), 2)

# Passo 4: todas as variáveis têm MSA >= 0.5 (o menor é Reap, ≈0.63),
# por isso paramos de remover
# As variáveis que removemos saem da PCA mas entram no clustering da Etapa III

ncol(ativas)   # 15 variáveis ativas
passivas       # 7 variáveis passivas (3 redundantes e 4 externas)

# Voltamos a verificar a adequação com as 15 variáveis
correlation <- cor(ativas)
cortest.bartlett(correlation, n = nrow(ativas))
# p-value ≈ 0 → continuamos a rejeitar H0

KMO(correlation)
# KMO global ≈ 0.77 → adequação aceitável (entre 0.7 e 0.8)
# Todas as variáveis têm MSA individual >= 0.5, por isso podemos avançar.

##############################################################
################## MODELAÇÃO E ESCOLHA DO ####################
################### NÚMERO DE COMPONENTES ####################
##############################################################

# Como não sabemos à partida quantas componentes reter, começamos com o
# número máximo possível (tantas quantas as variáveis).

# Estandardização das variáveis (escalas muito diferentes: contagens, anos, proporções)
data_scaled <- scale(ativas)

# PCA com n componentes
n <- ncol(ativas)   # 15 componentes
pcn <- principal(data_scaled, nfactors = n, rotate = "none")
pcn$loadings

# Critério de Kaiser (SS loadings / valores próprios > 1)
round(pcn$values, 3)
sum(pcn$values > 1)
# 3 componentes têm valor próprio superior a 1 (≈7.38, 3.26 e
# 1.33). A 4.ª fica logo abaixo (≈0.94). O critério de Kaiser recomenda 3.

# Critério da variância acumulada
round(cumsum(pcn$values) / n, 3)
# 2 componentes ≈ 71%, 3 ≈ 80%, 4 ≈ 86%, 5 ≈ 91%.
# Adotamos um limiar intermédio de 75%, entre os 60% habituais nas ciências
# sociais e os 90% que podem ser exigidos nas ciências naturais, dado que este
# trabalho é um meio-termo de ambos.
# Este critério aponta para 3 componentes.

# Kaiser e variância acumulada sugerem 3, vamos ver o que diz o scree plot
plot(pcn$values, type = "b", main = "Scree plot - aves de Prince Edward Island",
     xlab = "Número da componente", ylab = "Valor próprio")
abline(h = 1, lty = 2, col = "red")

# A curva desce muito da 1.ª para a 2.ª e para a 3.ª componente
# e achata a partir da 3.ª. O cotovelo está na componente 3, o que aponta para
# reter as 2 componentes à sua esquerda.
# Os critérios não coincidem (Kaiser: 3, variância 75%: 3 e scree plot: 2),
# por isso usamos as comunalidades para decidir entre 2 e 3.

# Comunalidades
# n=2
n <- 2
pcn <- principal(data_scaled, nfactors = n, rotate = "none")
round(pcn$communality, 3)
# O Reap fica com comunalidade muito baixa (≈0.236). Perde mais de
# 75% da sua informação. As restantes variáveis ficam acima de 0.5

# n=3
n <- 3
pcn <- principal(data_scaled, nfactors = n, rotate = "none")
round(pcn$communality, 3)
# Com 3 componentes todas as comunalidades ficam acima de 0.5
# (o Reap sobe para ≈0.70).
# DECISÃO: retemos 3 componentes. Cumprem o critério de Kaiser e o das
# comunalidades e explicam cerca de 80% da variância total.

##############################################################
############## INTERPRETAÇÃO DAS COMPONENTES #################
##############################################################

pcn$loadings
# Sem rotação, quase todas as variáveis têm um loading alto na
# PC1, tanto as de volume (Total, Pico...) como as de regularidade (Prop,
# Prop_lacunas...). A PC1 mistura tudo e é difícil dar-lhe um nome. Além disso,
# há variáveis com loadings altos em duas componentes ao mesmo tempo
# (cross-loadings), por exemplo Anos_1o (PC1 e PC2). Por isso aplicamos uma
# rotação que reorganiza os loadings para cada variável ficar
# associada a uma só componente.

# r <= 1.5      → cross-loading problemático
# 1.5 < r <= 2  → cross-loading potencial
# r > 2         → o cross-loading pode ser ignorado

# Anos_1o: -0.54 na PC2 e 0.50 na PC1
r_Anos_1o <- 0.54^2 / 0.50^2     
r_Anos_1o # ≈ 1.17 → cross-loading problemático

# Interv_max: 0.68 na PC2 e -0.56 na PC1
r_Interv_max <- 0.68^2 / 0.56^2     
r_Interv_max # ≈ 1.47 → cross-loading problemático

# Prop_lacunas: -0.74 na PC1 e 0.51 na PC2
r_Prop_lacunas <- 0.74^2 / 0.51^2     
r_Prop_lacunas # ≈ 2.1 → pode ser ignorado, mas está no limite

# Interv_med: 0.71 na PC2 e -0.48 na PC1
r_Interv_med <- 0.71^2 / 0.48^2
r_Interv_med # ≈ 2.19 → pode ser ignorado, mas está no limite

# Começamos pela rotação, porque não obriga a perder variáveis.
# A rotação reorganiza os loadings para cada variável ficar associada a uma
# só componente. Não muda os 80% explicados no total, só os distribui de
# outra forma pelas componentes.

rpcn <- principal(data_scaled, nfactors = n, rotate = "quartimax")
print(rpcn$loadings)
# A quartimax tende a concentrar a informação na 1.ª componente.

rpcn <- principal(data_scaled, nfactors = n, rotate = "equamax")
print(rpcn$loadings)
r_Avist_ult <- 0.65^2/0.46^2
r_Avist_ult # ≈ 2 → cross-loading potencial
# Logo podemos excluir o equamax

rpcn <- principal(data_scaled, nfactors = n, rotate = "varimax")
print(rpcn$loadings)

r_Total_U10 <- 0.69^2 / 0.43^2 
r_Total_U10 # → o cross-loading pode ser ignorado

r_Avist_ult <- 0.67^2 / 0.42^2 
r_Avist_ult # → o cross-loading pode ser ignorado

r_Prop_U10 <- 0.79^2 / 0.3^2 
r_Prop_U10 # → o cross-loading pode ser ignorado

r_Interv_med <- 0.79^2 / 0.45^2
r_Interv_med # → o cross-loading pode ser ignorado

# Varimax não tem cross-loadings (todos os rácios > 2), 
# e é a rotação mais usada. Além disso, a quartimax tende a concentrar tudo na 
# 1.ª componente, e isso vê-se nos SS loadings (5,71 contra 5,35).

##############################################################
#################### CÁLCULO DOS SCORES ######################
##############################################################

# A solução final tem rotação, por isso os scores são calculados a partir dela.

bd$pc1_abundancia    <- as.numeric(scale(rpcn$scores[, 1]))
bd$pc2_fiabilidade   <- as.numeric(scale(rpcn$scores[, 2]))

# Sinal invertido: valores altos = mais intermitência (mais reaparecimentos)
# Fazemos isto porque o Reap ficou com loading negativo, o que torna a leitura
# mais intuitiva
bd$pc3_intermitencia <- -as.numeric(scale(rpcn$scores[, 3]))

# PC1 - 5.349 / 15 ≈ 35,7%
# PC2 - 4.911 / 15 ≈ 32,7%
# PC3 - 1.702 / 15 ≈ 11,3%

head(bd)

# A base de dados com 3 colunas novas, uma por componente. Cada valor
# é a posição da espécie nessa componente: 0 é a média, valores positivos
# estão acima da média e negativos abaixo (em desvios-padrão)

# Guardar a base de dados com os scores, para usar na Etapa III (clustering)
write.csv(bd, "bd_com_componentes.csv", row.names = FALSE)

##############################################################
###################### ETAPA III - CLUSTERING ################
##############################################################

# Ler os dados
bd <- read.csv("bd_com_componentes.csv", header = TRUE, sep = ",", stringsAsFactors = FALSE, fileEncoding = "UTF-8")

# Vamos usar as 3 componentes retidas e as variáveis retiradas da PCA por terem 
# MSA baixo (Declive, Anos_ult, Anos_pico). As restantes variáveis são usadas
# apenas para caracterizar os clusters.

# Primeiro vamos estandardizar as 3 variáveis
# Os scores já foram estandardizados na Etapa II

dados <- scale(bd[, c("Anos_pico", "Declive", "Anos_ult")])
# Agora todas têm o mesmo peso

bd2 <- data.frame(dados, bd[, c("pc1_abundancia", "pc2_fiabilidade", "pc3_intermitencia")])
str(bd2)
# 142 espécies e 6 variáveis de input

round(cor(bd2), 2)
# As componentes não estão correlacionadas entre si e as 3 variáveis
# trazem informação que a PCA não resume

##############################################################
###################### ESCOLHA MÉTRICA DA ####################
################### DISTÂNCIA E DO ALGORITMO ##############
##############################################################

# Calculamos as distâncias entre todos os pares de espécies 
# Hierarchical cluster, com distancia padrão (euclidiana)
pc_dist <- dist(bd2)
hclust <- hclust(pc_dist, method='single')
plot(hclust, hang=-1, labels=FALSE)

# Indica um comportamento de forte encadeamento, sem grupos claros.
# É de difícil interpretação, portanto não o usamos

hclust <- hclust(pc_dist, method='ward.D2')
plot(hclust, hang=-1, labels=FALSE)

# Com o método de Ward os grupos são mais definidos. Para passar de 4 
# para 3 grupos, a altura da união passa de ≈12 para ≈15, ou
# seja, juntaríamos grupos muito diferentes. Por isso cortamos em 4 grupos

# Corte do dendrograma em 4 grupos
groups.k4 <- cutree(hclust, k=4)
plot(hclust, hang=-1, labels=FALSE)
rect.hclust(hclust, k=4, border="magenta")

# Silhouette
plot(silhouette(groups.k4, pc_dist))
# A silhouette média é ≈ 0.26, uma estrutura fraca

# Método do cotovelo, para escolher o número de grupos do k-means

wssplot <- function(xx, nc=15, seed=1234){
  wss <- (nrow(xx)-1)*sum(apply(xx,2,var))
  for (i in 2:nc){
    set.seed(seed)
    wss[i] <- sum(kmeans(xx, centers=i)$withinss)}
  plot(1:nc, wss, type="b", xlab="Number of Clusters",
       ylab="Within groups sum of squares")}

wssplot(bd2, nc=15)
# O WSS plot não revela um ponto de inflexão claro no intervalo considerado

# Vamos testar com k=3
groups.k3 <- cutree(hclust, k=3)
plot(hclust, hang=-1, labels=FALSE)
rect.hclust(hclust, k=3, border="magenta")

# Silhouette
plot(silhouette(groups.k3, pc_dist))

# A silhouette média é ≈0.24, uma estrutura ainda mais fraca que a anterior
# Vamos observar a representação gráfica da Silhouette Score

# Silhouette Score
silhouette_scores <- function(data, k) {
  set.seed(123)
  km <- kmeans(data, centers = k, nstart = 25)
  sil <- silhouette(km$cluster, dist(data))
  return(sil)
}

k_values <- 2:15

avg_sil <- sapply(k_values, function(k) {
  sil <- silhouette_scores(bd2, k)
  mean(sil[, "sil_width"])
})

plot(k_values, avg_sil, type = "b", pch = 19,
     xlab = "Number of clusters (k)",
     ylab = "Average silhouette width")

# Há uma subida de k=4 (≈0.28) para k=5 (≈0.32). Os valores mais altos
# surgem entre k=11 e k=14. Decidimos escolher k=5, porque tantos grupos
# seriam difíceis de interpretar

# Vamos comparar o k-means (5 clusters) com o do hierárquico (4 clusters)
kmeans.k5 <- kmeans(bd2, centers=5,nstart=100)
groups.k5 <- cutree(hclust, k=5)
table(groups.k5)
table(kmeans.k5$cluster, groups.k4)

round(kmeans.k5$centers, 2)
kmeans.k5$size
# 1 - Ausentes há muito tempo: não são vistas há muito mais anos do que a média
# (Anos_ult muito alto, 2.54)
# 2 - Regulares mas pouco numerosas: aparecem de forma mais consistente
# (maior fiabilidade, 0.96) e com abundância um pouco abaixo da média (-0.23)
# 3 - Em declínio: aparecem cada vez menos e com interrupções
# (Declive -0.97 e intermitência 0.90)
# 4 - Em expansão: o pico foi há pouco tempo e a ocorrência está a aumentar
# (Anos_pico -1.05 e Declive 0.98)
# 5 - Comuns e regulares: muito mais numerosas do que a média
# (abundância 3.95) e com fiabilidade acima da média (0.31)


# Silhouette
plot(silhouette(kmeans.k5$cluster,dist(bd2)))
# Silhouette média ≈0.32, os grupos são pouco separados.

# Para melhor visualização
sil <- silhouette(kmeans.k5$cluster,dist(bd2))
plot(
  sil,
  col = c("#E6536B", "#A3A600", "#5ACB4A", "#2196E5", "#D000C5"),
  border = NA,
  main = "Silhouette - k-means (k = 5)",
  xlab = "Silhouette width"
)

# Representação gráfica da solução: Clusplot
clusplot(bd2, kmeans.k5$cluster, labels = 4, col.p = kmeans.k5$cluster)

# Vamos testar k=4 para verificar se uma solução mais simples é suficiente 
kmeans.k4 <- kmeans(bd2, centers=4,nstart=100)
kmeans.k4

# Silhouette
plot(silhouette(kmeans.k4$cluster,dist(bd2)))
# Com k=4 a silhouette desce para ≈0.29

# Representação gráfica da solução: Clusplot
clusplot(bd2, kmeans.k4$cluster, labels = 4, col.p = kmeans.k4$cluster)

# Interpretação dos clusters
kmeans.k4$centers

# Testar k=6 para k-means
kmeans.k6 <- kmeans(bd2, centers=6,nstart=100)
kmeans.k6

# Silhouette
plot(silhouette(kmeans.k6$cluster,dist(bd2)))

# Com k=6 a silhouette (≈0.32) quase que não melhora e surge um grupo pequeno,
# de 8 espécies
# Decidimos manter a solução k=5

# Representação gráfica da solução: Clusplot
clusplot(bd2, kmeans.k6$cluster, labels = 4, col.p = kmeans.k6$cluster)

# Interpretação dos clusters
kmeans.k6$centers

bd$cluster <- kmeans.k5$cluster

# Variáveis passivas por cluster
aggregate(bd[, c("Media", "Freq_U10", "Ano_pico")], by = list(cluster = bd$cluster), mean)

# 1 - Ausentes há muito tempo (16 espécies): Media ≈ 0.2, Freq_U10 = 0 e
# Ano_pico ≈ 1980.
# 2 - Regulares mas pouco numerosas (46): Media ≈ 24, Freq_U10 ≈ 9.6 e
#Ano_pico ≈ 1996
# 3 - Em declínio (45): Media ≈ 3.4, Freq_U10 ≈ 2.6 e Ano_pico ≈ 1987
# 4 - Em expansão (28): Media ≈ 0.9, Freq_U10 ≈ 3.6 e Ano_pico ≈ 2014
# 5 - Comuns e regulares (7): Media ≈ 187, Freq_U10 ≈ 9 e Ano_pico ≈ 1988

prop.table(table(bd$cluster, bd$Reprod_ilha, useNA = "ifany"), 1)
# 2 - Regulares e 5 - Comuns: 100% reprodutoras
# 3 - Em declínio: 96% reprodutoras
# 1 - Ausentes: 81%
# 4 - Em expansão: 75%, a proporção mais baixa

prop.table(table(bd$cluster, bd$Habitat, useNA = "ifany"), 1)
# 1 - Ausentes: Grassland 25%, seguido de Forest, Wetland e Woodland (19% cada)
# 2 - Regulares: Forest 35% e Woodland 20%
# 3 - Em declínio: muitas espécies de zonas húmidas (Wetland 31%, o valor mais
#alto). As aves de zonas húmidas são um dos grupos que estão a diminuir.
# 4 - Em expansão: floresta (39%), zonas húmidas (29%) e floresta aberta (21%).
# 5 - Comuns: cada uma das 7 espécies tem um habitat diferente

prop.table(table(bd$cluster, bd$Familia, useNA = "ifany"), 1)
# 1 - Ausentes: patos (Anatidae), maçaricos/galinholas (Scolopacidae) e corujas
# (Strigidae), com 12.5% cada
# 2 - Regulares: sobretudo mariquitas (Parulidae, 26%) e pardais americanos (Passerellidae, 13%)
# 3 - Em declínio: patos (Anatidae, 13%) e mariquitas (Parulidae, 13%), seguidos
# de papa-moscas (Tyrannidae, 9%).
# 4 - Em expansão: patos (Anatidae, 18%) e aves de rapina (Accipitridae, 14%)
# 5 - Comuns: cada espécie é de uma família diferente

split(bd$species, bd$cluster)
# Exemplos para o guia (espécies com mais avistamentos em cada cluster):
# 1 - Ausentes há muito tempo: Horned Lark, American Woodcock, Vesper Sparrow, Cliff Swallow
# 2 - Regulares mas pouco numerosas: Red-winged Blackbird, Savannah Sparrow, Red-eyed Vireo, Blue Jay
# 3 - Em declínio: House Sparrow, Great Black-backed Gull, Swainson's Thrush, Killdeer
# 4 - Em expansão: Canada Goose, Red-breasted Nuthatch, Downy Woodpecker, Bald Eagle
# 5 - Comuns e regulares: American Crow, American Robin, Common Grackle, Song Sparrow
# (as 7 espécies são estas 4 mais European Starling, Bank Swallow e Herring Gull)

write.csv(bd, "bd_final.csv", row.names = FALSE)