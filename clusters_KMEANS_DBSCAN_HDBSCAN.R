# Seleção das variáveis
vars_cluster <- c("Renda", "Idade", "Dias_desde_ultima_compra", "Gastos_em_vinhos",
                  "Gastos_em_frutas", "Gastos_em_carnes", "Gastos_em_joias",
                  "Compras_com_desconto", "Compras_pela_web", "Compras_na_loja",
                  "Visitas_ao_site_por_mes")

dados_cluster <- dados_quanti[, vars_cluster]
df <- scale(dados_cluster)

# Cluster hierárquico
hc <- eclust(df, "hclust", hc_metric = "euclidian", hc_method = "ward.D")

# Dendrograma
fviz_dend(hc, k = 3, rect = TRUE, rect_fill = TRUE,
          rect_border = c("#3498DB", "#2ECC71", "#E74C3C"),
          color_labels_by_k = TRUE,
          ggtheme = tema_profissional) +
  labs(title = "Dendrograma - Clusterização Hierárquica",
       subtitle = "Método: Ward | Distância: Euclidiana | k = 3 clusters")

# Método do Cotovelo
wss <- (nrow(df) - 1) * sum(apply(df, 2, var))
for (i in 2:15) wss[i] <- sum(kmeans(df, centers = i)$withinss)

p1 <- qplot(1:15, wss, geom = c("point", "line"),
            xlab = "Número de Clusters (k)", 
            ylab = "Soma de Quadrados Intra-cluster") +
  geom_vline(xintercept = 3, linetype = "dashed", color = "#E74C3C", size = 1) +
  labs(title = "Método do Cotovelo",
       subtitle = "Ponto de inflexão sugere k = 3") +
  tema_profissional

# Método da Silhueta
avg_sil <- function(k) {
  km.res <- kmeans(df, centers = k, nstart = 25)
  ss <- silhouette(km.res$cluster, dist(df))
  mean(ss[, 3])
}
k.values <- 2:10
avg_sil_values <- map_dbl(k.values, avg_sil)

p2 <- qplot(k.values, avg_sil_values, geom = c("point", "line"),
            xlab = "Número de Clusters (k)", 
            ylab = "Silhueta Média") +
  geom_vline(xintercept = 3, linetype = "dashed", color = "#E74C3C", size = 1) +
  labs(title = "Método da Silhueta",
       subtitle = "Maior valor de silhueta em k = 3") +
  tema_profissional

grid.arrange(p1, p2, ncol = 2)


# Gap Statistic
set.seed(123)
hcluster <- clusGap(df, FUN = hcut, K.max = 7, B = 50)

dat <- data.table(hcluster$Tab)
dat[, k := .I]

p <- ggplot(dat, aes(k, gap)) + 
  geom_line(size = 1.2, color = "#3498DB") + 
  geom_point(size = 4, color = "#2C3E50") +
  geom_errorbar(aes(ymax = gap + SE.sim, ymin = gap - SE.sim), 
                width = 0.25, color = "#E74C3C", size = 0.8) +
  geom_vline(xintercept = 3, linetype = "dashed", color = "#E74C3C", size = 1) +
  labs(title = "Estatística Gap Bootstrap",
       x = "Número de Clusters (k)", 
       y = "Gap Statistic") +
  tema_profissional

print(p)

# K-means com k=3
set.seed(123)
km.res <- kmeans(df, centers = 3, nstart = 25)
dados$Cluster <- as.factor(km.res$cluster)

# Visualização
fviz_cluster(km.res, data = df, 
             palette = c("#3498DB", "#2ECC71", "#E74C3C"),
             ellipse.type = "convex",
             star.plot = TRUE,
             repel = TRUE,
             ggtheme = tema_profissional) +
  labs(title = "Clusters de Clientes - Visualização PCA",
       subtitle = "K-means com k = 3 clusters")

# Perfis dos clusters
perfis_clusters <- dados_quanti %>%
  mutate(Cluster = paste0("Cluster ", km.res$cluster)) %>%
  group_by(Cluster) %>%
  summarise(
    N_Clientes = n(),
    Renda_Média = round(mean(Renda, na.rm = TRUE), 0),
    Idade_Média = round(mean(Idade, na.rm = TRUE), 1),
    Dias_Última_Compra = round(mean(Dias_desde_ultima_compra, na.rm = TRUE), 1),
    Vinhos = round(mean(Gastos_em_vinhos, na.rm = TRUE), 0),
    Carnes = round(mean(Gastos_em_carnes, na.rm = TRUE), 0),
    Frutas = round(mean(Gastos_em_frutas, na.rm = TRUE), 0),
    Joias = round(mean(Gastos_em_joias, na.rm = TRUE), 0),
    Compras_Web = round(mean(Compras_pela_web, na.rm = TRUE), 1),
    Compras_Loja = round(mean(Compras_na_loja, na.rm = TRUE), 1)
  )

DT::datatable(perfis_clusters,
              options = list(pageLength = 10, dom = 't', scrollX = TRUE),
              rownames = FALSE,
              caption = "Tabela 6: Características médias dos clusters identificados",
              class = 'cell-border stripe hover') %>%
  formatRound(columns = c("Renda_Média", "Vinhos", "Carnes", "Frutas", "Joias"), digits = 0)

# Variáveis qualitativas
variaveis_qualitativas <- c("Tem_crianca", "Tem_adolescente", "estado_civil", "Escolaridade")

plots_qualis <- list()

for (var in variaveis_qualitativas) {
  p <- ggplot(dados, aes(x = Cluster, fill = !!sym(var))) +
    geom_bar(position = "fill") +
    scale_y_continuous(labels = scales::percent_format()) +
    scale_fill_brewer(palette = "Set2") +
    labs(title = paste(var),
         y = "Proporção", x = "Cluster") +
    tema_profissional
  plots_qualis[[var]] <- p
}

wrap_plots(plots_qualis, nrow = 2, ncol = 2)

# Variáveis quantitativas
variaveis_quant <- c("Renda", "Idade", "Gastos_em_vinhos", "Gastos_em_carnes", 
                     "Gastos_em_frutas", "Gastos_em_joias")

plots_quant <- list()

for (var in variaveis_quant) {
  p <- ggplot(dados, aes(x = .data[[var]], fill = Cluster)) +
    geom_density(alpha = 0.5) +
    scale_fill_manual(values = c("#3498DB", "#2ECC71", "#E74C3C")) +
    labs(title = var,
         x = var, y = "Densidade") +
    tema_profissional
  plots_quant[[var]] <- p
}

wrap_plots(plots_quant, nrow = 3, ncol = 2)


####  Cluster 1: Consumidores Moderados e Tradicionais
# Renda média e padrão de consumo equilibrado
# Destaque para gastos moderados em vinhos e carnes
# Preferência por compras em lojas físicas, mas também utilizam canais online
# Idade média de 48 anos - perfil mais maduro e tradicional
# Valorizam produtos específicos, mas de forma comedida

#### Cluster 2: Baixo Consumo e Menor Poder Aquisitivo
# Menor renda entre os grupos
# Gastos reduzidos em todas as categorias
# Baixa interação com canais digitais e descontos
# Idade média de 41 anos - perfil mais jovem
# Economicamente restritos e com baixo engajamento

#### Cluster 3: Consumidores Premium e Altamente Engajados
# Maior renda e maiores gastos em todas as categorias
# Consumidores sofisticados (vinhos, carnes, joias)
# Utilizam todos os canais de venda com alta frequência
# Idade média de 45 anos
# Público mais valioso para ações de marketing e fidelização


# K-means
kmeans_res <- kmeans(df, centers = 3)

# DBSCAN com diferentes parâmetros
dbscan_res1 <- dbscan(df, eps = 0.8, minPts = 5)
dbscan_res2 <- dbscan(df, eps = 1.5, minPts = 6)
dbscan_res3 <- dbscan(df, eps = 2, minPts = 8)

# HDBSCAN
hdbscan_res1 <- hdbscan(df, minPts = 5)
hdbscan_res2 <- hdbscan(df, minPts = 7)

# Visualização K-means
p1 <- fviz_cluster(list(data = df, cluster = kmeans_res$cluster), 
                   palette = c("#3498DB", "#2ECC71", "#E74C3C"),
                   geom = "point", 
                   ellipse.type = "convex",
                   ggtheme = tema_profissional) +
  labs(title = "K-means (k = 3)")

# Visualização DBSCAN
p2 <- fviz_cluster(list(data = df, cluster = dbscan_res1$cluster), 
                   palette = "Set2",
                   geom = "point", 
                   ggtheme = tema_profissional) +
  labs(title = "DBSCAN (eps = 0.8, minPts = 5)")

p3 <- fviz_cluster(list(data = df, cluster = dbscan_res3$cluster), 
                   palette = "Set2",
                   geom = "point", 
                   ggtheme = tema_profissional) +
  labs(title = "DBSCAN (eps = 2, minPts = 8)")

# Visualização HDBSCAN
p4 <- fviz_cluster(list(data = df, cluster = hdbscan_res1$cluster), 
                   palette = "Set2",
                   geom = "point", 
                   ggtheme = tema_profissional) +
  labs(title = "HDBSCAN (minPts = 5)")

p5 <- fviz_cluster(list(data = df, cluster = hdbscan_res2$cluster), 
                   palette = "Set2",
                   geom = "point", 
                   ggtheme = tema_profissional) +
  labs(title = "HDBSCAN (minPts = 7)")

grid.arrange(p1, p2, p3, p4, p5, ncol = 2, nrow = 3)


# Silhueta
sil_kmeans <- silhouette(kmeans_res$cluster, dist(df))
sil_dbscan <- silhouette(dbscan_res1$cluster, dist(df))
sil_hdbscan <- silhouette(hdbscan_res2$cluster, dist(df))

# Gráficos de silhueta
p_sil1 <- fviz_silhouette(sil_kmeans, palette = c("#3498DB", "#2ECC71", "#E74C3C")) +
  labs(title = "K-means - Silhueta") +
  tema_profissional

p_sil2 <- fviz_silhouette(sil_dbscan, palette = "Set2") +
  labs(title = "DBSCAN - Silhueta") +
  tema_profissional

p_sil3 <- fviz_silhouette(sil_hdbscan, palette = "Set2") +
  labs(title = "HDBSCAN - Silhueta") +
  tema_profissional

grid.arrange(p_sil1, p_sil2, p_sil3, ncol = 2, nrow = 2)

# Silhueta
sil_kmeans <- silhouette(kmeans_res$cluster, dist(df))
sil_dbscan <- silhouette(dbscan_res1$cluster, dist(df))
sil_hdbscan <- silhouette(hdbscan_res2$cluster, dist(df))

# Gráficos de silhueta
p_sil1 <- fviz_silhouette(sil_kmeans, palette = c("#3498DB", "#2ECC71", "#E74C3C")) +
  labs(title = "K-means - Silhueta") +
  tema_profissional

p_sil2 <- fviz_silhouette(sil_dbscan, palette = "Set2") +
  labs(title = "DBSCAN - Silhueta") +
  tema_profissional

p_sil3 <- fviz_silhouette(sil_hdbscan, palette = "Set2") +
  labs(title = "HDBSCAN - Silhueta") +
  tema_profissional

grid.arrange(p_sil1, p_sil2, p_sil3, ncol = 2, nrow = 2)

# Cálculo das métricas
mean_sil_kmeans <- mean(sil_kmeans[, 3])
mean_sil_dbscan <- mean(sil_dbscan[, 3])
mean_sil_hdbscan <- mean(sil_hdbscan[, 3])

# Calinski-Harabasz
ch_kmeans <- calinhara(df, kmeans_res$cluster)
ch_dbscan <- calinhara(df, dbscan_res1$cluster)
ch_hdbscan <- calinhara(df, hdbscan_res2$cluster)

# Índice de Dunn
dunn_kmeans <- dunn(dist(df), kmeans_res$cluster)
dunn_dbscan <- dunn(dist(df), dbscan_res1$cluster)
dunn_hdbscan <- dunn(dist(df), hdbscan_res2$cluster)

# Tabela comparativa
tabela_comparacao <- tibble(
  Método = c("K-means", "DBSCAN", "HDBSCAN"),
  `Silhueta Média` = round(c(mean_sil_kmeans, mean_sil_dbscan, mean_sil_hdbscan), 4),
  `Calinski-Harabasz` = round(c(ch_kmeans, ch_dbscan, ch_hdbscan), 2),
  `Índice de Dunn` = round(c(dunn_kmeans, dunn_dbscan, dunn_hdbscan), 4),
  `Nº Clusters` = c(length(unique(kmeans_res$cluster)), 
                    length(unique(dbscan_res1$cluster[dbscan_res1$cluster != 0])),
                    length(unique(hdbscan_res2$cluster[hdbscan_res2$cluster != 0]))),
  `Ruído/Outliers` = c("0", 
                       sum(dbscan_res1$cluster == 0),
                       sum(hdbscan_res2$cluster == 0))
)

DT::datatable(tabela_comparacao,
              options = list(pageLength = 10, dom = 't'),
              rownames = FALSE,
              caption = "Tabela 7: Métricas comparativas entre métodos de clusterização",
              class = 'cell-border stripe hover') %>%
  formatStyle(columns = c("Silhueta Média", "Calinski-Harabasz", "Índice de Dunn"),
              background = styleColorBar(c(0, max(tabela_comparacao[,2:4], na.rm = TRUE)), "#C8E6C9"))


