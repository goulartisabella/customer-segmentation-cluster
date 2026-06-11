# PCA
componentes_principais <- prcomp(dados_quanti, scale = TRUE)

# Variância explicada
var_individual <- componentes_principais$sdev^2 / sum(componentes_principais$sdev^2)
var_acumulada <- cumsum(var_individual)

var_explicada <- data.frame(
  PC = paste0("PC", 1:length(var_individual)),
  Autovalor = round(componentes_principais$sdev^2, 3),
  Variância_Individual = round(var_individual * 100, 2),
  Variância_Acumulada = round(var_acumulada * 100, 2)
)

# Gráfico de scree
scree_plot <- fviz_eig(componentes_principais, 
                       addlabels = TRUE, 
                       barfill = "#3498DB",
                       barcolor = "#2C3E50",
                       linecolor = "#E74C3C",
                       ncp = 10) +
  labs(title = "Variância Explicada por Componente Principal",
       subtitle = "Método: Scree Plot") +
  tema_profissional +
  theme(plot.title = element_text(hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5))

print(scree_plot)

DT::datatable(var_explicada[1:10, ],
              options = list(pageLength = 10, dom = 't'),
              rownames = FALSE,
              caption = "Tabela 5: Variância explicada pelos componentes principais",
              class = 'cell-border stripe hover') %>%
  formatStyle(columns = c("Variância_Individual", "Variância_Acumulada"),
              background = styleColorBar(c(0, 100), "#C8E6C9"))

# Análise Fatorial
dados_pca <- principal(dados_quanti, nfactors = 2, rotate = "none", residuals = TRUE)

# Gráfico de cargas
aux_graf_cargas <- data.frame(
  pc1 = c(dados_pca$loadings[,1]),
  pc2 = c(dados_pca$loadings[,2]),
  row.names = rownames(dados_pca$loadings)
)

plot_cargas <- ggplot(aux_graf_cargas, aes(x = pc1, y = pc2, label = rownames(aux_graf_cargas))) +
  geom_point(size = 3, color = "#3498DB") +
  geom_text(vjust = -0.8, hjust = 0.5, size = 3.5) +
  geom_hline(yintercept = 0, linetype = "dashed", alpha = 0.5) +
  geom_vline(xintercept = 0, linetype = "dashed", alpha = 0.5) +
  labs(x = "PC1", y = "PC2",
       title = "Cargas Fatoriais - Componentes Principais",
       subtitle = "Projeção das variáveis nos dois primeiros componentes") +
  tema_profissional

print(plot_cargas)

