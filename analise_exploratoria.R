# Importando os dados
data <- read_table2("marketing_campaign.csv")

# Renomeando as variáveis
dados <- data %>%
  rename(
    ID = ID,
    Ano_Nascimento = Year_Birth,
    Escolaridade = Education,
    Estado_Civil = Marital_Status,
    Renda = Income,
    Criancas_em_casa = Kidhome,
    Adolescentes_em_casa = Teenhome,
    Data_cadastro_cliente = Dt_Customer,
    Dias_desde_ultima_compra = Recency,
    Gastos_em_vinhos = MntWines,
    Gastos_em_frutas = MntFruits,
    Gastos_em_carnes = MntMeatProducts,
    Gastos_em_peixes = MntFishProducts,
    Gastos_em_doces = MntSweetProducts,
    Gastos_em_joias = MntGoldProds,
    Compras_com_desconto = NumDealsPurchases,
    Compras_pela_web = NumWebPurchases,
    Compras_por_catalogo = NumCatalogPurchases,
    Compras_na_loja = NumStorePurchases,
    Visitas_ao_site_por_mes = NumWebVisitsMonth,
    Aceitou_campanha3 = AcceptedCmp3,
    Aceitou_campanha4 = AcceptedCmp4,
    Aceitou_campanha5 = AcceptedCmp5,
    Aceitou_campanha1 = AcceptedCmp1,
    Aceitou_campanha2 = AcceptedCmp2,
    Fez_reclamacao = Complain,
    Custo_contato = Z_CostContact,
    Receita = Z_Revenue,
    Respondeu_campanha = Response
  )

# Criando uma tabela do dicionário de variáveis
dicionario <- data.frame(
  Variável = c("ID", "Ano_Nascimento", "Escolaridade", "Estado_Civil", "Renda",
               "Criancas_em_casa", "Adolescentes_em_casa", "Data_cadastro_cliente",
               "Dias_desde_ultima_compra", "Gastos_em_vinhos", "Gastos_em_frutas",
               "Gastos_em_carnes", "Gastos_em_peixes", "Gastos_em_doces",
               "Gastos_em_joias", "Compras_com_desconto", "Compras_pela_web",
               "Compras_por_catalogo", "Compras_na_loja", "Visitas_ao_site_por_mes",
               "Aceitou_campanha1-5", "Fez_reclamacao", "Respondeu_campanha"),
  Descrição = c("Identificador único do cliente", "Ano de nascimento do cliente",
                "Nível educacional", "Estado civil", "Renda anual do cliente",
                "Número de crianças em casa", "Número de adolescentes em casa",
                "Data de cadastro do cliente", "Dias desde a última compra",
                "Gastos com vinhos", "Gastos com frutas", "Gastos com carnes",
                "Gastos com peixes", "Gastos com doces", "Gastos com joias",
                "Compras realizadas com desconto", "Compras pelo site",
                "Compras por catálogo", "Compras na loja física",
                "Visitas mensais ao site", "Aceitação de campanhas de marketing",
                "Cliente fez reclamação", "Respondeu à última campanha")
)

DT::datatable(dicionario,
              options = list(
                pageLength = 20,
                dom = 'Bfrtip',
                buttons = c('copy', 'csv', 'excel')
              ),
              class = 'cell-border stripe hover',
              rownames = FALSE,
              caption = htmltools::tags$caption(
                style = 'caption-side: bottom; text-align: center;',
                'Tabela 1: Dicionário completo das variáveis do estudo'
              ))


# 1. Converter Renda para numérico 
dados <- dados %>%
  mutate(Renda = suppressWarnings(as.numeric(Renda))) %>%  
  filter(!is.na(Renda))

# 2. Ajustar data de cadastro para Date e remover inválidos
dados <- dados %>%
  mutate(Data_cadastro_cliente = dmy(Data_cadastro_cliente)) %>%
  filter(!is.na(Data_cadastro_cliente))

# 3. Dias desde a ultima compra para numérico
dados <- dados %>%
  mutate(Dias_desde_ultima_compra = as.numeric(Dias_desde_ultima_compra)) %>%
  filter(!is.na(Dias_desde_ultima_compra))

# 4. Binárias padronizadas
vars_binarias <- c("Aceitou_campanha1", "Aceitou_campanha2", "Aceitou_campanha3",
                   "Aceitou_campanha4", "Aceitou_campanha5", "Fez_reclamacao", 
                   "Respondeu_campanha")

dados <- dados %>%
  mutate(across(all_of(vars_binarias), ~ ifelse(. > 0, 1, 0)))

# 5. Crianças e adolescentes em numérico
dados <- dados %>%
  mutate(
    Criancas_em_casa = suppressWarnings(as.numeric(Criancas_em_casa)),
    Adolescentes_em_casa = suppressWarnings(as.numeric(Adolescentes_em_casa))
  ) %>%
  filter(Criancas_em_casa >= 0 & Criancas_em_casa <= 10,
         Adolescentes_em_casa >= 0 & Adolescentes_em_casa <= 10)

# Convertendo em binária
dados <- dados %>%
  mutate(
    Tem_crianca = ifelse(Criancas_em_casa > 0, 1, 0),
    Tem_adolescente = ifelse(Adolescentes_em_casa > 0, 1, 0)
  )

dados <- dados[, !(names(dados) %in% c("Criancas_em_casa", "Adolescentes_em_casa"))]

# 6. Removendo colunas constantes
dados <- dados[, !(names(dados) %in% c("Custo_contato", "Receita"))]

# 7. Binárias em Fator
dados <- dados %>%
  mutate(across(all_of(vars_binarias), ~ factor(.)))

# 8. Criando idade
dados <- dados %>%
  mutate(
    Data_nascimento = ymd(paste0(Ano_Nascimento, "-01-01")),
    Idade = floor(interval(Data_nascimento, Data_cadastro_cliente) / years(1))
  )

# Dados quantitativos
dados_quanti <- dados %>%
  select(where(is.numeric)) %>%
  select(-c(ID, Ano_Nascimento))

# Dados qualitativos
dados_quali <- dados %>% select_if(~is.character(.) | is.factor(.))

# Resumo estatístico
resumo_numerico <- dados_quanti %>%
  summary() %>%
  as.data.frame() %>%
  round(2)

# Tabela de frequências - Estado Civil
dados <- dados %>%
  mutate(estado_civil = case_when(
    Estado_Civil %in% c("Married", "Together") ~ "Casado/Junto",
    Estado_Civil == "Single" ~ "Solteiro(a)",
    Estado_Civil == "Divorced" ~ "Divorciado(a)",
    Estado_Civil == "Widow" ~ "Viúvo(a)",
    TRUE ~ "Outros/Desconhecido"
  )) %>%
  mutate(estado_civil = factor(estado_civil))

dados <- dados[, !(names(dados) %in% c("Estado_Civil"))]

# Criando tabela descritiva profissional
dados_quanti %>%
  select(Renda, Idade, Dias_desde_ultima_compra, Gastos_em_vinhos, 
         Gastos_em_carnes, Gastos_em_frutas, Gastos_em_joias) %>%
  summary() %>%
  as.data.frame() %>%
  kbl(caption = "Tabela 2: Estatísticas descritivas das principais variáveis quantitativas",
      booktabs = TRUE, digits = 2) %>%
  kable_styling(bootstrap_options = c("striped", "hover", "condensed"), 
                full_width = FALSE, position = "center") %>%
  row_spec(0, bold = TRUE, background = "#3498DB", color = "white")

# Histograma idade
g1 <- ggplot(dados, aes(x = Idade)) +
  geom_histogram(aes(y = after_stat(density)), bins = 30, 
                 fill = "#3498DB", color = "white", alpha = 0.7) +
  geom_density(color = "#E74C3C", size = 1.2) +
  labs(x = "Idade (anos)", y = "Densidade", 
       title = "Distribuição da Idade dos Clientes",
       subtitle = "Histograma com curva de densidade") +
  tema_profissional

# Histograma renda
g2 <- ggplot(dados, aes(x = Renda)) +
  geom_histogram(aes(y = after_stat(density)), bins = 30, 
                 fill = "#2ECC71", color = "white", alpha = 0.7) +
  geom_density(color = "#E74C3C", size = 1.2) +
  labs(x = "Renda (R$)", y = "Densidade", 
       title = "Distribuição da Renda dos Clientes",
       subtitle = "Histograma com curva de densidade") +
  tema_profissional

grid.arrange(g1, g2, ncol = 2)

g1_bar <- ggplot(dados, aes(x = Escolaridade, fill = Escolaridade)) +
  geom_bar(alpha = 0.8) +
  labs(x = "Nível de Escolaridade", y = "Frequência", 
       title = "Distribuição da Escolaridade") +
  tema_profissional +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

g2_bar <- ggplot(dados, aes(x = estado_civil, fill = estado_civil)) +
  geom_bar(alpha = 0.8) +
  labs(x = "Estado Civil", y = "Frequência", 
       title = "Distribuição do Estado Civil") +
  tema_profissional

grid.arrange(g1_bar, g2_bar, ncol = 2)

# Selecionando variáveis principais para correlação
var_cor <- c("Renda", "Idade", "Dias_desde_ultima_compra",
             "Gastos_em_vinhos", "Gastos_em_frutas", "Gastos_em_carnes",
             "Gastos_em_peixes", "Gastos_em_doces", "Gastos_em_joias",
             "Compras_pela_web", "Compras_na_loja", "Visitas_ao_site_por_mes")

# Matriz de correlação com corrplot
M <- cor(dados[, var_cor], use = "complete.obs")

corrplot(M, method = "color", type = "upper", order = "hclust",
         tl.col = "black", tl.srt = 45, tl.cex = 0.8,
         addCoef.col = "black", number.cex = 0.7,
         col = colorRampPalette(c("#E74C3C", "white", "#2ECC71"))(200),
         title = "Matriz de Correlação - Principais Variáveis",
         mar = c(0, 0, 2, 0))

# Teste de Shapiro-Wilk
resultados_shapiro <- sapply(dados_quanti, shapiro.test)

# Resumo dos resultados
resultados_df <- data.frame(
  Variável = names(resultados_shapiro),
  `P-valor` = round(sapply(resultados_shapiro, function(x) x$p.value), 4),
  `Normal?` = ifelse(sapply(resultados_shapiro, function(x) x$p.value) > 0.05, "Sim", "Não")
)

DT::datatable(resultados_df,
              options = list(pageLength = 15, dom = 't'),
              rownames = FALSE,
              caption = "Tabela 3: Teste de Normalidade de Shapiro-Wilk",
              class = 'cell-border stripe hover') %>%
  formatStyle("P-valor",
              backgroundColor = styleInterval(0.05, c("#FFCDD2", "#C8E6C9")))

# Distância de Mahalanobis
distancias_outlier <- mahalanobis(dados_quanti, 
                                  center = colMeans(dados_quanti), 
                                  cov = cov(dados_quanti))

p_valores_qui <- round(pchisq(distancias_outlier, df = ncol(dados_quanti), lower.tail = FALSE), 4)

# QQ-plot
ggplot(data = data.frame(distancias_outlier), 
       mapping = aes(sample = distancias_outlier)) +
  stat_qq_band(distribution = "chisq", dparams = list(df = ncol(dados_quanti)),
               fill = "#3498DB", alpha = 0.2) +
  stat_qq_line(distribution = "chisq", dparams = list(df = ncol(dados_quanti)),
               color = "#E74C3C", size = 1.2) +
  stat_qq_point(distribution = "chisq", dparams = list(df = ncol(dados_quanti)),
                color = "#2C3E50", alpha = 0.6) +
  labs(x = "Quantis Teóricos (χ²)", y = "Quantis Amostrais",
       title = "QQ-plot para Detecção de Outliers",
       subtitle = "Distância de Mahalanobis vs Distribuição Qui-quadrado") +
  tema_profissional

# Top 10 outliers
outliers_table <- cbind(dados_quanti, distancias_outlier) %>%
  arrange(desc(distancias_outlier)) %>%
  head(10) %>%
  select(ID, Renda, Idade, Gastos_em_vinhos, Dias_desde_ultima_compra, distancias_outlier)

DT::datatable(outliers_table,
              options = list(pageLength = 10, dom = 't'),
              rownames = FALSE,
              caption = "Tabela 4: Top 10 outliers identificados pela distância de Mahalanobis",
              class = 'cell-border stripe hover') %>%
  formatRound(columns = c("Renda", "Gastos_em_vinhos", "distancias_outlier"), digits = 2)


