# ==========================================================
# 1. PACOTES
# ==========================================================

})
install.packages("dplyr")
install.packages(c("readxl","psych","dplyr","gtsummary"))
install.packages("ggplot2")
install.packages("tidyr")

library(tidyr)
library(knitr)
library(kableExtra)
library(scales)
library(readxl)
library(psych)
library(dplyr)
library(ggplot2)

dados <- read_excel("C:/Users/Administrator/Desktop/Dados/Base.xlsx")


set.seed(123)

# ==========================================================
# 2. PALETA INSTITUCIONAL
# ==========================================================
fipag_azul <- "#0077B6"
fipag_ciano <- "#00B4D8"
fipag_claro <- "#90E0EF"
uem_verde <- "#006D3C"
uem_dourado <- "#F4A300"
uem_escuro <- "#0B3D2E"


# ==========================================================
# 6. FAIXA ETÁRIA
# ==========================================================
dados$Faixa_Idade <- cut(dados$Idade,
                         breaks=c(18,25,35,45,55,65),
                         labels=c("18–25","26–35","36–45","46–55","56–65"),
                         include.lowest=TRUE)

# ==========================================================
# 7. ESTATÍSTICA DESCRITIVA
# ==========================================================
demo_table <- dados %>%
  select(Sexo, Faixa_Idade, Escolaridade, Municipio) %>%
  tbl_summary(percent="column")

print(demo_table)

# ==========================================================
# 8. GRÁFICOS DESCRITIVOS
# ==========================================================

sexo_tab <- as.data.frame(table(dados$Sexo))
colnames(sexo_tab) <- c("Sexo","Freq")

sexo_tab$Perc <- round(100 * sexo_tab$Freq / sum(sexo_tab$Freq), 1)

ggplot(sexo_tab, aes(x = "", y = Freq, fill = Sexo)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y") +
  geom_text(aes(label = paste0(Perc, "%")),
            position = position_stack(vjust = 0.5),
            color = "white",
            size = 5) +
  scale_fill_manual(values = c("#0077B6", "#006D3C")) +
  theme_void()

#
mun_tab <- as.data.frame(table(dados$Municipio))
colnames(mun_tab) <- c("Municipio","Freq")

mun_tab$Perc <- round(100 * mun_tab$Freq / sum(mun_tab$Freq), 1)

ggplot(mun_tab, aes(x = "", y = Freq, fill = Municipio)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y") +
  geom_text(aes(label = paste0(Perc, "%")),
            position = position_stack(vjust = 0.5),
            size = 4,
            color = "white") +
  scale_fill_manual(values = c("#0077B6","#00B4D8","#006D3C","#F4A300")) +
  theme_void()
#
idade_tab <- as.data.frame(table(dados$Faixa_Idade))
colnames(idade_tab) <- c("Faixa","Freq")

idade_tab$Perc <- round(100 * idade_tab$Freq / sum(idade_tab$Freq), 1)

ggplot(idade_tab, aes(x = Faixa, y = Freq, fill = Faixa)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = paste0(Perc, "%")), vjust = -0.5) +
  scale_fill_manual(values = c("#0077B6","#00B4D8","#90E0EF","#006D3C","#F4A300")) +
  labs(title = "Distribuição por Faixa Etária (%)") +
  theme_minimal() +
  theme(legend.position = "none")
#
edu_tab <- as.data.frame(table(dados$Escolaridade))
colnames(edu_tab) <- c("Escolaridade","Freq")

edu_tab$Perc <- round(100 * edu_tab$Freq / sum(edu_tab$Freq), 1)

ggplot(edu_tab, aes(x = Escolaridade, y = Freq, fill = Escolaridade)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = paste0(Perc, "%")), vjust = -0.5) +
  scale_fill_manual(values = c("#006D3C","#0077B6","#F4A300")) +
  theme_minimal() +
  theme(legend.position = "none")



dados %>%
  count(Municipio, Tempo_uso) %>%
  group_by(Municipio) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = Municipio, y = prop, fill = Tempo_uso)) +
  geom_bar(stat = "identity", position = "dodge") +
  geom_text(
    aes(label = percent(prop)),
    position = position_dodge(width = 0.9),
    vjust = -0.3,
    size = 3
  ) +
  scale_y_continuous(labels = percent) +
  scale_fill_manual(values = c(fipag_azul, fipag_ciano, uem_verde)) +
  theme_minimal() +
  labs(
    title = "Tempo de Uso da FIPAG por Município",
    x = "Município",
    y = "Percentagem",
    fill = "Tempo de Uso"
  )





# ==========================================================
# 9. CONVERTER PARA NUMÉRICO
# ==========================================================
E_num <- E
P_num <- P

# ==========================================================
# 10. ALPHA DE CRONBACH (POR DIMENSÃO)
# ==========================================================

alpha_Tang_E <- psych::alpha(E_num[,1:4])
alpha_Fiab_E <- psych::alpha(E_num[,5:8])
alpha_Resp_E <- psych::alpha(E_num[,9:12])
alpha_Seg_E  <- psych::alpha(E_num[,13:16])
alpha_Emp_E  <- psych::alpha(E_num[,17:22])

alpha_Tang_P <- psych::alpha(P_num[,1:4])
alpha_Fiab_P <- psych::alpha(P_num[,5:8])
alpha_Resp_P <- psych::alpha(P_num[,9:12])
alpha_Seg_P  <- psych::alpha(P_num[,13:16])
alpha_Emp_P  <- psych::alpha(P_num[,17:22])

alpha_table <- data.frame(
  Dimensao=c("Tang","Fiab","Resp","Seg","Emp"),
  Alpha_E=c(alpha_Tang_E$total$raw_alpha,
            alpha_Fiab_E$total$raw_alpha,
            alpha_Resp_E$total$raw_alpha,
            alpha_Seg_E$total$raw_alpha,
            alpha_Emp_E$total$raw_alpha),
  Alpha_P=c(alpha_Tang_P$total$raw_alpha,
            alpha_Fiab_P$total$raw_alpha,
            alpha_Resp_P$total$raw_alpha,
            alpha_Seg_P$total$raw_alpha,
            alpha_Emp_P$total$raw_alpha)
)

print(alpha_table)

# ==========================================================
# 11. SERVQUAL (DIMENSÕES)
# ==========================================================

dados <- dados %>%
  mutate(
    Tang_E=rowMeans(E_num[,1:4]),
    Fiab_E=rowMeans(E_num[,5:8]),
    Resp_E=rowMeans(E_num[,9:12]),
    Seg_E=rowMeans(E_num[,13:16]),
    Emp_E=rowMeans(E_num[,17:22]),
    
    Tang_P=rowMeans(P_num[,1:4]),
    Fiab_P=rowMeans(P_num[,5:8]),
    Resp_P=rowMeans(P_num[,9:12]),
    Seg_P=rowMeans(P_num[,13:16]),
    Emp_P=rowMeans(P_num[,17:22])
  )

# ==========================================================
# 12. GAP SERVQUAL
# ==========================================================

dados <- dados %>%
  mutate(
    Gap_Tang = Tang_P - Tang_E,
    Gap_Fiab = Fiab_P - Fiab_E,
    Gap_Resp = Resp_P - Resp_E,
    Gap_Seg  = Seg_P - Seg_E,
    Gap_Emp  = Emp_P - Emp_E
  )

# ==========================================================
# 13. SATISFAÇÃO BASEADA NO GAP (CORRETO)
# ==========================================================

dados$Satisfacao <- rowMeans(dados[,c("Gap_Tang","Gap_Fiab","Gap_Resp","Gap_Seg","Gap_Emp")])





# ==========================================================
# 14. QUI-QUADRADO (DEPOIS DOS GAPS)
# ==========================================================
# remover coluna "Alta" (que tem zeros)
tab_chi2 <- tab_chi[, colSums(tab_chi) > 0]

# teste qui-quadrado corrigido
chi_result <- chisq.test(tab_chi2)
print(chi_result)


fisher_result <- fisher.test(tab_chi)
print(fisher_result)

# ==========================================================
# 15. GRÁFICO QUI-QUADRADO
# ==========================================================

ggplot(dados,aes(Satisfacao_cat,fill=Sexo))+
  geom_bar(position="dodge")+
  scale_fill_manual(values=c(fipag_azul,uem_verde))+
  theme_minimal()+
  labs(title="Satisfação por Sexo (GAP SERVQUAL)")


dados$Satisfacao_cat <- cut(
  dados$Satisfacao,
  breaks = quantile(dados$Satisfacao, probs = c(0, 0.33, 0.66, 1), na.rm = TRUE),
  include.lowest = TRUE,
  labels = c("Baixa", "Media", "Alta")
)



# cores estilo FIPAG / UEM
fipag_azul <- "#003366"
fipag_dourado <- "#D4AF37"
fipag_ciano <- "#00AEEF"
uem_verde <- "#2E8B57"
uem_dourado <- "#C9A227"
uem_escuro <- "#1C3D1C"





ggplot(serv_long, aes(Dim, Valor, fill = Tipo)) +
  geom_bar(stat = "identity", position = "dodge") +
  geom_text(aes(label = round(Valor,2)),
            position = position_dodge(width = 0.9),
            vjust = -0.3,
            size = 3) +
  scale_fill_manual(values = c(fipag_azul, fipag_dourado)) +
  theme_minimal() +
  labs(title = "SERVQUAL (Expectativa vs Percepção)")


ggplot(servqual_table, aes(Dimensao, GAP, fill = Dimensao)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = round(GAP,2)), vjust = -0.3) +
  scale_fill_manual(values = c(
    fipag_azul, fipag_ciano, uem_verde, uem_dourado, uem_escuro
  )) +
  theme_minimal() +
  labs(title = "GAP SERVQUAL")

# ==========================================================
# 16. TABELA SERVQUAL
# ==========================================================

servqual_table <- data.frame(
  Dimensao=c("Tang","Fiab","Resp","Seg","Emp"),
  Expectativa=c(mean(dados$Tang_E),
                mean(dados$Fiab_E),
                mean(dados$Resp_E),
                mean(dados$Seg_E),
                mean(dados$Emp_E)),
  Percepcao=c(mean(dados$Tang_P),
              mean(dados$Fiab_P),
              mean(dados$Resp_P),
              mean(dados$Seg_P),
              mean(dados$Emp_P))
)

servqual_table$GAP <- servqual_table$Percepcao - servqual_table$Expectativa

print(servqual_table)












































































# ==========================================================
# 17. GRÁFICO SERVQUAL
# ==========================================================

serv_long <- data.frame(
  Dim=c(rep(servqual_table$Dimensao,2)),
  Valor=c(servqual_table$Expectativa,servqual_table$Percepcao),
  Tipo=rep(c("Expectativa","Percepção"),each=5)
)

ggplot(serv_long,aes(Dim,Valor,fill=Tipo))+
  geom_bar(stat="identity",position="dodge")+
  scale_fill_manual(values=c(fipag_azul,fipag_dourado))+
  theme_minimal()+
  labs(title="SERVQUAL")

# ==========================================================
# 18. GRÁFICO GAP
# ==========================================================

ggplot(servqual_table,aes(Dimensao,GAP,fill=Dimensao))+
  geom_bar(stat="identity")+
  scale_fill_manual(values=c(fipag_azul,fipag_ciano,uem_verde,uem_dourado,uem_escuro))+
  theme_minimal()+
  labs(title="GAP SERVQUAL")

#


# ==========================================================
# SATISFAÇÃO GLOBAL (BASEADA NOS GAPS)
# ==========================================================

dados$Satisfacao <- rowMeans(dados[,c(
  "Gap_Tang","Gap_Fiab","Gap_Resp","Gap_Seg","Gap_Emp"
)], na.rm = TRUE)

# ==========================================================
# CATEGORIZAR SATISFAÇÃO
# ==========================================================

dados$Satisfacao_cat <- cut(
  dados$Satisfacao,
  breaks = quantile(dados$Satisfacao, probs = c(0, 0.33, 0.66, 1), na.rm = TRUE),
  include.lowest = TRUE,
  labels = c("Baixa", "Media", "Alta")
)

# ==========================================================
# TABELA DE CONTINGÊNCIA
# ==========================================================

tab_chi <- table(dados$Sexo, dados$Satisfacao_cat)

# remover colunas vazias
tab_chi2 <- tab_chi[, colSums(tab_chi) > 0]

tab_chi2

# ==========================================================
# QUI-QUADRADO
# ==========================================================

chi_result <- chisq.test(tab_chi2)
print(chi_result)

# ==========================================================
# FISHER (CASO NECESSÁRIO)
# ==========================================================

fisher_result <- fisher.test(tab_chi2)
print(fisher_result)

# calcular percentagens
dados_plot <- dados %>%
  group_by(Sexo, Satisfacao_cat) %>%
  summarise(Freq = n(), .groups = "drop") %>%
  group_by(Sexo) %>%
  mutate(Perc = Freq / sum(Freq))

# gráfico
ggplot(dados_plot, aes(x = Satisfacao_cat, y = Perc, fill = Sexo)) +
  geom_bar(stat = "identity", position = position_dodge()) +
  geom_text(aes(label = percent(Perc, accuracy = 0.1)),
            position = position_dodge(width = 0.9),
            vjust = -0.3,
            size = 4) +
  scale_y_continuous(labels = percent_format()) +
  scale_fill_manual(values = c("#003366","#2E8B57")) +
  theme_minimal() +
  labs(title = "Satisfação por Sexo (SERVQUAL)",
       x = "Nível de Satisfação",
       y = "Percentagem")



# ==========================================================
# TABELA SERVQUAL
# ==========================================================

servqual_table <- data.frame(
  Dimensao = c("Tang","Fiab","Resp","Seg","Emp"),
  Expectativa = c(
    mean(dados$Tang_E),
    mean(dados$Fiab_E),
    mean(dados$Resp_E),
    mean(dados$Seg_E),
    mean(dados$Emp_E)
  ),
  Percepcao = c(
    mean(dados$Tang_P),
    mean(dados$Fiab_P),
    mean(dados$Resp_P),
    mean(dados$Seg_P),
    mean(dados$Emp_P)
  )
)

servqual_table$GAP <- servqual_table$Percepcao - servqual_table$Expectativa

servqual_table



serv_long <- pivot_longer(servqual_table,
                          cols = c("Expectativa","Percepcao"),
                          names_to = "Tipo",
                          values_to = "Valor")

ggplot(serv_long, aes(Dimensao, Valor, fill = Tipo)) +
  geom_bar(stat = "identity", position = "dodge") +
  geom_text(aes(label = round(Valor,2)),
            position = position_dodge(width = 0.9),
            vjust = -0.3) +
  scale_fill_manual(values = c("#003366","#D4AF37")) +
  theme_minimal() +
  labs()

ggplot(servqual_table, aes(x = Dimensao)) +
  geom_line(aes(y = Expectativa, group = 1, color = "Expectativa"), size = 1.2) +
  geom_line(aes(y = Percepcao, group = 1, color = "Percepção"), size = 1.2) +
  geom_point(aes(y = Expectativa, color = "Expectativa"), size = 3) +
  geom_point(aes(y = Percepcao, color = "Percepção"), size = 3) +
  scale_color_manual(values = c("Expectativa" = "#003366",
                                "Percepção" = "#00AEEF")) +
  theme_minimal() +
  labs(title = "Diferença entre Expectativa e Percepção (SERVQUAL)")



# importante


# ==========================================================
# 2. CRIAR VARIÁVEL DE SATISFAÇÃO (BINÁRIA)
# ==========================================================
dados$Satisfacao_bin <- ifelse(dados$Satisfacao_cat == "Baixa", "Não", "Sim")



# ==========================================================
# 4. FUNÇÃO PARA GERAR TABELA n(%)
# ==========================================================
tabela_resumo <- function(var){
  
  # Tabela com percentagens
  tab <- dados %>%
    group_by(.data[[var]], Satisfacao_bin) %>%
    summarise(n = n(), .groups = "drop") %>%
    group_by(.data[[var]]) %>%
    mutate(
      total = sum(n),
      perc = round((n/total)*100,1),
      label = paste0(n," (",perc,"%)")
    ) %>%
    select(.data[[var]], Satisfacao_bin, label) %>%
    pivot_wider(names_from = Satisfacao_bin, values_from = label)
  
  # Qui-quadrado
  tab_chi <- table(dados[[var]], dados$Satisfacao_bin)
  chi <- chisq.test(tab_chi)
  
  tab$p_valor <- round(chi$p.value,4)
  
  names(tab)[1] <- "Categoria"
  tab$Variavel <- var
  
  return(tab)
}

# ==========================================================
# 5. APLICAR PARA TODAS VARIÁVEIS
# ==========================================================
tabela_final <- bind_rows(
  tabela_resumo("Sexo"),
  tabela_resumo("Escolaridade"),
  tabela_resumo("Municipio"),
  tabela_resumo("Faixa_Idade"),
  tabela_resumo("Tempo_uso")   # ajustar nome se necessário
)

# ==========================================================
# 6. ORGANIZAR TABELA
# ==========================================================
tabela_final <- tabela_final %>%
  select(Variavel, Categoria, Não, Sim, p_valor)

# VISUALIZAR
print(tabela_final)

# ==========================================================
# 7. TABELA BONITA NO R
# ==========================================================
kable(tabela_final,
      caption = "Associação entre variáveis sociodemográficas e satisfação dos consumidores domésticos",
      col.names = c("Variável","Categoria","Não n(%)","Sim n(%)","p-valor")) %>%
  kable_styling(full_width = FALSE)

# ==========================================================
# 8. EXPORTAR PARA LATEX (PRONTO)
# ==========================================================
kable(tabela_final, format = "latex",
      caption = "Associação entre variáveis sociodemográficas e satisfação dos consumidores domésticos",
      booktabs = TRUE,
      col.names = c("Variável","Categoria","Não n(%)","Sim n(%)","p-valor")) %>%
  kable_styling(latex_options = c("striped","hold_position"))

# ==========================================================
# 9. OPCIONAL — AGRUPAR VISUALMENTE POR VARIÁVEL (LATEX)
# ==========================================================
kable(tabela_final, format = "latex",
      caption = "Associação entre variáveis sociodemográficas e satisfação dos consumidores domésticos",
      booktabs = TRUE,
      col.names = c("Variável","Categoria","Não n(%)","Sim n(%)","p-valor")) %>%
  kable_styling(latex_options = c("striped","hold_position")) %>%
  collapse_rows(columns = 1, valign = "top")







