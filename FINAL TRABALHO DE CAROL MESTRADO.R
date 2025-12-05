# ==============================================================================
# SCRIPT MESTRADO CAROL V3.0 - MASTER EDITION
# Autor: Assistente de IA | Data: 05/12/2025
# Funcionalidade: Análise Nutricional, Pulmonar, Correlações + Excel/PDF/TIFF
# ==============================================================================

# --- 1. CONFIGURAÇÃO INICIAL E PACOTES ---
message("\n>>> 1/9: Carregando Bibliotecas e Configurando Ambiente...")

pacotes <- c("readxl", "dplyr", "lubridate", "openxlsx", "ggplot2", 
             "ggpubr", "tidyr", "gridExtra", "cowplot", "stringr")

invisible(lapply(pacotes, function(x) {
  if(!require(x, character.only=T)) install.packages(x, dependencies=T)
  library(x, character.only=T)
}))

options(scipen = 999) # Evita notação científica

# --- 2. DEFINIÇÃO DE CAMINHOS E CORES ---
# Define o caminho base e o arquivo de entrada
caminho_base <- "C:/Users/PECS/Documents/"
arquivo_entrada <- paste0(caminho_base, "teste3.xlsx")

# Define cores padrão para publicação (Azul TNN vs Vermelho DC)
cores_pub <- c("Diagnóstico Clínico" = "#E74C3C", "Triagem Neonatal" = "#2E86C1")

if(!file.exists(arquivo_entrada)) {
  stop("ERRO CRÍTICO: Arquivo 'teste3.xlsx' não encontrado em C:/Users/PECS/Documents/")
}

# --- 3. IMPORTAÇÃO E SANITIZAÇÃO (FAXINA) ---
message(">>> 2/9: Lendo e Limpando a Base de Dados...")

dados_raw <- read_excel(arquivo_entrada, .name_repair = "minimal")

# Funções de limpeza auxiliares
safe_num <- function(x) suppressWarnings(as.numeric(gsub(",", ".", as.character(x))))
clean_date <- function(x) {
  d <- suppressWarnings(as.Date(as.numeric(x), origin="1899-12-30"))
  if(all(is.na(d))) d <- dmy(x) # Tenta dia-mês-ano se falhar número
  return(d)
}

# Mapeamento dinâmico de colunas (busca inteligente de nomes)
find_c <- function(p) { 
  x <- grep(paste(p, collapse="|"), names(dados_raw), val=T, ignore.case=T)
  if(length(x)>0) x[1] else NA 
}

# Processamento Principal
df_master <- dados_raw %>%
  select(
    ID = !!find_c("id|cod"), 
    DtNasc = !!find_c("nasc|birth"), 
    DtCons = !!find_c("consu|visit"), 
    G_Raw = !!find_c("triag|diag"), 
    P_Raw = !!find_c("^peso"), 
    A_Raw = !!find_c("alt|estat"), 
    V_Raw = !!find_c("vef|fev")
  ) %>%
  mutate(
    DtNasc = clean_date(DtNasc),
    DtCons = clean_date(DtCons),
    Idade_Decimal = as.numeric(difftime(DtCons, DtNasc, units="days"))/365.25,
    Grupo = case_when(
      grepl("S|SIM|1|POS", toupper(G_Raw)) ~ "Triagem Neonatal",
      grepl("N|NAO|0|NEG", toupper(G_Raw)) ~ "Diagnóstico Clínico",
      TRUE ~ NA_character_
    ),
    Peso = safe_num(P_Raw),
    Altura = safe_num(A_Raw),
    # Ajuste se altura vier em cm (ex: 150 vira 1.50)
    Altura = ifelse(Altura > 3, Altura/100, Altura),
    IMC = Peso / (Altura^2),
    VEF1 = safe_num(V_Raw)
  ) %>%
  filter(!is.na(Grupo), !is.na(Idade_Decimal), IMC > 8, IMC < 40) # Filtro biológico básico

# --- 4. MOTOR DE COORTES (BEST MATCH) ---
message(">>> 3/9: Gerando Coortes Temporais (2, 5, 7, 10, 14 anos)...")

get_cohort <- function(df, target, window_half) {
  min_w <- target - window_half
  max_w <- target + window_half
  
  df %>% 
    filter(Idade_Decimal >= min_w & Idade_Decimal <= max_w) %>%
    mutate(Distancia = abs(Idade_Decimal - target)) %>%
    arrange(ID, Distancia) %>% 
    group_by(ID) %>% 
    slice(1) %>% # Pega apenas a consulta mais próxima do alvo por paciente
    ungroup() %>%
    mutate(Corte = paste0(target, " Anos"), Target_Num = target)
}

# Definindo janelas (ex: 2 anos +/- 1 ano)
c2  <- get_cohort(df_master, 2,  1.0)
c5  <- get_cohort(df_master, 5,  1.0)
c7  <- get_cohort(df_master, 7,  1.5)
c10 <- get_cohort(df_master, 10, 2.0)
c14 <- get_cohort(df_master, 14, 2.0)

# Unificando bases
df_nutri <- bind_rows(c2, c5, c7, c10, c14) %>% 
  mutate(Corte = factor(Corte, levels=c("2 Anos","5 Anos","7 Anos","10 Anos","14 Anos")))

df_pulmo <- bind_rows(c7, c10, c14) %>% # VEF1 só faz sentido > 6 anos
  filter(!is.na(VEF1)) %>% 
  mutate(Corte = factor(Corte, levels=c("7 Anos","10 Anos","14 Anos")))

# --- 5. GERAÇÃO DE LAUDOS AUTOMATIZADOS (PERSONAS) ---
message(">>> 4/9: Executando Estatística e Gerando Interpretações...")

gerar_interpreta <- function(df, var_col, idade, tipo) {
  # Teste T
  f <- as.formula(paste(var_col, "~ Grupo"))
  teste <- try(t.test(f, data=df), silent=T)
  
  if(inherits(teste, "try-error")) return(list(p=NA, txt_s="", txt_n="", txt_p=""))
  
  p <- teste$p.value
  m <- tapply(df[[var_col]], df$Grupo, mean, na.rm=T)
  tnn <- m["Triagem Neonatal"]; dc <- m["Diagnóstico Clínico"]
  
  # Persona Estatístico
  sig <- if(p < 0.05) "Diferença Significativa (p<0.05)" else "Diferença Não Significativa (p>0.05)"
  tend <- if(p >= 0.05 & p < 0.10) "Tendência marginal observada" else ""
  txt_s <- sprintf("Média TNN: %.2f | Média DC: %.2f. Valor-p: %.4f. %s. %s", tnn, dc, p, sig, tend)
  
  # Persona Nutricionista (IMC)
  txt_n <- "N/A"
  if(tipo == "IMC") {
    if(p < 0.05 & tnn > dc) txt_n <- "Triagem protege: TNN com vantagem nutricional clara nesta idade."
    else if(p >= 0.05) txt_n <- "Catch-up Growth: Grupo clínico recuperou o déficit e igualou a TNN."
    else if(tnn < dc) txt_n <- "Inversão (Viés?): Grupo clínico apresenta IMC maior, sugerindo sobrevivência seletiva."
  }
  
  # Persona Pneumologista (VEF1)
  txt_p <- "N/A"
  if(tipo == "VEF1") {
    if(p >= 0.05) txt_p <- "Paradoxo de Rosenfeld: Nutrição pode estar igual, mas pulmão não difere. Espirometria insensível ou dano independente."
    else if(p < 0.05 & tnn > dc) txt_p <- "Benefício Real: TNN preservou função pulmonar significativamente."
    else txt_p <- "Efeito do Sobrevivente: Grupo clínico 'melhor' artificialmente devido à perda dos casos graves."
  }
  
  return(list(p=p, m_tnn=tnn, m_dc=dc, stat=txt_s, nutri=txt_n, pneumo=txt_p))
}

# Rodar análises
res_nutri <- lapply(levels(df_nutri$Corte), function(c) {
  d <- df_nutri %>% filter(Corte == c)
  r <- gerar_interpreta(d, "IMC", c, "IMC")
  data.frame(Idade=c, Var="IMC", P_valor=r$p, TNN=r$m_tnn, DC=r$m_dc, 
             Laudo_Nutri=r$nutri, Laudo_Stat=r$stat)
}) %>% bind_rows()

res_pulmo <- lapply(levels(df_pulmo$Corte), function(c) {
  d <- df_pulmo %>% filter(Corte == c)
  r <- gerar_interpreta(d, "VEF1", c, "VEF1")
  data.frame(Idade=c, Var="VEF1", P_valor=r$p, TNN=r$m_tnn, DC=r$m_dc, 
             Laudo_Pneumo=r$pneumo, Laudo_Stat=r$stat)
}) %>% bind_rows()

# Correlações
res_corr <- df_pulmo %>% 
  group_by(Corte) %>% 
  summarise(
    Pearson_R = cor(IMC, VEF1, use="complete.obs"),
    P_valor = cor.test(IMC, VEF1)$p.value,
    Interpretacao = ifelse(P_valor < 0.05, "Associação estatisticamente significativa.", "Sem correlação clara.")
  )

# --- 6. VISUALIZAÇÃO (GRÁFICOS DE ALTO NÍVEL) ---
message(">>> 5/9: Gerando Gráficos Científicos...")

theme_set(theme_pubr(base_size = 12)) # Tema estilo publicação

# G1: Boxplot IMC (Evolução)
g1 <- ggplot(df_nutri, aes(x=Corte, y=IMC, fill=Grupo)) +
  geom_boxplot(alpha=0.8, outlier.shape = NA) +
  geom_jitter(position=position_jitterdodge(), alpha=0.2, size=1) +
  scale_fill_manual(values=cores_pub) +
  labs(title="Evolução do Estado Nutricional (IMC)", y="IMC (kg/m²)", x=NULL) +
  theme(legend.position="top")

# G2: Trajetória de Médias (Catch-up)
medias_imc <- df_nutri %>% group_by(Corte, Grupo, Target_Num) %>% summarise(IMC=mean(IMC, na.rm=T))
g2 <- ggplot(medias_imc, aes(x=Target_Num, y=IMC, color=Grupo, group=Grupo)) +
  geom_line(size=1.5) + geom_point(size=4) +
  scale_color_manual(values=cores_pub) +
  scale_x_continuous(breaks=c(2,5,7,10,14)) +
  labs(title="Dinâmica de Recuperação Nutricional (Catch-up)", 
       subtitle="Convergência das médias TNN e DC ao longo do tempo",
       y="IMC Médio", x="Idade (Anos)") +
  theme_bw() + theme(legend.position="top")

# G3: Violin Plot VEF1 (Paradoxo) - Estilo Beanplot
g3 <- ggplot(df_pulmo, aes(x=Corte, y=VEF1, fill=Grupo)) +
  geom_violin(position=position_dodge(0.8), alpha=0.6, trim=FALSE) +
  geom_boxplot(width=0.2, position=position_dodge(0.8), fill="white", alpha=0.8) +
  scale_fill_manual(values=cores_pub) +
  labs(title="Função Pulmonar (VEF1) - Paradoxo de Rosenfeld", 
       subtitle="Comparação de distribuições TNN vs DC", y="VEF1 (Litros)", x=NULL) +
  theme(legend.position="top")

# G4-G6: Dispersão (Correlações)
plot_corr <- function(idade) {
  ggplot(df_pulmo %>% filter(Corte==idade), aes(x=IMC, y=VEF1)) +
    geom_point(alpha=0.5, color="#2C3E50") +
    geom_smooth(method="lm", color="#C0392B", fill="#D7BDE2") +
    stat_cor(method = "pearson", label.x.npc = "left", label.y.npc = "top") +
    labs(title=paste("Correlação IMC x VEF1 -", idade), x="IMC", y="VEF1 (L)") +
    theme_bw()
}
g4 <- plot_corr("7 Anos")
g5 <- plot_corr("10 Anos")
g6 <- plot_corr("14 Anos")

# --- 7. EXPORTAÇÃO EXCEL ---
message(">>> 6/9: Exportando Excel 'Relatorio_Master_TCC.xlsx'...")

wb <- createWorkbook()
hs <- createStyle(fgFill="#1F618D", fontColour="white", textDecoration="bold", halign="center")

addWorksheet(wb, "1. Resumo Executivo")
writeData(wb, 1, data.frame(Item=c("Total Pacientes Base","Data Geração","Analista"), 
                            Valor=c(nrow(dados_raw), as.character(Sys.Date()), "IA Gemini")), headerStyle=hs)

addWorksheet(wb, "2. Nutrição (Resultados)")
writeData(wb, 2, res_nutri, headerStyle=hs)
setColWidths(wb, 2, cols=1:7, widths=25)

addWorksheet(wb, "3. Pulmão (Resultados)")
writeData(wb, 3, res_pulmo, headerStyle=hs)
setColWidths(wb, 3, cols=1:7, widths=25)

addWorksheet(wb, "4. Correlações")
writeData(wb, 4, res_corr, headerStyle=hs)

addWorksheet(wb, "5. Auditoria (Dados Brutos)")
writeData(wb, 5, df_nutri %>% select(ID, Corte, Grupo, IMC, VEF1), headerStyle=hs)

saveWorkbook(wb, paste0(caminho_base, "Relatorio_Master_TCC.xlsx"), overwrite = TRUE)

# --- 8. EXPORTAÇÃO PDF ---
message(">>> 7/9: Gerando Relatório Visual em PDF...")

pdf_final <- paste0(caminho_base, "Relatorio_Visual_Graficos.pdf")
pdf(pdf_final, width=11, height=8.5)
print(g1)
print(g2)
print(g3)
grid.arrange(g4, g5, g6, ncol=3) # Correlações juntas
dev.off()

# --- 9. EXPORTAÇÃO TIFF (PARA ARTIGO - 300 DPI) ---
message(">>> 8/9: Salvando Figuras TIFF de Alta Resolução...")

salvar_tiff <- function(plot, nome) {
  tiff(paste0(caminho_base, nome, ".tiff"), units="in", width=10, height=7, res=300, compression = "lzw")
  print(plot)
  dev.off()
}

salvar_tiff(g1, "Fig1_Evolucao_Nutricional")
salvar_tiff(g2, "Fig2_Trajetoria_CatchUp")
salvar_tiff(g3, "Fig3_Funcao_Pulmonar_Violin")

message(">>> 9/9: Processo Concluído!")
message("\n=======================================================")
message(" ARQUIVOS GERADOS EM: ", caminho_base)
message(" [XLSX] Relatorio_Master_TCC.xlsx (Tabelas e Laudos)")
message(" [PDF]  Relatorio_Visual_Graficos.pdf (Todos os gráficos)")
message(" [TIFF] Fig1, Fig2, Fig3 (Alta resolução para artigo)")
message("=======================================================")
