# Instalar Pacotes necessários

install.packages(c("readr", "dplyr", "ggplot2", "lubridate", "tidyr", "scales", "knitr", "kableExtra"))

library(readr)
library(dplyr)
library(ggplot2)
library(lubridate)
library(tidyr)
library(scales)
library(knitr)
library(kableExtra)

# Carregar dados

entidades  <- read_csv("entidades_anon_empresas.csv", show_col_types = FALSE)
lancamento <- read_csv("lancamento.csv", show_col_types = FALSE)
parcelas   <- read_csv("parcelas_anon.csv", show_col_types = FALSE)

# Visualizar estrutura

glimpse(entidades)
glimpse(lancamento)
glimpse(parcelas)

# Garantir que códigos são numéricos

lancamento <- lancamento %>%
  mutate(
    cod_entidade   = as.numeric(cod_entidade),
    cod_lancamento = as.numeric(cod_lancamento)
  )

parcelas <- parcelas %>%
  mutate(
    cod_lancamento = as.numeric(cod_lancamento)
  )


lancamento_2024 <- lancamento %>%
  mutate(
    data_lancamento = as.Date(registro),
    ano        = year(data_lancamento),
    mes        = month(data_lancamento),
    mes_nome   = month(data_lancamento, label = TRUE, abbr = FALSE),
    trimestre  = quarter(data_lancamento)
  ) %>%
  filter(ano == 2024)

# Parcelas 2024 (com base no vencimento)

parcelas_2024 <- parcelas %>%
  mutate(
    data_vencimento = as.Date(vencimento_parcelas),
    data_pagamento  = as.Date(pagamento),
    ano_venc        = year(data_vencimento)
  ) %>%
  filter(ano_venc == 2024)

cat("Total de lançamentos em 2024:", nrow(lancamento_2024), "\n")
cat("Total de parcelas em 2024:", nrow(parcelas_2024), "\n")


# Análise Global por Mês (Total Movimentado) - Geração de Gráfico

lancamento_2024 %>%
  mutate(
    mes      = month(data_lancamento),
    mes_nome = month(data_lancamento, label = TRUE, abbr = FALSE)
  ) %>%
  group_by(mes, mes_nome) %>%
  summarise(
    total = sum(valor, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(mes) %>%
  ggplot(aes(x = mes_nome, y = total, group = 1)) + 
  geom_line(size = 1.2, color = "steelblue") +
  geom_point(size = 3, color = "darkblue") +
  scale_y_continuous(labels = label_number(
    prefix = "R$ ", 
    big.mark = ".", 
    decimal.mark = ","
  )) +
  labs(
    title = "Total Movimentado por Mês - 2024",
    x = "Mês",
    y = "Valor Total (R$)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# Contas a Pagar (Objetivo Específico 1) - Geração de Tabela e Gráfico
# Filtrar contas a pagar 2024
contas_pagar_2024 <- lancamento_2024 %>%
  filter(tipo_conta == "D") %>%
  mutate(
    mes_num = month(data_lancamento),
    mes = month(data_lancamento, label = TRUE, abbr = TRUE)
  ) %>%
  group_by(mes_num, mes) %>%
  summarise(
    total_pagar = sum(valor, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(mes_num)

# Exibir tabela
kable(
  contas_pagar_2024 %>% select(mes, total_pagar),
  caption = "Contas a Pagar por Mês - 2024",
  col.names = c("Mês", "Total a Pagar (R$)"),
  format.args = list(big.mark = ".", decimal.mark = ",")
) %>%
  kable_styling(full_width = FALSE, bootstrap_options = c("striped", "hover"))

# Exibir gráfico

ggplot(contas_pagar_2024, aes(x = mes, y = total_pagar)) +
  geom_col(fill = "firebrick") +
  geom_text(
    aes(label = format(total_pagar, big.mark = ".", decimal.mark = ",", nsmall = 0)),
    vjust = -0.5,
    size = 3
  ) +
  scale_y_continuous(
    labels = label_number(prefix = "R$ ", big.mark = ".", decimal.mark = ",")
  ) +
  labs(
    title = "Contas a Pagar por Mês - 2024",
    x = "Mês",
    y = "Total a Pagar (R$)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    axis.text.x = element_text(angle = 0, hjust = 0.5)
  )


# Contas a Receber (Objetivo Específico 2) - Geração de Tabela e Gráfico
# Filtrar contas a receber 2024
contas_receber_2024 <- lancamento_2024 %>%
  filter(tipo_conta == "C") %>%
  mutate(
    mes_num = month(data_lancamento),
    mes = month(data_lancamento, label = TRUE, abbr = TRUE)
  ) %>%
  group_by(mes_num, mes) %>%
  summarise(
    total_receber = sum(valor, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(mes_num)

# Exibir tabela
kable(
  contas_receber_2024 %>% select(mes, total_receber),
  caption = "Contas a Receber por Mês - 2024",
  col.names = c("Mês", "Total a Receber (R$)"),
  format.args = list(big.mark = ".", decimal.mark = ",")
) %>%
  kable_styling(full_width = FALSE, bootstrap_options = c("striped", "hover"))

# Exibir gráfico
ggplot(contas_receber_2024, aes(x = mes, y = total_receber)) +
  geom_col(fill = "darkgreen") +
  geom_text(
    aes(label = format(total_receber, big.mark = ".", decimal.mark = ",", nsmall = 0)),
    vjust = -0.5,
    size = 3
  ) +
  scale_y_continuous(
    labels = label_number(prefix = "R$ ", big.mark = ".", decimal.mark = ",")
  ) +
  labs(
    title = "Contas a Receber por Mês - 2024",
    x = "Mês",
    y = "Total a Receber (R$)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    axis.text.x = element_text(angle = 0, hjust = 0.5)
  )


# Fluxo de Caixa (Objetivo Específico 3) - Geração de Tabela
# Criar dataframe base com todos os 12 meses
meses_completos <- data.frame(
  mes_num = 1:12,
  mes = factor(
    c("jan", "fev", "mar", "abr", "mai", "jun",
      "jul", "ago", "set", "out", "nov", "dez"),
    levels = c("jan", "fev", "mar", "abr", "mai", "jun",
               "jul", "ago", "set", "out", "nov", "dez")
  )
)

# Juntar receitas e despesas
fluxo_2024 <- meses_completos %>%
  left_join(
    contas_receber_2024 %>% select(mes_num, total_receber),
    by = "mes_num"
  ) %>%
  left_join(
    contas_pagar_2024 %>% select(mes_num, total_pagar),
    by = "mes_num"
  ) %>%
  mutate(
    total_receber = replace_na(total_receber, 0),
    total_pagar   = replace_na(total_pagar, 0),
    saldo         = total_receber - total_pagar,
    saldo_acumulado = cumsum(saldo)
  ) %>%
  select(mes, total_receber, total_pagar, saldo, saldo_acumulado)

# Exibir tabela
kable(
  fluxo_2024,
  caption = "Fluxo de Caixa Calculado Automaticamente - 2024",
  col.names = c("Mês", "Receitas (R$)", "Despesas (R$)", "Saldo Mensal (R$)", "Saldo Acumulado (R$)"),
  format.args = list(big.mark = ".", decimal.mark = ",", nsmall = 2)
) %>%
  kable_styling(
    full_width = FALSE, 
    bootstrap_options = c("striped", "hover", "condensed")
  ) %>%
  row_spec(which(fluxo_2024$saldo < 0), bold = TRUE, color = "white", background = "#EF5350") %>%
  row_spec(which(fluxo_2024$saldo_acumulado < 0), bold = TRUE, color = "white", background = "#D32F2F")


# Viabilidade de Liquidação Financeira (Objetivo Específico 4) 

min_saldo   <- min(fluxo_2024$saldo_acumulado)
max_saldo   <- max(fluxo_2024$saldo_acumulado)
saldo_final <- tail(fluxo_2024$saldo_acumulado, 1)

#Analise de Viabilidade Finandecira 2024

if (min_saldo < 0) {
  cat("⚠️  ALERTA: A empresa em algum momento fica com caixa NEGATIVO.\n\n")
  cat("   📉 Menor saldo acumulado: R$",
      format(min_saldo, big.mark = ".", decimal.mark = ",", nsmall = 2), "\n")
  
  mes_critico <- fluxo_2024 %>%
    filter(saldo_acumulado == min_saldo) %>%
    pull(mes)
  
  cat("   📅 Mês crítico:", as.character(mes_critico), "\n\n")
  cat("   ⚡ RECOMENDAÇÃO: Necessário buscar capital de giro ou\n")
  cat("      renegociar prazos de pagamento para este período.\n\n")
} else {
  cat("✅ POSITIVO: A empresa mantém caixa POSITIVO durante todo o ano.\n\n")
}

cat("📊 Resumo do Fluxo de Caixa:\n")
cat("   • Maior saldo acumulado: R$", 
    format(max_saldo, big.mark = ".", decimal.mark = ",", nsmall = 2), "\n")
cat("   • Menor saldo acumulado: R$", 
    format(min_saldo, big.mark = ".", decimal.mark = ",", nsmall = 2), "\n")
cat("   • Saldo final (dezembro): R$", 
    format(saldo_final, big.mark = ".", decimal.mark = ",", nsmall = 2), "\n\n")

# Totais anuais
total_receitas_ano <- sum(fluxo_2024$total_receber)
total_despesas_ano <- sum(fluxo_2024$total_pagar)
resultado_ano      <- total_receitas_ano - total_despesas_ano
margem             <- (resultado_ano / total_receitas_ano) * 100

cat("💰 Totais Anuais:\n")
cat("   • Total de Receitas: R$", 
    format(total_receitas_ano, big.mark = ".", decimal.mark = ",", nsmall = 2), "\n")
cat("   • Total de Despesas: R$", 
    format(total_despesas_ano, big.mark = ".", decimal.mark = ",", nsmall = 2), "\n")
cat("   • Resultado do Ano: R$", 
    format(resultado_ano, big.mark = ".", decimal.mark = ",", nsmall = 2), "\n\n")

cat("📈 Margem Líquida: ", round(margem, 2), "%\n\n")


# Gráfico Integrado – Fluxo de Caixa e Viabilidade - Geração de Gráfico

fluxo_long <- fluxo_2024 %>%
  select(mes, total_receber, total_pagar, saldo_acumulado) %>%
  pivot_longer(
    cols = c(total_receber, total_pagar),
    names_to = "tipo",
    values_to = "valor"
  ) %>%
  mutate(
    tipo_label = case_when(
      tipo == "total_receber" ~ "Receita",
      tipo == "total_pagar"   ~ "Despesa"
    ),
    valor_abs = abs(valor)
  )

ggplot() +
  geom_col(
    data = fluxo_long,
    aes(x = mes, y = valor_abs, fill = tipo_label),
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  geom_line(
    data = fluxo_2024,
    aes(x = mes, y = saldo_acumulado, group = 1, color = "Saldo Acumulado"),
    linewidth = 1.3
  ) +
  geom_point(
    data = fluxo_2024,
    aes(x = mes, y = saldo_acumulado, color = "Saldo Acumulado"),
    size = 3
  ) +
  geom_text(
    data = fluxo_2024,
    aes(x = mes, y = saldo_acumulado, 
        label = format(round(saldo_acumulado, 0), big.mark = ".", decimal.mark = ",")),
    vjust = -1, size = 3, color = "black", fontface = "bold"
  ) +
  scale_fill_manual(
    values = c("Receita" = "#66BB6A", "Despesa" = "#EF5350"),
    name = ""
  ) +
  scale_color_manual(
    values = c("Saldo Acumulado" = "black"),
    name = ""
  ) +
  scale_y_continuous(
    labels = label_number(big.mark = ".", decimal.mark = ","),
    expand = expansion(mult = c(0.1, 0.15))
  ) +
  geom_hline(yintercept = 0, linetype = "solid", color = "black", linewidth = 0.4) +
  labs(
    title = "Fluxo de Caixa e Viabilidade Financeira - 2024",
    subtitle = "Receitas, Despesas e Evolução do Saldo Acumulado",
    x = NULL,
    y = "Valores (R$)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(hjust = 0, face = "bold", size = 14, margin = margin(b = 5)),
    plot.subtitle = element_text(hjust = 0, size = 11, color = "gray40", margin = margin(b = 15)),
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.text = element_text(size = 10),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(color = "gray85", linewidth = 0.3),
    axis.text.x = element_text(angle = 0, hjust = 0.5, size = 10),
    axis.text.y = element_text(size = 9)
  )


# Análise Complementar por Trimestre - Geração de Tabela e Gráfico

fluxo_trimestral <- lancamento_2024 %>%
  mutate(
    trimestre = paste0("T", quarter(data_lancamento))
  ) %>%
  group_by(trimestre, tipo_conta) %>%
  summarise(
    total = sum(valor, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = tipo_conta,
    values_from = total,
    values_fill = 0
  ) %>%
  rename(
    Receitas = C,
    Despesas = D
  ) %>%
  mutate(
    Saldo = Receitas - Despesas
  )

kable(
  fluxo_trimestral,
  caption = "Análise Trimestral - 2024",
  format.args = list(big.mark = ".", decimal.mark = ",", nsmall = 2)
) %>%
  kable_styling(full_width = FALSE, bootstrap_options = c("striped", "hover"))

fluxo_trimestral %>%
  pivot_longer(
    cols = c(Receitas, Despesas),
    names_to = "tipo",
    values_to = "valor"
  ) %>%
  ggplot(aes(x = trimestre, y = valor, fill = tipo)) +
  geom_col(position = "dodge", width = 0.7) +
  scale_fill_manual(
    values = c("Receitas" = "#66BB6A", "Despesas" = "#EF5350")
  ) +
  scale_y_continuous(
    labels = label_number(prefix = "R$ ", big.mark = ".", decimal.mark = ",")
  ) +
  labs(
    title = "Análise Trimestral - 2024",
    x = "Trimestre",
    y = "Valor (R$)",
    fill = ""
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    legend.position = "bottom"
  )


# Conclusões e Recomendações - Geração de Texto


meses_negativos <- fluxo_2024 %>%
  filter(saldo < 0) %>%
  pull(mes)

if (length(meses_negativos) > 0) {
  cat("⚠️  Meses com fluxo de Caixa líquido Mensal negativo:", paste(meses_negativos, collapse = ", "), "\n\n")
}

media_receitas <- mean(fluxo_2024$total_receber)
media_despesas <- mean(fluxo_2024$total_pagar)

cat("📊 Médias Mensais:\n")
cat("   • Receita média mensal: R$", 
    format(media_receitas, big.mark = ".", decimal.mark = ",", nsmall = 2), "\n")
cat("   • Despesa média mensal: R$", 
    format(media_despesas, big.mark = ".", decimal.mark = ",", nsmall = 2), "\n")
cat("   • Saldo médio mensal: R$", 
    format(media_receitas - media_despesas, big.mark = ".", decimal.mark = ",", nsmall = 2), "\n\n")

cat("💡 Recomendações:\n")
if (min_saldo < 0) {
  cat("   1. Estabelecer reserva de emergência para cobrir períodos críticos.\n")
  cat("   2. Renegociar prazos de pagamento com fornecedores.\n")
  cat("   3. Planejar antecipação de recebíveis nos meses mais críticos.\n")
} else {
  cat("   1. Manter a disciplina financeira atual.\n")
  cat("   2. Avaliar investimentos para o excedente de caixa.\n")
  cat("   3. Explorar oportunidades de expansão com base na folga de caixa.\n")
}
