# =============================================================================
# Preparo da base da segunda entrega
# Gravidez na adolescência nos municípios brasileiros (SINASC 2022)
#
# O que este script faz:
#   1. Lê os microdados do SINASC 2022 (um registro por nascido vivo).
#   2. Conta, para cada município de residência da mãe, quantos nascidos vivos
#      houve e quantos foram de mães com 10 a 19 anos (adolescentes, definição da OMS).
#   3. Junta essas contagens com as variáveis municipais da primeira entrega
#      (APS, médicos, renda, alfabetização, % rural, população, densidade).
#   4. Grava a planilha "planilha_segunda_entrega.xlsx", que é a entrada do notebook.
#
# Só é preciso rodar este script se quiser refazer a planilha a partir do arquivo
# bruto. O CSV descompactado de Dados/Tabelas/SINASC_2022.rar tem cerca de 900 MB.
# =============================================================================

pacotes <- c("data.table", "readxl", "writexl")
for (p in pacotes) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")
  suppressPackageStartupMessages(library(p, character.only = TRUE))
}

# Caminhos (ajuste se necessário)
arquivo_sinasc   <- "SINASC_2022.csv"   # extraído de Dados/Tabelas/SINASC_2022.rar
arquivo_entrega1 <- "planilha_dados_originais_e_transformados.xlsx"
arquivo_saida    <- "planilha_segunda_entrega.xlsx"

# -----------------------------------------------------------------------------
# 1. Microdados: só as duas colunas necessárias
# -----------------------------------------------------------------------------
sinasc <- fread(arquivo_sinasc, select = c("CODMUNRES", "IDADEMAE"),
                colClasses = "character", encoding = "Latin-1")
cat("Nascidos vivos no arquivo:", nrow(sinasc), "\n")

sinasc[, cod   := substr(CODMUNRES, 1, 6)]   # código IBGE de 6 dígitos
sinasc[, idade := suppressWarnings(as.integer(IDADEMAE))]

# Idade válida: 10 a 59 anos. 99 = ignorado; valores de 60 a 98 são erros de digitação.
sinasc[, idade_valida := !is.na(idade) & idade >= 10 & idade <= 59]
cat("Registros com idade da mãe ignorada ou inválida:", sum(!sinasc$idade_valida), "\n")

# -----------------------------------------------------------------------------
# 2. Contagens por município de residência da mãe
# -----------------------------------------------------------------------------
agregado <- sinasc[, .(
  nascidos           = .N,                                        # todos os nascidos vivos
  nascidos_idade_ok  = sum(idade_valida),                         # denominador de Y
  nasc_mae_10a14     = sum(idade_valida & idade <= 14),
  nasc_mae_15a19     = sum(idade_valida & idade >= 15 & idade <= 19)
), by = cod]
agregado[, nasc_mae_adolesc := nasc_mae_10a14 + nasc_mae_15a19]
agregado[, y_adolesc := 100 * nasc_mae_adolesc / nascidos_idade_ok]

# Códigos terminados em 0000 são "município ignorado" dentro da UF: ficam de fora.
agregado <- agregado[!grepl("0000$", cod)]

cat("Brasil: % de nascidos vivos de mães adolescentes =",
    round(100 * sum(agregado$nasc_mae_adolesc) / sum(agregado$nascidos_idade_ok), 2), "\n")

# -----------------------------------------------------------------------------
# 3. Junção com as variáveis municipais da primeira entrega
# -----------------------------------------------------------------------------
entrega1 <- as.data.table(read_excel(arquivo_entrega1, sheet = "dados"))
entrega1[, cod := as.character(cod)]
entrega1 <- entrega1[, .(cod, nome, uf, x1_cob_aps, x2_med_mil, x3_renda, x4_alfab,
                         x5_pct_rural, x6_prenatal7, x7_pop, x8_dens)]

base <- merge(entrega1, agregado, by = "cod", all.x = TRUE)
cat("Municípios sem registro no SINASC:", sum(is.na(base$nascidos)), "\n")

regioes <- c(RO = "Norte", AC = "Norte", AM = "Norte", RR = "Norte", PA = "Norte", AP = "Norte",
             TO = "Norte", MA = "Nordeste", PI = "Nordeste", CE = "Nordeste", RN = "Nordeste",
             PB = "Nordeste", PE = "Nordeste", AL = "Nordeste", SE = "Nordeste", BA = "Nordeste",
             MG = "Sudeste", ES = "Sudeste", RJ = "Sudeste", SP = "Sudeste", PR = "Sul",
             SC = "Sul", RS = "Sul", MS = "Centro-Oeste", MT = "Centro-Oeste",
             GO = "Centro-Oeste", DF = "Centro-Oeste")
base[, regiao := unname(regioes[uf])]

setcolorder(base, c("cod", "nome", "uf", "regiao", "y_adolesc", "nascidos", "nascidos_idade_ok",
                    "nasc_mae_adolesc", "nasc_mae_10a14", "nasc_mae_15a19"))
setorder(base, cod)

dicionario <- data.frame(
  coluna = names(base),
  descricao = c("Código IBGE do município (6 dígitos)", "Nome do município", "Unidade da Federação",
                "Grande região",
                "Y: % de nascidos vivos de mães com 10 a 19 anos (2022)",
                "Nascidos vivos de mães residentes no município (2022)",
                "Nascidos vivos com idade da mãe válida (denominador de Y)",
                "Nascidos vivos de mães com 10 a 19 anos (numerador de Y)",
                "Nascidos vivos de mães com 10 a 14 anos",
                "Nascidos vivos de mães com 15 a 19 anos",
                "Cobertura da Atenção Primária à Saúde, jan/2022 (%)",
                "Médicos por mil habitantes", "Rendimento domiciliar per capita (R$)",
                "Taxa de alfabetização, 15 anos ou mais (%)", "População rural (% do total)",
                "Nascidos vivos com 7+ consultas de pré-natal (%) - não usado como X",
                "População residente (habitantes)", "Densidade demográfica (hab/km²)"),
  fonte = c("IBGE", "IBGE", "IBGE", "IBGE", "SINASC 2022", "SINASC 2022", "SINASC 2022",
            "SINASC 2022", "SINASC 2022", "SINASC 2022", "e-Gestor APS", "CNES + IBGE",
            "Censo 2022", "Censo 2022", "Censo 2022", "SINASC 2022", "Censo 2022", "Censo 2022"))

write_xlsx(list(dados = base, dicionario = dicionario), arquivo_saida)
cat("Planilha gravada em", arquivo_saida, "com", nrow(base), "municípios\n")
