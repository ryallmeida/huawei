# =============================================================================
# UNIVERSIDADE FEDERAL DE PERNAMBUCO — Departamento de Ciência Política
# Disciplina: Análise de Política Externa
# Arquivo:    regressao_ordinal_huawei.R
#
# OBJETIVO (didático):
#   Estimar um modelo logit ordenado (MASS::polr) para explicar a posição dos
#   20 países da América Latina diante dos fornecedores chineses de 5G
#   (1 = adesão < 2 = neutralidade < 3 = restrição), painel país-ano 2018–2025,
#   a partir dos atributos de Estado de Neack (2018, cap. 5): tamanho,
#   desenvolvimento econômico e abertura política, com VIs defasadas em t−1.
#   Segue a sequência de Fernandes et al. (2020): identificar a VD, checar
#   requisitos, estimar, interpretar (razão de chance) e avaliar o ajuste.
#   O script foi feito para ser rodado PASSO A PASSO: rode um passo, copie a
#   saída do console e envie para escrevermos os resultados juntos.
#
# SAÍDAS:
#   saidas/tabela_razoes_chance.csv
#   saidas/figura_probabilidades_preditas.png  (300 dpi, fundo branco)
#   saidas/figura_probabilidades_preditas.pdf  (vetorial, cairo_pdf)
#
# CODIFICAÇÃO: salve e abra este arquivo em UTF-8
#   (RStudio: File > Reopen with Encoding > UTF-8).
# VERSÃO MÍNIMA DO R: 4.1.0 (por causa do pipe nativo |>).
# =============================================================================


# =============================================================================
# GUIA RÁPIDO DE SINTAXE (só o que aparece neste script)
# -----------------------------------------------------------------------------
# pacote::funcao()  chama a função de um pacote sem depender de library();
#                   deixa claro de onde cada função vem (ex.: dplyr::mutate()).
# objeto <- valor   atribuição: guarda o valor no objeto.
# x |> f()          pipe nativo: "pegue x e entregue como 1º argumento de f()".
# VD ~ X1 + X2      fórmula: VD à esquerda, explicativas à direita.
# c("a", "b")       cria um vetor.
# dados$coluna      acessa uma coluna de uma tabela.
# function(x) {...} cria uma função própria (usada para não repetir código).
# ggplot2::aes()    liga colunas da tabela a elementos visuais (x, y, cor).
# camada + camada   no ggplot2, o "+" empilha camadas do gráfico.
# painel_a | painel_b   no patchwork, "|" põe gráficos lado a lado.
# %in%              "está contido em" (ex.: x %in% c(1, 2, 3)).
# ==, !=, !         igual, diferente, negação.
# =============================================================================


# =============================================================================
# PASSO 0: CONFIGURAÇÃO E PACOTES
# -----------------------------------------------------------------------------
# Tudo o que você pode precisar mudar fica aqui: o caminho do CSV, a ordem
# das categorias, o agrupamento da VD e as colunas numéricas.
# pacman::p_load() verifica cada pacote: instala se faltar e carrega todos.
# =============================================================================

base::message("PASSO 0: configuração e pacotes")

# Instala o pacman uma única vez, se ainda não estiver instalado
if (!base::requireNamespace("pacman", quietly = TRUE)) utils::install.packages("pacman")

# pacman::p_load() instala o que faltar e carrega todos os pacotes
pacman::p_load(dplyr, readr, tidyr, MASS, car,
               lmtest, sandwich, ggplot2, patchwork, viridisLite)

# Banco baixado do Google Sheets (aba painel_pais_ano) em CSV.
# No R, use "/" no caminho (ou "\\"), nunca uma "\" sozinha.
caminho_banco <- "C:/Users/ryall/OneDrive/Desktop/R/huawei/data/v1.1huawei.csv"

# Ordem da VD: do menor ao maior grau de restrição
ordem_vd <- c("adesao", "neutralidade", "restricao")

# O banco guarda só a escala de 5 códigos (codigo_vd, livro de códigos v1.1+).
# A VD do modelo, vd_3cat, é criada aqui, como no desenho de pesquisa:
#   1 adesão ativa                -> adesao
#   2 neutralidade                -> neutralidade
#   3 abertura com mitigação      -> restricao
#   4 exclusão parcial            -> restricao
#   5 proibição total             -> restricao
agrupamento_vd <- c("1" = "adesao", "2" = "neutralidade",
                    "3" = "restricao", "4" = "restricao", "5" = "restricao")

# Cores fixas por categoria (viridis, vetor nomeado)
cores_vd <- stats::setNames(viridisLite::viridis(3, end = 0.9), ordem_vd)

# Colunas numéricas (decimal com vírgula na planilha): datas parciais,
# indicadoras 0/1 do livro de códigos e variáveis independentes.
colunas_numericas <- c(
  # tempo
  "ano", "mes", "dia", "tempo_imputado",
  # indicadoras 0/1
  "posicao_herdada", "sem_evidencia", "acordo_eua", "suspensao_judicial",
  "sem_5g", "ente_subnacional", "criterio_funcional",
  "pib_imputado", "imp_china_imputado",
  # variáveis independentes
  "ind_dem_eleitoral", "ind_dem_eleitoral_t1", "aliado_otan_2018",
  "populacao_t1", "pib_pc_ppc_t1", "imp_china_t1"
)

# Colunas de data completa (AAAA-MM-DD). As que têm só AAAA-MM ficam como texto.
colunas_data <- c("proxy_temporal")

pasta_saida <- "saidas"
base::dir.create(pasta_saida, showWarnings = FALSE)

utils::str(cores_vd)


# =============================================================================
# PASSO 1: LER O PAINEL (CSV LOCAL)
# -----------------------------------------------------------------------------
# readr::read_csv() lê o CSV exportado do Google Sheets (colunas separadas
# por vírgula; números como "0,78" vêm entre aspas). Lemos TUDO como texto
# (.default = "c") e convertemos no passo 2 com controle total.
# base::file.exists() faz o script parar cedo se o caminho estiver errado.
# =============================================================================

base::message("PASSO 1: leitura do painel país-ano")

if (!base::file.exists(caminho_banco)) base::stop("Arquivo não encontrado: ", caminho_banco)

painel_bruto <- readr::read_csv(caminho_banco,
                                col_types = readr::cols(.default = "c"),
                                locale = readr::locale(encoding = "UTF-8"))

dplyr::glimpse(painel_bruto)

# Conferência: a tabela não pode vir vazia e precisa ter as colunas usadas
colunas_necessarias <- c("iso3", "pais", "sub_regiao", "codigo_vd", colunas_numericas)
colunas_ausentes <- base::setdiff(colunas_necessarias, base::names(painel_bruto))
if (base::length(colunas_ausentes) > 0) {
  base::stop("Colunas ausentes: ", base::paste(colunas_ausentes, collapse = ", "),
             "\nColunas disponíveis: ", base::paste(base::names(painel_bruto), collapse = ", "))
}
base::stopifnot(base::nrow(painel_bruto) > 0)


# =============================================================================
# PASSO 2: TIPAR AS VARIÁVEIS E ORDENAR A VD
# -----------------------------------------------------------------------------
# readr::parse_number() converte texto em número; com
# readr::locale(decimal_mark = ",") ele entende "0,78" como 0.78.
# base::factor(..., ordered = TRUE) diz ao R que a VD tem ORDEM
# (adesao < neutralidade < restricao). Sem isso, o R ordenaria pelo alfabeto
# e o polr estimaria os cortes errados (roteiro, seção 2.3).
# Também criamos os logaritmos de população e PIB per capita: variáveis muito
# assimétricas; o log faz o coeficiente ser lido como efeito proporcional.
# =============================================================================

base::message("PASSO 2: tipagem das variáveis")

converter_numero <- function(x) {
  readr::parse_number(x, na = c("", "NA"), locale = readr::locale(decimal_mark = ","))
}

# Conferência: a VD só pode ter 1 a 5 ou NA
valores_vd_invalidos <- base::setdiff(base::unique(painel_bruto$codigo_vd),
                                      c(base::names(agrupamento_vd), "NA", NA))
if (base::length(valores_vd_invalidos) > 0) {
  base::stop("codigo_vd com valores fora da escala: ",
             base::paste(valores_vd_invalidos, collapse = ", "))
}

painel <- painel_bruto |>
  dplyr::mutate(
    dplyr::across(dplyr::all_of(colunas_numericas), converter_numero),
    # proxy_temporal mistura "2020-07-08", "2019-09" e "2022": só a data
    # completa vira Date; as parciais viram NA (a precisão está em precisao_proxy)
    dplyr::across(dplyr::all_of(colunas_data),
                  \(x) base::as.Date(x, format = "%Y-%m-%d"), .names = "{.col}_data"),
    codigo_vd_5 = base::as.integer(codigo_vd),
    vd_3cat = base::factor(base::unname(agrupamento_vd[codigo_vd]),
                           levels = ordem_vd, ordered = TRUE),
    log_populacao_t1 = base::log(populacao_t1),
    log_pib_pc_t1    = base::log(pib_pc_ppc_t1),
    aliado_otan_2018 = base::factor(aliado_otan_2018, levels = c(0, 1),
                                    labels = c("nao", "sim"))
  )

dplyr::glimpse(painel)

# Conferência: as indicadoras só podem ter 0, 1 ou NA
indicadoras <- c("posicao_herdada", "sem_evidencia", "acordo_eua",
                 "suspensao_judicial", "sem_5g", "ente_subnacional",
                 "criterio_funcional", "pib_imputado", "imp_china_imputado")
valores_indicadoras <- base::unique(base::unlist(painel[indicadoras]))
base::stopifnot(base::all(valores_indicadoras %in% c(0, 1, NA)))

# Conferência do agrupamento: cada código de 1 a 5 caiu na categoria certa?
dplyr::count(painel, codigo_vd_5, vd_3cat)


# =============================================================================
# PASSO 3: AMOSTRA DO MODELO E DESCRITIVAS DA VD
# -----------------------------------------------------------------------------
# Fernandes et al. (2020): o 1º passo é olhar a distribuição da VD. Uma
# categoria com menos de 5% dos casos é "evento raro" e pede cuidado.
# tidyr::drop_na() remove linhas com NA nas variáveis do modelo; o polr
# faria isso sozinho, mas aqui você VÊ quantos casos saem.
# =============================================================================

base::message("PASSO 3: amostra e distribuição da VD")

variaveis_modelo <- c("vd_3cat", "ind_dem_eleitoral_t1", "log_populacao_t1",
                      "log_pib_pc_t1", "imp_china_t1", "aliado_otan_2018")

amostra <- painel |>
  tidyr::drop_na(dplyr::all_of(variaveis_modelo))

dplyr::glimpse(amostra)

base::message("Linhas no painel: ", base::nrow(painel),
              " | no modelo: ", base::nrow(amostra),
              " | excluídas por NA: ", base::nrow(painel) - base::nrow(amostra))

distribuicao_vd <- amostra |>
  dplyr::count(vd_3cat) |>
  dplyr::mutate(percentual = base::round(100 * n / base::sum(n), 1))
distribuicao_vd

# Distribuição por país (quem fica sempre na mesma categoria?)
amostra |>
  dplyr::count(pais, vd_3cat) |>
  tidyr::pivot_wider(names_from = vd_3cat, values_from = n, values_fill = 0)

base::stopifnot(base::all(base::table(amostra$vd_3cat) > 0))  # todas as categorias presentes


# =============================================================================
# PASSO 4: PRESSUPOSTO — MULTICOLINEARIDADE (VIF)
# -----------------------------------------------------------------------------
# car::vif() calcula o Fator de Inflação da Variância. Como no roteiro, usamos
# um modelo linear auxiliar (stats::lm) só para isso. VIF > 5 merece atenção;
# > 10 é grave. Para fatores, olhe a coluna GVIF^(1/(2*Df)).
# =============================================================================

base::message("PASSO 4: multicolinearidade (VIF)")

formula_modelo <- vd_3cat ~ ind_dem_eleitoral_t1 + log_populacao_t1 + log_pib_pc_t1 +
  imp_china_t1 + aliado_otan_2018

modelo_vif <- stats::lm(stats::update(formula_modelo, base::as.numeric(vd_3cat) ~ .),
                        data = amostra)
car::vif(modelo_vif)


# =============================================================================
# PASSO 5: ESTIMAR O MODELO ORDINAL
# -----------------------------------------------------------------------------
# MASS::polr() estima o logit ordenado. Hess = TRUE guarda a matriz hessiana,
# necessária para erros-padrão. Parametrização: logit[P(Y <= k)] = zeta_k - eta.
# Logo, coeficiente POSITIVO = maior chance de categorias mais RESTRITIVAS.
# Os "Intercepts" (adesao|neutralidade, neutralidade|restricao) são os cortes.
# =============================================================================

base::message("PASSO 5: estimação do modelo polr")

modelo <- MASS::polr(formula_modelo, data = amostra, Hess = TRUE)

base::summary(modelo)
base::stopifnot(modelo$convergence == 0)  # 0 = convergiu


# =============================================================================
# PASSO 6: PRESSUPOSTO — CHANCES PROPORCIONAIS (LINHAS PARALELAS)
# -----------------------------------------------------------------------------
# car::poTest() testa se o efeito de cada VI é o mesmo nos dois cortes.
# p > 0,05: mantém o logit ordenado. p < 0,05: o efeito muda entre cortes
# (alternativas: logit multinomial ou chances proporcionais parciais).
# Diferente do roteiro, aqui os dados são REAIS: violação é possível.
# =============================================================================

base::message("PASSO 6: teste das chances proporcionais")

car::poTest(modelo)


# =============================================================================
# PASSO 7: AJUSTE GERAL — MODELO NULO x MODELO COMPLETO
# -----------------------------------------------------------------------------
# Fernandes et al. (2020): comparar o modelo só com interceptos (nulo) e o
# modelo com as VIs. stats::anova() faz o teste de razão de verossimilhança
# (diferença de -2LL, qui-quadrado). Calculamos também o pseudo-R² de
# McFadden = 1 - logLik(completo)/logLik(nulo), e AIC/BIC (quanto menor, melhor).
# =============================================================================

base::message("PASSO 7: ajuste geral do modelo")

modelo_nulo <- MASS::polr(vd_3cat ~ 1, data = amostra, Hess = TRUE)

stats::anova(modelo_nulo, modelo)

medidas_ajuste <- base::data.frame(
  menos2LL_nulo     = -2 * base::as.numeric(stats::logLik(modelo_nulo)),
  menos2LL_completo = -2 * base::as.numeric(stats::logLik(modelo)),
  pseudo_r2_mcfadden = 1 - base::as.numeric(stats::logLik(modelo)) /
    base::as.numeric(stats::logLik(modelo_nulo)),
  aic = stats::AIC(modelo),
  bic = stats::BIC(modelo)
)
dplyr::glimpse(medidas_ajuste)


# =============================================================================
# PASSO 8: EFEITOS GLOBAIS E COEFICIENTES COM p-VALOR
# -----------------------------------------------------------------------------
# car::Anova(type = "II", test.statistic = "Wald"): efeito global de cada VI.
# lmtest::coeftest() dá os p-valores que o summary do polr omite.
# ATENÇÃO: o painel tem o MESMO país em 8 anos, o que fere a independência
# das observações. Por isso também calculamos erros-padrão agrupados por país
# com sandwich::vcovCL(cluster = amostra$iso3). Com só 20 clusters, leia-os com
# cautela, mas são os mais honestos aqui.
# =============================================================================

base::message("PASSO 8: efeitos globais e coeficientes")

car::Anova(modelo, type = "II", test.statistic = "Wald")

# Erros-padrão convencionais
lmtest::coeftest(modelo)

# Erros-padrão agrupados por país
matriz_cluster <- sandwich::vcovCL(modelo, cluster = amostra$iso3)
lmtest::coeftest(modelo, vcov. = matriz_cluster)


# =============================================================================
# PASSO 9: RAZÕES DE CHANCE (OR) E INTERVALOS DE 95%
# -----------------------------------------------------------------------------
# base::exp() transforma log-odds em razão de chance. OR > 1: a VI aumenta a
# chance de estar em categoria mais restritiva; OR < 1: diminui.
# Variação percentual = (OR - 1) * 100. Se o IC contém 1, não é significativo.
# stats::confint() no polr usa perfil de verossimilhança (mais lento, exato).
# =============================================================================

base::message("PASSO 9: razões de chance")

tabela_or <- base::data.frame(
  variavel = base::names(stats::coef(modelo)),
  or       = base::exp(stats::coef(modelo)),
  base::exp(stats::confint(modelo)),
  row.names = NULL
) |>
  dplyr::rename(ic_inferior = X2.5.., ic_superior = X97.5..) |>
  dplyr::mutate(variacao_percentual = (or - 1) * 100,
                dplyr::across(dplyr::where(base::is.numeric), \(x) base::round(x, 3)))

dplyr::glimpse(tabela_or)
tabela_or

readr::write_csv(tabela_or, base::file.path(pasta_saida, "tabela_razoes_chance.csv"))

# ==============================================================================

# IC 95% de Wald com erro-padrão agrupado por país
ep_cluster <- base::sqrt(base::diag(matriz_cluster))[base::names(stats::coef(modelo))]
ic_cluster <- base::data.frame(
  variavel    = base::names(stats::coef(modelo)),
  or          = base::exp(stats::coef(modelo)),
  ic_inferior = base::exp(stats::coef(modelo) - 1.96 * ep_cluster),
  ic_superior = base::exp(stats::coef(modelo) + 1.96 * ep_cluster),
  row.names = NULL
)
dplyr::glimpse(ic_cluster)

ic_cluster

# =============================================================================
# PASSO 10: TABELA DE CLASSIFICAÇÃO (CAPACIDADE PREDITIVA)
# -----------------------------------------------------------------------------
# Fernandes et al. (2020, Tabela 9): cruzar categoria observada x predita.
# stats::predict(type = "class") devolve a categoria mais provável.
# Compare a acurácia com a "regra ingênua" (chutar sempre a mais frequente).
# =============================================================================

base::message("PASSO 10: tabela de classificação")

amostra_predita <- amostra |>
  dplyr::mutate(vd_predita = stats::predict(modelo, type = "class"))

dplyr::glimpse(amostra_predita)

tabela_classificacao <- base::table(observada = amostra_predita$vd_3cat,
                                    predita   = amostra_predita$vd_predita)
tabela_classificacao

acuracia       <- base::sum(base::diag(tabela_classificacao)) / base::sum(tabela_classificacao)
acuracia_ingenua <- base::max(base::table(amostra$vd_3cat)) / base::nrow(amostra)
base::message("Acurácia do modelo: ", base::round(100 * acuracia, 1),
              "% | Regra ingênua: ", base::round(100 * acuracia_ingenua, 1), "%")


# =============================================================================
# PASSO 11: PROBABILIDADES PREDITAS PELA DEMOCRACIA (t−1)
# -----------------------------------------------------------------------------
# Variamos o índice de democracia eleitoral do mínimo ao máximo observado e
# fixamos as demais VIs na média (numéricas) e na categoria "nao" (OTAN).
# base::expand.grid() monta essa grade; stats::predict(type = "probs")
# devolve a probabilidade de cada categoria; tidyr::pivot_longer() passa
# de formato largo para longo (substitui o reshape2::melt do roteiro).
# =============================================================================

base::message("PASSO 11: probabilidades preditas")

grade <- base::expand.grid(
  ind_dem_eleitoral_t1 = base::seq(base::min(amostra$ind_dem_eleitoral_t1),
                                   base::max(amostra$ind_dem_eleitoral_t1),
                                   length.out = 100),
  log_populacao_t1 = base::mean(amostra$log_populacao_t1),
  log_pib_pc_t1    = base::mean(amostra$log_pib_pc_t1),
  imp_china_t1     = base::mean(amostra$imp_china_t1),
  aliado_otan_2018 = base::factor("nao", levels = c("nao", "sim"))
)

probabilidades <- base::cbind(grade, stats::predict(modelo, newdata = grade, type = "probs")) |>
  tidyr::pivot_longer(cols = dplyr::all_of(base::unname(ordem_vd)),
                      names_to = "categoria", values_to = "probabilidade") |>
  dplyr::mutate(categoria = base::factor(categoria, levels = ordem_vd))

dplyr::glimpse(probabilidades)

# Conferência: em cada ponto da grade as 3 probabilidades somam 1
soma_por_ponto <- probabilidades |>
  dplyr::summarise(soma = base::sum(probabilidade), .by = ind_dem_eleitoral_t1)
base::stopifnot(base::all(base::abs(soma_por_ponto$soma - 1) < 1e-8))


# =============================================================================
# PASSO 12: GRÁFICO EM CAMADAS (PAINÉIS A, B, C)
# -----------------------------------------------------------------------------
# Tipo de linha fixo por categoria (vetor nomeado): o gráfico é em preto,
# então as categorias se distinguem pelo padrão do tracejado
tipos_linha_vd <- c(adesao = "dotted", neutralidade = "dashed", restricao = "dotdash")
rotulos_vd     <- c(adesao = "Adesão", neutralidade = "Neutralidade", restricao = "Restrição")

# =============================================================================

# Titulo: Probabilidade predita da posição diante do 5G chinês
# subtitulo: Pelo índice de democracia eleitoral (t−1); demais variáveis na média
# Legenda: Fonte: elaboração própria com dados de V-Dem, Banco Mundial e WITS.

base::message("PASSO 12: gráfico das probabilidades preditas")


# Posição de cada rótulo: o ponto em que a linha da categoria atinge o máximo.
# dplyr::slice_max() pega, em cada categoria (.by), a linha de maior probabilidade.
# hjust alinha o texto: 0 = começa no ponto (borda esquerda),
# 1 = termina no ponto (borda direita), 0.5 = centralizado.
rotulos_linhas <- probabilidades |>
  dplyr::slice_max(probabilidade, n = 1, by = categoria) |>
  dplyr::mutate(
    rotulo = rotulos_vd[base::as.character(categoria)],
    alinhamento = dplyr::case_when(
      categoria == "adesao"    ~ 0,
      categoria == "restricao" ~ 1,
      .default                 = 0.5
    )
  )

dplyr::glimpse(rotulos_linhas)

figura_final <- ggplot2::ggplot(probabilidades,
                                ggplot2::aes(x = ind_dem_eleitoral_t1, y = probabilidade,
                                             linetype = categoria)) +
  ggplot2::geom_line(color = "black", linewidth = 0.8) +
  ggplot2::geom_text(data = rotulos_linhas,
                     ggplot2::aes(label = rotulo, hjust = alinhamento),
                     vjust = -0.8, size = 3.5, color = "black") +
  ggplot2::scale_linetype_manual(values = tipos_linha_vd, labels = rotulos_vd) +
  ggplot2::scale_y_continuous(labels = \(x) base::paste0(base::round(100 * x), "%"),
                              limits = c(0, 1)) +
  ggplot2::labs(
    title    = "",
    subtitle = "",
    x        = "Índice de democracia eleitoral (V-Dem, t−1)",
    y        = "Probabilidade predita",
    caption  = ""
  ) +
  ggplot2::theme_classic() +
  ggplot2::theme(
    panel.grid   = ggplot2::element_blank(),
    panel.border = ggplot2::element_rect(color = "black", fill = NA, linewidth = 0.8),
    axis.line    = ggplot2::element_blank(),
    legend.position = "none",
    text = ggplot2::element_text(color = "black")
  )

figura_final

ggplot2::ggsave(base::file.path(pasta_saida, "figura_probabilidades_preditas.png"),
                figura_final, width = 8, height = 5, dpi = 300, bg = "white")

# =============================================================================
# PASSO 13: FIGURA FINAL E EXPORTAÇÃO
# -----------------------------------------------------------------------------
# ggplot2::labs() põe título, subtítulo e fonte. ggplot2::ggsave() salva em
# PNG (300 dpi, fundo branco) e PDF vetorial (grDevices::cairo_pdf, que
# preserva acentos).
# =============================================================================

base::message("PASSO 13: figura final")

figura_final <- painel_c +
  ggplot2::labs(
    title    = "Probabilidade predita da posição diante do 5G chinês",
    subtitle = "Pelo índice de democracia eleitoral (t−1); demais variáveis na média",
    x        = "Índice de democracia eleitoral (V-Dem, t−1)",
    y        = "Probabilidade predita",
    color    = "Posição",
    caption  = "Fonte: elaboração própria com dados de V-Dem, Banco Mundial e WITS."
  )

figura_final

# ggplot2::ggsave(base::file.path(pasta_saida, "figura_probabilidades_preditas.png"), figura_final, width = 8, height = 5, dpi = 300, bg = "white")

# ggplot2::ggsave(base::file.path(pasta_saida, "figura_probabilidades_preditas.pdf"),figura_final, width = 8, height = 5, device = grDevices::cairo_pdf)


# =============================================================================
# PASSO 13: GRÁFICO SECCIONADO POR CATEGORIA, COM OS PAÍSES (ISO3)
# -----------------------------------------------------------------------------
# Um painel para cada categoria da VD (ggplot2::facet_wrap). Em cada painel:
#   - a linha pontilhada é a curva do PASSO 11 (país "médio");
#   - cada ponto é um PAÍS: média do seu índice de democracia (t−1) e média
#     da probabilidade predita para aquela categoria, calculada com os valores
#     REAIS de todas as suas variáveis (stats::predict sobre a amostra);
#   - ponto preto = país observado na maior parte dos anos naquela categoria;
#     ponto branco = não observado nela (a moda).
# Por isso os pontos não caem sobre a linha: a linha fixa tamanho, renda e
# comércio na média; os pontos usam os valores de cada país.
# ggrepel::geom_text_repel() afasta os rótulos para não se sobreporem.
# =============================================================================

base::message("PASSO 13: gráfico seccionado com os países")

# Categoria mais frequente de cada país na amostra (moda)
categoria_modal <- amostra |>
  dplyr::count(iso3, vd_3cat) |>
  dplyr::slice_max(n, n = 1, by = iso3, with_ties = FALSE) |>
  dplyr::select(iso3, categoria_observada = vd_3cat)

dplyr::glimpse(categoria_modal)

# Probabilidade predita de cada país-ano, com seus valores reais
probabilidades_paises <- base::cbind(
  amostra |> dplyr::select(iso3, ind_dem_eleitoral_t1),
  stats::predict(modelo, newdata = amostra, type = "probs")
) |>
  tidyr::pivot_longer(cols = dplyr::all_of(ordem_vd),
                      names_to = "categoria", values_to = "probabilidade") |>
  dplyr::summarise(ind_dem_eleitoral_t1 = base::mean(ind_dem_eleitoral_t1),
                   probabilidade        = base::mean(probabilidade),
                   .by = c(iso3, categoria)) |>
  dplyr::left_join(categoria_modal, by = "iso3") |>
  dplyr::mutate(
    categoria = base::factor(categoria, levels = ordem_vd),
    observada_na_categoria = dplyr::if_else(
      base::as.character(categoria_observada) == base::as.character(categoria),
      "sim", "nao")
  )

dplyr::glimpse(probabilidades_paises)

# Conferências: 19 países x 3 categorias, e nenhum NA depois da junção
base::stopifnot(base::nrow(probabilidades_paises) == dplyr::n_distinct(amostra$iso3) * 3)
if (base::anyNA(probabilidades_paises$categoria_observada)) {
  base::stop("Países sem categoria modal: ",
             base::paste(base::unique(probabilidades_paises$iso3[
               base::is.na(probabilidades_paises$categoria_observada)]), collapse = ", "))
}

figura_seccionada <- ggplot2::ggplot(probabilidades,
                                     ggplot2::aes(x = ind_dem_eleitoral_t1, y = probabilidade)) +
  ggplot2::geom_line(linetype = "dotted", color = "black", linewidth = 0.8) +
  ggplot2::geom_point(data = probabilidades_paises,
                      ggplot2::aes(fill = observada_na_categoria),
                      shape = 21, size = 2.2, color = "black") +
  ggrepel::geom_text_repel(data = probabilidades_paises,
                           ggplot2::aes(label = iso3),
                           size = 2.6, color = "black", max.overlaps = Inf,
                           min.segment.length = 0, segment.color = "grey50") +
  ggplot2::facet_wrap(~ categoria, nrow = 1,
                      labeller = ggplot2::as_labeller(rotulos_vd)) +
  ggplot2::scale_fill_manual(values = c(sim = "black", nao = "white"),
                             labels = c(sim = "Sim", nao = "Não"),
                             name = "País observado nesta categoria (moda)") +
  ggplot2::scale_y_continuous(labels = \(x) base::paste0(base::round(100 * x), "%"),
                              limits = c(0, 1)) +
  ggplot2::labs(
    x = "Índice de democracia eleitoral (V-Dem, t−1)",
    y = "Probabilidade predita"
  ) +
  ggplot2::theme_classic() +
  ggplot2::theme(
    panel.grid   = ggplot2::element_blank(),
    panel.border = ggplot2::element_rect(color = "black", fill = NA, linewidth = 0.8),
    axis.line    = ggplot2::element_blank(),
    strip.background = ggplot2::element_rect(color = "black", fill = "white", linewidth = 0.8),
    strip.text   = ggplot2::element_text(face = "bold"),
    legend.position = "bottom",
    text = ggplot2::element_text(color = "black")
  )

figura_seccionada



# =============================================================================
# PASSO 14: EXPORTAÇÃO DAS FIGURAS
# -----------------------------------------------------------------------------
# salvar_figura() evita repetir o ggsave: salva cada figura em PNG (300 dpi,
# fundo branco) e em PDF vetorial (grDevices::cairo_pdf, preserva acentos).
# =============================================================================

base::message("PASSO 14: exportação das figuras")

salvar_figura <- function(figura, nome, largura, altura) {
  ggplot2::ggsave(base::file.path(pasta_saida, base::paste0(nome, ".png")),
                  figura, width = largura, height = altura, dpi = 300, bg = "white")
  ggplot2::ggsave(base::file.path(pasta_saida, base::paste0(nome, ".pdf")),
                  figura, width = largura, height = altura, device = grDevices::cairo_pdf)
}

salvar_figura(figura_final,      "figura_probabilidades_preditas", 8,  5)
salvar_figura(figura_seccionada, "figura_probabilidades_paises",   11, 4.5)

# =============================================================================
# PASSO FINAL: REPRODUTIBILIDADE
# =============================================================================

base::message("PASSO FINAL: informações da sessão")
utils::sessionInfo()
