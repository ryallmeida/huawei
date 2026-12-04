

pacman::p_load(tidyverse, 
               car, 
               MASS,
               lmtest,
               gtsummary,
               reshape2,
               mlogit)


huawei <- utils::read.csv("https://raw.githubusercontent.com/ryallmeida/huawei/refs/heads/main/data/huawei.csv")


# Rótulos da escala v1.3, na ordem de 1 (mais aberta) a 5 (mais restritiva)
rotulos_vd <- c("1" = "Adesão ativa",
                "2" = "Neutralidade",
                "3" = "Abertura com mitigação",
                "4" = "Exclusão parcial",
                "5" = "Proibição total")

huawei <- huawei |>
  dplyr::mutate(
    codigo_vd_ord = base::factor(codigo_vd,
                                 levels  = base::names(rotulos_vd),  # define a ordem
                                 labels  = rotulos_vd,
                                 ordered = TRUE))

# 1 < 2 < 3 < 4 < 5

vis_decimais <- c("ind_dem_eleitoral", "ind_dem_eleitoral_t1", "pib_pc_ppc_t1", "imp_china_t1")


huawei <- huawei |>
  dplyr::mutate(dplyr::across(dplyr::all_of(vis_decimais),
                              ~ readr::parse_number(.x, 
                                                    locale = readr::locale(decimal_mark = ","))),
                dplyr::across(c(tempo_observado, 
                                proxy_temporal, 
                                precisao_proxy, 
                                tempo_final),
                              ~ dplyr::na_if(.x, "")))   # texto vazio vira NA

# ==============================================================================
# MULTICOLINEARIDADE
# ==============================================================================

dados <- huawei |>
  dplyr::select(
    # Identificadores (necessários para agrupar os erros por país e ordenar o painel)
    iso3, ano,
    # VD
    codigo_vd_ord,
    # VIs (modelo principal, defasadas em t−1, mais a dummy fixa)
    populacao_t1,          # H1 – tamanho
    pib_pc_ppc_t1,         # H2 – desenvolvimento
    ind_dem_eleitoral_t1,  # H3 – abertura política
    aliado_otan_2018,      # H5a – aliança com os EUA
    imp_china_t1           # H5b – comércio com a China
  )

dplyr::glimpse(dados)

m <- lm(as.numeric(codigo_vd_ord) ~ populacao_t1 + pib_pc_ppc_t1 + ind_dem_eleitoral_t1 + aliado_otan_2018 + imp_china_t1, data = dados)

m2 <- lm(as.numeric(codigo_vd_ord) ~ log(populacao_t1) + pib_pc_ppc_t1 + ind_dem_eleitoral_t1 + aliado_otan_2018 + imp_china_t1, data = dados)

summary(m2)
summary(m)

dados_modelo <- dados |>
  dplyr::mutate(
    log_populacao_pad = base::as.numeric(base::scale(base::log(populacao_t1))),
    log_pib_pc_pad    = base::as.numeric(base::scale(base::log(pib_pc_ppc_t1))),
    ind_dem_pad       = base::as.numeric(base::scale(ind_dem_eleitoral_t1)),
    imp_china_pad     = base::as.numeric(base::scale(imp_china_t1))
  )
dplyr::glimpse(dados_modelo)


car::vif(m)
car::vif(m2)

# DA PRA USAR SEM LOG NA POPULAÇÃO

# PARÂMETRO VIF > 10 OU > 6

mod <- MASS::polr(codigo_vd_ord ~ populacao_t1 + pib_pc_ppc_t1 + ind_dem_eleitoral_t1 + aliado_otan_2018 + imp_china_t1, 
                  data = dados,
                  Hess = TRUE)


print(mod)

car::poTest(mod)
