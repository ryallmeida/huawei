# Who shuts the door on Huawei? State type and stance on Chinese 5G in Latin America
Replication materials, datasets and code for the academic research project "Who Closes the Door to Huawei?" 


Ordered logit (MASS::polr) on a country-year panel of 20 Latin American countries, 2018–2025. Independent variables are lagged one year (t−1). DV (vd_3cat): three ordered categories, from the most open to the most closed stance: adherence, neutrality and restriction. It is built from codigo_vd, the original five-point scale: code 1 becomes adherence, code 2 becomes neutrality, and codes 3, 4 and 5 are grouped as restriction.

## How to run

```r
# Install pacman once, if it is not installed yet
if (!base::requireNamespace("pacman", quietly = TRUE)) utils::install.packages("pacman")

# Install any missing packages and load them all
pacman::p_load(dplyr, readr, tidyr, MASS, car,
               lmtest, sandwich, ggplot2, ggrepel)
```
## Dataset

```r
data <- utils::read.csv("https://raw.githubusercontent.com/ryallmeida/huawei/refs/heads/main/data/v1.1huawei.csv")
```

## Hypotheses (Neack, 2018; Rosenau's typology)

| | Attribute | Indicator (t−1) | Expected effect on restriction |
|---|---|---|---|
| H1 | Size | log population | + |
| H2 | Economic development | log GDP per capita, PPP | + |
| H3 | Political openness | electoral democracy (V-Dem) | + |
| H4 | Rosenau's ideal type | 8 combinations | no gain (null test) |
| H5a | Security dependence on the US | NATO / major non-NATO ally (2018) | + |
| H5b | Trade dependence on China | % of imports from China | − |

## Main results

n = 116 country-years, 19 countries; standard errors clustered by country.

| | Result | Verdict |
|---|---|---|
| H1 | Positive sign: when population doubles, the odds of restriction rise by 77% (OR = 1.77; CI 0.93–3.35; p = 0.084). Significant only without clustering. | **Inconclusive** |
| H2 | No effect, with the opposite sign to the one expected (OR = 0.74; CI 0.15–3.62; p = 0.711) | **Refuted** |
| H3 | A 0.1 increase in the democracy index raises the odds of restriction by 81% (OR = 1.81; CI 1.06–3.09; p = 0.032) | **Confirmed** |
| H4 | Not estimated in this script | **Not tested** |
| H5a | Opposite sign (OR = 0.36; p = 0.065). Only Argentina is coded 1, so the variable acts as a country-specific effect. | **Inconclusive** |
| H5b | Null effect with a narrow interval: each percentage point changes the odds by 3% (OR = 0.97; CI 0.83–1.14; p = 0.707) | **Refuted** |

**Fit:** χ² = 48.04 (df = 5; p < 0.001) against the null model; McFadden pseudo-R² = 0.216; 66.4% correctly classified (naive rule: 55.2%).
**Assumptions:** highest VIF = 2.47; proportional odds not rejected (χ² = 4.12; df = 5; p = 0.533).
**Caveats:** only 15 restriction cases, concentrated in four countries (6 of them Brazil); 13 of the 19 countries never change category over the period.

## Figures

![Predicted probability by category, with countries (ISO3)](saidas/figura_probabilidades_paises.png)
