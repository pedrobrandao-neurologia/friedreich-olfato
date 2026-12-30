# friedreich-olfato

Código da análise estatística feita no estudo caso-controle sobre alterações de olfato na ataxia de Friedreich.

R code for the statistical analysis of the matched case–control study *Odor identification is impaired in Friedreich ataxia: a matched case–control study* (Piazza AFCZ, Brandão PRP, Carvalho ACP, Faber I, Nakanishi M; manuscript under review).

## Contents

| File | What it is |
|---|---|
| `analise_v5_AF_olfato.R` | Analysis script. It reads the de-identified data file and prints the numbers reported in the tables, figures and supplementary material of the article. |

This repository holds code only. No data are stored here.

## Data

Individual-level data are not public: the cohort is small, concerns a rare disease and includes minors, which could allow re-identification. De-identified data are available to editors and reviewers and, after publication, from the corresponding author of the article upon reasonable request.

The script expects one Excel file with one row per participant (20 patients and 20 individually matched controls). Variable names and coded values are in Portuguese, as recorded:

| Column | Content |
|---|---|
| `pair_id` | pair number (1–20) |
| `participant_id` | pseudonymous code |
| `grupo` | group: `AF` (Friedreich ataxia) or `Controle` (control) |
| `idade` | age in completed years at data extraction |
| `sexo` | sex |
| `escolaridade` | educational level |
| `idade_inicio` | age at onset (patients) |
| `duracao_sintomas` | disease duration in years (patients) |
| `multiscent20` | MultiScent-20 score (0–20) |
| 20 odor columns, between `multiscent_categoria` and `AnswerTime` | answer chosen for each odor; the column name is the correct answer |
| `AnswerTime` | total response time logged by the device (s) |
| `Trials` | number of odor releases logged by the device |
| `SDMT` | oral Symbol Digit Modalities Test, raw score (text instead of a number in the three patients with optic atrophy, who were not tested) |
| `Diabetes Mellitus`, `cardiomiopatia`, `cardiomiopatia_desc`, `historico_familiar` | diabetes, cardiomyopathy and family history (patients) |
| `mfars_total`, `mfars_bulbar`, `mfars_mmss`, `mfars_mmii`, `mfars_estabilidade` | modified Friedreich Ataxia Rating Scale: total, bulbar, upper limb, lower limb and upright stability |

Dates of testing are not part of the de-identified file. The analyses that classify minors by age at the date of testing identify the pairs by number inside the script (see the note on age in its header).

## How to run

R 4.3.3 with readxl 1.4.3, pROC 1.18.5 and boot 1.3-32, in a UTF-8 locale.

```bash
# data file in the working directory, under the default name given in the script
Rscript analise_v5_AF_olfato.R > saida_analise_v5.txt

# or with the data file anywhere else
AF_OLFATO_DATA=/path/to/data.xlsx Rscript analise_v5_AF_olfato.R > saida_analise_v5.txt
```

The only random procedure is the bootstrap of block 9, whose seed is fixed in the script.

## What each block reproduces

| Block | Analysis | In the article |
|---|---|---|
| 1 | Sample and matching | Table 1 |
| 2 | Primary outcome: paired Wilcoxon signed-rank test, Hodges–Lehmann estimate (median of the Walsh averages), effect size | Table 2, Figure 1, Supplementary Methods |
| 3 | Scores below the guideline threshold, in all patients, in adults and in pairs without minors | Table 2, Results |
| 4 | Oral SDMT | Table 2, Supplementary Figure S1A |
| 5 | Paired model adjusted for the SDMT | Figure 3, Supplementary Figure S2A |
| 6 | Response time and number of trials; paired model adjusted for response time | Table 2, Figure 3, Supplementary Figures S1B and S2B |
| 6b | Models that ignore the matching | Supplementary Table S2 |
| 7 | Clinical correlates in patients | Table 3, Figure 4 |
| 8 | Item-level analysis, KR-20, paired permutation of whole response vectors | Supplementary Table S1, Figure 2, response to reviewers |
| 9 | Exploratory ROC analysis with confidence intervals by bootstrap resampling of intact pairs | Supplementary Results, Supplementary Figure S3 |
| 10 | Sensitivity analyses | Figure 3 (lower panel), Results |
| 11 | Minimum detectable difference | Methods |
| 12 | Residual and influence diagnostics of the within-pair models | Supplementary Table S3 |

## Notes

- Figures were drawn in Python (matplotlib 3.10) from the values computed by this script. The plotting code is not in this repository.
- As stated in the article, an artificial intelligence assistant (Claude, Anthropic) was used to support the statistical programming.
