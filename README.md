# Rainfall and Student Performance in Brazil

Replication code for Luiz Guilherme Vieira Kottas's MSc Economics thesis at Vrije Universiteit Amsterdam. The analysis links municipality-level SAEB results to rainfall measured by INMET weather stations. It estimates fixed-effects regressions for the 2011–2023 SAEB rounds across several pre-test windows and the official testing window.

## Reproduce the analysis

Run the following commands from the repository root with R and an authenticated Google Cloud project with BigQuery enabled. Set the environment variable `BIGQUERY_BILLING_PROJECT` to your project ID. Use `bigrquery::bq_auth()` from an interactive R session to authorize your Google account before running the downloader. Base dos Dados uses the billing project to run queries, which may incur BigQuery charges.

```sh
Rscript 00_install_packages.R
Rscript 01_download_data.R
Rscript 01b_aggregate_rainfall.R
Rscript 02_prepare_data.R
Rscript 03_run_analysis.R
```

The downloader skips existing nonempty files and records the status of each monthly input under `output/logs/`. The rainfall aggregation uses July–December weather records from 2000–2023 and sums valid hourly precipitation by station and date in UTC. It preserves the difference between zero rainfall and a day with no valid readings. The count of missing readings refers to rows present in the source data.

## Data sources

| Input | Source |
| --- | --- |
| Municipal SAEB results | INEP via Base dos Dados, `basedosdados.br_inep_saeb.municipio` |
| Hourly weather and station metadata | INMET/BDMEP via Base dos Dados, `basedosdados.br_inmet_bdmep.microdados` and `basedosdados.br_inmet_bdmep.estacao` |
| Municipality-to-region crosswalk | [IBGE, Divisões Regionais do Brasil](https://www.ibge.gov.br/geociencias/organizacao-do-territorio/divisao-regional/15778-divisoes-regionais-do-brasil.html), 2017 composition of immediate and intermediate geographic regions |
| SAEB testing windows | INEP announcements and official publications, cited by year in `data/raw/saeb_exam_windows_2011_2023.csv` |

The downloader retrieves the 2018-09-11 IBGE workbook when it is absent. The SAEB testing calendar is included in `data/raw/`.

## Verification

The R scripts were syntax-checked and the rainfall aggregation was tested on sample inputs. Full replication requires running the pipeline against the source data through an authenticated BigQuery project.

## Outputs

Prepared analysis datasets are written to `data/processed/`, regression results to `output/results/`, comparison tables to `output/audit/`, and run logs and validation summaries to `output/logs/`.
