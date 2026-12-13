# cis-mcp

**English** · [Español](README.es.md)

An MCP server for the surveys of the Centro de Investigaciones Sociológicas (CIS), in R. It lets an AI assistant search 2,600 studies, 176,000 questions and 4,000 time series, read questionnaires, technical sheets and results, and compute weighted estimates and trends from the microdata.

**In development.** The tools and their names can still change.

This is an independent project. It is not affiliated with or endorsed by the CIS.

There is a [user guide in Spanish](docs/guia-de-uso.md), with examples of questions, how to read the results and solutions to common problems.

## Installation

You need R 4.1 or later. In R:

```r
install.packages("remotes")
remotes::install_github("jordi-munoz/cis-mcp")
cismcp::check()
```

`check()` looks up one study and reads its technical sheet. Then add the server to your assistant. For Claude Code:

```bash
claude mcp add --scope user cis -- Rscript -e "cismcp::serve()"
```

For Claude Desktop, in `claude_desktop_config.json` (Settings → Developer → Edit Config):

```json
{ "mcpServers": { "cis": { "command": "Rscript", "args": ["-e", "cismcp::serve()"] } } }
```

If `Rscript` is not found, which is usual on Windows, give its full path. In R, `file.path(R.home("bin"), "Rscript")` shows it.

To update, close the assistant, run `remotes::install_github()` again and restart it.

## What you can ask

- Has the CIS asked about trust in political parties? With which scale, and in which years?
- Show me the technical sheet of study 3505.
- What were the main problems of Spain in April 2025?
- Do men and women differ in ideology? Is the difference significant?
- Repeat the analysis for Catalonia only.
- How has concern about housing changed since 2018?

The assistant chooses the variables and words the conclusions, and it can make mistakes. Check the wording of the question, the variable and the base before you publish a figure.

## Tools

| Tool | What it does |
|---|---|
| `cis_search_questions` | Finds questions by their wording, with the studies and dates that asked them, or lists the questions of a study |
| `cis_search_studies` | Finds studies by title, summary, subject or year |
| `cis_get_study` | Date, sample, documents, series and microdata of a study |
| `cis_read_document` | Reads or searches a questionnaire, technical sheet, results, crosstabs or vote estimate |
| `cis_search_series`, `cis_get_series` | Finds time series, their dates, studies and changes in how the data were collected |
| `cis_list_variables`, `cis_describe_variables` | Variables in the microdata of a study: labels, categories, missing values, weights |
| `cis_frequencies`, `cis_crosstab` | Weighted percentages, with confidence intervals |
| `cis_multiple_response` | Questions with several answers, such as the three main problems of Spain |
| `cis_summarize`, `cis_compare` | Means of scales and indices, and differences between groups |
| `cis_trend` | Evolution of an answer or a mean since 1984, by study or by year |
| `cis_available_datasets` | Microdata already on your computer |

The last nine need microdata: see [Getting microdata](#getting-microdata).

Good to know:

- The search works by words, in Spanish. The assistant is told to try synonyms.
- The first question search takes about 20 seconds, because it saves a list of all the studies. Later ones take from one to five.
- Questionnaires from before about 2020 are scanned images without text. The wording of their questions comes from the catalogue instead.
- The values of the time series are not available. The CIS's `robots.txt` closes their address to programs, so the server gives the link to the page.

## Getting microdata

There are two ways, and files you already have are always used first.

**Your own files.** Download the ZIP from the study's page on [cis.es](https://www.cis.es/es/estudios), keep its name (`MD3505.zip`), and set the environment variable `CIS_MCP_DATA_DIR` to the folder where you keep them. Files named `3505.sav` work too.

**Automatic download, which you have to turn on.** Run this once in R:

```r
cismcp::accept_cis_terms()
```

It shows the CIS's [conditions for reusing its data](https://www.cis.es/es/condiciones-reutilizaci%C3%B3n-datos-del-cis) and asks whether you accept them. Until you do, nothing is downloaded. `cismcp::revoke_cis_terms()` turns it off again.

What you should know before turning it on:

- The CIS's website asks for an email address before a download, for its statistics and to tell you about changes to a file. This package reads the file's address from the study's page instead, so **the CIS will not have your address and cannot notify you**. The package checks the update date of each file once a week.
- Requests are sent as `cis-mcp`, one per second on average and up to ten in a row, with no information about you.
- If the CIS says there are too many requests, the server sends none for at least 15 minutes.
- If the CIS answers with a challenge or a refusal, the download stops and you are told how to get the file by hand. The package does not try to get around it.
- An AI assistant must not accept the conditions for you. The server will not offer it as a tool.

## Trends

`cis_trend` uses [cislongitudinal](https://github.com/hmeleiro/cislongitudinal), a file by Héctor Meleiro (Spain Electoral Project) with the answers of 333 studies since 1984 under common names: vote, ideology, main problems, ratings of leaders and ministers, the economic and political situation, and more. **It is not an official CIS file.** The server downloads it from its author's website (about 40 MB) the first time it is needed, once you have accepted the CIS's conditions. The first trend takes about 45 seconds. Later ones take from one to twenty, but questions with several answers over many years can take more than a minute.

The other tools can use it too, with `cislongitudinal` as the study.

- **Twelve studies are left out of national figures**, such as 3117, 3242 and 3263. They gave more interviews to some regions than their population, and the file has no weights to correct it. The server finds them by itself, and the result lists them. The CIS's own file can have the weights.
- **Two studies are left out of regional figures** (1444 and 1654), because their regions have the wrong names.
- **Breaks are marked**: telephone interviews since April 2020, education in the weights since March 2025, and changes in the ends of a scale.
- **For questions that are not in the file**, give the numbers of the studies and the CIS's own files are used. The trend stops if a code means different things in two studies.

`dev/merged-check/` compares the mean ideology and its base with those of the CIS's own files. Of the 21 studies between 1987 and 2026 that could be compared, 20 give the same figures, and one differs by 0.0006 points.

## Estimates

The tools use these R functions, which you can also call yourself:

```r
library(cismcp)

ds <- load_study("3505")
svy_mean(ds, "ESCIDEOL")
svy_crosstab(ds, "INTENCIONGR", "SEXO")
svy_multiple(ds, c("PESPANNA1", "PESPANNA2", "PESPANNA3"))
svy_trend(load_study("cislongitudinal"), "ideol", statistic = "mean", wave = "anyo")
```

Every result has a `method` block with the weight, the cases excluded and the base, and a `source_note` with the citation the CIS asks for. Analyses use the file's national weight, or its regional weight when the filters keep a single autonomous community. If a file seems to have a weight that cannot be used, the analysis stops instead of running unweighted.

Things to know about the data:

- **Confidence intervals are approximate**, and too narrow for face-to-face surveys, because CIS files do not identify the sampling points.
- **Vote intention is not the CIS's estimate.** Results on vote variables are the raw answers, say so, and link to the CIS's own estimate when the study has one.
- **Older studies without an SPSS file.** About a fifth of a sample of archives, mostly from 1995 to 2015, have only raw data and an SPSS script. The server reads the script, without running it, and converts the data. In 26 studies that also have the SPSS file, the values were the same, except for rounding in two weights.

Compared with the results the CIS publishes for 13 studies from 1977 to 2025, 964 of 1,071 questions agree within 0.1 points. The check reads tables out of PDF files automatically, so it also misses questions laid out in another way. `dev/published-tables/` repeats it.

## Settings

They are optional environment variables, for the `env` block of the client's configuration.

| Variable | What it sets | Default |
|---|---|---|
| `CIS_MCP_DATA_DIR` | Folder with the files you download | none |
| `CIS_MCP_CACHE_DIR` | Folder for what the server downloads | `.cache/cis-mcp` in your user folder |
| `CIS_MCP_MIN_BASE` | Estimates with fewer cases have a warning | 50 |
| `CIS_MCP_SUPPRESS_BASE` | Estimates with fewer cases are not shown | 10 |
| `CIS_MCP_MAX_DOWNLOAD_MB` | Largest download, in MB | 200 |
| `CIS_MCP_DOWNLOAD_TIMEOUT` | Longest download, in seconds | 300 |

## Development

| Path | Contents |
|---|---|
| `R/conventions.R` | Every rule that is specific to the CIS: weights, missing values, vote variables, citation |
| `R/tools.R`, `R/tools-analysis.R`, `R/tools-trend.R`, `R/server.R` | The MCP tools and the server |
| `R/search.R`, `R/catalogue.R`, `R/documents.R` | Studies, questions, series and documents |
| `R/http.R` | The only network access |
| `R/access.R`, `R/raw.R` | Finding and downloading microdata, and converting raw data |
| `R/microdata.R`, `R/stats.R`, `R/multiple.R`, `R/compare.R` | Reading files and computing estimates |
| `R/merged.R`, `R/trend.R` | cislongitudinal, the studies in it with problems, and trends |
| `tests/` | Offline tests |
| `dev/search-benchmark/` | Live check that searches find what a researcher would expect |
| `dev/published-tables/` | Live check of the estimates against the results published by the CIS |
| `dev/merged-check/` | Check of cislongitudinal against the CIS's own files |
| `reference/` | Read-only clones of the source projects, ignored by git |

The tests never contact the CIS. To add the checks on real barometers, set `CIS_MCP_TEST_DATA` to a folder that has them.

To restore `reference/`:

```bash
git clone https://github.com/jordi-munoz/ceo-mcp.git reference/ceo-mcp   # based on a4ef1ba
git clone https://github.com/hmeleiro/opencis.git reference/opencis      # based on eb3cd49
git clone https://github.com/hmeleiro/cislongitudinal.git reference/cislongitudinal   # based on f5bf0c5
```

## Credits and licence

GPL-3 (see `LICENSE.md`). The statistical core and the reading of documents are adapted from [ceo-mcp](https://github.com/jordi-munoz/ceo-mcp). The way of locating microdata files follows [opencis](https://github.com/hmeleiro/opencis), and trends use the data of [cislongitudinal](https://github.com/hmeleiro/cislongitudinal), both by Héctor Meleiro.
