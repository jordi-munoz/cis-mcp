# cis-mcp

An MCP server for the surveys of the Centro de Investigaciones Sociológicas (CIS), in R. **In development: the R functions for downloading microdata and computing estimates work, but there is no MCP server yet.**

This is an independent project. It is not affiliated with or endorsed by the CIS.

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
- Requests are sent as `cis-mcp`, at most one per second, with no information about you.
- If the CIS answers with a challenge or a refusal, the download stops and you are told how to get the file by hand. The package does not try to get around it.
- An AI assistant must not accept the conditions for you. The server will not offer it as a tool.

## Estimates

```r
ds <- load_study("3505")
svy_mean(ds, "ESCIDEOL")
svy_crosstab(ds, "INTENCIONGR", "SEXO")
```

Every result has a `method` block with the weight, the cases excluded and the base, and a `source_note` with the citation the CIS asks for. Analyses use the file's national weight, or its regional weight when the filters keep a single autonomous community. If a file seems to have a weight that cannot be used, the analysis stops instead of running unweighted.

CIS files do not identify the sampling points, so confidence intervals are approximate, and too narrow for face-to-face surveys.

## Development

| Path | Contents |
|---|---|
| `R/conventions.R` | Every rule that is specific to the CIS: weights, missing values, vote variables, citation |
| `R/access.R`, `R/http.R` | Finding and downloading microdata; the only network access |
| `R/microdata.R`, `R/stats.R`, `R/compare.R` | Reading files and computing estimates |
| `tests/` | Offline tests |
| `reference/` | Read-only clones of the source projects, ignored by git |

The tests never contact the CIS. To add the checks on real barometers, set `CIS_MCP_TEST_DATA` to a folder that has them.

To restore `reference/`:

```bash
git clone https://github.com/jordi-munoz/ceo-mcp.git reference/ceo-mcp   # based on a4ef1ba
git clone https://github.com/hmeleiro/opencis.git reference/opencis      # based on eb3cd49
git clone https://github.com/hmeleiro/cislongitudinal.git reference/cislongitudinal   # based on f5bf0c5
```

## Credits and licence

GPL-3 (see `LICENSE.md`). The statistical core is adapted from [ceo-mcp](https://github.com/jordi-munoz/ceo-mcp). The way of locating microdata files follows [opencis](https://github.com/hmeleiro/opencis), by Héctor Meleiro.
