## __cfbfastR-data__ 
[![Twitter Follow](https://img.shields.io/twitter/follow/cfbfastR?color=blue&label=%40cfbfastR&logo=twitter&style=for-the-badge)](https://twitter.com/cfbfastR) 
[![Twitter Follow](https://img.shields.io/twitter/follow/saiemgilani?color=blue&label=%40saiemgilani&logo=twitter&style=for-the-badge)](https://twitter.com/saiemgilani) 
<a href="https://github.com/saiemgilani" target="blank"><img src="https://img.shields.io/github/followers/saiemgilani?color=eee&logo=Github&style=for-the-badge" alt="@saiemgilani" /></a>

### __cfbfastR data (legacy committed tree 2002–2021; CFBD datasets under `data/` still updated)__

> **Frozen trees — do not read these for current data.** `pbp/` (2002–2021), `teams/` (`teams_colors_logos.csv`) and `data/parquet/` are legacy artifacts that are no longer rebuilt. The live play-by-play lives on [sportsdataverse-data](https://github.com/sportsdataverse/sportsdataverse-data/releases) as two releases: `cfbfastR_cfb_pbp` (the CFBD-based line, read by `cfbfastR::load_cfb_pbp()`) and `espn_cfb_pbp` (the ESPN-processed line, every season through the current one, rebuilt September 2026, read by `cfbfastR::load_espn_cfb_pbp()`). Team info comes from `cfbfastR::espn_cfb_teams()` / the ESPN teams release. The datasets this repo still updates daily are the CFBD-derived ones under `data/` (rosters, betting, player stats, `games_in_data_repo.csv`).

## cfbfastR-data workflow diagram

```mermaid
  graph LR;
    S[ESPN]-->A[cfbfastR-data];
    A[cfbfastR-data]-->T[committed tree: pbp/ schedules/ rosters/ teams/ team_info/ player_stats/ betting/];
    T-->U[cfbfastR users via raw.githubusercontent.com];
```

```mermaid
flowchart TB;
    subgraph A[cfbfastR-data — legacy R producer (pbp/ frozen at 2021; CFBD datasets still scheduled)];
        direction TB;
        A0[scripts/daily_cfb_R_processor.sh]-->A1[R/espn_cfb_01_pbp_creation.R];
        A1[R/espn_cfb_01_pbp_creation.R]-->A2[R/espn_cfb_02_team_box_creation.R];
        A2[R/espn_cfb_02_team_box_creation.R]-->A3[R/espn_cfb_03_player_box_creation.R];
        A3[R/espn_cfb_03_player_box_creation.R]-->A4[R/espn_cfb_04_roster_creation.R];
    end;
```

This repo commits datasets to its own tree (consumed over
`raw.githubusercontent.com`, per the snippets below). The `espn_cfb_*` release
tags on `sportsdataverse-data` are produced by the successor
[cfbfastR-cfb-data](https://github.com/sportsdataverse/cfbfastR-cfb-data)
python pipeline — not from here.

[cfbfastR-cfb-raw repository (source: ESPN)](https://github.com/sportsdataverse/cfbfastR-cfb-raw)

[cfbfastR-cfb-data repository (modeling + releases)](https://github.com/sportsdataverse/cfbfastR-cfb-data)

## RDS
```
seasons <- 2002:2020
pbp <- purrr::map_df(seasons, function(x) {
  readRDS(
    url(
      glue::glue("https://raw.githubusercontent.com/sportsdataverse/cfbfastR-data/master/pbp/rds/play_by_play_{x}.rds")
    )
  )
})
```

## CSV (compressed)

```
seasons <- 2002:2020
pbp <- purrr::map_df(seasons, function(x) {
  readr::read_csv(
    url(
      glue::glue("https://raw.githubusercontent.com/sportsdataverse/cfbfastR-data/master/pbp/csv/play_by_play_{x}.csv.gz")
    )
  )
})
```

## Parquet (arrow)
```
seasons <- 2002:2020
pbp <- purrr::map_df(seasons, function(x) {
  download.file(glue::glue("https://raw.githubusercontent.com/sportsdataverse/cfbfastR-data/master/data/parquet/play_by_play_{x}.parquet"),"tmp.parquet")
  df <- arrow::read_parquet("tmp.parquet")
  return(df)
})
```

## Repository layout

<!-- BEGIN GENERATED: layout -->

```
cfbfastR-data/
├── R/   # R pipeline stages and publish toolchain
│   ├── 0000_create_cfbfastR_releases_init.R
│   ├── 0001_push_existing_release_data.R
│   ├── espn_cfb_01_pbp_creation.R
│   ├── espn_cfb_02_team_box_creation.R
│   ├── espn_cfb_03_player_box_creation.R
│   ├── espn_cfb_04_roster_creation.R
│   ├── make_pbp_commit.R
│   └── models_prep.R
├── betting/
│   ├── csv/
│   ├── parquet/
│   └── rds/
├── cfb/
│   ├── pbp/
│   ├── roster/
│   └── schedules/
├── data/   # committed datasets
│   ├── parquet/
│   └── rds/
├── dev/   # working notes, not part of the pipeline
│   ├── _sched_release/
│   └── _sched_stage/
├── figures/   # generated figures
├── models/   # model artifacts, cards and the registry
├── pbp/
│   └── parquet/
├── player_stats/
│   ├── csv/
│   ├── parquet/
│   └── rds/
├── rosters/
│   ├── csv/
│   ├── parquet/
│   └── rds/
├── schedules/
│   ├── csv/
│   ├── parquet/
│   └── rds/
├── scripts/   # bash drivers (the daily/weekly entry points)
│   └── daily_cfb_R_processor.sh
├── team_info/
│   ├── parquet/
│   └── rds/
├── teams/
└── themes/   # plot themes
    └── generators/
```

<!-- END GENERATED: layout -->

## Reports & explainers

<!-- BEGIN GENERATED: reports -->

| Report | What it is | Last updated |
|---|---|---|
| _none yet_ | — | — |

<!-- END GENERATED: reports -->

## Automation & status

<!-- BEGIN GENERATED: status -->

| workflow | schedule | last run |
|---|---|---|
| [![daily_cfb.yml](https://github.com/sportsdataverse/cfbfastR-data/actions/workflows/daily_cfb.yml/badge.svg)](https://github.com/sportsdataverse/cfbfastR-data/actions/workflows/daily_cfb.yml) | day 1 04:05 UTC in Jan-Aug; Mondays 06:30 UTC in Sep-Dec; Sundays 06:30 UTC in Sep-Dec; Saturdays 16:00 UTC in Sep-Dec; Saturdays 20:15 UTC in Sep-Dec; daily 04:05 UTC in Jan, Dec | 2026-08-30 |
| [![update_rosters.yml](https://github.com/sportsdataverse/cfbfastR-data/actions/workflows/update_rosters.yml/badge.svg)](https://github.com/sportsdataverse/cfbfastR-data/actions/workflows/update_rosters.yml) | on dispatch | 2026-08-30 |

<!-- END GENERATED: status -->

## License

The data in this repository and its releases is licensed under the [Creative Commons Attribution 4.0 International license (CC BY 4.0)](https://creativecommons.org/licenses/by/4.0/); see [LICENSE](LICENSE). You may share and adapt SportsDataverse's part of it for any purpose, including commercially, as long as you give credit. Suggested credit: "Data: SportsDataverse (sportsdataverse.org), CC BY 4.0."

The license covers SportsDataverse's rights in the data: how it was collected, cleaned, joined and modeled. It doesn't grant rights a source holds itself, such as league or team names and logos or a provider's own terms, and it doesn't cover betting lines or odds that appear in the data.

How this applies to private research, commercial use and upstream providers' terms: see [DATA-USE.md](https://github.com/sportsdataverse/sportsdataverse-data/blob/main/DATA-USE.md).
