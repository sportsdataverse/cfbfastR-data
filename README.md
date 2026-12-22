# **cfbfastR-data** <a href='https://cfbfastR.sportsdataverse.org/'><img alt="cfbfastR hex logo" src='https://raw.githubusercontent.com/sportsdataverse/cfbfastR/main/logo.png' align="right" width="20%" min-width="100px"/></a>

**College football play-by-play, schedules, rosters and team info from CollegeFootballData, updated through the season and read by the `cfbfastR` R package and `sportsdataverse` for Python.**

<!-- badges: start -->

[![CFB data build](https://img.shields.io/github/actions/workflow/status/sportsdataverse/cfbfastR-data/daily_cfb.yml?branch=main&label=CFB%20data%20build&logo=github&style=for-the-badge)](https://github.com/sportsdataverse/cfbfastR-data/actions/workflows/daily_cfb.yml?query=branch%3Amain)
[![orphan scripts](https://img.shields.io/github/actions/workflow/status/sportsdataverse/cfbfastR-data/orphan_scripts.yml?branch=main&label=orphan%20scripts&logo=github&style=for-the-badge)](https://github.com/sportsdataverse/cfbfastR-data/actions/workflows/orphan_scripts.yml?query=branch%3Amain)
[![License: CC BY 4.0](https://img.shields.io/badge/License-CC%20BY%204.0-blue.svg?style=for-the-badge)](https://github.com/sportsdataverse/cfbfastR-data/blob/main/LICENSE)
[![Contributors](https://img.shields.io/github/contributors/sportsdataverse/cfbfastR-data?style=for-the-badge)](https://github.com/sportsdataverse/cfbfastR-data/graphs/contributors)
[![GitHub stars](https://img.shields.io/github/stars/sportsdataverse/cfbfastR-data?logo=github&style=for-the-badge)](https://github.com/sportsdataverse/cfbfastR-data)
[![X Follow](https://img.shields.io/twitter/follow/SportsDataverse?color=blue&label=%40SportsDataverse&logo=x&style=for-the-badge)](https://x.com/SportsDataverse)

<!-- badges: end -->
## **cfbfastR-data workflow diagram**

```mermaid
flowchart LR;
    S[CollegeFootballData API]-->W[week.R];
    S-->X[add_rosters.R];
    S-->Y[add_team_info.R];
    W-->P[cfbfastR_cfb_pbp release];
    W-->T[schedules/ player_stats/ data/];
    X-->U[rosters/];
    Y-->V[team_info/];
    P-->C[cfbfastR and sportsdataverse for Python];
    T-->C;
    U-->C;
    V-->C;
```

`scripts/daily_cfb_R_processor.sh` runs `week.R` for each season, publishes the play-by-play to
[`sportsdataverse-data`](https://github.com/sportsdataverse/sportsdataverse-data/releases) and
commits the other files here. The ESPN play-by-play and every `espn_cfb_*` release come from
[`cfbfastR-cfb-data`](https://github.com/sportsdataverse/cfbfastR-cfb-data).

## **What it produces**

### Releases

| Release tag | What it holds | Seasons | R | Python |
|---|---|---|---|---|
| [`cfbfastR_cfb_pbp`](https://github.com/sportsdataverse/sportsdataverse-data/releases/tag/cfbfastR_cfb_pbp) | One row per play from CollegeFootballData, with EPA and WPA | 2014 to current | `load_cfb_pbp()` | `load_cfb_pbp_r()` |
| [`cfb_team_info`](https://github.com/sportsdataverse/sportsdataverse-data/releases/tag/cfb_team_info) | One row per team per season, from `team_info/` | 2001 to current | — | `load_cfb_team_info()` |

### Files in this repository

| Folder | What it holds | Seasons | Updated |
|---|---|---|---|
| `schedules/` | One row per game | 2001 to current | Every build |
| `player_stats/` | One row per play, with the players involved | 2014 to current | Every build |
| `data/games_in_data_repo.csv` | The games in the play-by-play, read by `cfbfastR::update_cfb_db()` | 2014 to current | Every build |
| `data/rds/` | Players and positions for each play | 2014 to current | Every build |
| `rosters/` | One row per athlete, read by `load_cfb_rosters_cfbd()` in Python | 2004 to current | By hand, once a year |
| `team_info/` | One row per team | 2001 to current | By hand, once a year |
| `betting/` | Betting lines, one file for all seasons | All | By hand |

> **Frozen folders: don't use these for current data.** `pbp/` (2002 to 2021), `teams/`,
> `data/parquet/` and `cfb/` are no longer rebuilt. They stay because older code still links to
> them. `models/` is deprecated: `cfbfastR` uses it only as a fallback.

## **Usage**

### Load the data

In R:

```r
library(cfbfastR)

pbp <- load_cfb_pbp(seasons = 2026)            # CollegeFootballData, 2014 to current
espn_pbp <- load_espn_cfb_pbp(seasons = 2026)  # ESPN, 2004 to current
```

In Python:

```python
from sportsdataverse.cfb import load_cfb_pbp, load_cfb_pbp_r

pbp = load_cfb_pbp_r(seasons=[2026])   # CollegeFootballData, 2014 to current
espn_pbp = load_cfb_pbp(seasons=[2026])  # ESPN, 2004 to current
```

The 2003 play-by-play is only in the frozen files (2002 holds a single game):

```r
url <- "https://raw.githubusercontent.com/sportsdataverse/cfbfastR-data/main/pbp/parquet/play_by_play_2003.parquet"
download.file(url, "play_by_play_2003.parquet", mode = "wb")
pbp_2003 <- arrow::read_parquet("play_by_play_2003.parquet")
```

### Rebuild it

| Command | What it does |
|---|---|
| `bash scripts/daily_cfb_R_processor.sh -s 2026 -e 2026` | Fetches each season again, **publishes the play-by-play** and commits the files |
| `Rscript add_rosters.R` | Rebuilds `rosters/`; `update_rosters.yml` runs it |
| `Rscript add_team_info.R` | Rebuilds `team_info/`. It doesn't upload the release |
| `Rscript add_schedules.R` | Rebuilds `schedules/`, then **commits and pushes** |

- **Every rebuild calls CollegeFootballData.** There is no stored raw copy, so reprocessing a
  season means fetching it again. A failed week is tried up to three times.
- **The four ESPN stages in `R/` are off.** Their releases now come from `cfbfastR-cfb-data`. Set
  `RUN_ESPN_STAGES=1` to run them.

## **Repository layout**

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

## **Reports & explainers**

<!-- BEGIN GENERATED: reports -->

| Report | What it is | Last updated |
|---|---|---|
| _none yet_ | — | — |

<!-- END GENERATED: reports -->

## **Automation & status**

<!-- BEGIN GENERATED: status -->

| workflow | schedule | last run |
|---|---|---|
| [![daily_cfb.yml](https://github.com/sportsdataverse/cfbfastR-data/actions/workflows/daily_cfb.yml/badge.svg)](https://github.com/sportsdataverse/cfbfastR-data/actions/workflows/daily_cfb.yml) | day 1 04:05 UTC in Jan-Aug; Mondays 06:30 UTC in Sep-Dec; Sundays 06:30 UTC in Sep-Dec; Saturdays 16:00 UTC in Sep-Dec; Saturdays 20:15 UTC in Sep-Dec; daily 04:05 UTC in Jan, Dec | 2026-12-21 |
| [![orphan_scripts.yml](https://github.com/sportsdataverse/cfbfastR-data/actions/workflows/orphan_scripts.yml/badge.svg)](https://github.com/sportsdataverse/cfbfastR-data/actions/workflows/orphan_scripts.yml) | on push / PR / dispatch | 2026-12-11 |
| [![update_rosters.yml](https://github.com/sportsdataverse/cfbfastR-data/actions/workflows/update_rosters.yml/badge.svg)](https://github.com/sportsdataverse/cfbfastR-data/actions/workflows/update_rosters.yml) | on dispatch | 2026-12-19 |

| release tag | assets | size | last publish |
|---|---:|---:|---|
| [`cfbfastR_cfb_pbp`](https://github.com/sportsdataverse/sportsdataverse-data/releases/tag/cfbfastR_cfb_pbp) | 54 | 6,978.5 MB | 2026-12-21 |
| [`cfb_team_info`](https://github.com/sportsdataverse/sportsdataverse-data/releases/tag/cfb_team_info) | 52 | 5.0 MB | 2026-08-27 |

<!-- END GENERATED: status -->

## **Consumers**

The packages that read what this repo produces:

- **R:** [`cfbfastR`](https://cfbfastR.sportsdataverse.org/)
- **Python:** [`sportsdataverse.cfb`](https://py.sportsdataverse.org/)

Related repositories:

- [`cfbfastR-cfb-raw`](https://github.com/sportsdataverse/cfbfastR-cfb-raw): the ESPN scraper and the stored game files
- [`cfbfastR-cfb-data`](https://github.com/sportsdataverse/cfbfastR-cfb-data): the ESPN datasets, ratings and models

## **Stage inventory**

| Script | What it builds | Runs |
|---|---|---|
| `week.R` | Play-by-play, schedules, player stats and the games index | Every build |
| `add_rosters.R` | `rosters/` | By hand, once a year |
| `add_team_info.R` | `team_info/` | By hand, once a year |
| `add_schedules.R` | `schedules/` | By hand |
| `R/espn_cfb_01_pbp_creation.R` | ESPN play-by-play | Off |
| `R/espn_cfb_02_team_box_creation.R` | ESPN team box scores | Off |
| `R/espn_cfb_03_player_box_creation.R` | ESPN player box scores and schedules | Off |
| `R/espn_cfb_04_roster_creation.R` | ESPN rosters | Off |

## **Maintainer setup**

- **R** with the packages in [`DESCRIPTION`](DESCRIPTION).
- **Secrets (names only):** `CFBD_API_KEY` reads CollegeFootballData, `SDV_GH_TOKEN` uploads to
  `sportsdataverse-data`, and the built-in `GITHUB_TOKEN` commits to this repository.
- **Repository variables:** `CFBD_WORKERS` sets how many requests run at once, and
  `RUN_ESPN_STAGES` turns the ESPN stages on.
- **The folder paths are read by released packages.** Don't rename or move them.

## **The SportsDataverse**

`cfbfastR-data` is part of the [SportsDataverse](https://sportsdataverse.org/), a set of
open-source packages for sports data. It holds the CollegeFootballData play-by-play and reference files that `cfbfastR` and the Python package load.

| Package | Sport / Scope |
|---|---|
| [**cfbfastR**](https://cfbfastR.sportsdataverse.org/) | College football |
| [**hoopR**](https://hoopR.sportsdataverse.org/) | Men's basketball (NBA and NCAA) |
| [**wehoop**](https://wehoop.sportsdataverse.org/) | Women's basketball (WNBA and NCAA) |
| [**fastRhockey**](https://fastRhockey.sportsdataverse.org/) | Hockey (NHL and PWHL) |
| [**baseballr**](https://billpetti.github.io/baseballr/) | Baseball (MLB, MiLB, NCAA) |
| [**softballR**](https://github.com/sportsdataverse/softballR) | College softball |
| [**oddsapiR**](https://oddsapiR.sportsdataverse.org/) | Sports betting odds |
| [**recruitR**](https://recruitR.sportsdataverse.org/) | College football recruiting |
| [**usfootballR**](https://usfootballR.sportsdataverse.org/) | US soccer |
| [**cfbseedR**](https://cfbseedR.sportsdataverse.org/) · [**cfb4th**](https://cfb4th.sportsdataverse.org/) | CFB playoff simulation · fourth-down decisions |
| [**cfbplotR**](https://cfbplotR.sportsdataverse.org/) · [**sdvplotR**](https://sdvplotR.sportsdataverse.org/) · [**sportyR**](https://sportyR.sportsdataverse.org/) | Logos, colors, tables · playing surfaces |
| [**sportsdataverse-R**](https://r.sportsdataverse.org/) | Umbrella R metapackage |
| [**sportsdataverse-py**](https://py.sportsdataverse.org/) · [**sportsdataverse.js**](https://js.sportsdataverse.org/) | Python and Node.js |

See the full ecosystem at [sportsdataverse.org](https://sportsdataverse.org/).

## **Follow [cfbfastR](https://x.com/cfbfastR) and the [SportsDataverse](https://x.com/SportsDataverse) on X and star this repo**

[![X Follow](https://img.shields.io/twitter/follow/cfbfastR?color=blue&label=%40cfbfastR&logo=x&style=for-the-badge)](https://x.com/cfbfastR)
[![X Follow](https://img.shields.io/twitter/follow/SportsDataverse?color=blue&label=%40SportsDataverse&logo=x&style=for-the-badge)](https://x.com/SportsDataverse)

[![GitHub stars](https://img.shields.io/github/stars/sportsdataverse/cfbfastR-data.svg?color=eee&logo=github&style=for-the-badge&label=Star%20cfbfastR--data&maxAge=2592000)](https://github.com/sportsdataverse/cfbfastR-data)

## **Our Authors**

- [Saiem Gilani](https://x.com/saiemgilani)
  <a href="https://x.com/saiemgilani" target="blank"><img src="https://img.shields.io/twitter/follow/saiemgilani?color=blue&label=%40saiemgilani&logo=x&style=for-the-badge" alt="@saiemgilani" /></a>
  <a href="https://github.com/saiemgilani" target="blank"><img src="https://img.shields.io/github/followers/saiemgilani?color=eee&logo=Github&style=for-the-badge" alt="@saiemgilani" /></a>

- [Akshay Easwaran](https://x.com/akeaswaran)
  <a href="https://x.com/akeaswaran" target="blank"><img src="https://img.shields.io/twitter/follow/akeaswaran?color=blue&label=%40akeaswaran&logo=x&style=for-the-badge" alt="@akeaswaran" /></a>
  <a href="https://github.com/akeaswaran" target="blank"><img src="https://img.shields.io/github/followers/akeaswaran?color=eee&logo=Github&style=for-the-badge" alt="@akeaswaran" /></a>

- Jared Lee
  <a href="https://github.com/Kazink36" target="blank"><img src="https://img.shields.io/github/followers/Kazink36?color=eee&logo=Github&style=for-the-badge" alt="@Kazink36" /></a>

- [Eric Hess](https://x.com/arbitanalytics)
  <a href="https://x.com/arbitanalytics" target="blank"><img src="https://img.shields.io/twitter/follow/arbitanalytics?color=blue&label=%40arbitanalytics&logo=x&style=for-the-badge" alt="@arbitanalytics" /></a>
  <a href="https://github.com/ehess" target="blank"><img src="https://img.shields.io/github/followers/ehess?color=eee&logo=Github&style=for-the-badge" alt="@ehess" /></a>

## **Citations**

To cite this data in publications, please use:

```bibtex
@misc{cfbfastr_data,
  author = {Gilani, Saiem and Easwaran, Akshay and Lee, Jared and Hess, Eric},
  title = {cfbfastR-data: college football data for the SportsDataverse},
  url = {https://github.com/sportsdataverse/cfbfastR-data},
  year = {2021}
}
```

## **License**

The data in this repository and its releases is licensed under the [Creative Commons Attribution 4.0 International license (CC BY 4.0)](https://creativecommons.org/licenses/by/4.0/); see [LICENSE](LICENSE). You may share and adapt SportsDataverse's part of it for any purpose, including commercially, as long as you give credit. Suggested credit: "Data: SportsDataverse (sportsdataverse.org), CC BY 4.0."

The license covers SportsDataverse's rights in the data: how it was collected, cleaned, joined and modeled. It doesn't grant rights a source holds itself, such as league or team names and logos or a provider's own terms, and it doesn't cover betting lines or odds that appear in the data.

How this applies to private research, commercial use and upstream providers' terms: see [DATA-USE.md](https://github.com/sportsdataverse/sportsdataverse-data/blob/main/DATA-USE.md).
