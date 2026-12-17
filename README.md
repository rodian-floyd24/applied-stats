# NFL passing analysis | When is a deeper throw worth the risk?

On third-and-eight, a nine-yard throw reaches the first-down marker. The same pass on third-and-twelve leaves the receiver three yards to gain. This R analysis uses **2023 NFL play-by-play data** to measure both how far quarterbacks throw and how often they target the yards needed for a first down.

[Research question (PDF)](research_question.pdf) · [Analysis code](analyze_qb_air_aggressiveness_2023.R) · [Scouting report source](report_qb_air_aggressiveness.Rmd)

## What the analysis measures

| Question | Measure |
|---|---|
| Who throws deep? | Percentage of eligible throws traveling at least 20 yards in the air. |
| Who targets the line to gain? | Percentage with air yards at least as large as yards to go. |
| What is the trade-off? | Interception rate and expected points added (EPA) by throw depth. |
| Does the situation matter? | Breakdowns by down, red zone, pressure and play action where available. |
| How do drives end? | Team-level points, touchdowns and interceptions per qualifying drive. |

The analysis fits a **logistic regression** for interceptions and a **robust regression** for EPA. A squared air-yards term lets the relationship bend as throws get deeper. The models include down, distance, score differential and completion percentage over expected. The EPA model limits extreme values at the 1st and 99th percentiles and falls back to ordinary least squares if the robust fit fails.

The quarterback summary requires 100 qualifying plays per passer and team. The report uses a separate 20-attempt minimum for deep passing and excludes drives shorter than three plays from drive summaries. These comparisons describe associations in one season. Play design, receivers and defensive coverage can also affect outcomes.

## Reproduce the analysis

Use the **full** 2023 nflfastR play-by-play file. The [optional cleaning script](clean_nflfastR_pbp.R) makes a smaller table for exploration and drops fields the models require. From the repository root, run the following in R.

```r
install.packages(c("data.table", "nflfastR", "nflreadr", "ggplot2", "MASS", "knitr", "rmarkdown"))

if (!file.exists("nflfastR_pbp_2023.csv")) {
  data.table::fwrite(nflreadr::load_pbp(2023), "nflfastR_pbp_2023.csv")
}
source("build_qb_data_2023.R")
source("analyze_qb_air_aggressiveness_2023.R")
```

The [QB data builder](build_qb_data_2023.R) reads a local `nflfastR_player_stats_2023.csv` or fetches player statistics. It creates `qb_weekly_2023.csv` and `qb_season_2023.csv`. The analysis also checks the parent directory for existing inputs. See the [play-by-play preview](load_nflfastR_pbp.R) and [player statistics loader](load_player_stats_2023.R) to inspect data before modeling.

Start with **`outputs/summary.md`**. Then compare the two quartile plots and the regression coefficient tables in `outputs/`. The repository excludes generated results and input CSV files. The optional [R Markdown report](report_qb_air_aggressiveness.Rmd) uses those outputs, including the third- and fourth-down table, and requires Pandoc and XeLaTeX for PDF rendering.
