# Social participation indicators in municipal sanitation and solid waste planning (Espírito Santo, Brazil)

Data and code for the article *Monitoring Social Participation in Municipal Sanitation and Solid Waste Planning: A Practice-Grounded Indicator Set Applied Across Three Planning Stages in Brazil* (Environmental Management, revised submission 2026).
The repository reproduces every statistic, table and figure reported in the article from municipality-by-stage counts and individual expert ratings.

## Quick start

```
Rscript R/analysis.R      # run from the repository root; about 3 minutes
```

Requirements: R >= 4.3 with the packages `dplyr`, `tidyr`, `readr`, `ggplot2`, `lme4`, `emmeans`, `patchwork` (tested with R 4.6.1). The script uses relative paths only, sets a random seed (20261130), recomputes every indicator from the counts and stops if a recomputed value differs from the stored one, and makes no replacement of missing values by zero. Results are written to `output/` (tables `T01`–`T27` (including `T13b`) as CSV, figures as PNG and PDF, and `results_summary.txt` with the session information).

## Contents

| Path | Content |
|---|---|
| `data/dataset_stage_level.csv` | One row per municipality and stage: attendance, population denominator, numerators and denominators of every indicator, forms returned and answers by item, outreach instruments, meeting date, hearing venue type, flags, and the recomputed indicators. |
| `data/data_dictionary.csv` | Definition of every column. |
| `data/expert_ratings_long.csv` | 770 ratings of the expert panel (10 evaluators x 11 statements x 7 indicators); evaluators anonymized (E01-E10). AOI was appraised under the label CEI. |
| `data/decision_log.csv` | Every reconciliation decision: source conflict, value used, alternatives, rule, and whether authors' confirmation is still needed. |
| `data/channels_wave2.csv` | How attendees learned about the meeting (diagnosis forms of the 11 second-wave municipalities). |
| `R/analysis.R` | Single analysis script. |
| `output/` | Tables, figures and summary produced by the script. |
| `provenance/` | Python scripts that parsed the original spreadsheets, the meeting calendar, and IBGE population series used to build the data files. They refer to local copies of the original records and are included for transparency; they are not needed to reproduce the statistics. |

## Notes on the data

* Attendance records are attendance occasions, not distinct persons (attendance lists were not linked across stages). The total is 3,625 (2,302 at diagnosis in 29 municipalities, 667 at planning in 18, 656 at public hearings in 17).
* Population denominators are IBGE estimates for the reference year (2014 for the first wave, 2016 for the second).
* MI and CCI divide "yes" answers by attendees; versions over returned forms are also provided. Items differ between the first and second wave at diagnosis (column `instrument`).
* RI1 is undefined (missing) when no organization was mapped (five municipalities).
* Outreach denominators for the planning and hearing stages come from the municipal calculation sheets; an earlier version of the dataset differs in 30 cells and is used as a sensitivity analysis (`outreach_den_S2`).

## Changes in this version (v2.0)

The files of the first release (an earlier supplementary table, the earlier script and two workbooks) were replaced because they contained inconsistencies identified during peer review: percent-scale and mislabeled columns, population transcription errors, counts of affirmative answers copied between indicators, and a script that could not run on the shared files. The earlier versions remain available in the git history.

## Citation and contact

Please cite the article. Questions: corresponding author, Rodrigo Pratte Santos (rodrigo.pratte@ufes.br), Environmental Sanitation Management Laboratory (LAGESA), Federal University of Espírito Santo. Licences are described in the next section.

## Licence

* Code (`R/` and `provenance/`): MIT Licence (file `LICENSE`).
* Data and results (`data/` and `output/`): Creative Commons Attribution 4.0 International, CC BY 4.0 (file `LICENSE-DATA.txt`; https://creativecommons.org/licenses/by/4.0/).

Please cite the article when reusing the data or the code.
