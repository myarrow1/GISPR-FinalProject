# Night Transit Service Dashboard

How transfers work at night (18:00 to 06:00) on King County Metro and Sound Transit.

- **Notebook** (how it was built, with diagrams and code): `index.qmd`, rendered to
  `docs/index.html` and published with GitHub Pages.
- **Dashboard**: the Shiny app in `app/`, hosted on shinyapps.io.

## Project layout

| Folder / file | What it holds |
|---|---|
| `index.qmd` | The Quarto notebook. Render it (RStudio's Render button, or `quarto render`) to update `docs/index.html`. |
| `GISPR_test_code.R` | My early exploration of the GTFS data (reproduced in the notebook). |
| `scripts/` | The data pipeline, run in order: 01, 02, 03, 04, 04b, 05, 06, 08, 09, 10, 11, 12, 13 (there is no 07). |
| `R/` | Shared functions: GTFS helpers, transfer settings, stop hubs, and the C++ search code. |
| `app/` | The Shiny dashboard. `app/data/` is the data it reads, written by `scripts/13_app_data.R`. |
| `deploy/deploy_shinyapps.R` | Deploys `app/` to shinyapps.io. |
| `notebook/` | Helpers for the notebook: tab screenshots and the post-render clean-up. |
| `images/` | Dashboard screenshots used in the notebook. |
| `inputs/`, `outputs/` | Downloaded feeds and pipeline outputs. Not on GitHub (too large): the scripts rebuild them. |

## Running it

1. Open `gispr-project.Rproj` in RStudio.
2. Run the scripts in `scripts/` in the order above. Step 01 downloads the feeds.
3. Run the dashboard locally: `shiny::runApp("app")`.
4. Render the notebook: open `index.qmd` and click **Render**.

## Publishing

- **Notebook**: in the GitHub repository, Settings > Pages > Deploy from a branch > `main`,
  folder `/docs`.
- **Dashboard**: see `deploy/deploy_shinyapps.R`. Then set `dashboard_url` (and `repo_url`) at the
  top of `index.qmd` and render again, so the notebook's Launch button points to the app.
