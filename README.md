# DRP Explorer

Shiny app to explore ex vivo drug response profiles (DRP).

## Run

```r
renv::restore()          # install the locked package versions
pkgload::load_all()
run_app()
```

or with Docker:

```sh
docker build -t drp-explorer .
docker run -p 3838:3838 drp-explorer   # http://localhost:3838
```

## Views

All views use the cohort defined in the global sidebar (diagnosis, disease
stage, subtype, tissue, fresh/frozen) and the selected dataset version.

| View | Function | What it shows |
|---|---|---|
| Distribution | `plot_distribution()` | Distribution of drug activity across the cohort |
| Volcano | `plot_volcano()` | Per-drug differential response between two groups (`differential_response()`). |
| Rank scatter | `plot_scatter()` | Percentile ranks for one sample across drugs or one drug across samples. |

## Data versioning

The data are stored as a [pins](https://pins.rstudio.com) board in
`inst/board` with semantic versioning

To release a new version

```sh
Rscript data-raw/import_features.R path/to/features.csv 1.1.0 "Added 40 relapse samples"
```