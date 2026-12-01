# DRP Atlas

Shiny app to explore ex vivo drug response profiles (DRP). Visit [DRP-Atlas](https://leukemia-kispi.github.io/drp-atlas/) (works best with Firefox or Chrome)

## Views

The webapp exposes different views to explore the data:

| View | Function | What it shows |
|---|---|---|
| Distribution | `plot_distribution()` | Distribution of drug activity across the cohort |
| Volcano | `plot_volcano()` | Per-drug differential response between two groups (`differential_response()`). |
| Rank scatter | `plot_scatter()` | Percentile ranks for one sample across drugs or one drug across samples. |


## Local development

```r
renv::restore()          # install the locked package versions
pkgload::load_all()
run_app()
```

or with Docker:

```sh
docker build -t drp-atlas .
docker run -p 3838:3838 drp-atlas   # http://localhost:3838
```

or in the browser using [shinylive](https://posit-dev.github.io/r-shinylive/):

```sh
Rscript tools/build-shinylive.R _site   # verifies checksums, exports _site/
Rscript -e 'httpuv::runStaticServer("_site")'
```

## Data versioning

The data are stored as a [pins](https://pins.rstudio.com) board in
`inst/board` with semantic versioning

To release a new version, run from the package root

```r
pkgload::load_all()
board <- board_features("inst/board")
import_features(
  "path/to/features.csv",
  version = "1.1.0",
  notes = "Added new drugs and samples",
  board = board
)
list_feature_versions(board)
```

> The package uses semantic versioning: Major versions and minor versions for API changes, and patch versions for corrections or datasets updates.

## License

MIT, see [LICENSE.md](LICENSE.md).
